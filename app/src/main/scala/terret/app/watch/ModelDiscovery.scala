package terret.app.watch

import heddle.client.Client
import heddle.http.Method
import heddle.http.header.Headers
import terret.catalog.*
import terret.model.ModelCatalog
import zio.{durationInt, Chunk, IO, UIO, ZIO}

import java.nio.charset.StandardCharsets.UTF_8
import scala.jdk.CollectionConverters.*

/** Lists models for the editor. A failed source becomes a reason. The sessions page does not call this. */
object ModelDiscovery:
  private val AwsWait  = 15.seconds
  private val HttpWait = 5.seconds
  private val BodyCap  = 1024 * 1024

  def sessionModels(aliases: AliasCatalog, catalog: ModelCatalog): UIO[Chunk[String]] =
    for
      rows <- aliases.list.orElseSucceed(Chunk.empty)
      keys <- catalog.known.orElseSucceed(Chunk.empty)
    yield (rows.flatMap(row => Route.names(row.alias)) ++ keys.map(_.value)).distinct.sorted

  def form(aliases: AliasCatalog, catalog: ModelCatalog, query: WatchQuery): UIO[ModelForm] =
    for
      workers <- catalog.known.map(_.map(_.value)).orElseSucceed(Chunk.empty)
      rows    <- aliases.list.orElseSucceed(Chunk.empty)
      held    <- aliases.providers.orElseSucceed(Chunk.empty)
      hosts = ModelLists.remembered(rows.map(_.provider match
        case Provider.OpenAi(base) => base.value))
      regions = bedrockRegions(held)
      region  = query.region.orElse(regions.headOption).getOrElse(ModelLists.DefaultRegion)
      listed <- query.source match
        case ModelSource.Xai     => xai(rows, aliases)
        case ModelSource.Bedrock => bedrock(region)
        case ModelSource.Other   => other(query.host, rows, aliases)
      save = prepared(query.source, region, query.host, rows, held)
    yield ModelForm(listed.models, listed.unavailable, save, hosts, regions, region, workers.distinct.sorted)

  /** One HTTP read. Tests pass a stub. The live edge is [[Transport.http]]. */
  def readOpenAi(
      url: String,
      stored: Option[String],
      transport: Transport,
  ): UIO[SourceList] =
    transport
      .send(url, None)
      .foldZIO(
        reason => ZIO.succeed(SourceList.Unavailable(reason)),
        reply =>
          if reply.status == 401 then
            stored match
              case None      => ZIO.succeed(SourceList.Unavailable("a key is missing"))
              case Some(key) =>
                transport.send(url, Some(key)).fold(SourceList.Unavailable(_), interpret)
          else ZIO.succeed(interpret(reply)),
      )

  private def xai(rows: Chunk[RedactedAlias], aliases: AliasCatalog): UIO[SourceList] =
    keyFor(rows.filter(row => ModelLists.xaiHost(row.provider)), aliases).flatMap {
      case None      => ZIO.succeed(SourceList.Unavailable("a key is missing"))
      case Some(key) =>
        Transport.http.send(ModelLists.XaiBase + "/models", Some(key)).fold(SourceList.Unavailable(_), interpret)
    }

  private def other(
      host: Option[String],
      rows: Chunk[RedactedAlias],
      aliases: AliasCatalog,
  ): UIO[SourceList] =
    host.map(_.trim).filter(_.nonEmpty) match
      case None      => ZIO.succeed(SourceList.Ready(Chunk.empty))
      case Some(raw) =>
        ModelLists.endpoint(raw) match
          case Left(reason) => ZIO.succeed(SourceList.Unavailable(reason))
          case Right(base)  =>
            val same = rows.filter(_.provider match
              case Provider.OpenAi(url) => url.value == base)
            keyFor(same, aliases).flatMap(stored => readOpenAi(s"$base/models", stored, Transport.http))

  private def bedrock(region: String): UIO[SourceList] =
    ModelLists.awsArgv(region) match
      case Left(reason) => ZIO.succeed(SourceList.Unavailable(reason))
      case Right(argv)  =>
        ZIO
          .scoped {
            ZIO
              .acquireRelease(
                ZIO.attemptBlocking(new ProcessBuilder(argv.asJava).redirectErrorStream(true).start())
              )(process => ZIO.attemptBlocking(process.destroyForcibly()).ignore)
              .flatMap { process =>
                ZIO.attemptBlocking {
                  val text = new String(process.getInputStream.readNBytes(BodyCap), UTF_8)
                  (process.waitFor(), text)
                }
              }
          }
          .timeout(AwsWait)
          .map {
            case None            => SourceList.Unavailable("aws timed out")
            case Some((0, text)) =>
              ModelLists.bedrock(text).fold(SourceList.Unavailable(_), SourceList.Ready(_))
            case Some((_, text)) => SourceList.Unavailable(awsReason(text))
          }
          .catchAll(_ => ZIO.succeed(SourceList.Unavailable("aws is not available")))

  private def prepared(
      source: ModelSource,
      region: String,
      host: Option[String],
      rows: Chunk[RedactedAlias],
      held: Chunk[AuthProvider],
  ): Option[PreparedSave] =
    source match
      case ModelSource.Xai =>
        rows.flatMap { row =>
          if ModelLists.xaiHost(row.provider) then
            authOf(row.auth) match
              case Some((kind, name)) => Chunk(PreparedSave(ModelLists.XaiBase, kind, name))
              case None               => Chunk.empty
          else Chunk.empty
        }.headOption
      case ModelSource.Bedrock =>
        ModelLists.mantle(region).toOption.flatMap { base =>
          bedrockProvider(held).map(name => PreparedSave(base, "provider", name))
        }
      case ModelSource.Other =>
        host.flatMap(raw => ModelLists.endpoint(raw).toOption).map { base =>
          val named = rows.flatMap { row =>
            row.provider match
              case Provider.OpenAi(url) if url.value == base =>
                authOf(row.auth) match
                  case Some(pair) => Chunk(pair)
                  case None       => Chunk.empty
              case _ => Chunk.empty
          }.headOption
          named match
            case Some((kind, name)) => PreparedSave(base, kind, name)
            case None               => PreparedSave(base, "none", "")
        }

  private def authOf(auth: ShownAuth): Option[(String, String)] =
    auth match
      case ShownAuth.Secret(name, true) => Some(("secret", name.value))
      case ShownAuth.Env(name)          => Some(("env", name.value))
      case ShownAuth.Provider(name)     => Some(("provider", name.value))
      case _                            => None

  private def keyFor(rows: Chunk[RedactedAlias], aliases: AliasCatalog): UIO[Option[String]] =
    ZIO.foldLeft(rows)(Option.empty[String]) { (found, row) =>
      found match
        case some @ Some(_) => ZIO.succeed(some)
        case None           =>
          row.auth match
            case ShownAuth.Secret(name, true) =>
              aliases.readCredential(name).orElseSucceed(None).map(_.map(_.wire).filter(_.nonEmpty))
            case ShownAuth.Env(name) =>
              zio.System.env(name.value).orElseSucceed(None).map(_.filter(_.nonEmpty))
            case _ => ZIO.succeed(None)
    }

  private def bedrockProvider(held: Chunk[AuthProvider]): Option[String] =
    held.collectFirst { case provider if provider.name.value.toLowerCase.contains("bedrock") => provider.name.value }

  private def bedrockRegions(held: Chunk[AuthProvider]): Chunk[String] =
    val found = held.flatMap(_.args.map(_.value)).flatMap(raw => ModelLists.region(raw).toOption.filter(looks))
    val named = if found.isEmpty then Chunk(ModelLists.DefaultRegion) else found.distinct
    named

  private def looks(raw: String): Boolean =
    raw.count(_ == '-') >= 2 && raw.exists(_.isDigit)

  private def interpret(reply: Reply): SourceList =
    if reply.status == 401 then SourceList.Unavailable("a key is missing")
    else if reply.status != 200 then SourceList.Unavailable("the model list was refused")
    else ModelLists.openai(reply.body).fold(SourceList.Unavailable(_), SourceList.Ready(_))

  private def awsReason(text: String): String =
    val lower = text.toLowerCase
    if lower.contains("expired") || lower.contains("unable to locate credentials") || lower.contains("sso") then
      "aws login expired"
    else if lower.contains("not found") || lower.contains("no such file") then "aws is not available"
    else "aws could not list models"

  final case class Reply(status: Int, body: String)

  trait Transport:
    def send(url: String, bearer: Option[String]): IO[String, Reply]

  object Transport:
    val http: Transport = new:
      def send(url: String, bearer: Option[String]): IO[String, Reply] =
        val headers = bearer.fold(Headers.empty)(token => Headers("Authorization", s"Bearer $token"))
        val config  = Client.Config.default.copy(connectTimeout = 3.seconds, idleTimeout = HttpWait)
        Client
          .request(Method.GET, url, headers, config = config)
          .timeout(HttpWait)
          .mapError(_ => "the host did not answer")
          .flatMap {
            case None           => ZIO.fail("the host did not answer")
            case Some(response) =>
              ZIO.succeed(Reply(response.status.code, response.body.text.getOrElse("")))
          }
end ModelDiscovery

enum SourceList:
  case Ready(ids: Chunk[String])
  case Unavailable(reason: String)

  def models: Chunk[String] = this match
    case Ready(ids)     => ids
    case Unavailable(_) => Chunk.empty

  def unavailable: Option[String] = this match
    case Ready(_)            => None
    case Unavailable(reason) => Some(reason)
end SourceList
