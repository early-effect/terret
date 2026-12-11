package terret.app.watch

import heddle.client.Client
import heddle.http.Method
import heddle.http.header.Headers
import terret.catalog.*
import terret.model.ModelCatalog
import zio.{durationInt, Chunk, Duration, IO, UIO, ZIO}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** Lists models for the editor. A failed source becomes a reason. The sessions page does not call this. */
object ModelDiscovery:
  private val AwsWait   = 15.seconds
  private val LoginWait = 5.minutes
  private val HttpWait  = 5.seconds
  private val BodyCap   = 1024 * 1024

  /** Harness model keys only. A saved alias is a route name, not a key the session opener accepts. */
  def sessionModels(catalog: ModelCatalog): UIO[Chunk[String]] =
    catalog.known.orElseSucceed(Chunk.empty).map(keys => Chunk.fromIterable(keys.map(_.value).distinct).sorted)

  def form(
      aliases: AliasCatalog,
      query: WatchQuery,
      aws: AwsRun = AwsRun.live,
      configText: UIO[String] = AwsRun.configText,
      profileEnv: UIO[Option[String]] = AwsRun.profileEnv,
  ): UIO[ModelForm] =
    stage(aliases, query, aws, configText, profileEnv).flatMap { (shown, rest) =>
      rest match
        case None         => ZIO.succeed(shown)
        case Some(review) => review
    }

  /** Profiles and the selected region from the AWS config file. This does not start a process. */
  def shell(
      aliases: AliasCatalog,
      query: WatchQuery,
      configText: UIO[String] = AwsRun.configText,
      profileEnv: UIO[Option[String]] = AwsRun.profileEnv,
  ): UIO[ModelForm] =
    for
      rows <- aliases.list.orElseSucceed(Chunk.empty)
      held <- aliases.providers.orElseSucceed(Chunk.empty)
      text <- configText
      env  <- profileEnv
      profiles = BedrockGrant.parse(text)
      names    = profiles.map(_.name)
      hosts    = hostsOf(rows)
    yield BedrockGrant.choose(profiles, query.profile, env) match
      case Left(reason) =>
        ModelForm(
          Chunk.empty,
          Some(reason),
          None,
          hosts,
          Chunk(ModelLists.DefaultRegion),
          ModelLists.DefaultRegion,
          names,
        )
      case Right(profile) =>
        val region  = query.region.orElse(profile.region).getOrElse(ModelLists.DefaultRegion)
        val save    = prepared(query.source, region, query.host, rows, held)
        val missing =
          if save.isEmpty then Some("no bedrock auth provider for this region") else None
        ModelForm(
          Chunk.empty,
          missing,
          save,
          hosts,
          Chunk(region),
          region,
          names,
          profile.name,
          access = Some("Checking which models this role can invoke."),
          loading = true,
        )

  /** The role catalog, and the availability filter when the policy allows every model. The filter effect has not run.
    */
  def stage(
      aliases: AliasCatalog,
      query: WatchQuery,
      aws: AwsRun = AwsRun.live,
      configText: UIO[String] = AwsRun.configText,
      profileEnv: UIO[Option[String]] = AwsRun.profileEnv,
  ): UIO[(ModelForm, Option[UIO[ModelForm]])] =
    for
      rows <- aliases.list.orElseSucceed(Chunk.empty)
      held <- aliases.providers.orElseSucceed(Chunk.empty)
      hosts = hostsOf(rows)
      picked <- query.source match
        case ModelSource.Bedrock => bedrock(query, aws, configText, profileEnv)
        case ModelSource.Xai     =>
          xai(rows, aliases).map(list =>
            BedrockPage(
              list,
              Chunk.empty,
              "",
              "",
              AwsSession.SignedOut,
              Chunk(ModelLists.DefaultRegion),
              ModelLists.DefaultRegion,
            )
          )
        case ModelSource.Other =>
          other(query.host, rows, aliases).map(list =>
            BedrockPage(
              list,
              Chunk.empty,
              "",
              "",
              AwsSession.SignedOut,
              Chunk(ModelLists.DefaultRegion),
              ModelLists.DefaultRegion,
            )
          )
      save    = prepared(query.source, picked.region, query.host, rows, held)
      missing =
        if query.source == ModelSource.Bedrock && save.isEmpty && picked.list.unavailable.isEmpty then
          Some("no bedrock auth provider for this region")
        else picked.list.unavailable
      publish = (page: BedrockPage) =>
        ModelForm(
          page.list.models,
          missing,
          save,
          hosts,
          page.regions,
          page.region,
          page.profiles,
          page.profile,
          page.role,
          page.session,
          page.access,
          page.checking,
        )
      shown = publish(picked)
      rest  = Option.when(picked.checking)(review(picked, aws).map(publish))
    yield (shown, rest)

  private def hostsOf(rows: Chunk[RedactedAlias]): Chunk[String] =
    ModelLists.remembered(rows.map(_.provider match
      case Provider.OpenAi(base) => base.value))

  /** Sign in or refresh. A profile that is not in the config file never starts a process. The default profile remints
    * the stored provider when one exists. Any other profile is `aws sso login`.
    */
  def signIn(
      profile: String,
      region: String,
      held: Chunk[AuthProvider],
      aliases: AliasCatalog,
      aws: AwsRun = AwsRun.live,
      configText: UIO[String] = AwsRun.configText,
      profileEnv: UIO[Option[String]] = AwsRun.profileEnv,
  ): UIO[Either[String, Unit]] =
    for
      text <- configText
      env  <- profileEnv
      profiles = BedrockGrant.parse(text)
      result <- BedrockGrant.choose(profiles, Some(profile), env) match
        case Left(reason)  => ZIO.succeed(Left(reason))
        case Right(chosen) =>
          val preferred = BedrockGrant.choose(profiles, None, env).toOption.map(_.name)
          bedrockProvider(held, region) match
            case Some(provider) if preferred.contains(chosen.name) => refresh(aliases, provider)
            case _                                                 =>
              BedrockGrant.loginArgv(chosen.name) match
                case Left(reason) => ZIO.succeed(Left(reason))
                case Right(argv)  => aws.login(argv).either.map(_.left.map(_ => BedrockGrant.LoginFailed))
    yield result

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

  private def bedrock(
      query: WatchQuery,
      aws: AwsRun,
      configText: UIO[String],
      profileEnv: UIO[Option[String]],
  ): UIO[BedrockPage] =
    for
      text <- configText
      env  <- profileEnv
      profiles = BedrockGrant.parse(text)
      names    = profiles.map(_.name)
      page <- BedrockGrant.choose(profiles, query.profile, env) match
        case Left(reason) =>
          ZIO.succeed(blank(SourceList.Unavailable(reason), names, "", "", AwsSession.SignedOut))
        case Right(profile) =>
          val region = query.region.orElse(profile.region).getOrElse(ModelLists.DefaultRegion)
          BedrockGrant.identityArgv(profile.name) match
            case Left(reason) =>
              ZIO.succeed(
                blank(SourceList.Unavailable(reason), names, profile.name, profile.role, AwsSession.SignedOut, region)
              )
            case Right(argv) =>
              aws
                .run(argv)
                .foldZIO(
                  reason =>
                    ZIO.succeed(
                      blank(
                        SourceList.Unavailable(reason),
                        names,
                        profile.name,
                        profile.role,
                        AwsSession.SignedOut,
                        profile.region.getOrElse(ModelLists.DefaultRegion),
                      )
                    ),
                  body => allow(profile, names, region, body, aws),
                )
    yield page

  private def allow(
      profile: BedrockGrant.Profile,
      names: Chunk[String],
      asked: String,
      identity: String,
      aws: AwsRun,
  ): UIO[BedrockPage] =
    BedrockGrant.roleName(identity) match
      case None =>
        ZIO.succeed(
          blank(
            SourceList.Unavailable(BedrockGrant.PolicyUnreadable),
            names,
            profile.name,
            profile.role,
            AwsSession.SignedIn,
            asked,
          )
        )
      case Some(role) =>
        policies(profile.name, role, aws).foldZIO(
          _ =>
            ZIO.succeed(
              blank(
                SourceList.Unavailable(BedrockGrant.PolicyUnreadable),
                names,
                profile.name,
                role,
                AwsSession.SignedIn,
                asked,
              )
            ),
          documents =>
            val grant   = BedrockGrant.policies(documents)
            val regions = BedrockGrant.regions(grant, profile.region)
            val region  =
              Option(asked).filter(regions.contains).orElse(regions.headOption).getOrElse(ModelLists.DefaultRegion)
            BedrockGrant.profilesArgv(region, profile.name) match
              case Left(reason) =>
                ZIO.succeed(
                  page(SourceList.Unavailable(reason), names, profile.name, role, AwsSession.SignedIn, regions, region)
                )
              case Right(argv) =>
                aws
                  .run(argv)
                  .foldZIO(
                    reason =>
                      ZIO.succeed(
                        page(
                          SourceList.Unavailable(reason),
                          names,
                          profile.name,
                          role,
                          AwsSession.SignedIn,
                          regions,
                          region,
                        )
                      ),
                    json =>
                      ModelLists.bedrock(json) match
                        case Left(reason) =>
                          ZIO.succeed(
                            page(
                              SourceList.Unavailable(reason),
                              names,
                              profile.name,
                              role,
                              AwsSession.SignedIn,
                              regions,
                              region,
                            )
                          )
                        case Right(ids) =>
                          val shown = BedrockGrant.visible(grant, region, ids)
                          if !BedrockGrant.broad(grant, region) then
                            ZIO.succeed(
                              page(
                                SourceList.Ready(shown),
                                names,
                                profile.name,
                                role,
                                AwsSession.SignedIn,
                                regions,
                                region,
                                Some("Models this role may invoke in this region."),
                              )
                            )
                          else
                            ZIO.succeed(
                              page(
                                SourceList.Ready(shown),
                                names,
                                profile.name,
                                role,
                                AwsSession.SignedIn,
                                regions,
                                region,
                                Some("Checking which models this role can invoke."),
                                checking = true,
                              )
                            ),
                  ),
        )

  private def policies(profile: String, role: String, aws: AwsRun): IO[String, Chunk[String]] =
    for
      attached <- must(BedrockGrant.attachedArgv(profile, role), aws)
      arns     <- ZIO.fromEither(BedrockGrant.attachedArns(attached))
      managed  <- ZIO.foreach(arns) { arn =>
        for
          meta    <- must(BedrockGrant.policyArgv(profile, arn), aws)
          version <- ZIO.fromEither(BedrockGrant.defaultVersion(meta))
          doc     <- must(BedrockGrant.versionArgv(profile, arn, version), aws)
        yield doc
      }
      inline <- must(BedrockGrant.inlineArgv(profile, role), aws)
      names  <- ZIO.fromEither(BedrockGrant.inlineNames(inline))
      local  <- ZIO.foreach(names)(name => must(BedrockGrant.inlineDocArgv(profile, role, name), aws))
    yield managed ++ local

  private def must(argv: Either[String, List[String]], aws: AwsRun): IO[String, String] =
    argv match
      case Left(_)     => ZIO.fail(BedrockGrant.PolicyUnreadable)
      case Right(args) => aws.run(args).mapError(_ => BedrockGrant.PolicyUnreadable)

  private def blank(
      list: SourceList,
      profiles: Chunk[String],
      profile: String,
      role: String,
      session: AwsSession,
      region: String = ModelLists.DefaultRegion,
  ): BedrockPage =
    page(list, profiles, profile, role, session, Chunk(region), region)

  private def page(
      list: SourceList,
      profiles: Chunk[String],
      profile: String,
      role: String,
      session: AwsSession,
      regions: Chunk[String],
      region: String,
      access: Option[String] = None,
      checking: Boolean = false,
  ): BedrockPage =
    BedrockPage(list, profiles, profile, role, session, regions, region, access, checking)

  private def review(page: BedrockPage, aws: AwsRun): UIO[BedrockPage] =
    narrow(page.profile, page.region, page.list.models, aws).map { kept =>
      val (models, note) = kept match
        case None =>
          (
            page.list.models,
            "This role's policy allows every model in the region. Availability for each model could not be read.",
          )
        case Some(open) if open.isEmpty && page.list.models.nonEmpty =>
          (Chunk.empty[String], "This role cannot invoke any model in this region.")
        case Some(open) =>
          (open, "Models this role can invoke in this region.")
      page.copy(list = SourceList.Ready(models), access = Some(note), checking = false)
    }

  /** `None` means the availability read could not be trusted, so the caller keeps the policy list. */
  private def narrow(
      profile: String,
      region: String,
      ids: Chunk[String],
      aws: AwsRun,
  ): UIO[Option[Chunk[String]]] =
    ids.headOption match
      case None       => ZIO.succeed(Some(Chunk.empty))
      case Some(head) =>
        one(profile, region, head, aws).flatMap {
          case None | Some(BedrockGrant.Access.Unknown) => ZIO.succeed(None)
          case Some(first)                              =>
            ZIO
              .foreachPar(ids.drop(1))(id => one(profile, region, id, aws).map(id -> _))
              .withParallelism(8)
              .map { rest =>
                Some(((head -> Some(first)) +: rest).flatMap {
                  case (_, Some(BedrockGrant.Access.Blocked)) => Chunk.empty
                  case (id, _)                                => Chunk(id)
                })
              }
        }

  private def one(
      profile: String,
      region: String,
      model: String,
      aws: AwsRun,
  ): UIO[Option[BedrockGrant.Access]] =
    BedrockGrant.availabilityArgv(region, profile, model) match
      case Left(_)     => ZIO.succeed(None)
      case Right(argv) =>
        aws.run(argv).fold(_ => None, body => Some(BedrockGrant.availability(body)))

  private final case class BedrockPage(
      list: SourceList,
      profiles: Chunk[String],
      profile: String,
      role: String,
      session: AwsSession,
      regions: Chunk[String],
      region: String,
      access: Option[String] = None,
      checking: Boolean = false,
  )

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
        bedrockProvider(held, region).flatMap { provider =>
          BedrockGrant
            .saveBase("us.xai.listed", region)
            .map(base => PreparedSave(base, "provider", provider.name.value))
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

  private def bedrockProvider(held: Chunk[AuthProvider], region: String): Option[AuthProvider] =
    val bedrock = held.filter(_.name.value.toLowerCase.contains("bedrock"))
    val named   = bedrock.find(_.args.exists(_.value == region))
    val plain   = bedrock.find(provider => !provider.args.exists(arg => BedrockGrant.realRegion(arg.value)))
    named.orElse(plain)

  private def refresh(aliases: AliasCatalog, provider: AuthProvider): UIO[Either[String, Unit]] =
    BearerMint.live(aliases).flatMap { mint =>
      mint
        .bearer(ThinkerAuth.Provider(provider.name), refresh = true)
        .foldZIO(
          _ => ZIO.succeed(Left(BedrockGrant.LoginFailed)),
          minted => ZIO.succeed(if minted.isDefined then Right(()) else Left(BedrockGrant.LoginFailed)),
        )
    }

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

  /** Fixed argv only. `run` returns stdout and never the error text. `login` inherits the terminal so the browser
    * prompt is visible, and it does not copy that text into the page.
    */
  trait AwsRun:
    def run(argv: List[String]): IO[String, String]
    def login(argv: List[String]): IO[String, Unit]

  object AwsRun:
    val live: AwsRun = new:
      def run(argv: List[String]): IO[String, String] =
        capture(argv, AwsWait, inherit = false).flatMap {
          case None                => ZIO.fail("aws timed out")
          case Some((0, out, _))   => ZIO.succeed(out)
          case Some((_, out, err)) => ZIO.fail(awsReason(s"$out $err"))
        }

      def login(argv: List[String]): IO[String, Unit] =
        capture(argv, LoginWait, inherit = true).flatMap {
          case Some((0, _, _)) => ZIO.unit
          case _               => ZIO.fail(BedrockGrant.LoginFailed)
        }

    val configText: UIO[String] =
      zio.System.property("user.home").orElseSucceed(None).flatMap {
        case None       => ZIO.succeed("")
        case Some(home) =>
          ZIO
            .attemptBlocking {
              val path = Path.of(home, ".aws", "config")
              if Files.isRegularFile(path) then Files.readString(path) else ""
            }
            .orElseSucceed("")
      }

    val profileEnv: UIO[Option[String]] =
      zio.System.env("DSH_BEDROCK_PROFILE").orElseSucceed(None).flatMap {
        case Some(value) if value.trim.nonEmpty => ZIO.succeed(Some(value.trim))
        case _ => zio.System.env("AWS_PROFILE").orElseSucceed(None).map(_.map(_.trim).filter(_.nonEmpty))
      }

    private def capture(argv: List[String], wait: Duration, inherit: Boolean): UIO[Option[(Int, String, String)]] =
      ZIO
        .scoped {
          ZIO
            .acquireRelease(
              ZIO.attemptBlocking {
                val builder = new ProcessBuilder(argv.asJava)
                if inherit then
                  val _ = builder.inheritIO()
                builder.start()
              }
            )(process => ZIO.succeed(halt(process)))
            .flatMap { process =>
              ZIO.attemptBlocking {
                if inherit then (process.waitFor(), "", "")
                else
                  val out = new String(process.getInputStream.readNBytes(BodyCap), UTF_8)
                  val err = new String(process.getErrorStream.readNBytes(BodyCap), UTF_8)
                  (process.waitFor(), out, err)
              }
            }
        }
        .timeout(wait)
        .orElseSucceed(None)

    private def halt(process: Process): Unit =
      val handle = process.toHandle()
      handle.descendants().forEach(child => child.destroyForcibly())
      handle.destroyForcibly()
  end AwsRun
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
