package terret.catalog

import scala.annotation.publicInBinary
import scala.quoted.*

import java.net.URI

import zio.json.JsonCodec

/** An OpenAI-compatible origin. Public hosts are `https`. Loopback may be `http`, for a model running on this machine.
  */
opaque type BaseUrl = String

object BaseUrl:
  inline def apply(inline raw: String): BaseUrl = ${ BaseUrlMacro.literal('raw) }

  def from(raw: String): Either[BaseUrlReject, BaseUrl] =
    if raw.isEmpty then Left(BaseUrlReject.Empty)
    else parse(raw)

  extension (url: BaseUrl) def value: String = url

  given JsonCodec[BaseUrl] = textJson(raw => BaseUrl.from(raw).left.map(_.message), _.value)

  @publicInBinary private[terret] def trusted(raw: String): BaseUrl = raw

  private def parse(raw: String): Either[BaseUrlReject, BaseUrl] =
    val secure = raw.startsWith("https://")
    val local  = raw.startsWith("http://")
    if (!secure && !local) || raw.exists(c => c.isWhitespace || c < ' ') then Left(BaseUrlReject.NotHttps)
    else
      scala.util.Try(new URI(raw)).toEither.left.map(_ => BaseUrlReject.NotHttps).flatMap { uri =>
        val path = Option(uri.getRawPath).getOrElse("")
        val host = Option(uri.getHost).filter(_.nonEmpty)
        if Option(uri.getRawQuery).isDefined then Left(BaseUrlReject.HasQuery)
        else if Option(uri.getRawFragment).isDefined then Left(BaseUrlReject.HasFragment)
        else if Option(uri.getRawUserInfo).isDefined then Left(BaseUrlReject.HasUserInfo)
        else if host.isEmpty then Left(BaseUrlReject.NoHost)
        else if local && !host.exists(loopback) then Left(BaseUrlReject.NotHttps)
        else if path.endsWith("/") || path.split("/").exists(_ == "..") then Left(BaseUrlReject.BadPath)
        else if raw.length > 2048 then Left(BaseUrlReject.BadPath)
        else Right(trusted(raw))
      }

  private def loopback(host: String): Boolean =
    val name = host.toLowerCase
    name == "localhost" || name == "127.0.0.1" || name == "::1"
end BaseUrl

enum BaseUrlReject:
  case Empty, NotHttps, HasQuery, HasFragment, HasUserInfo, NoHost, BadPath

  def message: String = this match
    case Empty       => "base url is empty"
    case NotHttps    => "base url must be https, or http on localhost"
    case HasQuery    => "base url must not have a query"
    case HasFragment => "base url must not have a fragment"
    case HasUserInfo => "base url must not have user info"
    case NoHost      => "base url must name a host"
    case BadPath     => "base url path is not usable"
end BaseUrlReject

private object BaseUrlMacro:
  def literal(raw: Expr[String])(using Quotes): Expr[BaseUrl] =
    import quotes.reflect.report
    raw.value match
      case None       => report.errorAndAbort("BaseUrl(...) takes a literal. Use BaseUrl.from at runtime.", raw)
      case Some(text) =>
        BaseUrl.from(text) match
          case Left(error) => report.errorAndAbort(error.message, raw)
          case Right(_)    => '{ BaseUrl.trusted(${ Expr(text) }) }
