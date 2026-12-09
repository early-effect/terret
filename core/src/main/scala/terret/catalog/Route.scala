package terret.catalog

import zio.Chunk

/** How a picker name uses one alias. The name is the consent. */
enum Route:
  case Proxy, Drive, DriveRun

object Route:
  def name(route: Route, alias: Alias): String = route match
    case Route.Proxy    => alias.value
    case Route.Drive    => s"drive/${alias.value}"
    case Route.DriveRun => s"drive/run/${alias.value}"

  def names(alias: Alias): Chunk[String] =
    Chunk(Route.Proxy, Route.Drive, Route.DriveRun).map(name(_, alias))

  /** `sol`, `drive/sol`, and `drive/run/sol`. A bare `drive` or `drive/run` is not a name. */
  def parse(raw: String): Either[PickerFault, (Route, Alias)] =
    if raw.isEmpty || raw.startsWith("/") || raw.endsWith("/") || raw.contains("//") then Left(PickerFault.IllFormed)
    else
      val parts = raw.split("/", -1)
      val route = parts match
        case Array(alias)                 => Right((Route.Proxy, alias))
        case Array("drive", alias)        => Right((Route.Drive, alias))
        case Array("drive", "run", alias) => Right((Route.DriveRun, alias))
        case _                            => Left(PickerFault.IllFormed)
      route.flatMap { (kind, segment) =>
        Alias.from(segment).left.map(_ => PickerFault.IllFormed).map((kind, _))
      }
end Route

enum PickerFault:
  case IllFormed
