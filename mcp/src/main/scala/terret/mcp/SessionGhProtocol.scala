package terret.mcp

import heddle.mcp.protocol.ProtocolVersion
import zio.Chunk

/** Revisions this endpoint will `initialize`.
  *
  * The 2025-11-25 lifecycle says: echo the client's version when this server speaks it, otherwise answer with the
  * latest version this server speaks. That latest revision is `2025-11-25`. `2026-07-28` removed `initialize`. Grok
  * probes it with `server/discover` (`make_client_info` pins `V_2025_11_25` for the fallback handshake) and falls back
  * when that method is not found.
  *
  * A later `MCP-Protocol-Version` that is missing, unsupported, or not the echoed revision is HTTP 400. That is the
  * 2025-11-25 streamable HTTP rule for an invalid or unsupported protocol header.
  */
private[mcp] object SessionGhProtocol:
  val June: ProtocolVersion     = ProtocolVersion("2025-06-18")
  val November: ProtocolVersion = ProtocolVersion("2025-11-25")

  val supported: Chunk[ProtocolVersion] = Chunk(November, June)

  def accept(raw: String): Option[ProtocolVersion] =
    val version = ProtocolVersion(raw)
    if version == November then Some(November)
    else if version == June then Some(June)
    else None

  def select(requested: ProtocolVersion): ProtocolVersion =
    accept(requested.value).getOrElse(November)

  /** The header must be this revision once `initialize` has echoed one. Before that, either supported revision. */
  def allows(header: Option[String], agreed: Option[ProtocolVersion]): Boolean =
    header.flatMap(accept) match
      case Some(version) => agreed.forall(_ == version)
      case None          => false

  def offered(agreed: Option[ProtocolVersion]): Chunk[ProtocolVersion] =
    agreed.fold(supported)(version => Chunk(version))
end SessionGhProtocol
