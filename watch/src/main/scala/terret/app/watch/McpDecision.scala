package terret.app.watch

private[watch] enum McpDecision(val segment: String):
  case Approve extends McpDecision("approve")
  case Deny    extends McpDecision("deny")

  def path(id: String): String           = s"${McpDecision.base}/$id/$segment"
  def pattern: scala.util.matching.Regex = path(McpDecision.id.regex).r
end McpDecision

private[watch] object McpDecision:
  val base       = "/watch/mcp/approvals"
  private val id = "[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}".r

  def validId(value: String): Boolean = id.matches(value)
end McpDecision
