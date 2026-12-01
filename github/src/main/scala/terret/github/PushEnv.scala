package terret.github

/** Environment for a push child.
  *
  * `host` keeps the service environment the other gh tools see, including the token. `isolate` drops git config
  * rewrites and askpass for fetch and push, and keeps that token so `gh auth git-credential` can read it. The token is
  * not an argument. The session sandbox does not receive either map. `GH_FORCE_TTY` is removed from every map: gh
  * treats any value as a request for terminal formatting.
  */
object PushEnv:
  val ghHost: String = "github.com"

  /** Git stops searching for a repository at this directory. */
  val ceiling: String = "GIT_CEILING_DIRECTORIES"

  val drop: Set[String] = Set(
    "GH_HOST",
    "GIT_ASKPASS",
    "SSH_ASKPASS",
    "GIT_SSH",
    "GIT_SSH_COMMAND",
    "SSH_AUTH_SOCK",
    "GIT_TRACE",
    "GIT_TRACE_PACKET",
    "GIT_TRACE_PERFORMANCE",
    "GIT_TRACE_SETUP",
    "GIT_CURL_VERBOSE",
    "GIT_TRACE_CURL",
    "GIT_CONFIG_PARAMETERS",
    "GIT_CONFIG_COUNT",
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_COMMON_DIR",
    "GIT_OBJECT_DIRECTORY",
    "GIT_ALTERNATE_OBJECT_DIRECTORIES",
    "GIT_NAMESPACE",
    "GIT_CONFIG_GLOBAL",
    "GIT_CONFIG_SYSTEM",
  )

  val pin: Map[String, String] = Map(
    "GIT_CONFIG_GLOBAL"     -> "/dev/null",
    "GIT_CONFIG_SYSTEM"     -> "/dev/null",
    "GIT_CONFIG_NOSYSTEM"   -> "1",
    "GIT_TERMINAL_PROMPT"   -> "0",
    "GH_HOST"               -> ghHost,
    "GH_PROMPT_DISABLED"    -> "1",
    "GH_NO_UPDATE_NOTIFIER" -> "1",
    "GIT_PAGER"             -> "cat",
    "PAGER"                 -> "cat",
  )

  def isolate(inherited: Map[String, String], extra: Map[String, String]): Map[String, String] =
    inherited.filterNot((key, _) => dropped(key)) ++ pin ++ extra.filterNot((key, _) => dropped(key) && !extraKeep(key))

  /** Plain-text pins for every gh child. */
  private[github] val plain: Map[String, String] = Map(
    "NO_COLOR"              -> "1",
    "CLICOLOR"              -> "0",
    "GH_PROMPT_DISABLED"    -> "1",
    "GH_PAGER"              -> "",
    "PAGER"                 -> "",
    "GH_NO_UPDATE_NOTIFIER" -> "1",
  )

  /** Service environment for `gh`, plus `GH_HOST` and `GH_REPO`. A parent git dir cannot select the workspace. `plain`
    * is applied after `extra`, so a caller cannot turn terminal formatting back on.
    */
  def host(inherited: Map[String, String], repo: String, extra: Map[String, String]): Map[String, String] =
    inherited.filterNot((key, _) => hostHide(key)) ++ extra.filterNot((key, _) => hostHide(key)) ++ hostPin(repo)

  /** `gh` against github.com with git config left in place. Token env does not survive this map. */
  def pinGh(inherited: Map[String, String]): Map[String, String] =
    inherited.filterNot((key, _) => ghDrop(key)) ++ plain + ("GH_HOST" -> ghHost)

  private def hostPin(repo: String): Map[String, String] =
    Map(
      "GH_HOST" -> ghHost,
      "GH_REPO" -> repo,
    ) ++ plain

  /** gh treats every value, including `0`, as a request for terminal formatting. */
  private def forceTty(key: String): Boolean =
    key == "GH_FORCE_TTY"

  private def hostHide(key: String): Boolean =
    forceTty(key) || key == "GIT_DIR" || key == "GIT_WORK_TREE" || key == "GIT_COMMON_DIR" || key == "GH_REPO" ||
      key == "GH_HOST"

  def dropped(key: String): Boolean =
    forceTty(key) || drop.contains(key) || key.startsWith("GIT_CONFIG_KEY_") || key.startsWith("GIT_CONFIG_VALUE_")

  private def extraKeep(key: String): Boolean =
    key == "GIT_DIR"

  private def ghDrop(key: String): Boolean =
    forceTty(key) || key == "GH_TOKEN" || key == "GITHUB_TOKEN" || key == "GH_ENTERPRISE_TOKEN" ||
      key == "GITHUB_PAT" || key == "GH_HOST" || key == "GIT_ASKPASS" || key == "SSH_ASKPASS" || proxy(key) ||
      key.startsWith("GIT_TRACE")

  private def proxy(key: String): Boolean =
    key == "http_proxy" || key == "https_proxy" || key == "HTTP_PROXY" || key == "HTTPS_PROXY" ||
      key == "ALL_PROXY" || key == "all_proxy"
end PushEnv
