package terret.github

/** Environment for a push child. Inherited credentials and git rewrites are removed. Nothing here is a token. */
object PushEnv:
  val ghHost: String = "github.com"

  val drop: Set[String] = Set(
    "GH_TOKEN",
    "GITHUB_TOKEN",
    "GH_ENTERPRISE_TOKEN",
    "GITHUB_PAT",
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
    "http_proxy",
    "https_proxy",
    "HTTP_PROXY",
    "HTTPS_PROXY",
    "ALL_PROXY",
    "all_proxy",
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

  /** `gh` still has to read the workspace remote to name the repository. The host and the token env do not. */
  def pinGh(inherited: Map[String, String]): Map[String, String] =
    inherited.filterNot((key, _) => ghDrop(key)) + ("GH_HOST" -> ghHost)

  def dropped(key: String): Boolean =
    drop.contains(key) || key.startsWith("GIT_CONFIG_KEY_") || key.startsWith("GIT_CONFIG_VALUE_")

  private def extraKeep(key: String): Boolean =
    key == "GIT_DIR"

  private def ghDrop(key: String): Boolean =
    key == "GH_TOKEN" || key == "GITHUB_TOKEN" || key == "GH_ENTERPRISE_TOKEN" || key == "GITHUB_PAT" ||
      key == "GH_HOST" || key == "GIT_ASKPASS" || key == "SSH_ASKPASS" || proxy(key) || key.startsWith("GIT_TRACE")

  private def proxy(key: String): Boolean =
    key == "http_proxy" || key == "https_proxy" || key == "HTTP_PROXY" || key == "HTTPS_PROXY" ||
      key == "ALL_PROXY" || key == "all_proxy"
end PushEnv
