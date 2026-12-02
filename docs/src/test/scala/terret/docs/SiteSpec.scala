package terret.docs

import terret.proc.WritableTmp
import zio.test.*
import zio.{ConfigProvider, ZIO}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

object SiteSpec extends ZIOSpecDefault:
  def spec =
    WritableTmp.install()
    suite("site")(
      test("the index tells why, how to run, and the ship coordinate") {
        ZIO.scoped {
          val made = ZIO.attempt(Files.createTempDirectory(WritableTmp.directory(), "terret-site"))
          ZIO.acquireRelease(made)(remove).flatMap { dir =>
            val props = Map(
              "specular.meta.name"         -> "terret",
              "specular.meta.organization" -> "rocks.earlyeffect",
              "specular.meta.version"      -> "0.0.1",
              "specular.meta.scalaVersion" -> "3",
              "specular.meta.title"        -> "Terret",
              "specular.meta.description"  -> "Hosts talk to coding harnesses.",
              "specular.site.dir"          -> dir.toString,
            )
            BuildSite.build
              .withConfigProvider(ConfigProvider.fromMap(props))
              .flatMap { _ =>
                ZIO.attempt {
                  val index      = Files.readString(dir.resolve("index.html"))
                  val jobs       = Files.readString(dir.resolve("jobs.html"))
                  val attach     = Files.readString(dir.resolve("attach.html"))
                  val events     = Files.readString(dir.resolve("events.html"))
                  val security   = Files.readString(dir.resolve("security.html"))
                  val operations = Files.readString(dir.resolve("operations.html"))
                  val config     = Files.readString(dir.resolve("config.html"))
                  val watch      = Files.readString(dir.resolve("watch.html"))
                  (index, jobs, attach, events, security, operations, config, watch)
                }
              }
              .map { (index, jobs, attach, events, security, operations, config, watch) =>
                assertTrue(
                  index.contains("the ring a rein passes through"),
                  index.contains("Typed code mode"),
                  index.contains("Secure local execution"),
                  index.contains("jobs.html#code-mode"),
                  index.contains("security.html#protected-personal-directories"),
                  index.contains("watch.html#mcp-approvals"),
                  index.contains("config.html#models-and-supervisor"),
                  index.contains("http://127.0.0.1:8080/mcp"),
                  index.contains("rocks.earlyeffect::terret:0.0.1"),
                  index.contains("rocks.earlyeffect::terret-app:0.0.1"),
                  index.contains("./histos run app"),
                  index.contains("latest stable"),
                  index.contains("images/logo.png"),
                  !index.contains("unreleased"),
                  jobs.contains("id=\"code-mode\""),
                  jobs.contains("Mcp.native"),
                  jobs.contains("open"),
                  jobs.contains("worktree"),
                  jobs.contains("terret-worktrees/terret/fix-sandbox"),
                  jobs.contains("remove_worktree"),
                  jobs.contains("HTTP authorization"),
                  jobs.contains("watch.html"),
                  watch.contains("id=\"mcp-approvals\""),
                  watch.contains("id=\"session-card\""),
                  watch.contains("experimental.serverResources.subscribe"),
                  watch.contains("terret://session-states"),
                  watch.contains("notifications/resources/updated"),
                  watch.contains("not live"),
                  security.contains("id=\"protected-personal-directories\""),
                  security.contains("id=\"github-credentials\""),
                  security.contains("id=\"mcp-passkey-step-up\""),
                  security.contains("x-terret-step-up"),
                  security.contains("_meta.rocks.earlyeffect/stepUp"),
                  config.contains("id=\"models-and-supervisor\""),
                  config.contains("passkey.origins"),
                  config.contains("passkey.mcpStepUp"),
                  config.contains("TERRET_PASSKEY_MCP_STEP_UP"),
                  operations.contains("npm ci --ignore-scripts"),
                  config.contains("worktreeRoot"),
                  config.contains("GROK_HOME"),
                  config.contains("mcp_servers"),
                  jobs.contains("grok-history/"),
                  jobs.contains("BadResume"),
                  security.contains("core.hooksPath"),
                  jobs.contains("run"),
                  jobs.contains("resume"),
                  jobs.contains("export"),
                  jobs.contains("cancel"),
                  jobs.contains("status"),
                  jobs.contains("find"),
                  jobs.contains("call"),
                  attach.contains("x-terret-key"),
                  events.contains("session.milestone"),
                  events.contains("Stalled"),
                  events.contains("CommandFinished"),
                  events.contains("CommandFailed"),
                  events.contains("Refused"),
                  events.contains("Progress"),
                  events.contains("command.stall"),
                  events.contains("command.progress"),
                  events.contains("session.activity"),
                  events.contains("[redacted]"),
                  security.contains("x-terret-key"),
                  security.contains("Cf-Access-Jwt-Assertion"),
                  operations.contains("scripts/terret-restart"),
                  operations.contains("TERRET_SUPERVISOR"),
                  operations.contains("TERRET_LAUNCHD_LABELS"),
                  operations.contains("https://www.earlyeffect.rocks/terret/"),
                  config.contains("~/.config/terret/terret.conf"),
                  config.contains("TERRET_CONFIG"),
                  config.contains("launchctl kickstart"),
                  config.contains("floor = \"1 minute\""),
                  config.contains("key.file"),
                  config.contains("command.timeout"),
                  config.contains("best-effort deny-list"),
                  config.contains("kill timer is the real limit"),
                  config.contains("command.stall"),
                  config.contains("command.progress"),
                  config.contains("TERRET_KEY_SERVICE"),
                  config.contains("TERRET_KEY_FILE"),
                  security.contains("log stream"),
                  security.contains("Refused"),
                  security.contains("sleep"),
                  security.contains("tail -F"),
                  security.contains("terret.command.timeout"),
                  security.contains("best-effort deny-list"),
                  security.contains("kill timer is the real limit"),
                  security.contains("early-effect-githooks"),
                  security.contains("core.hooksPath"),
                  security.contains("/private/etc/ssl"),
                  security.contains("/etc/ssl"),
                  config.contains("confined to the workspace"),
                  !config.contains("The shell is not"),
                )
              }
          }
        }
      }
    )

  private def remove(path: Path): ZIO[Any, Nothing, Unit] =
    ZIO.attempt(delete(path)).ignore

  private def delete(path: Path): Unit =
    if Files.isDirectory(path) then
      val kids = Files.list(path)
      try kids.iterator.asScala.foreach(delete)
      finally kids.close()
    Files.deleteIfExists(path)
end SiteSpec
