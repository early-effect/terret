package terret.app

import zio.ConfigProvider
import zio.test.*

object CloudflareRunSpec extends ZIOSpecDefault:
  def spec = suite("cloudflare run")(
    test("a missing field fails and a complete section is a fixed argv") {
      val bin  = "/opt/homebrew/opt/cloudflared/bin/cloudflared"
      val file = "/tmp/cloudflared.yml"
      for
        absent  <- zio.ZIO.config(CloudflareRun.settings).withConfigProvider(ConfigProvider.fromMap(Map.empty))
        partial <- zio.ZIO
          .config(CloudflareRun.settings)
          .withConfigProvider(ConfigProvider.fromMap(Map("terret.cloudflare.command" -> bin)))
        full <- zio.ZIO
          .config(CloudflareRun.settings)
          .withConfigProvider(
            ConfigProvider.fromMap(
              Map(
                "terret.cloudflare.command" -> bin,
                "terret.cloudflare.config"  -> file,
                "terret.cloudflare.name"    -> "terret",
              )
            )
          )
      yield assertTrue(
        absent == Right(None),
        partial == Left("terret.cloudflare needs command, config, and name"),
        full == Right(Some(CloudflareRun(bin, file, "terret"))),
        full.toOption.flatten.exists(
          _.argv == List(bin, "--config", file, "tunnel", "run", "terret")
        ),
      )
    }
  )
