package terret.docs

import specular.*
import terret.app.{Listen, ProcessConfig, ProcessError, WarpLocal}
import zio.test.*
import zio.{ConfigProvider, ZIO}

/** HTTP is the attach path. Warp reads the local file. There is no Warp.local library. */
object Attach extends DocSpec:
  def doc = page("Attach")(
    md"""
Attaching is how a host reaches the Terret process. The usual way is HTTP on this machine.

The process listens at `127.0.0.1`, port 8080, path `/mcp`. `terret.app.Main` listens on
HTTP by default. Point the host at `http://127.0.0.1:8080/mcp`.

```text
http://127.0.0.1:8080/mcp
x-terret-key: <the key from terret.conf>
```

The **key** is a shared secret in that header. HTTP refuses `/mcp` unless the header matches
the configured key. There is one key. The [Config](config.html) page covers how to set it. A
missing source on HTTP logs the error and exits non-zero. The same key is `Authorization: Bearer`
on `/v1`, the OpenAI model router. [Models](models.html#the-model-router) is that contract.
`/mcp` does not use the bearer.

Warp's local agent reads `.warp/.mcp.json` in the project or in the home directory. The file names
that URL. A bind on `0.0.0.0` or `::` is not an address a local client can open. The file uses
`127.0.0.1` instead. An IPv6 address is written in brackets.

**Stdio** is the other listen mode. The host starts Terret and talks over the pipe. It offers the
same jobs and trusts the owner of the pipe. `events/subscribe` on that pipe stays forbidden.
Optional [passkey step-up](security.html) applies to mutating tools on either transport.
""",
    exampleZIO {
      ZIO
        .config(ProcessConfig.raw)
        .mapError(ProcessError.Config(_))
        .flatMap(raw => ProcessConfig.load(raw))
        .withConfigProvider(ConfigProvider.fromMap(Map.empty))
    }.assert { config =>
      val url = config.listen match
        case http: Listen.Http => WarpLocal.url(http.host, http.port)
        case Listen.Stdio      => ""
      assertTrue(
        config == ProcessConfig.local,
        url == "http://127.0.0.1:8080/mcp",
        WarpLocal.File == ".warp/.mcp.json",
      )
    },
    exampleValue(WarpLocal.url("0.0.0.0", WarpLocal.Port)).assert { url =>
      assertTrue(url == "http://127.0.0.1:8080/mcp")
    },
    exampleValue(WarpLocal.url("::1", 9)).assert { url =>
      assertTrue(url == "http://[::1]:9/mcp")
    },
    exampleValue(WarpLocal.http(WarpLocal.url("0.0.0.0", WarpLocal.Port))).assert { json =>
      assertTrue(endpoint(json) == Some("http://127.0.0.1:8080/mcp"))
    },
  )

  private def endpoint(doc: zio.json.ast.Json): Option[String] =
    doc match
      case root: zio.json.ast.Json.Obj =>
        root.get("mcpServers") match
          case Some(servers: zio.json.ast.Json.Obj) =>
            servers.get("terret") match
              case Some(entry: zio.json.ast.Json.Obj) =>
                entry.get("url") match
                  case Some(zio.json.ast.Json.Str(url)) => Some(url)
                  case _                                => None
              case _ => None
          case _ => None
      case _ => None
end Attach
