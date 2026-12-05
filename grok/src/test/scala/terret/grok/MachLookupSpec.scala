package terret.grok

import zio.Chunk
import zio.test.*

object MachLookupSpec extends ZIOSpecDefault:
  private val policy = SeatbeltAccess.empty

  def spec = suite("mach lookup allowlist")(
    test("the profile names the documented agents and refuses Security services") {
      val text  = SeatbeltProfile.render(SeatbeltPolicy(policy, network = false))
      val lines = text.split('\n').toList
      assertTrue(
        MachLookup.services.forall(name => lines.contains(s"""       (global-name "$name")""")),
        MachLookup.refused.forall(name => !text.contains(name)),
        !text.contains("(allow mach*)"),
        !text.contains("(allow ipc*)"),
        lines.contains("(allow mach-bootstrap)"),
        lines.contains("(allow mach-register (local-name-prefix \"\"))"),
        lines.contains("(allow ipc-posix-shm (ipc-posix-name \"apple.shm.notification_center\"))"),
        text.contains("com.apple.secinitd"),
        !text.contains("com.apple.secd"),
      )
    },
    test("closed ports are denied after a network grant, and also when network is off") {
      val ports  = Chunk(8080, 8091)
      val opened = SeatbeltProfile.render(SeatbeltPolicy(policy, network = true, closedPorts = ports))
      val closed = SeatbeltProfile.render(SeatbeltPolicy(policy, network = false, closedPorts = ports))
      val lines  = opened.split('\n').toList
      val allow  = lines.indexOf("(allow network*)")
      val denies = lines.zipWithIndex.collect {
        case (line, index) if line.startsWith("(deny network-outbound") => index
      }
      assertTrue(
        allow >= 0,
        denies.nonEmpty,
        denies.forall(_ > allow),
        ports.forall(port => lines.contains(deny(port))),
        !opened.contains("127.0.0.1"),
        !opened.contains("[::1]"),
        lines.forall(line => !line.startsWith("(allow") || ports.forall(port => !line.contains(port.toString))),
        !closed.contains("(allow network*)"),
        ports.forall(port => closed.contains(deny(port))),
        !closed.contains("127.0.0.1"),
        !closed.contains("[::1]"),
      )
    },
  )

  private def deny(port: Int): String =
    s"""(deny network-outbound (remote ip "localhost:$port"))"""
end MachLookupSpec
