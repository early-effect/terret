package terret.grok

import zio.Chunk

/** Mach and XPC lookups a sandboxed command may perform. Every other name stays denied, including
  * the Security and keychain services.
  *
  * The names are Apple's documented profile lists, not a probe. `system.sb` is the base profile
  * `bsd.sb` imports. `application.sb` is the app-sandbox list. A compile that needs another service
  * names that service, and that name is what gets added.
  */
object MachLookup:
  val services: Chunk[String] = standardAgents ++ launchAndTrust ++ networkAgents

  val rules: Chunk[String] =
    Chunk("(allow mach-lookup") ++
      services.map(name => s"""       (global-name "$name")""") ++
      Chunk(
        ")",
        // bsd.sb, next to the notification center the standard agent list already names.
        "(allow ipc-posix-shm (ipc-posix-name \"apple.shm.notification_center\"))",
      )

  /** `system.sb`, "Allow IPC to standard system agents". libsystem uses these for any process, so
    * the JVM, scala-cli, Histos, git, and coursier do too. `trustd` evaluates TLS certificates. It
    * is not `SecurityServer`.
    */
  private val standardAgents: Chunk[String] = Chunk(
    "com.apple.bsd.dirhelper",
    "com.apple.cfprefsd.agent",
    "com.apple.cfprefsd.daemon",
    "com.apple.logd",
    "com.apple.logd.events",
    "com.apple.secinitd",
    "com.apple.system.DirectoryService.libinfo_v1",
    "com.apple.system.logger",
    "com.apple.system.notification_center",
    "com.apple.system.opendirectoryd.libinfo",
    "com.apple.system.opendirectoryd.membership",
    "com.apple.trustd",
    "com.apple.trustd.agent",
  )

  /** `application.sb` mach-lookup list. Distributed notifications and Launch Services are what the
    * macOS JVM port uses. `ocspd` is the OCSP check git, the JVM, and coursier hit on HTTPS.
    */
  private val launchAndTrust: Chunk[String] = Chunk(
    "com.apple.CoreServices.coreservicesd",
    "com.apple.coreservices.launchservicesd",
    "com.apple.distributed_notifications@1v3",
    "com.apple.distributed_notifications@Uv3",
    "com.apple.ocspd",
  )

  /** `system.sb` `(system-network)`, the agents CFNetwork and libcurl look up. Not the network-extension
    * helpers.
    */
  private val networkAgents: Chunk[String] = Chunk(
    "com.apple.SystemConfiguration.SCNetworkReachability",
    "com.apple.cfnetwork.cfnetworkagent",
    "com.apple.dnssd.service",
    "com.apple.networkd",
  )

  /** Keychain and Security services. Present so a test can say the allowlist does not contain them. */
  val refused: Chunk[String] = Chunk(
    "com.apple.SecurityServer",
    "com.apple.SecurityAgent",
    "com.apple.securityd",
    "com.apple.secd",
    "com.apple.keychain",
  )
end MachLookup
