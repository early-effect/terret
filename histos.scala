import dev.earlyeffect.specular.{Site, SiteCi, Specular}
import histos.*
import histos.plugin.{Site as _, *}
import zio.*

import java.nio.file.{Files, Path}

object build extends HistosBuild:
  def graph =
    val ship       = Ship("terret")
    val library    = ship.next(0, 0, 1)
    val scala3     = scala"3.10.1"
    val zio        = dep"dev.zio::zio:2.1.27"
    val zioStreams = dep"dev.zio::zio-streams:2.1.27"
    val zioJson    = dep"dev.zio::zio-json:1.1.3"
    val zioTest    = dep"dev.zio::zio-test:2.1.27"
    val zioTestSbt = dep"dev.zio::zio-test-sbt:2.1.27"
    // zio's Scala.js artifacts pull scalajs-scalalib 3.9.0. The linker keeps the first scala.Char$, and 3.9.0 has no
    // isLetterOrDigit. Pin 3.10.1 so heddle's origin check links. javalib 1.22 shadows 1.23 the same way.
    val scalaJsLibrary  = dep"org.scala-js:scalajs-library_2.13:1.23.0".on(Js)
    val scalaJsScalalib = dep"org.scala-js:scalajs-scalalib_2.13:3.10.1".on(Js)
    val scalaJsJavalib  = dep"org.scala-js:scalajs-javalib:1.23.0".on(Js)
    val scalaJavaTime   = dep"io.github.cquiroz::scala-java-time:2.11.0".on(Js)
    val core            = ship
      .parent(Jvm)(scala3)
      .in(path"core")
      .scalac(
        ScalacFlag.Deprecation,
        ScalacFlag.Feature,
        ScalacFlag.UnusedAll,
        ScalacFlag.ImplicitConversions,
      )
      .libraryDependencies(zio, zioStreams, zioJson)
      .testDependencies(zioTest, zioTestSbt)
    val grok = module("grok", Jvm)(scala3)
      .dependsOn(core)
      .scalac(
        ScalacFlag.Deprecation,
        ScalacFlag.Feature,
        ScalacFlag.UnusedAll,
        ScalacFlag.ImplicitConversions,
      )
      .libraryDependencies(
        zio,
        zioStreams,
        zioJson,
        dep"dev.zio::zio-config-toml:4.1.3",
        dep"rocks.earlyeffect::heddle:0.16.0-SNAPSHOT",
      )
      .testDependencies(zioTest, zioTestSbt, dep"rocks.earlyeffect::slayer:0.3.0")
    val dsh = module("dsh", Jvm)(scala3)
      .dependsOn(core)
      .scalac(
        ScalacFlag.Deprecation,
        ScalacFlag.Feature,
        ScalacFlag.UnusedAll,
        ScalacFlag.ImplicitConversions,
      )
      .libraryDependencies(zio, zioStreams, zioJson, dep"rocks.earlyeffect::heddle:0.16.0-SNAPSHOT")
      .testDependencies(zioTest, zioTestSbt)
    val github = module("github", Jvm)(scala3)
      .dependsOn(core)
      .scalac(
        ScalacFlag.Deprecation,
        ScalacFlag.Feature,
        ScalacFlag.UnusedAll,
        ScalacFlag.ImplicitConversions,
      )
      .libraryDependencies(zio)
      .testDependencies(zioTest, zioTestSbt, dep"rocks.earlyeffect::slayer:0.3.0")
    val find = module("find", Jvm)(scala3)
      .scalac(
        ScalacFlag.Deprecation,
        ScalacFlag.Feature,
        ScalacFlag.UnusedAll,
        ScalacFlag.ImplicitConversions,
      )
      .libraryDependencies(
        zio,
        zioStreams,
        dep"com.microsoft.onnxruntime:onnxruntime:1.32.0",
        dep"ai.djl.huggingface:tokenizers:0.41.0",
        dep"rocks.earlyeffect::saferis:0.21.0",
        dep"rocks.earlyeffect::saferis-sqlite-jdbc:0.21.0",
      )
      .jvmOptions(findJvm)
      .testDependencies(zioTest, zioTestSbt, dep"rocks.earlyeffect::slayer:0.3.0")
    val domTests = ScopedRoot(
      RepoPath("ui-test/src/test/scalajs"),
      SourceSet.Test,
      PlatformSelection.only(Js),
      RootKind.Sources,
    )
    val card = module("card", Js)(scala3)
      .in(path"card")
      .roots(domTests, cardWire(Js))
      .scalac(
        ScalacFlag.Deprecation,
        ScalacFlag.Feature,
        ScalacFlag.UnusedAll,
        ScalacFlag.ImplicitConversions,
      )
      .libraryDependencies(
        zio,
        zioJson,
        dep"rocks.earlyeffect::heddle-mcp-apps:0.16.0-SNAPSHOT",
        dep"rocks.earlyeffect::ascent-css:0.10.2",
        scalaJsLibrary,
        scalaJsScalalib,
        scalaJsJavalib,
      )
      .testDependencies(zioTest, zioTestSbt)
      .jsVersion(JsVersion("1.23.0"))
      .jsModule(JsModuleKind.NoModule)
      .jsEnv(JsEnv.Node)
      .jsOptimize(JsOptimize.Full)
      // Node. The default test job does not install Node, so name this suite to run it.
      .lane(TestLane.Verify)
      .main(MainClass("terret.card.CardApp"))
    val watch = module("watch", Jvm, Js)(scala3)
      .in(path"watch")
      .roots(domTests)
      .scalac(
        ScalacFlag.Deprecation,
        ScalacFlag.Feature,
        ScalacFlag.UnusedAll,
        ScalacFlag.ImplicitConversions,
      )
      .libraryDependencies(
        zio,
        dep"rocks.earlyeffect::ascent-dom-facade:0.11.2".on(Js),
        scalaJsLibrary,
        scalaJsScalalib,
        scalaJsJavalib,
        scalaJavaTime,
      )
      .testDependencies(zioTest, zioTestSbt)
      .jsVersion(JsVersion("1.23.0"))
      .jsModule(JsModuleKind.NoModule)
      .jsEnv(JsEnv.Node)
      .jsOptimize(JsOptimize.Full)
      // Node. The default test job does not install Node, so name this suite to run it.
      .lane(TestLane.Verify)
      .runPlatform(Js)
      .main(MainClass("terret.app.watch.Client"))
    val mcp = module("mcp", Jvm)(scala3)
      .dependsOn(core, find, github)
      .roots(cardWire(Jvm))
      .scalac(
        ScalacFlag.Deprecation,
        ScalacFlag.Feature,
        ScalacFlag.UnusedAll,
        ScalacFlag.ImplicitConversions,
      )
      .libraryDependencies(
        zio,
        zioStreams,
        zioJson,
        dep"rocks.earlyeffect::heddle-mcp:0.16.0-SNAPSHOT",
        dep"rocks.earlyeffect::heddle-mcp-apps:0.16.0-SNAPSHOT",
        dep"rocks.earlyeffect::heddle-oauth:0.16.0-SNAPSHOT",
      )
      .testDependencies(zioTest, zioTestSbt, dep"rocks.earlyeffect::slayer:0.3.0")
    val app = module("app", Jvm)(scala3)
      .dependsOn(watch, mcp, grok, dsh, find, github)
      .main(MainClass("terret.app.Main"))
      .scalac(
        ScalacFlag.Deprecation,
        ScalacFlag.Feature,
        ScalacFlag.UnusedAll,
        ScalacFlag.ImplicitConversions,
      )
      .libraryDependencies(
        zio,
        zioStreams,
        zioJson,
        dep"dev.zio::zio-config-typesafe:4.1.3",
        dep"rocks.earlyeffect::heddle:0.16.0-SNAPSHOT",
        dep"rocks.earlyeffect::heddle-mcp:0.16.0-SNAPSHOT",
        dep"rocks.earlyeffect::heddle-oauth:0.16.0-SNAPSHOT",
        dep"rocks.earlyeffect::ascent-html:0.10.1",
        dep"rocks.earlyeffect::ascent-css:0.10.2",
      )
      .jvmOptions(findJvm)
      .testDependencies(zioTest, zioTestSbt, dep"rocks.earlyeffect::slayer:0.3.0")
    val docs = module("docs", Jvm)(scala3)
      .dependsOn(app, dsh, github)
      .scalac(
        ScalacFlag.Deprecation,
        ScalacFlag.Feature,
        ScalacFlag.UnusedAll,
        ScalacFlag.ImplicitConversions,
      )
      .libraryDependencies(
        dep"rocks.earlyeffect::specular-core:0.21.5",
        dep"rocks.earlyeffect::specular-zio-test:0.21.5",
        dep"rocks.earlyeffect::specular-site:0.21.5",
        dep"rocks.earlyeffect::early-effect-docs-theme:0.21.5",
        dep"rocks.earlyeffect::heddle:0.16.0-SNAPSHOT",
        zio,
        zioJson,
      )
      .testDependencies(zioTest, zioTestSbt)
      .note(PluginId("dev.earlyeffect.specular"), NoteKey("library"), shipNote(library.released.revision))
    Projects.scalafmt
      .runnerTools(RunnerTools(Some(NodeFloor(25)), None, None))
      .organization(organization"rocks.earlyeffect")
      .license(License(license"Apache-2.0", MetadataUri("https://www.apache.org/licenses/LICENSE-2.0.txt")))
      .developer(Developer(developer"russwyte", pom"Russ White"))
      .scm(
        Scm(
          MetadataUri("https://github.com/early-effect/terret"),
          connection"scm:git@github.com:early-effect/terret.git",
        )
      )
      .description(pom"Terret lets coding hosts talk to coding harnesses.")
      .url(MetadataUri("https://github.com/early-effect/terret"))
      .resolvers(
        Resolver.Maven(RepositoryUrl("https://central.sonatype.com/repository/maven-snapshots/")),
        Resolver.Central,
      )(
        ships(library(core, grok, dsh, mcp, app)),
        core,
        grok,
        dsh,
        mcp,
        app,
        docs,
        find,
        github,
        card,
        watch,
      )

  private def cardWire(platform: Platform): ScopedRoot =
    ScopedRoot(RepoPath("card-wire/src/main/scala"), SourceSet.Main, PlatformSelection.only(platform), RootKind.Sources)

  override def services =
    BuildServices.default
      .add[Specular](ZLayer.succeed(site) >>> Specular.layer)
      .tasks[Specular](ZLayer.succeed(site) >>> Specular.layer)
      .tasks[WatchBundle](WatchBundle.layer)
      .tasks[CardBundle](CardBundle.layer)

  /** The suite child does not receive `JDK_JAVA_OPTIONS`, so its `java.io.tmpdir` stays the denied default.
    *
    * ONNX Runtime calls `Files.createTempDirectory`, which uses the directory captured when the JVM starts. `TMPDIR` is
    * the session directory, and it is writable. A path with a space is not a system property, so it is left unset.
    */
  private val findJvm: JvmOptions =
    val dir = sys.env.get("TMPDIR").map(_.trim).filter { raw =>
      raw.nonEmpty && !raw.exists(_.isWhitespace) && Files.isDirectory(Path.of(raw))
    }
    dir.flatMap(path => SystemProperty.from(s"java.io.tmpdir=$path").toOption) match
      case Some(property) => JvmOptions(properties = List(property))
      case None           => JvmOptions.empty

  private val site =
    Site
      .forProject("docs", "terret.docs.BuildSite")
      .basePath("/terret")
      .docsUrl("https://www.earlyeffect.rocks/terret/")
      .name("terret")
      .organization("rocks.earlyeffect")
      .title("Terret")
      .description("Typed code mode and confined local execution for coding hosts.")
      .homepage("https://github.com/early-effect/terret")
      .libraryShip
      .ci(SiteCi.Publish(SitePublish.Automatic))

  /** A ship revision is one line. `not-a-ship` is the branch a revision cannot take. */
  private def shipNote(revision: String): NoteText =
    NoteText.from(revision) match
      case Right(text) => text
      case Left(_)     => NoteText("not-a-ship")
end build

final class WatchBundle extends HistosPlugin:
  val id: PluginId   = PluginId("rocks.earlyeffect.terret-watch")
  private val task   = TaskName("watch-bundle")
  private val watch  = ProjectName("watch")
  private val output = OutputName("watch-script")
  private val path   = RepoPath("target/generated/watch/watch.js")

  val contribute: Contribution = Contribution(
    List(
      DeclaredTask(
        task,
        Seal.Hermetic,
        Set.empty,
        List(DeclaredInput.File(RepoPath("histos.scala"))),
        List(DeclaredOutput.File(output, path)),
        List(
          TaskDep.Link(watch, None, Some(JsOptimize.Full)),
          TaskDep.EmitScoped(
            ProjectName("app"),
            SourceSet.Main,
            PlatformSelection.only(Jvm),
            EmittedContent.ResourceFile(ResourceName("terret/watch-client.js")),
            output,
          ),
        ),
      )
    ),
    Nil,
    Nil,
  )

  def run(request: RunRequest): ZIO[Scope & PluginScopes, PluginRunError, PluginOutput] =
    if request.id.plugin != id || request.id.name != task then ZIO.fail(PluginRunError.Unknown(request.id))
    else
      for
        source <- request.linked.filter(link => link.module == watch && link.optimize == JsOptimize.Full) match
          case link :: Nil => ZIO.succeed(link.script)
          case _           => ZIO.fail(PluginRunError.Failed(PluginDetail("expected one full watch client link")))
        destination <- ZIO.fromEither(request.file(output))
        _           <- ZIO
          .attemptBlocking {
            Files.createDirectories(destination.getParent)
            Files.copy(source, destination, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
          }
          .mapError(_ => PluginRunError.Failed(PluginDetail("could not stage the linked watch client")))
      yield PluginOutput("watch client staged", List(WrittenFile(output, path)))
end WatchBundle

object WatchBundle:
  val layer: ULayer[WatchBundle] = ZLayer.succeed(new WatchBundle)

/** Links the session card and emits it as `terret/session-card.js` on the mcp classpath. */
final class CardBundle extends HistosPlugin:
  val id: PluginId   = PluginId("rocks.earlyeffect.terret-card")
  private val task   = TaskName("card-bundle")
  private val card   = ProjectName("card")
  private val output = OutputName("card-script")
  private val path   = RepoPath("target/generated/card/session-card.js")

  val contribute: Contribution = Contribution(
    List(
      DeclaredTask(
        task,
        Seal.Hermetic,
        Set.empty,
        List(DeclaredInput.File(RepoPath("histos.scala"))),
        List(DeclaredOutput.File(output, path)),
        List(
          TaskDep.Link(card, None, Some(JsOptimize.Full)),
          TaskDep.EmitScoped(
            ProjectName("mcp"),
            SourceSet.Main,
            PlatformSelection.only(Jvm),
            EmittedContent.ResourceFile(ResourceName("terret/session-card.js")),
            output,
          ),
        ),
      )
    ),
    Nil,
    Nil,
  )

  def run(request: RunRequest): ZIO[Scope & PluginScopes, PluginRunError, PluginOutput] =
    if request.id.plugin != id || request.id.name != task then ZIO.fail(PluginRunError.Unknown(request.id))
    else
      for
        source <- request.linked.filter(link => link.module == card && link.optimize == JsOptimize.Full) match
          case link :: Nil => ZIO.succeed(link.script)
          case _           => ZIO.fail(PluginRunError.Failed(PluginDetail("expected one full card link")))
        destination <- ZIO.fromEither(request.file(output))
        _           <- ZIO
          .attemptBlocking {
            Files.createDirectories(destination.getParent)
            Files.copy(source, destination, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
          }
          .mapError(_ => PluginRunError.Failed(PluginDetail("could not stage the linked session card")))
      yield PluginOutput("session card staged", List(WrittenFile(output, path)))
end CardBundle

object CardBundle:
  val layer: ULayer[CardBundle] = ZLayer.succeed(new CardBundle)
