package terret.proc

import java.io.IOException
import java.nio.file.{Files, InvalidPathException, Path}

/** The suite JVM does not receive `JDK_JAVA_OPTIONS`, so `java.io.tmpdir` stays the denied default.
  *
  * `install` replaces that default with `target/sandbox-tmp` when a probe directory cannot be created there. A writable
  * default is left alone.
  */
object WritableTmp:
  def install(): Unit =
    val current = Option(System.getProperty("java.io.tmpdir")).filter(_.nonEmpty)
    val parent  = current.fold(Path.of("target"))(Path.of(_))
    val probe   = parent.resolve("terret-tmp-probe-" + System.nanoTime)
    val refused =
      try
        Files.createDirectory(probe)
        Files.deleteIfExists(probe)
        false
      catch
        case _: IOException | _: SecurityException | _: InvalidPathException | _: UnsupportedOperationException =>
          true
    if refused then
      val base = Path.of("target", "sandbox-tmp").toAbsolutePath.normalize
      Files.createDirectories(base)
      System.setProperty("java.io.tmpdir", base.toString)

  /** The directory `install` left in place. Read it at the call and pass it to `createTempFile`. */
  def directory(): Path =
    val raw = Option(System.getProperty("java.io.tmpdir")).filter(_.nonEmpty).getOrElse("/tmp")
    Path.of(raw)
end WritableTmp
