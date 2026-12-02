package terret.workspace

import zio.Chunk

object PersonalDirectories:
  val macOS: Chunk[String] = Chunk(
    "Desktop",
    "Documents",
    "Downloads",
    "Library/Mobile Documents",
    "Library/Application Support/Firefox",
    "Library/Application Support/BraveSoftware",
    "Library/Application Support/Google/Chrome",
    "Library/Safari",
  )
