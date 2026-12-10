package terret.catalog

import zio.json.JsonCodec

private[catalog] def textJson[A](read: String => Either[String, A], write: A => String): JsonCodec[A] =
  JsonCodec.string.transformOrFail(read, write)
