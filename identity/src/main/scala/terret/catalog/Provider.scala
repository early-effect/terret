package terret.catalog

import zio.json.JsonCodec

/** The protocol an alias speaks. OpenAI-compatible covers a hosted API and a model running on this machine. */
enum Provider derives JsonCodec:
  case OpenAi(base: BaseUrl)
