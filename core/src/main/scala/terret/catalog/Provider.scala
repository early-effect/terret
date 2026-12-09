package terret.catalog

/** The protocol an alias speaks. OpenAI-compatible covers a hosted API and a model running on this machine. */
enum Provider:
  case OpenAi(base: BaseUrl)
