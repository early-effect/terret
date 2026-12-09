package terret.catalog

/** Who answers a completion. The credential lives beside this, named by the alias row. */
enum Provider:
  case OpenAi(base: BaseUrl)
