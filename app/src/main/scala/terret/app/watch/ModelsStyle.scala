package terret.app.watch

import ascent.{CssClass, S}

/** Rules for the models editor. The class text is what `CssClass` renders. The page puts it in the nonce'd style. */
private[watch] object ModelsStyle:
  object Section extends CssClass(S.display.grid, S.gap.px(12), S.padding.px(16))

  object Form extends CssClass(S.display.grid, S.gap.px(8))

  object Names extends CssClass(S.fontFamily("var(--font-mono, ui-monospace, monospace)"))

  object Row
      extends CssClass(
        S.display.grid,
        S.gridTemplateColumns("minmax(0, 1fr) auto auto"),
        S.alignItems.center,
        S.gap.px(12),
      )

  val sheet: String = Section.renderCss + Form.renderCss + Names.renderCss + Row.renderCss
end ModelsStyle
