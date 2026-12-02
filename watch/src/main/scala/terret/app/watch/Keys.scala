package terret.app.watch

/** Which chord table the watch page is using. The attribute is `vim` or `plain`. */
enum Keys:
  case Vim
  case Plain

  def wire: String = this match
    case Keys.Vim   => "vim"
    case Keys.Plain => "plain"
end Keys
