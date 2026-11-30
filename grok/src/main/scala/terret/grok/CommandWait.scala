package terret.grok

import terret.config.CommandBudget
import zio.{Chunk, Duration}

/** Refuses a command that waits on a guessed string instead of a process exit.
  *
  * An unclosed quote is left to the write scan: that command is already opaque. An unbalanced substitution, or a
  * command nested deeper than eight shells, is refused here. A shell heredoc is refused, because its script is not in
  * the arguments. A shell here-string is that script. A `while` or `until` that runs `sleep`, including `sleep` inside
  * a substitution, is refused. `busybox` in front of a watch is that watch. `LESS=+F` in front of `less` is `less +F`.
  */
object CommandWait:
  val deniedTools: Chunk[String] = Chunk(
    "get_command_or_subagent_output",
    "get_task_output",
    "monitor",
    "wait_commands_or_subagents",
    "wait_tasks",
  )

  def isWatchTool(name: String): Boolean =
    deniedTools.contains(name.trim.toLowerCase.replace('-', '_'))

  enum WaitRefusal:
    case Follow(program: String)
    case Background
    case Detach(program: String)
    case Hidden
    case OverCap(shown: String, cap: Duration)
    case Tool(name: String)
    case Loop

    def explain: String =
      val lead = this match
        case Follow(program)     => s"$program follows output until it is killed"
        case Background          => "a background job does not wait for the process exit"
        case Detach(program)     => s"$program detaches the process from this session"
        case Hidden              => "the command hides what it will run"
        case OverCap(shown, cap) =>
          s"timeout $shown is longer than ${CommandBudget.render(cap)}"
        case Tool(name) => s"$name waits on a background job"
        case Loop       => "a loop that sleeps does not wait for one process exit"
      s"$lead. Run the command in the foreground and wait for its exit code. Do not match a guessed string in the output."
  end WaitRefusal

  def admit(command: String, cap: Duration): Option[WaitRefusal] =
    admitAt(command, cap, 0)

  /** A tool wait, in milliseconds. Zero or a negative value does not wait for an exit. */
  def admitMillis(raw: java.math.BigDecimal, cap: Duration): Option[WaitRefusal] =
    val stripped = raw.stripTrailingZeros
    if stripped.signum <= 0 then Some(WaitRefusal.Background)
    else if stripped.compareTo(java.math.BigDecimal.valueOf(cap.toMillis)) > 0 then
      val shown =
        if stripped.scale > 0 || stripped.compareTo(java.math.BigDecimal.valueOf(Long.MaxValue)) > 0 then
          s"${Long.MaxValue}ms"
        else s"${stripped.longValue}ms"
      Some(WaitRefusal.OverCap(shown, cap))
    else None

  /** A decimal millisecond count. Anything else is not a wait we can cap. */
  def readMillis(raw: String): Option[java.math.BigDecimal] =
    if decimal(raw) then Some(new java.math.BigDecimal(raw)) else None

  private val MaxDepth = 8

  /** Stands in for a substitution so the outer command still parses, and so a generated script stays visible. */
  private val SubMark = "\u0001"

  private val Shells   = Set("sh", "bash", "zsh", "dash", "ksh", "ash", "csh", "tcsh", "fish")
  private val Wrappers = Set("sudo", "doas", "nice", "stdbuf", "time", "command", "exec", "env")
  private val SudoBool = Set('n', 'A', 'b', 'E', 'H', 'k', 'K', 'S', 'i', 'l', 'v', 'h', 'V', 'P', 's')
  private val SudoVal  = Set('u', 'g', 'p', 'C', 'D')

  private enum Quote:
    case None, Single, Double

  private enum Line:
    case OpenQuote
    case Text

  private enum Split:
    case Background
    case Parts(values: List[String])

  private enum ShellParse:
    case Absent
    case Hidden
    case Script(text: String)

  private def admitAt(command: String, cap: Duration, depth: Int): Option[WaitRefusal] =
    if depth > MaxDepth then Some(WaitRefusal.Hidden)
    else
      closed(command) match
        case Line.OpenQuote => None
        case Line.Text      =>
          substituted(command) match
            case None                    => Some(WaitRefusal.Hidden)
            case Some(rewritten -> subs) =>
              subs
                .collectFirst(Function.unlift(inner => innerOf(inner, command.length, cap, depth)))
                .orElse {
                  split(rewritten) match
                    case Split.Background  => Some(WaitRefusal.Background)
                    case Split.Parts(rows) =>
                      if loopSleeps(expandLoops(loopTokens(rewritten), subs)) then Some(WaitRefusal.Loop)
                      else rows.collectFirst(Function.unlift(part => admitPart(part, cap, depth)))
                }

  private def innerOf(inner: String, outer: Int, cap: Duration, depth: Int): Option[WaitRefusal] =
    if inner.length >= outer then Some(WaitRefusal.Hidden)
    else admitAt(inner, cap, depth + 1)

  private def admitPart(part: String, cap: Duration, depth: Int): Option[WaitRefusal] =
    program(words(part), cap, depth)

  /** A substitution is inlined, so `$(sleep 1)` inside the loop is still `sleep`. */
  private def expandLoops(tokens: List[String], subs: List[String]): List[String] =
    def go(left: List[String], subs: List[String], acc: List[String]): List[String] =
      left match
        case Nil                             => acc.reverse
        case word :: rest if word == SubMark =>
          subs match
            case inner :: more =>
              val nested = substituted(inner) match
                case Some(rewritten -> innerSubs) => expandLoops(loopTokens(rewritten), innerSubs)
                case None                         => Nil
              go(rest, more, nested.reverse ++ acc)
            case Nil => go(rest, Nil, acc)
        case word :: rest => go(rest, subs, word :: acc)
    go(tokens, subs, Nil)

  /** `while` and `until` are open-ended when the condition or the body runs `sleep`. A finite `for` is not this check.
    * `done` closes a loop only when it starts a command, so `grep done log` stays an argument.
    */
  private def loopSleeps(tokens: List[String]): Boolean =
    def go(left: List[String], prev: Option[String]): Boolean =
      left match
        case Nil                                                                           => false
        case word :: rest if (word == "while" || word == "until") && commandBoundary(prev) =>
          betweenDo(rest, Some(word)) match
            case None                 => go(rest, Some(word))
            case Some(inside -> more) => inside.exists(isSleep) || go(more, Some("done"))
        case word :: rest => go(rest, Some(word))
    go(tokens, None)

  private def betweenDo(
      tokens: List[String],
      prev: Option[String],
  ): Option[(List[String], List[String])] =
    def go(left: List[String], prev: Option[String], acc: List[String]): Option[(List[String], List[String])] =
      left match
        case Nil                                   => None
        case "do" :: rest if commandBoundary(prev) =>
          closedLoop(rest).map { (body, more) =>
            (acc.reverse ++ ("do" :: body), more)
          }
        case word :: rest => go(rest, Some(word), word :: acc)
    go(tokens, prev, Nil)

  private def closedLoop(tokens: List[String]): Option[(List[String], List[String])] =
    def go(
        left: List[String],
        depth: Int,
        acc: List[String],
        prev: Option[String],
    ): Option[(List[String], List[String])] =
      left match
        case Nil                                                     => None
        case "done" :: rest if depth == 0 && commandBoundary(prev)   => Some((acc.reverse, rest))
        case word :: rest if word == "done" && commandBoundary(prev) =>
          go(rest, depth - 1, word :: acc, Some(word))
        case word :: rest if opensLoop(word) && commandBoundary(prev) =>
          go(rest, depth + 1, word :: acc, Some(word))
        case word :: rest => go(rest, depth, word :: acc, Some(word))
    go(tokens, 0, Nil, Some("do"))

  private val Boundaries = Set(";", "\n", "do", "then", "{", "&&", "||")

  private def commandBoundary(prev: Option[String]): Boolean =
    prev.fold(true)(Boundaries.contains)

  private def opensLoop(word: String): Boolean =
    word == "while" || word == "until" || word == "for"

  private def isSleep(word: String): Boolean =
    basename(word) == "sleep"

  private def loopTokens(raw: String): List[String] =
    def go(index: Int, acc: List[String]): List[String] =
      if index >= raw.length then acc.reverse
      else
        val ch = raw.charAt(index)
        if ch == '\n' || ch == ';' then go(index + 1, ch.toString :: acc)
        else if ch.isWhitespace then go(index + 1, acc)
        else if ch == '\'' || ch == '"' || (ch == '$' && index + 1 < raw.length && raw.charAt(index + 1) == '\'') then
          val (text, next) = readWord(raw, index)
          go(next, text :: acc)
        else
          val (text, next) = loopWord(raw, index, new StringBuilder)
          go(next, text :: acc)
    go(0, Nil)

  private def loopWord(raw: String, index: Int, built: StringBuilder): (String, Int) =
    if index >= raw.length then (built.toString, index)
    else
      val ch = raw.charAt(index)
      if ch.isWhitespace || ch == ';' || ch == '\n' then (built.toString, index)
      else if ch == '\\' && index + 1 < raw.length then
        built.append(raw.charAt(index + 1))
        loopWord(raw, index + 2, built)
      else
        built.append(ch)
        loopWord(raw, index + 1, built)

  private def program(
      tokens: List[String],
      cap: Duration,
      depth: Int,
      lessArmed: Boolean = false,
  ): Option[WaitRefusal] =
    val opened            = unwrap(tokens)
    val (armedHere, bare) = leadingAssignments(opened)
    val armed             = lessArmed || armedHere
    bare match
      case Nil         => None
      case raw :: rest =>
        val name = basename(raw)
        if name == "nohup" || name == "setsid" then Some(WaitRefusal.Detach(name))
        else if name == "busybox" then busybox(rest, cap, depth, armed)
        else if Wrappers.contains(name) then
          val next = armed || (name == "env" && envLess(rest))
          peel(name, rest) match
            case None       => Some(WaitRefusal.Hidden)
            case Some(left) => program(left, cap, depth, next)
        else if Shells.contains(name) then shell(rest, cap, depth)
        else if name == "eval" then evalOf(rest, cap, depth)
        else if name == "script" then scriptOf(rest, cap, depth)
        else if name == "timeout" then timeoutOf(rest, cap, depth)
        else if name == "watch" then Some(WaitRefusal.Follow("watch"))
        else if name == "tailf" then Some(WaitRefusal.Follow("tailf"))
        else if name == "tail" then tailOf(rest)
        else if name == "less" then if armed || lessOf(rest).isDefined then Some(WaitRefusal.Follow("less")) else None
        else None

  /** Leading `NAME=value` words. `LESS=+F` arms `less` the same way `less +F` does. */
  private def leadingAssignments(tokens: List[String]): (Boolean, List[String]) =
    tokens match
      case word :: rest if assignment(word) =>
        val (more, left) = leadingAssignments(rest)
        (lessFollowAssignment(word) || more, left)
      case other => (false, other)

  /** Assignments and flags before the program `env` will run. */
  private def envLess(rest: List[String]): Boolean =
    rest match
      case Nil                                                      => false
      case "--" :: _                                                => false
      case word :: tail if assignment(word)                         => lessFollowAssignment(word) || envLess(tail)
      case "-u" :: _ :: tail                                        => envLess(tail)
      case word :: tail if word.startsWith("--unset=")              => envLess(tail)
      case word :: tail if word.startsWith("-u") && word.length > 2 => envLess(tail)
      case ("-i" | "-0" | "-v" | "--null") :: tail                  => envLess(tail)
      case _                                                        => false

  private def lessFollowAssignment(word: String): Boolean =
    val at = word.indexOf('=')
    at > 0 && word.take(at) == "LESS" && lessOf(words(word.drop(at + 1))).isDefined

  /** The applet is the command. An unknown flag hides it. */
  private def busybox(
      rest: List[String],
      cap: Duration,
      depth: Int,
      lessArmed: Boolean,
  ): Option[WaitRefusal] =
    rest match
      case Nil            => None
      case "--" :: applet => program(applet, cap, depth, lessArmed)
      case word :: _ if word == "--help" || word == "--list" || word == "--list-full" => None
      case word :: _ if word.startsWith("-")                                          => Some(WaitRefusal.Hidden)
      case applet => program(applet, cap, depth, lessArmed)

  private def shell(rest: List[String], cap: Duration, depth: Int): Option[WaitRefusal] =
    shellArgs(rest) match
      case ShellParse.Hidden       => Some(WaitRefusal.Hidden)
      case ShellParse.Script(text) =>
        if text.contains(SubMark) || onlyVar(text) then Some(WaitRefusal.Hidden)
        else admitAt(text, cap, depth + 1)
      case ShellParse.Absent =>
        shellInput(rest) match
          case ShellParse.Hidden       => Some(WaitRefusal.Hidden)
          case ShellParse.Script(text) => admitAt(text, cap, depth + 1)
          case ShellParse.Absent       => None

  /** A here-string is the script. A heredoc is not on the command line. */
  private def shellInput(rest: List[String]): ShellParse =
    rest match
      case Nil                                                    => ShellParse.Absent
      case "<<<" :: body :: _                                     => ShellParse.Script(body)
      case "<<<" :: Nil                                           => ShellParse.Hidden
      case word :: _ if word.startsWith("<<<") && word.length > 3 => ShellParse.Script(word.drop(3))
      case word :: _ if heredoc(word)                             => ShellParse.Hidden
      case _ :: tail                                              => shellInput(tail)

  private def heredoc(word: String): Boolean =
    (word == "<<" || word.startsWith("<<")) && !word.startsWith("<<<")

  /** `(tail -F log)` and `{ tail -F log; }` are the command inside the group. */
  private def unwrap(tokens: List[String]): List[String] =
    tokens match
      case Nil         => Nil
      case raw :: rest =>
        val opened = peelOpen(raw)
        val row    = if opened.isEmpty then rest else opened :: rest
        val core   = dropClose(row)
        if core == tokens then tokens else unwrap(core)

  private def peelOpen(raw: String): String =
    raw.dropWhile(ch => ch == '(' || ch == '{')

  private def dropClose(tokens: List[String]): List[String] =
    tokens.reverse match
      case Nil           => Nil
      case last :: front =>
        val peeled = last.reverse.dropWhile(ch => ch == ')' || ch == '}').reverse
        if peeled == last then tokens
        else if peeled.isEmpty then front.reverse
        else (peeled :: front).reverse

  private def shellArgs(rest: List[String]): ShellParse =
    rest match
      case Nil                                                     => ShellParse.Absent
      case "--" :: _                                               => ShellParse.Absent
      case ("-c" | "--command") :: script :: _                     => ShellParse.Script(script)
      case ("-c" | "--command") :: Nil                             => ShellParse.Hidden
      case word :: _ if word.startsWith("--command=")              => ShellParse.Script(word.drop("--command=".length))
      case word :: _ if word.startsWith("--")                      => ShellParse.Hidden
      case word :: tail if word.startsWith("-") && word.length > 1 =>
        val flags = word.drop(1)
        if flags.contains('c') then
          tail match
            case script :: _ => ShellParse.Script(script)
            case Nil         => ShellParse.Hidden
        else if flags.forall(ch => ch == 'l' || ch == 'i' || ch == 's') then shellArgs(tail)
        else ShellParse.Hidden
      case _ => ShellParse.Absent

  private def evalOf(rest: List[String], cap: Duration, depth: Int): Option[WaitRefusal] =
    if rest.isEmpty || rest.exists(_.contains(SubMark)) then Some(WaitRefusal.Hidden)
    else
      rest match
        case one :: Nil => admitAt(one, cap, depth + 1)
        case many       => admitAt(requote(many), cap, depth + 1)

  private def scriptOf(rest: List[String], cap: Duration, depth: Int): Option[WaitRefusal] =
    scriptCommand(rest) match
      case None                                     => Some(WaitRefusal.Follow("script"))
      case Some(script) if script.contains(SubMark) => Some(WaitRefusal.Hidden)
      case Some(script)                             => admitAt(script, cap, depth + 1)

  private def scriptCommand(rest: List[String]): Option[String] =
    rest match
      case Nil                                        => None
      case ("-c" | "--command") :: script :: _        => Some(script)
      case word :: _ if word.startsWith("--command=") => Some(word.drop("--command=".length))
      case "-a" :: _ :: tail                          => scriptCommand(tail)
      case word :: tail if word.startsWith("-")       =>
        val flags = if word.startsWith("--") then "" else word.drop(1)
        if flags.contains('c') then tail.headOption
        else scriptCommand(tail)
      case _ :: tail => scriptCommand(tail)

  private def timeoutOf(rest: List[String], cap: Duration, depth: Int): Option[WaitRefusal] =
    skipTimeout(rest) match
      case None               => Some(WaitRefusal.Hidden)
      case Some(Nil)          => Some(WaitRefusal.Hidden)
      case Some(shown :: cmd) =>
        parseDuration(shown) match
          case None                                  => Some(WaitRefusal.Hidden)
          case Some(wait) if wait.compareTo(cap) > 0 => Some(WaitRefusal.OverCap(shown, cap))
          case Some(_) if cmd.isEmpty                => Some(WaitRefusal.Hidden)
          case Some(_)                               => admitAt(requote(cmd), cap, depth + 1)

  private def skipTimeout(rest: List[String]): Option[List[String]] =
    rest match
      case Nil                                                                                => Some(Nil)
      case "--" :: tail                                                                       => Some(tail)
      case ("--foreground" | "--verbose" | "--preserve-status") :: tail                       => skipTimeout(tail)
      case word :: tail if word.startsWith("--kill-after=")                                   => skipTimeout(tail)
      case word :: tail if word.startsWith("--signal=")                                       => skipTimeout(tail)
      case "-k" :: _ :: tail                                                                  => skipTimeout(tail)
      case word :: tail if word.startsWith("-k") && word.length > 2                           => skipTimeout(tail)
      case "-s" :: _ :: tail                                                                  => skipTimeout(tail)
      case word :: tail if word.startsWith("-s") && !word.startsWith("--") && word.length > 2 =>
        skipTimeout(tail)
      case word :: tail if shortCluster(word, ch => ch == 'f' || ch == 'v' || ch == 'p') =>
        skipTimeout(tail)
      case word :: _ if word.startsWith("-") => None
      case other                             => Some(other)

  private def tailOf(rest: List[String]): Option[WaitRefusal] =
    if beforeDoubleDash(rest).exists(followFlag) then Some(WaitRefusal.Follow("tail"))
    else None

  private def lessOf(rest: List[String]): Option[WaitRefusal] =
    if rest.exists(word => word == "--follow-name" || word.startsWith("--follow-name=") || word.startsWith("+F")) then
      Some(WaitRefusal.Follow("less"))
    else None

  private def followFlag(word: String): Boolean =
    word == "--follow" || word.startsWith("--follow=") || shortCluster(word, ch => ch == 'f' || ch == 'F')

  private def shortCluster(word: String, hit: Char => Boolean): Boolean =
    word.startsWith("-") && !word.startsWith("--") && word.length > 1 && word.drop(1).exists(hit)

  private def beforeDoubleDash(rest: List[String]): List[String] =
    rest match
      case Nil          => Nil
      case "--" :: _    => Nil
      case head :: tail => head :: beforeDoubleDash(tail)

  private def onlyVar(text: String): Boolean =
    val trimmed = text.trim
    trimmed.startsWith("$") && trimmed.forall(ch => ch != ' ' && ch != '\t' && ch != '\n' && ch != ';')

  private def peel(name: String, rest: List[String]): Option[List[String]] =
    name match
      case "sudo" | "doas" => peelFlags(rest, SudoBool, SudoVal)
      case "nice"          => peelFlags(rest, Set.empty, Set('n'))
      case "stdbuf"        => peelFlags(rest, Set.empty, Set('o', 'e', 'i'))
      case "time"          => peelFlags(rest, Set('p', 'v'), Set('f', 'o'))
      case "command"       => peelFlags(rest, Set('p', 'v', 'V'), Set.empty)
      case "exec"          => peelFlags(rest, Set('c', 'l'), Set('a'))
      case "env"           => peelEnv(rest)
      case _               => Some(rest)

  private def peelFlags(rest: List[String], bools: Set[Char], valued: Set[Char]): Option[List[String]] =
    rest match
      case Nil                                   => Some(Nil)
      case "--" :: tail                          => Some(tail)
      case word :: tail if word.startsWith("--") =>
        if word.contains('=') then peelFlags(tail, bools, valued) else None
      case word :: tail if word.startsWith("-") && word.length > 1 =>
        cluster(word.drop(1), tail, bools, valued)
      case other => Some(other)

  private def cluster(
      flags: String,
      tail: List[String],
      bools: Set[Char],
      valued: Set[Char],
  ): Option[List[String]] =
    if flags.isEmpty then peelFlags(tail, bools, valued)
    else
      val ch   = flags.charAt(0)
      val more = flags.drop(1)
      if bools.contains(ch) then cluster(more, tail, bools, valued)
      else if valued.contains(ch) then
        if more.nonEmpty then peelFlags(tail, bools, valued)
        else
          tail match
            case Nil       => Some(Nil)
            case _ :: rest => peelFlags(rest, bools, valued)
      else None

  private def peelEnv(rest: List[String]): Option[List[String]] =
    rest match
      case Nil                                                                                          => Some(Nil)
      case "--" :: tail                                                                                 => Some(tail)
      case word :: tail if assignment(word)                                                             => peelEnv(tail)
      case "-u" :: _ :: tail                                                                            => peelEnv(tail)
      case word :: tail if word.startsWith("-u") && word.length > 2                                     => peelEnv(tail)
      case word :: tail if word.startsWith("--unset=")                                                  => peelEnv(tail)
      case ("-i" | "-0" | "-v" | "--null") :: tail                                                      => peelEnv(tail)
      case word :: _ if word == "-S" || word.startsWith("--split-string") || word.startsWith("--chdir") =>
        None
      case word :: _ if word.startsWith("-") => None
      case other                             => Some(other)

  private def assignment(word: String): Boolean =
    val at = word.indexOf('=')
    at > 0 && word.take(at).forall(ch => ch.isLetterOrDigit || ch == '_')

  private def basename(program: String): String =
    val slash = program.lastIndexOf('/')
    val name  = if slash < 0 || slash == program.length - 1 then program else program.substring(slash + 1)
    name.toLowerCase

  private def requote(tokens: List[String]): String =
    tokens.map(quote).mkString(" ")

  private def quote(word: String): String =
    val plain = word.nonEmpty && word.forall { ch =>
      !ch.isWhitespace && ch != ';' && ch != '&' && ch != '|' && ch != '(' && ch != ')' &&
      ch != '\'' && ch != '"' && ch != '\\' && ch != '$' && ch != '`'
    }
    if plain then word else "'" + word.replace("'", "'\\''") + "'"

  private def words(part: String): List[String] =
    def go(index: Int, acc: List[String]): List[String] =
      if index >= part.length then acc.reverse
      else if part.charAt(index).isWhitespace then go(index + 1, acc)
      else
        val (text, next) = readWord(part, index)
        go(next, text :: acc)
    go(0, Nil)

  private def readWord(part: String, start: Int): (String, Int) =
    val ch = part.charAt(start)
    if ch == '\'' then quoted(part, start + 1, '\'', new StringBuilder)
    else if ch == '"' then quoted(part, start + 1, '"', new StringBuilder)
    else if ch == '$' && start + 1 < part.length && part.charAt(start + 1) == '\'' then
      ansi(part, start + 2, new StringBuilder)
    else bare(part, start, new StringBuilder)

  private def ansi(part: String, index: Int, built: StringBuilder): (String, Int) =
    if index >= part.length then (built.toString, index)
    else
      val ch = part.charAt(index)
      if ch == '\\' && index + 1 < part.length then
        built.append(part.charAt(index + 1))
        ansi(part, index + 2, built)
      else if ch == '\'' then (built.toString, index + 1)
      else
        built.append(ch)
        ansi(part, index + 1, built)

  private def quoted(part: String, index: Int, mark: Char, built: StringBuilder): (String, Int) =
    if index >= part.length then (built.toString, index)
    else
      val ch = part.charAt(index)
      if mark == '"' && ch == '\\' && index + 1 < part.length then
        built.append(part.charAt(index + 1))
        quoted(part, index + 2, mark, built)
      else if ch == mark then (built.toString, index + 1)
      else
        built.append(ch)
        quoted(part, index + 1, mark, built)

  private def bare(part: String, index: Int, built: StringBuilder): (String, Int) =
    if index >= part.length || part.charAt(index).isWhitespace then (built.toString, index)
    else
      val ch = part.charAt(index)
      if ch == '\\' && index + 1 < part.length then
        built.append(part.charAt(index + 1))
        bare(part, index + 2, built)
      else
        built.append(ch)
        bare(part, index + 1, built)

  private def closed(raw: String): Line =
    def go(index: Int, mode: Quote): Line =
      if index >= raw.length then
        mode match
          case Quote.None => Line.Text
          case _          => Line.OpenQuote
      else
        val ch = raw.charAt(index)
        mode match
          case Quote.Single =>
            if ch == '\'' then go(index + 1, Quote.None) else go(index + 1, Quote.Single)
          case Quote.Double =>
            if ch == '\\' && index + 1 < raw.length then go(index + 2, Quote.Double)
            else if ch == '"' then go(index + 1, Quote.None)
            else go(index + 1, Quote.Double)
          case Quote.None =>
            if ch == '\\' && index + 1 < raw.length then go(index + 2, Quote.None)
            else if ch == '\'' then go(index + 1, Quote.Single)
            else if ch == '"' then go(index + 1, Quote.Double)
            else go(index + 1, Quote.None)
    go(0, Quote.None)

  /** `None` is an unbalanced `$(` or backtick. A finished substitution is replaced with a mark. */
  private def substituted(raw: String): Option[(String, List[String])] =
    def go(
        index: Int,
        mode: Quote,
        built: StringBuilder,
        found: List[String],
    ): Option[(String, List[String])] =
      if index >= raw.length then
        mode match
          case Quote.None => Some((built.toString, found.reverse))
          case _          => Some((built.toString, found.reverse))
      else
        val ch = raw.charAt(index)
        mode match
          case Quote.Single =>
            built.append(ch)
            if ch == '\'' then go(index + 1, Quote.None, built, found)
            else go(index + 1, Quote.Single, built, found)
          case Quote.Double =>
            if ch == '\\' && index + 1 < raw.length then
              built.append(ch).append(raw.charAt(index + 1))
              go(index + 2, Quote.Double, built, found)
            else if ch == '`' then tick(raw, index + 1, Quote.Double, built, found)
            else if ch == '$' && index + 1 < raw.length && raw.charAt(index + 1) == '(' then
              dollar(raw, index + 2, Quote.Double, built, found)
            else
              built.append(ch)
              val next = if ch == '"' then Quote.None else Quote.Double
              go(index + 1, next, built, found)
          case Quote.None =>
            if ch == '\\' && index + 1 < raw.length then
              built.append(ch).append(raw.charAt(index + 1))
              go(index + 2, Quote.None, built, found)
            else if ch == '\'' then
              built.append(ch)
              go(index + 1, Quote.Single, built, found)
            else if ch == '"' then
              built.append(ch)
              go(index + 1, Quote.Double, built, found)
            else if ch == '`' then tick(raw, index + 1, Quote.None, built, found)
            else if ch == '$' && index + 1 < raw.length && raw.charAt(index + 1) == '(' then
              dollar(raw, index + 2, Quote.None, built, found)
            else if (ch == '<' || ch == '>') && index + 1 < raw.length && raw.charAt(index + 1) == '(' then
              dollar(raw, index + 2, Quote.None, built, found)
            else
              built.append(ch)
              go(index + 1, Quote.None, built, found)

    def tick(
        raw: String,
        index: Int,
        mode: Quote,
        built: StringBuilder,
        found: List[String],
    ): Option[(String, List[String])] =
      endTick(raw, index) match
        case None      => None
        case Some(end) =>
          built.append(' ').append(SubMark).append(' ')
          go(end, mode, built, raw.substring(index, end - 1) :: found)

    def dollar(
        raw: String,
        index: Int,
        mode: Quote,
        built: StringBuilder,
        found: List[String],
    ): Option[(String, List[String])] =
      endParen(raw, index, 1, Quote.None) match
        case None      => None
        case Some(end) =>
          built.append(' ').append(SubMark).append(' ')
          go(end, mode, built, raw.substring(index, end - 1) :: found)

    go(0, Quote.None, new StringBuilder, Nil)
  end substituted

  private def endTick(raw: String, index: Int): Option[Int] =
    if index >= raw.length then None
    else if raw.charAt(index) == '`' then Some(index + 1)
    else if raw.charAt(index) == '\\' && index + 1 < raw.length then endTick(raw, index + 2)
    else endTick(raw, index + 1)

  private def endParen(raw: String, index: Int, depth: Int, mode: Quote): Option[Int] =
    if index >= raw.length then None
    else
      val ch = raw.charAt(index)
      mode match
        case Quote.Single =>
          val next = if ch == '\'' then Quote.None else Quote.Single
          endParen(raw, index + 1, depth, next)
        case Quote.Double =>
          if ch == '\\' && index + 1 < raw.length then endParen(raw, index + 2, depth, Quote.Double)
          else
            val next = if ch == '"' then Quote.None else Quote.Double
            endParen(raw, index + 1, depth, next)
        case Quote.None =>
          if ch == '\'' then endParen(raw, index + 1, depth, Quote.Single)
          else if ch == '"' then endParen(raw, index + 1, depth, Quote.Double)
          else if ch == '\\' && index + 1 < raw.length then endParen(raw, index + 2, depth, Quote.None)
          else if ch == '(' then endParen(raw, index + 1, depth + 1, Quote.None)
          else if ch == ')' then
            if depth == 1 then Some(index + 1)
            else endParen(raw, index + 1, depth - 1, Quote.None)
          else endParen(raw, index + 1, depth, Quote.None)

  private def split(raw: String): Split =
    def go(index: Int, mode: Quote, built: StringBuilder, acc: List[String]): Split =
      if index >= raw.length then
        mode match
          case Quote.None => Split.Parts(flush(built, acc).reverse)
          case _          => Split.Parts(flush(built, acc).reverse)
      else
        val ch = raw.charAt(index)
        mode match
          case Quote.Single =>
            built.append(ch)
            val next = if ch == '\'' then Quote.None else Quote.Single
            go(index + 1, next, built, acc)
          case Quote.Double =>
            if ch == '\\' && index + 1 < raw.length then
              built.append(ch).append(raw.charAt(index + 1))
              go(index + 2, Quote.Double, built, acc)
            else
              built.append(ch)
              val next = if ch == '"' then Quote.None else Quote.Double
              go(index + 1, next, built, acc)
          case Quote.None =>
            if ch == '\\' && index + 1 < raw.length then
              built.append(ch).append(raw.charAt(index + 1))
              go(index + 2, Quote.None, built, acc)
            else if ch == '\'' then
              built.append(ch)
              go(index + 1, Quote.Single, built, acc)
            else if ch == '"' then
              built.append(ch)
              go(index + 1, Quote.Double, built, acc)
            else if ch == '\n' || ch == ';' then go(index + 1, Quote.None, new StringBuilder, flush(built, acc))
            else if ch == '|' then
              val (skip, _) =
                if index + 1 < raw.length && (raw.charAt(index + 1) == '|' || raw.charAt(index + 1) == '&') then
                  (2, true)
                else (1, true)
              go(index + skip, Quote.None, new StringBuilder, flush(built, acc))
            else if ch == '&' then
              val next = if index + 1 < raw.length then Some(raw.charAt(index + 1)) else None
              val prev = if built.nonEmpty then Some(built.charAt(built.length - 1)) else None
              if next.contains('&') then go(index + 2, Quote.None, new StringBuilder, flush(built, acc))
              else if next.contains('>') || prev.contains('>') then
                built.append(ch)
                go(index + 1, Quote.None, built, acc)
              else Split.Background
            else
              built.append(ch)
              go(index + 1, Quote.None, built, acc)
    go(0, Quote.None, new StringBuilder, Nil)

  private def flush(built: StringBuilder, acc: List[String]): List[String] =
    val text = built.toString.trim
    if text.isEmpty then acc else text :: acc

  private def parseDuration(raw: String): Option[Duration] =
    val suffix = raw.lastOption.filter(ch => ch == 's' || ch == 'm' || ch == 'h' || ch == 'd')
    val num    = suffix.fold(raw)(_ => raw.dropRight(1))
    if !decimal(num) then None
    else
      val factor = suffix.getOrElse('s') match
        case 'm' => 60L
        case 'h' => 3600L
        case 'd' => 86400L
        case _   => 1L
      val nanos = new java.math.BigDecimal(num)
        .multiply(java.math.BigDecimal.valueOf(factor))
        .multiply(java.math.BigDecimal.valueOf(1000000000L))
        .stripTrailingZeros
      if nanos.signum < 0 then None
      else if nanos.scale > 0 then None
      else if nanos.compareTo(java.math.BigDecimal.valueOf(Long.MaxValue)) > 0 then
        Some(Duration.fromNanos(Long.MaxValue))
      else Some(Duration.fromNanos(nanos.longValue))

  private def decimal(raw: String): Boolean =
    val dot = raw.indexOf('.')
    if raw.isEmpty || (dot >= 0 && raw.indexOf('.', dot + 1) >= 0) then false
    else
      val digits = if dot < 0 then raw else raw.take(dot) + raw.drop(dot + 1)
      digits.nonEmpty && digits.forall(_.isDigit)
end CommandWait
