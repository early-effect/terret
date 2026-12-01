package terret.grok

import terret.config.CommandBudget
import zio.test.*

object CommandWaitSpec extends ZIOSpecDefault:
  private val cap = CommandBudget.default.command

  def spec = suite("CommandWait")(
    test("an open-ended watch is refused, including wrappers") {
      val refused = List(
        "tail -f target/assembly.log",
        "tail -F target/assembly.log",
        "tail -fn 20 target/assembly.log",
        "tail --follow target/assembly.log",
        "tail --follow=name target/assembly.log",
        "tailf target/assembly.log",
        "watch ./histos test",
        "less +F target/assembly.log",
        "less +Ftarget/assembly.log",
        "less --follow-name target/assembly.log",
        "sh -c 'tail -F target/assembly.log'",
        "bash -lc 'tail -F target/assembly.log'",
        "bash -lc 'sh -c \"tail -F x\"'",
        "nohup ./histos test",
        "echo done &",
        "script -c 'tail -F target/assembly.log'",
        "script typescript",
        "script -F typescript",
        "timeout 99999 echo hi",
        "sh -c '$CMD'",
        "sh -c '${CMD}'",
        "$(tail -F target/assembly.log)",
        "tail -F $(echo target/assembly.log)",
        "sudo tail -F target/assembly.log",
        "nice -n 19 tail -F target/assembly.log",
        "env FOO=1 tail -F target/assembly.log",
        "stdbuf -oL tail -F target/assembly.log",
        "eval 'tail -F target/assembly.log'",
        "echo $(tail -F target/assembly.log)",
        "timeout 10s tail -F target/assembly.log",
        "setsid ./histos test",
        "bash -lc $'tail -F target/assembly.log'",
        "sh -c \"$(printf 'tail -F target/assembly.log')\"",
        "script -c \"$(printf 'tail -F target/assembly.log')\"",
        "<(tail -F target/assembly.log)",
        "eval \"$(printf 'tail -F target/assembly.log')\"",
        "(tail -F target/assembly.log)",
        "((tail -F target/assembly.log))",
        "{ tail -F target/assembly.log; }",
        "bash <<EOF",
        "bash <<< 'tail -F target/assembly.log'",
        "while true; do sleep 1; done",
        "until grep done target/assembly.log; do sleep 1; done",
        "sh -c 'while sleep 1; do grep done target/assembly.log; done'",
        "bash -lc 'while true; do /bin/sleep 1; done'",
        "while true; do $(sleep 1); done",
        "while true; do `sleep 1`; done",
        "sh -c 'while true; do $(sleep 1); grep done target/assembly.log; done'",
        "busybox tail -F target/assembly.log",
        "busybox sh -c 'tail -F target/assembly.log'",
        "command -p tail -F target/assembly.log",
        "env LESS=+F less target/assembly.log",
        "LESS=+F less target/assembly.log",
        "sudo env LESS='+F' less target/assembly.log",
        "echo hi | bash",
        "echo hi | sh",
        "cat f.sh | bash -s",
        "bash < f.sh",
        "bash <f.sh",
        "sh f.sh",
        "bash script.sh",
        "sh -s",
        "bash -l script.sh",
        "echo 'unterminated",
        "sh -c 'tail",
      )
      assertTrue(
        refused.forall { command =>
          CommandWait.admit(command, cap).exists(_.explain.contains("foreground")) &&
          CommandWait.admit(command, cap).exists(_.explain.contains("exit code"))
        }
      )
    },
    test("a finite command and an equal timeout stay") {
      val allowed = List(
        "echo hi | grep hi",
        "echo hi && echo there",
        "echo hi 2>&1",
        "tail -n 20 target/assembly.log",
        "tail -- -f",
        "less -F README.md",
        "timeout 10s echo hi",
        "timeout 15m echo hi",
        "timeout 900s echo hi",
        "sh -c 'echo hi'",
        "echo $(date)",
        "diff <(echo a) <(echo b)",
        "(echo hi)",
        "{ echo hi; }",
        "bash <<< 'echo hi'",
        "sleep 1; echo hi",
        "while true; do echo hi; done",
        "for i in 1 2; do sleep 1; done",
        "echo 'while true; do sleep 1; done'",
        "echo $(sleep 1)",
        "env LESS=+F echo hi",
        "busybox echo hi",
        "while true; do echo $(date); done",
      )
      assertTrue(allowed.forall(command => CommandWait.admit(command, cap).isEmpty))
    },
    test("a hidden command and a timeout past the cap name the reason") {
      val hidden = CommandWait.admit("sh -c '$CMD'", cap)
      val over   = CommandWait.admit("timeout 99999 echo hi", cap)
      val open   = CommandWait.admit("sh -c 'tail", cap)
      val bare   = CommandWait.admit("echo $(tail", cap)
      assertTrue(
        hidden.contains(CommandWait.WaitRefusal.Hidden),
        over.contains(CommandWait.WaitRefusal.OverCap("99999", cap)),
        open.contains(CommandWait.WaitRefusal.Hidden),
        bare.contains(CommandWait.WaitRefusal.Hidden),
        CommandWait.admit("echo done &", cap).contains(CommandWait.WaitRefusal.Background),
        CommandWait.admit("nohup echo hi", cap).contains(CommandWait.WaitRefusal.Detach("nohup")),
        CommandWait.admit("setsid ./histos test", cap).contains(CommandWait.WaitRefusal.Detach("setsid")),
        CommandWait.admit("tail -F log", cap).contains(CommandWait.WaitRefusal.Follow("tail")),
        CommandWait.admit("while true; do sleep 1; done", cap).contains(CommandWait.WaitRefusal.Loop),
        CommandWait.admit("sh -c 'while sleep 1; do echo; done'", cap).contains(CommandWait.WaitRefusal.Loop),
        CommandWait
          .admit("until grep done target/assembly.log; do sleep 1; done", cap)
          .contains(CommandWait.WaitRefusal.Loop),
        CommandWait
          .admit("while true; do grep done target/assembly.log; sleep 1; done", cap)
          .contains(CommandWait.WaitRefusal.Loop),
        CommandWait
          .admit("bash -lc 'while true; do /bin/sleep 1; done'", cap)
          .contains(CommandWait.WaitRefusal.Loop),
        CommandWait.admit("while true; do $(sleep 1); done", cap).contains(CommandWait.WaitRefusal.Loop),
        CommandWait.admit("busybox tail -F log", cap).contains(CommandWait.WaitRefusal.Follow("tail")),
        CommandWait.admit("LESS=+F less log", cap).contains(CommandWait.WaitRefusal.Follow("less")),
        CommandWait.admit("env LESS=+F less log", cap).contains(CommandWait.WaitRefusal.Follow("less")),
        CommandWait.admit("sh -c \"$(printf 'tail -F log')\"", cap).contains(CommandWait.WaitRefusal.Hidden),
        CommandWait.admitMillis(java.math.BigDecimal.ZERO, cap).contains(CommandWait.WaitRefusal.Background),
        CommandWait.admitMillis(java.math.BigDecimal.valueOf(-1), cap).contains(CommandWait.WaitRefusal.Background),
        CommandWait.readMillis("soon").isEmpty,
        CommandWait.isWatchTool("Monitor"),
        CommandWait.isWatchTool("wait-tasks"),
        !CommandWait.isWatchTool("run_terminal_command"),
      )
    },
  )
end CommandWaitSpec
