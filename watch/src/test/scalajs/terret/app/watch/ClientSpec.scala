package terret.app.watch

import ascent.dom.*
import zio.test.*
import terret.test.NodeDom
import zio.{Scope, ZIO, durationInt}

import scala.annotation.tailrec

object ClientSpec extends ZIOSpecDefault:
  def spec =
    val tests = cases.provideSomeLayer[TestEnvironment](Scope.default)
    tests @@ TestAspect.sequential @@ NodeDom.aspect @@ TestAspect.timeout(60.seconds)

  private def cases = suite("watch client")(
    test("a mutating watch form is intercepted before native navigation") {
      mounted { root =>
        val form = document.createElement(HtmlTag.form)
        form.setAttribute("method", "post")
        form.setAttribute("action", "/watch/open")
        val _ = root.appendChild(form)
      }.map { _ =>
        val event = new Event(
          "submit",
          new EventInit:
            bubbles = true
            cancelable = true,
        )
        document.querySelector("form").foreach { form =>
          val _ = form.dispatchEvent(event)
        }
        assertTrue(event.defaultPrevented)
      }
    },
    test("focus opens the combo list and an anthropic id is not saved") {
      mounted { root =>
        val combo = el("div")
        combo.setAttribute("data-combo", "region")
        val input = document.createElement(HtmlTag.input)
        input.setAttribute("data-combo-input", "region")
        val list = el("div")
        list.setAttribute("data-combo-list", "region")
        list.setAttribute("hidden", "")
        val option = document.createElement(HtmlTag.button)
        option.setAttribute("data-combo-option", "us-west-2")
        option.textContent = Some("us-west-2")
        val _ = list.appendChild(option)
        val _ = combo.appendChild(input)
        val _ = combo.appendChild(list)
        val _ = root.appendChild(combo)
      }.map { _ =>
        val opened = document.querySelector("[data-combo-input]").exists { field =>
          val _ = field.dispatchEvent(
            new Event(
              "focusin",
              new EventInit:
                bubbles = true,
            )
          )
          document.querySelector("[data-combo-list]").exists(list => !list.hasAttribute("hidden"))
        }
        assertTrue(
          opened,
          Client.aliasable("us.xai.grok-4.7"),
          !Client.aliasable("us.anthropic.claude"),
          !Client.aliasable(""),
        )
      }
    },
    test("choosing a suggestion fills the field and closes the list") {
      mounted { root =>
        val combo = el("div")
        combo.setAttribute("data-combo", "upstream")
        val input = document.createElement(HtmlTag.input)
        input.setAttribute("data-combo-input", "upstream")
        val list = el("div")
        list.setAttribute("data-combo-list", "upstream")
        list.setAttribute("hidden", "")
        val option = document.createElement(HtmlTag.button)
        option.setAttribute("data-combo-option", "global.amazon.ergo-1.0")
        option.textContent = Some("global.amazon.ergo-1.0")
        val _ = list.appendChild(option)
        val _ = combo.appendChild(input)
        val _ = combo.appendChild(list)
        val _ = root.appendChild(combo)
      }.map { _ =>
        document.querySelector("[data-watch-chrome]").foreach { chrome =>
          document.querySelector("[data-combo]").foreach { combo =>
            val _ = chrome.appendChild(combo)
          }
        }
        document.querySelector("[data-combo-input]").foreach { field =>
          val _ = field.dispatchEvent(
            new Event(
              "focusin",
              new EventInit:
                bubbles = true,
            )
          )
        }
        val opened = document.querySelector("[data-combo-list]").exists(list => !list.hasAttribute("hidden"))
        document.querySelector("[data-combo-option]").foreach { option =>
          val _ = option.dispatchEvent(
            new Event(
              "click",
              new EventInit:
                bubbles = true,
            )
          )
        }
        val value = document.querySelector("[data-combo-input]") match
          case Some(field: HTMLInputElement) => field.value
          case _                             => ""
        val closed = document.querySelector("[data-combo-list]").exists(_.hasAttribute("hidden"))
        assertTrue(opened, closed, value == "global.amazon.ergo-1.0")
      }
    },
    test("a workspace suggestion submits its path") {
      mounted { root =>
        val combo = el("div")
        combo.setAttribute("data-combo", "workspace")
        val input = document.createElement(HtmlTag.input)
        input.setAttribute("data-combo-input", "workspace")
        val list = el("div")
        list.setAttribute("data-combo-list", "workspace")
        list.setAttribute("hidden", "")
        val option = document.createElement(HtmlTag.button)
        option.setAttribute("data-combo-option", "/work/histos")
        option.textContent = Some("histos")
        val _ = list.appendChild(option)
        val _ = combo.appendChild(input)
        val _ = combo.appendChild(list)
        val _ = root.appendChild(combo)
      }.map { _ =>
        document.querySelector("[data-watch-chrome]").foreach { chrome =>
          document.querySelector("[data-combo]").foreach { combo =>
            val _ = chrome.appendChild(combo)
          }
        }
        document.querySelector("[data-combo-option]").foreach { option =>
          val _ = option.dispatchEvent(
            new Event(
              "click",
              new EventInit:
                bubbles = true,
            )
          )
        }
        val value = document.querySelector("[data-combo-input]") match
          case Some(field: HTMLInputElement) => field.value
          case _                             => ""
        assertTrue(value == "/work/histos")
      }
    },
    test("leaving the field or pressing escape closes the combo list") {
      mounted { root =>
        val combo = el("div")
        combo.setAttribute("data-combo", "upstream")
        val input = document.createElement(HtmlTag.input)
        input.setAttribute("data-combo-input", "upstream")
        val list = el("div")
        list.setAttribute("data-combo-list", "upstream")
        list.setAttribute("hidden", "")
        val option = document.createElement(HtmlTag.button)
        option.setAttribute("data-combo-option", "global.amazon.ergo-1.0")
        option.textContent = Some("global.amazon.ergo-1.0")
        val _ = list.appendChild(option)
        val _ = combo.appendChild(input)
        val _ = combo.appendChild(list)
        val _ = root.appendChild(combo)
      }.map { _ =>
        document.querySelector("[data-watch-chrome]").foreach { chrome =>
          document.querySelector("[data-combo]").foreach { combo =>
            val _ = chrome.appendChild(combo)
          }
        }
        def hidden: Boolean =
          document.querySelector("[data-combo-list]").exists(_.hasAttribute("hidden"))
        def open(): Unit =
          document.querySelector("[data-combo-input]").foreach { field =>
            val _ = field.dispatchEvent(
              new Event(
                "focusin",
                new EventInit:
                  bubbles = true,
              )
            )
          }
        open()
        val opened = !hidden
        document.querySelector("[data-combo-input]").foreach { field =>
          val _ = field.dispatchEvent(
            new Event(
              "focusout",
              new EventInit:
                bubbles = true,
            )
          )
        }
        val left = hidden
        open()
        document.querySelector("[data-combo-option]").foreach { option =>
          val _ = option.dispatchEvent(
            new Event(
              "mousedown",
              new EventInit:
                bubbles = true
                cancelable = true,
            )
          )
        }
        val kept = !hidden
        document.querySelector("[data-combo-input]").foreach {
          case field: HTMLInputElement =>
            field.focus()
            press(field, "Escape")
          case _ => ()
        }
        assertTrue(opened, left, kept, hidden)
      }
    },
    test("the pin is the bottom 48 pixels") {
      assertTrue(
        Client.atBottom(scrollHeight = 200, scrollTop = 160, clientHeight = 40),
        !Client.atBottom(scrollHeight = 200, scrollTop = 100, clientHeight = 40),
      )
    },
    test("the picker accepts only a watch path") {
      assertTrue(
        Client.pickerHref("/watch/s-1").contains("/watch/s-1"),
        Client.pickerHref("/watch").contains("/watch"),
        Client.pickerHref("/sessions").isEmpty,
        Client.pickerHref("https://evil.example/watch").isEmpty,
        Client.pickerHref("//evil.example/watch").isEmpty,
        Client.pickerHref("/watch/../sessions").isEmpty,
        Client.pickerHref("/watching").isEmpty,
        Client.pickerHref("/watch/s-1/run").isEmpty,
      )
    },
    test("search changes only the q parameter") {
      val set     = Client.searchHref("http://127.0.0.1/watch/s-1?kinds=Output", "cancel")
      val cleared = Client.searchHref("http://127.0.0.1/watch/s-1?q=keep&kinds=Output", "")
      assertTrue(
        set.exists(href => pathOf(href).contains("/watch/s-1") && queryOf(href, "q").contains("cancel")),
        set.exists(href => !pathOf(href).exists(_.endsWith("/cancel"))),
        set.exists(href => queryOf(href, "kinds").contains("Output")),
        cleared.exists(href => queryOf(href, "q").isEmpty && queryOf(href, "kinds").contains("Output")),
        Client.searchHref("not a url", "q").isEmpty,
      )
    },
    test("a patch frame keeps elements, selector, and mode") {
      val frame = Client.readPatch(
        "selector #feed\nmode inner\nelements <p data-row=\"1\"></p>\nelements <p data-row=\"2\"></p>\n"
      )
      val outer = Client.readPatch("elements <p data-row=\"1\"></p>\n")
      assertTrue(
        frame.selector == "#feed",
        frame.mode == "inner",
        frame.elements == "<p data-row=\"1\"></p>\n<p data-row=\"2\"></p>",
        outer.mode == "outer",
        outer.selector.isEmpty,
      )
    },
    test("vim scrolls, focuses, and leaves a field on escape") {
      mounted { root =>
        val feed = el("div")
        feed.id = "feed"
        val search = document.createElement(HtmlTag.input)
        search.setAttribute("data-search", "q")
        val composer = el("div")
        composer.setAttribute("data-composer", "live")
        val area = document.createElement(HtmlTag.textarea)
        val _    = composer.appendChild(area)
        val _    = root.appendChild(feed)
        val _    = root.appendChild(search)
        val _    = root.appendChild(composer)
      }.map { _ =>
        val feed   = document.getElementById("feed")
        val before = feed.map(_.scrollTop).getOrElse(0.0)
        pressPage("j")
        val down = feed.map(_.scrollTop).getOrElse(before)
        pressPage("k")
        val search = document.querySelector("[data-search='q']")
        pressPage("/")
        val focused = document.activeElement == search
        search.foreach(press(_, "j"))
        val held = feed.map(_.scrollTop).getOrElse(0.0)
        search.foreach(press(_, "Escape"))
        val blurred = document.activeElement != search
        pressPage("i")
        val area     = document.querySelector("[data-composer] textarea")
        val inserted = area.exists(node => document.activeElement.contains(node))
        assertTrue(
          down == before + Client.Step,
          feed.exists(_.scrollTop == before),
          focused,
          held == before,
          blurred,
          inserted,
        )
      }
    },
    test("a field ignores plain arrows and meta never matches") {
      mounted { root =>
        document.documentElement.foreach(_.setAttribute("data-keys", "plain"))
        val feed = el("div")
        feed.id = "feed"
        val search = document.createElement(HtmlTag.input)
        search.setAttribute("data-search", "q")
        val _ = root.appendChild(feed)
        val _ = root.appendChild(search)
      }.map { _ =>
        pressPage("j")
        val ignored = document.getElementById("feed").exists(_.scrollTop == 0)
        pressPage("ArrowDown")
        val moved = document.getElementById("feed").exists(_.scrollTop == Client.Step)
        pressPage("ArrowUp", meta = true)
        val held   = document.getElementById("feed").exists(_.scrollTop == Client.Step)
        val search = document.querySelector("[data-search='q']")
        search.foreach(press(_, "ArrowDown"))
        val typing = document.getElementById("feed").exists(_.scrollTop == Client.Step)
        pressPage("f", ctrl = true)
        assertTrue(ignored, moved, held, typing, document.activeElement == search)
      }
    },
    test("enter would open the selected row href") {
      mounted { root =>
        val link = document.createElement(HtmlTag.a)
        link.setAttribute("data-selected", "true")
        link.setAttribute("href", "/watch/s-1")
        val _ = root.appendChild(link)
      }.map { _ =>
        val href = Client.selectedHref()
        assertTrue(href.contains("/watch/s-1"))
      }
    },
    test("enter without a selection does not change the location") {
      mounted { root =>
        val feed = el("div")
        feed.id = "feed"
        val _ = root.appendChild(feed)
      }.map { _ =>
        val before = window.location.href
        pressPage("Enter")
        assertTrue(window.location.href == before, Client.selectedHref().isEmpty)
      }
    },
    test("the picker refuses a url that is not a watch path") {
      mounted { root =>
        val picker = document.createElement(HtmlTag.select)
        picker.setAttribute("data-chrome-part", "picker")
        val option = document.createElement(HtmlTag.option)
        option.value = "https://evil.example/sessions"
        option.selected = true
        val _ = picker.appendChild(option)
        picker.value = option.value
        val _ = root.appendChild(picker)
      }.map { _ =>
        val before = window.location.href
        document.querySelector("[data-chrome-part='picker']").foreach { picker =>
          val _ = picker.dispatchEvent(
            new Event(
              "change",
              new EventInit:
                bubbles = true,
            )
          )
        }
        assertTrue(window.location.href == before)
      }
    },
    test("jump pins the feed and clears the pending count") {
      mounted { root =>
        val feed = el("div")
        feed.id = "feed"
        val follow = el("span")
        follow.setAttribute("data-follow", "paused")
        val jump = document.createElement(HtmlTag.button)
        jump.setAttribute("data-jump", "latest")
        jump.setAttribute("data-pending", "2")
        jump.textContent = Some("2 new")
        val _ = root.appendChild(feed)
        val _ = root.appendChild(follow)
        val _ = root.appendChild(jump)
      }.map { _ =>
        document.querySelector("[data-jump='latest']").foreach { jump =>
          val _ = jump.dispatchEvent(
            new Event(
              "click",
              new EventInit:
                bubbles = true,
            )
          )
        }
        assertTrue(
          document.querySelector("[data-follow]").flatMap(_.getAttribute("data-follow")).contains("live"),
          document.querySelector("[data-pending]").flatMap(_.getAttribute("data-pending")).contains("0"),
          document.querySelector("[data-pending]").flatMap(_.textContent).forall(_.isEmpty),
        )
      }
    },
    test("an inner patch replaces the feed rows and an unknown selector does not") {
      mounted { root =>
        val feed = el("div")
        feed.id = "feed"
        val row = el("p")
        row.setAttribute("data-row", "old")
        val _ = feed.appendChild(row)
        val _ = root.appendChild(feed)
      }.flatMap { page =>
        page.applyPatch("selector #missing\nmode inner\nelements <p data-row=\"no\"></p>\n")
        val kept = document.querySelector("[data-row]").flatMap(_.getAttribute("data-row"))
        page.applyPatch(
          "selector #feed\nmode inner\nelements <p data-row=\"one\"></p>\nelements <p data-row=\"two\"></p>\n"
        )
        val rows = document.getElementById("feed").map(node => node.querySelectorAll("[data-row]").length).getOrElse(0)
        ZIO.succeed(assertTrue(kept.contains("old"), rows == 2))
      }
    },
    test("an outer patch replaces the feed element") {
      mounted { root =>
        val feed = el("div")
        feed.id = "feed"
        val row = el("p")
        row.setAttribute("data-row", "old")
        val _ = feed.appendChild(row)
        val _ = root.appendChild(feed)
      }.flatMap { page =>
        page.applyPatch("elements <div id=\"feed\"><p data-row=\"fresh\"></p></div>\n")
        val row = document.querySelector("[data-row]").flatMap(_.getAttribute("data-row"))
        ZIO.succeed(assertTrue(row.contains("fresh"), document.getElementById("feed").isDefined))
      }
    },
    test("setting the approval error shows the alert text") {
      mounted(_ => ()).flatMap { page =>
        val form = document.createElement(HtmlTag.form)
        page.showError(form, ApprovalError.Refused).map { _ =>
          val shown = document.querySelector("[data-watch-approval]").flatMap(_.textContent)
          assertTrue(shown.contains(ApprovalError.Refused.message))
        }
      }
    },
    test("a patch with no elements leaves the feed") {
      mounted { root =>
        val feed = el("div")
        feed.id = "feed"
        val row = el("p")
        row.setAttribute("data-row", "stay")
        val _ = feed.appendChild(row)
        val _ = root.appendChild(feed)
      }.flatMap { page =>
        page.applyPatch("mode inner\nselector #feed\n")
        val row = document.querySelector("[data-row]").flatMap(_.getAttribute("data-row"))
        ZIO.succeed(assertTrue(row.contains("stay")))
      }
    },
    test("a catalog body fills the model list and the role") {
      val raw =
        """{"models":["us.xai.grok-4.7"],"regions":["us-west-2"],"role":"Dev","session":"SignedIn","note":"Models this role can invoke in this region.","unavailable":"","checking":false}"""
      val root = el("div")
      val role = el("p")
      role.setAttribute("data-role", "")
      val note = el("p")
      note.setAttribute("data-models", "access")
      val list = el("div")
      list.setAttribute("data-combo-list", "upstream")
      val button = el("button")
      button.setAttribute("data-sso", "SignedOut")
      button.textContent = Some("Sign in")
      val _ = root.appendChild(role)
      val _ = root.appendChild(note)
      val _ = root.appendChild(list)
      val _ = root.appendChild(button)
      document.body.foreach(body => body.appendChild(root))
      val parsed = Client.readModelBody(raw)
      parsed.foreach(Client.showModels)
      val models = document.querySelector("[data-combo-option]").flatMap(_.getAttribute("data-combo-option"))
      val shown  = document.querySelector("[data-role]").flatMap(_.textContent)
      val label  = document.querySelector("[data-sso]").flatMap(_.textContent)
      document.body.foreach(_.removeChild(root))
      assertTrue(
        parsed.exists(_.checking == false),
        Client.readModelBody("nope").isEmpty,
        models.contains("us.xai.grok-4.7"),
        shown.contains("Dev"),
        label.contains("Refresh session"),
      )
    },
  )

  private def pathOf(href: String): Option[String] =
    Option.when(URL.canParse(href))(new URL(href).pathname)

  private def queryOf(href: String, name: String): Option[String] =
    Option.when(URL.canParse(href))(new URL(href)).flatMap(_.searchParams.get(name))

  private def pressPage(
      name: String,
      ctrl: Boolean = false,
      meta: Boolean = false,
      alt: Boolean = false,
  ): Unit =
    val target = document.querySelector("[data-watch-chrome]").getOrElse(document)
    press(target, name, ctrl, meta, alt)

  private def press(
      target: EventTarget,
      name: String,
      ctrl: Boolean = false,
      meta: Boolean = false,
      alt: Boolean = false,
  ): Unit =
    val _ = target.dispatchEvent(
      new KeyboardEvent(
        "keydown",
        new KeyboardEventInit:
          key = name
          bubbles = true
          ctrlKey = ctrl
          metaKey = meta
          altKey = alt,
      )
    )

  private def el(tag: String): HTMLElement =
    tag match
      case "div"  => document.createElement(HtmlTag.div)
      case "span" => document.createElement(HtmlTag.span)
      case "p"    => document.createElement(HtmlTag.p)
      case _      => document.createElement(HtmlTag.div)

  private def mounted(build: Element => Unit): ZIO[Scope, ApprovalError, Installed] =
    ZIO.acquireRelease(
      ZIO
        .attempt {
          document.documentElement.foreach(_.removeAttribute("data-keys"))
          document.body.foreach { body =>
            clear(body)
            val root = document.createElement(HtmlTag.div)
            build(root)
            val _ = body.appendChild(root)
          }
          Client.install()
        }
        .mapError(_ => ApprovalError.Malformed)
        .flatten
    )(page =>
      ZIO.succeed {
        page.close()
        document.body.foreach(clear)
        document.documentElement.foreach(_.removeAttribute("data-keys"))
      }
    )

  private def clear(node: Node): Unit =
    @tailrec
    def go(): Unit =
      node.firstChild match
        case Some(child) =>
          val _ = node.removeChild(child)
          go()
        case None => ()
    go()
end ClientSpec
