package hrf
//
//
//
//
import hrf.colmat._
import hrf.logger._
//
//
//
//

import org.scalajs.dom
import scalajs.js

// "Notes" (2026-12-18, ironhide on Discord, after Twilight Wars' notepad: "in async games it might actually help to remember what was the
// plan"; geffrey: a button at the bottom of every game): a private free-text pad for this player and this game, up to 2000 characters,
// saved as it is typed. It is kept in this browser only (Garrett's pick, 2026-12-18: no server change): an online game's under
// "<settings key>.notes.<lobby>.<user>", a saved local game's beside its moves, "<settings key>.<kind>.notes.<time>", deleted with
// the game when storage is short (web.Local). Nobody else sees it; another browser or device has its own.
// Callbacks.canNotes and notes(), set in hrf.scala; each game's menu has the button.
object GameNotes {
    val limit = 2000

    // where a game's notes are: load gives the text (or fails), save sends it (ok, or failed)
    case class Store(load : (String => Unit, () => Unit) => Unit, save : (String, () => Unit, () => Unit) => Unit)

    def local(key : String) = Store(
        (then, fail) => then(web.Local.get(key, "")),
        (text, ok, fail) => { if (text.isEmpty) web.Local.remove(key) else web.Local.set(key, text) ; ok() }
    )

    private def el[T <: dom.html.Element](tag : String, style : String) : T = {
        val e = dom.document.createElement(tag).asInstanceOf[T]
        e.setAttribute("style", style)
        e
    }

    private val buttonStyle = "font: inherit; font-size: 2.2vh; margin: 1vh 1vh 0 0; padding: 0.6vh 2vh; cursor: pointer; border-radius: 0.6vh; border: 1px solid #707070; background: #303030; color: #e0e0e0;"

    def show(store : Store, onClose : () => Unit) {
        val overlay = el[dom.html.Div]("div", "position: fixed; left: 0; top: 0; width: 100%; height: 100%; z-index: 100000; background: rgba(0, 0, 0, 0.75); display: flex; align-items: center; justify-content: center;")
        val box = el[dom.html.Div]("div", "box-sizing: border-box; width: 90vw; max-width: 90vh; max-height: 90vh; display: flex; flex-direction: column; padding: 2vh; background: #181818; color: #c0c0c0; border: 1px solid #707070; border-radius: 1vh; font-size: 2.2vh; font-family: system-ui, sans-serif;")

        val head = el[dom.html.Div]("div", "display: flex; align-items: baseline; justify-content: space-between; margin-bottom: 1vh;")
        val title = el[dom.html.Div]("div", "font-size: 2.8vh; color: #ffffff;")
        title.textContent = "Notes"
        val count = el[dom.html.Div]("div", "color: #909090;")
        head.appendChild(title)
        head.appendChild(count)

        val help = el[dom.html.Div]("div", "margin-bottom: 1vh; color: #909090;")
        help.textContent = "Your plans for this game. Only you see them. They save as you type, in this browser only."

        val text = el[dom.html.TextArea]("textarea", "box-sizing: border-box; width: 100%; height: 50vh; font: inherit; padding: 0.8vh; background: #000000; color: #e0e0e0; border: 1px solid #707070; resize: vertical;")
        text.maxLength = limit
        text.disabled = true
        text.placeholder = "Loading..."

        val status = el[dom.html.Div]("div", "margin-top: 1vh; min-height: 2.5vh;")

        val close = el[dom.html.Button]("button", buttonStyle)
        close.textContent = "Close"

        var saved = ""
        var sending = false
        var timer : |[Int] = None

        def counted() { count.textContent = text.value.length + "/" + limit }

        def save(then : () => Unit) {
            timer.foreach(dom.window.clearTimeout)
            timer = None
            val t = text.value.take(limit)
            if (t == saved || text.disabled)
                then()
            else {
                sending = true
                status.textContent = "Saving..."
                store.save(t, () => {
                    sending = false
                    saved = t
                    status.textContent = (text.value == t).?("✓ Saved").|("")
                    then()
                }, () => {
                    sending = false
                    status.textContent = "Not saved."
                })
            }
        }

        text.oninput = (e : dom.Event) => {
            counted()
            status.textContent = ""
            timer.foreach(dom.window.clearTimeout)
            timer = |(dom.window.setTimeout(() => save(() => ()), 1500))
        }

        def done() {
            overlay.remove()
            onClose()
        }

        close.onclick = (e : dom.MouseEvent) => {
            if (text.value == saved || text.disabled)
                done()
            else
                save(() => done())
        }

        // keep typing from reaching the game's keyboard shortcuts
        overlay.addEventListener("keyup", (e : dom.KeyboardEvent) => e.stopPropagation())
        overlay.addEventListener("keydown", (e : dom.KeyboardEvent) => e.stopPropagation())

        box.appendChild(head)
        box.appendChild(help)
        box.appendChild(text)
        box.appendChild(status)
        box.appendChild(close)
        overlay.appendChild(box)
        dom.document.body.appendChild(overlay)

        counted()

        store.load(t => {
            saved = t
            text.value = t
            text.disabled = false
            text.placeholder = "Write your plan here"
            counted()
            text.focus()
        }, () => {
            status.textContent = "Couldn't load your notes."
        })
    }
}
