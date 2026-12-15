package hrf
//
//
//
//
import hrf.colmat._
//
//
//
//

import hrf.meta._
import hrf.ui._

import org.scalajs.dom

// The Northgard site's build (2026-12-15; sites/all/site.scala has the main site's): only Northgard, its own menu for a main page,
// and no Discord, which is the main site's alone (owner, 2026-12-15)
object Site {
    val only : |[String] = |("nort")

    val discord = false

    val pictures : |[$[String]] = |($("nort"))

    val metaUIs : $[(MetaGame, BaseUI)] = $(
        nort.Meta -> nort.UI,
        nort.MetaAdset -> nort.UI,
    )

    val menuMetas = $[MetaGame](nort.Meta)

    val rootMetas = $[MetaGame]()

    def home : MetaGame = nort.Meta

    def menus(ui : HRFUI) = new SiteMenus(ui)
}

// the game's own menu is the site's main page
class SiteMenus(val ui : HRFUI) {
    def topMenu(wrong : Boolean = false) {
        new HRFMetaUI(ui, Site.home, 0)(ui.resources).withMeta()
    }

    def newGameMenu(pick : |[String] = None) {
        dom.document.location.assign("/play/" + Site.home.name + "/online/new")
    }
}
