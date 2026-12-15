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

import hrf.elem._
import hrf.html._
import hrf.meta._
import hrf.base._
import hrf.ui._
import hrf.web._

import org.scalajs.dom

// The games this build of the client holds (2026-12-15). The main site's build holds every game, with this file; each separate
// site's build (sites/<game>/site.scala, picked by HRF_SITE in common.sbt) holds one game and its own Site, so nothing of the other
// games is in it. The core refers to the games only through Site.
object Site {
    // the one game this build is for (its meta's name), None for the main site's
    val only : |[String] = None

    // Discord (turn pings, roles, the LFG catalog) is the main site's alone (owner, 2026-12-15)
    val discord = true

    // the folders of webp2 this build's pictures come from (None: any)
    val pictures : |[$[String]] = None

    val metaUIs : $[(MetaGame, BaseUI)] = $(
        root.Meta -> root.UI,
        root.MetaAdset -> root.UI,
        root.MetaMirror -> root.UI,
        cthw.Meta -> cthw.UI,
        dwam.Meta -> dwam.UI,
        vast.Meta -> vast.UI,
        arcs.Meta -> arcs.UI,
        arcs.MetaBR -> arcs.UI,
        doms.Meta -> doms.UI,
        inis.Meta -> inis.UI,
        coup.Meta -> coup.UI,
        sehi.Meta -> sehi.UI,
        suok.Meta -> suok.UI,
        yarg.Meta -> yarg.UI,
        nort.Meta -> nort.UI,
        nort.MetaAdset -> nort.UI,
        pincer.Meta -> pincer.UI,
        tactics.Meta -> tactics.UI,
        cyclades.Meta -> cyclades.UI,
        cycladesle.Meta -> cycladesle.UI,
        oath.Meta -> oath.UI,
    )

    // the main page lists them alphabetically by label (2026-12-05, asked for); Oath's tile is ready in topMenu but hidden for now
    val menuMetas = $[MetaGame](root.Meta, nort.Meta, pincer.Meta, tactics.Meta, cyclades.Meta, arcs.Meta, cycladesle.Meta)

    val rootMetas = $[MetaGame](root.Meta, root.MetaAdset, root.MetaMirror)

    // the meta whose menus show the pages of no one game (My Online Games, My Account): Root's, whose tournament they list too,
    // and Company of Heroes' in its own mode on this site (SingleGame)
    def home : MetaGame = SingleGame.only.has("tactics").?(tactics.Meta : MetaGame).|(root.Meta)

    def menus(ui : HRFUI) = new SiteMenus(ui)
}

// the main page, the Root, Cyclades and Arcs menus it opens, and the new online game page
class SiteMenus(val ui : HRFUI) {
    implicit def resources : Resources = ui.resources

    def topMenu(wrong : Boolean = false) {
        hrf.elem.Translation.set("", identity, identity)

        val title = "Kings and Chronicles".hh(xstyles.larger110)(ExternalStyle("consolas"))

        def emblems(l : $[String]) : Elem = Div(l./(i => Image(i, $(ExternalStyle("home-emblem")), |("")) : Elem).merge, ExternalStyle("home-emblems"))

        def card(m : MetaGame, l : $[String], about : String, onClick : () => Unit) =
            ZBasic(title, Div(emblems(l) ~ Div(ui.metaLabel(m), ExternalStyle("home-name")) ~ Div(about, ExternalStyle("home-about")), ExternalStyle("home-in")), onClick, ZBasic.choice.but(xstyles.thumargin) :+ ExternalStyle("home-card"))

        ui.action.asker.zask(
            wrong.$(ZOption(title, Div("There is no page at that address. Pick a game below.", ZBasic.info :+ xstyles.warning))) ++
            $(ZOption(title, Div("Board games to play here online with friends, against bots, or around one device.", ExternalStyle("home-lead")))) ++
            // one Cyclades card, like Root's: it opens Standard or the Legendary Edition (2026-12-04, asked for)
            HRF.menuMetas.%(_ != cycladesle.Meta).sortBy(_.label.toLowerCase)./(m =>
                if (m == root.Meta)
                    card(m, $("home-mc", "home-ed", "home-wa", "home-vb"), "Woodland factions fight for the forest", () => { rootLanguage(root.EnglishLanguage) ; rootMenu() })
                else if (m == pincer.Meta)
                    card(m, $("home-musketeer", "home-cavalry", "home-cannon", "home-frigate"), "Colonial powers trade, build and wage a gentleman's war", () => new HRFMetaUI(ui, m, 0)(resources).withMeta())
                else if (m == tactics.Meta)
                    card(m, $("home-us", "home-wehrmacht", "home-british", "home-soviet"), "Squads and armor fight for ground, munitions and fuel", () => new HRFMetaUI(ui, m, 0)(resources).withMeta())
                else if (m == cyclades.Meta)
                    card(m, $("home-poseidon", "home-ares", "home-zeus", "home-athena"), "Greek cities bid for the gods' favor: the original game or the Legendary Edition", () => cycladesMenu())
                else if (m == arcs.Meta)
                    card(m, $("home-arcs-anarchist", "home-arcs-warrior", "home-arcs-agitator", "home-arcs-noble"), "Leaders vie for power across the Reach through cards, ambitions and war: the base game or the campaign", () => arcsMenu())
                else if (m == oath.Meta)
                    card(m, $("home-arcane", "home-discord", "home-hearth", "home-order"), "Exiles scheme, campaign and rewrite the Oath that rules the land", () => new HRFMetaUI(ui, m, 0)(resources).withMeta())
                else
                    card(m, $("home-wolf", "home-stag", "home-bear", "home-raven"), "Viking clans explore, build and conquer", () => new HRFMetaUI(ui, m, 0)(resources).withMeta())
            ) ++
            $(ZBasic(title, (root.Meta.label + " en français").spn(ExternalStyle(root.Meta.titleFont.|(""))), () => { rootLanguage(root.FrenchLanguage) ; rootMenu() })) ++
            // the player's online games of every game, and their account (names, ratings, Discord, codes), above About (2026-11-22, asked for)
            (HRF.server.any && HRF.offline.not).??($(
                ZBasic("You", "My Online Games".hh, () => dom.document.location.assign("/play/my-games")),
                ZBasic("You", "My Account".hh, () => dom.document.location.assign("/play/account"))
            )) :+
            ZBasic(" ", "About".hh, () => ui.creditsMenu())
        )
    }

    // Root's language is one of its settings (shared by all the Root metas), so the French entry
    // only saves it and every Root game, online or local, is the same game in either language
    def rootLanguage(language : root.LanguageOption) {
        val key = root.Meta.settingsKey + ".settings"
        val saved = Local.get(key, "").split(' ').$.%(s => s != "" && s != root.EnglishLanguage.toString && s != root.FrenchLanguage.toString)
        Local.set(key, (saved :+ language.toString).mkString(" "))
        root.Meta.translation($(language)) @@ { case (language, text, image) => hrf.elem.Translation.set(language, text, image) }
    }

    def rootMenu() {
        ui.action.asker.zask(HRF.rootMetas./(m => ZBasic("Root".hh(xstyles.larger110)(ExternalStyle(root.Meta.titleFont.|(""))), rootLabel(m), () => new HRFMetaUI(ui, m, 0)(resources).withMeta(), ZBasic.choice.but(xstyles.thumargin))) :+
            ZBasic(" ", "Back", () => ui.topMenu()))
    }

    def cycladesMenu() {
        val head = "Cyclades".hh(xstyles.larger110)(ExternalStyle(cyclades.Meta.titleFont.|("")))
        // each edition as a card like the home page's, with its own gods' art
        def emblems(l : $[String]) : Elem = Div(l./(i => Image(i, $(ExternalStyle("home-emblem")), |("")) : Elem).merge, ExternalStyle("home-emblems"))
        def edition(m : MetaGame, art : $[String], name : String, about : String) =
            ZBasic(head, Div(emblems(art) ~ Div(name.spn(xstyles.larger110)(ExternalStyle(m.titleFont.|(""))), ExternalStyle("home-name")) ~ Div(about, ExternalStyle("home-about")), ExternalStyle("home-in")), () => new HRFMetaUI(ui, m, 0)(resources).withMeta(), ZBasic.choice.but(xstyles.thumargin) :+ ExternalStyle("home-card"))
        ui.action.asker.zask($(
            edition(cyclades.Meta, $("home-poseidon", "home-ares", "home-zeus", "home-athena"), "Standard", "The original game: bid for the gods' favor, first to two Metropolises"),
            edition(cycladesle.Meta, $("home-le-zeus", "home-le-hera", "home-le-poseidon", "home-le-ares"), "Legendary Edition", "Heroes, Hera and Creatures, first to three Metropolises; teams and 2 players"),
            ZBasic(" ", "Back", () => ui.topMenu())))
    }

    // Arcs' card opens the base game or the Blighted Reach campaign, as Cyclades' does its editions (2026-12-05, asked for)
    def arcsMenu() {
        val head = "Arcs".hh(xstyles.larger110)(ExternalStyle(arcs.Meta.titleFont.|("")))
        def emblems(l : $[String]) : Elem = Div(l./(i => Image(i, $(ExternalStyle("home-emblem")), |("")) : Elem).merge, ExternalStyle("home-emblems"))
        def edition(m : MetaGame, art : $[String], name : String, about : String) =
            ZBasic(head, Div(emblems(art) ~ Div(name.spn(xstyles.larger110)(ExternalStyle(m.titleFont.|(""))), ExternalStyle("home-name")) ~ Div(about, ExternalStyle("home-about")), ExternalStyle("home-in")), () => new HRFMetaUI(ui, m, 0)(resources).withMeta(), ZBasic.choice.but(xstyles.thumargin) :+ ExternalStyle("home-card"))
        ui.action.asker.zask($(
            edition(arcs.Meta, $("home-arcs-anarchist", "home-arcs-warrior", "home-arcs-agitator", "home-arcs-noble"), "Base Game", "A single game of the Reach: leaders, the Court, ambitions and war"),
            edition(arcs.MetaBR, $("home-arcs-steward", "home-arcs-admiral", "home-arcs-believer", "home-arcs-partisan"), "Campaign", "The Blighted Reach: each player follows a Fate through the Empire's fall"),
            ZBasic(" ", "Back", () => ui.topMenu())))
    }

    // /play/new-game, opened by My Online Games' "Start a New Online Game" (2026-12-08, asked for: a page like the home page):
    // each game a card like the home page's, opening its own new online game; Cyclades and Arcs a choice of edition first, and
    // Root its Advanced Setup, as players start (owner, 2026-11-23)
    def newGameMenu(pick : |[String] = None) {
        val title = "Start a New Online Game".hh(xstyles.larger110)(ExternalStyle("consolas"))
        def emblems(l : $[String]) : Elem = Div(l./(i => Image(i, $(ExternalStyle("home-emblem")), |("")) : Elem).merge, ExternalStyle("home-emblems"))
        def go(m : MetaGame) = () => dom.document.location.assign("/play/" + m.name + "/online/new")
        def card(name : Elem, l : $[String], about : String, onClick : () => Unit) =
            ZBasic(title, Div(emblems(l) ~ Div(name, ExternalStyle("home-name")) ~ Div(about, ExternalStyle("home-about")), ExternalStyle("home-in")), onClick, ZBasic.choice.but(xstyles.thumargin) :+ ExternalStyle("home-card"))
        def named(m : MetaGame, name : String) : Elem = name.spn(xstyles.larger110)(ExternalStyle(m.titleFont.|("")))
        val back = ZBasic(" ", "Back", () => if (pick.any) newGameMenu() else dom.document.location.assign("/play/my-games"))

        pick match {
            case Some("cyclades") =>
                ui.action.asker.zask($(
                    card(named(cyclades.Meta, "Cyclades: Standard"), $("home-poseidon", "home-ares", "home-zeus", "home-athena"), "The original game: bid for the gods' favor, first to two Metropolises", go(cyclades.Meta)),
                    card(named(cycladesle.Meta, "Cyclades: Legendary Edition"), $("home-le-zeus", "home-le-hera", "home-le-poseidon", "home-le-ares"), "Heroes, Hera and Creatures, first to three Metropolises; teams and 2 players", go(cycladesle.Meta)),
                    back))
            case Some("arcs") =>
                ui.action.asker.zask($(
                    card(named(arcs.Meta, "Arcs: Base Game"), $("home-arcs-anarchist", "home-arcs-warrior", "home-arcs-agitator", "home-arcs-noble"), "A single game of the Reach: leaders, the Court, ambitions and war", go(arcs.Meta)),
                    card(named(arcs.MetaBR, "Arcs: Campaign"), $("home-arcs-steward", "home-arcs-admiral", "home-arcs-believer", "home-arcs-partisan"), "The Blighted Reach: each player follows a Fate through the Empire's fall", go(arcs.MetaBR)),
                    back))
            case _ =>
                ui.action.asker.zask(
                    $(ZOption(title, Div("Pick a game to set up a new online game and invite players.", ExternalStyle("home-lead")))) ++
                    HRF.menuMetas.%(_ != cycladesle.Meta).sortBy(_.label.toLowerCase)./(m =>
                        if (m == root.Meta)
                            card(named(m, "Root: Advanced Setup"), $("home-mc", "home-ed", "home-wa", "home-vb"), "Woodland factions fight for the forest", go(root.MetaAdset))
                        else if (m == pincer.Meta)
                            card(ui.metaLabel(m), $("home-musketeer", "home-cavalry", "home-cannon", "home-frigate"), "Colonial powers trade, build and wage a gentleman's war", go(m))
                        else if (m == tactics.Meta)
                            card(ui.metaLabel(m), $("home-us", "home-wehrmacht", "home-british", "home-soviet"), "Squads and armor fight for ground, munitions and fuel", go(m))
                        else if (m == cyclades.Meta)
                            card(ui.metaLabel(m), $("home-poseidon", "home-ares", "home-zeus", "home-athena"), "Greek cities bid for the gods' favor: the original game or the Legendary Edition", () => newGameMenu(|("cyclades")))
                        else if (m == arcs.Meta)
                            card(ui.metaLabel(m), $("home-arcs-anarchist", "home-arcs-warrior", "home-arcs-agitator", "home-arcs-noble"), "Leaders vie for power across the Reach: the base game or the campaign", () => newGameMenu(|("arcs")))
                        else if (m == oath.Meta)
                            card(ui.metaLabel(m), $("home-arcane", "home-discord", "home-hearth", "home-order"), "Exiles scheme, campaign and rewrite the Oath that rules the land", go(m))
                        else
                            card(ui.metaLabel(m), $("home-wolf", "home-stag", "home-bear", "home-raven"), "Viking clans explore, build and conquer", go(m))
                    ) :+ back)
        }
    }

    def rootLabel(m : MetaGame) : Elem = (m match {
        case root.MetaAdset => "Advanced Setup"
        case root.MetaMirror => "Mirror"
        case _ => "Standard"
    }).spn(xstyles.larger110)(ExternalStyle(m.titleFont.|("")))

}
