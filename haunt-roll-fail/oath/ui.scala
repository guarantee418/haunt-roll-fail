package oath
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

import hrf.elem._
import hrf.html._
import hrf.web._
import hrf.ui._
import hrf.ui.again._

import oath.elem._

// A panel for each lineage (its advisers and relics as small cards), the world (the three regions, each a row of its sites'
// cards with the denizens under them and the pieces on them: the ruler's warbands or the bandits, the pawns, relics, favor and
// secrets), the banners, banks and tracks, the log and the choices. Tapping a card anywhere shows it large with its text.
object UI extends BaseUI {
    val mmeta = Meta

    def create(uir : ElementAttachmentPoint, arity : Int, options : $[mmeta.O], resources : Resources, title : String, callbacks : hrf.Callbacks) = new UI(uir, arity, resources, callbacks)
}

class UI(val uir : ElementAttachmentPoint, arity : Int, val resources : Resources, callbacks : hrf.Callbacks) extends GUI {
    val statuses = 1.to(arity)./(i => newPane("status-" + i, Content, styles.status, xlo.flexhtop))
    val worldPane = newPane("world", Content, styles.world)
    val overlayPane = newOuterPane("overlay", Content)
    var overlayShown = false

    def factionElem(f : Faction) = f.name.styled(f)

    def count(n : Int, what : String) = n.hl ~ " " ~ what

    def cardLink(c : Card) : Elem = c.elem.onClick.param(c)

    // a card's picture, or its name in a box for the cards without art
    def cardPic(c : Card, style : Style) : Elem =
        if (Cards.hasArt(c.id))
            OnClick(c, Image("card:" + c.id.toLowerCase, style, c.info.name))
        else
            OnClick(c, Div(c.elem, $(styles.textcard, style)))

    def facedown(style : Style) : Elem = Div("?".txt, $(styles.facedown, style))

    // a piece: a colored badge with a count (warbands) or a letter (pawns)
    def badge(color : Style, text : String, round : Boolean, hint : String) : Elem =
        Hint(hint, Span(text.txt, $(round.?(styles.pawn).|(styles.warband), color)))

    def tokens(c : Card) : Elem = {
        val f = game.favorOn.getOrElse(c, 0)
        val s = game.secretsOn.getOrElse(c, 0)
        ((f > 0).?(" " ~ f.hl ~ " favor").|(Empty) ~ (s > 0).?(" " ~ s.hl ~ " secret" ~ (s > 1).??("s")).|(Empty)).spn(styles.small)
    }

    def factionStatus(f : Faction, container : Container) {
        if (game.states.contains(f).not)
            return

        val p = game.states(f)

        val user = resources.getName(f).|(f.name)
        val name = f.name.styled(f).spn(styles.name) ~ (user != f.name).?(" " ~ hrf.Champion.mark(user).spn(styles.username))

        val title = game.oathkeeper.has(f).?(Break ~ (game.usurper.?("Usurper").|("Oathkeeper")).styled(styles.title))
        val banners = game.heldBanners(f)./(b => Break ~ b.elem ~ " (" ~ game.bannerValue(b).hl ~ ")")

        val stats =
            "Exile".spn(styles.dim) ~ " at " ~ Option(p.pawn)./(_.elem).|("-".txt) ~ Break ~
            "Supply " ~ p.supply.hl ~ " | " ~ count(p.favor, "favor") ~ " | " ~ count(p.secrets, "secret" + (p.secrets != 1).??("s")) ~ (p.secretsDown > 0).?(" (+" ~ p.secretsDown.hl ~ " down)") ~ Break ~
            "Warbands: " ~ p.board.hl ~ " on board, " ~ game.onMap(f).hl ~ " on the map, " ~ game.warbandBank(f).hl ~ " in the bank" ~ Break ~
            "Sites: " ~ game.ruled(f).num.hl

        val advisers = p.advisers./(c => Div(p.faceup.contains(c).?(cardPic(c, styles.small_card)).|(facedown(styles.small_card)) ~ tokens(c), styles.cardslot))
        val relics = p.relics./(r => Div(p.relicsUp.contains(r).?(cardPic(r, styles.small_card)).|(facedown(styles.small_card)), styles.cardslot))
        val vision = p.vision./(v => Div(cardPic(v, styles.small_card), styles.cardslot)).$
        val cards = (advisers ++ relics ++ vision).any.?(Div((advisers ++ relics ++ vision).merge, styles.cardrow))

        container.replace(Div(name ~ title ~ banners.merge ~ Break ~ stats ~ cards, styles.panel), resources, onClick)

        if (f == game.current)
            container.attach.parent.style.outline = "3px solid " + colors(f)
        else
        if (game.highlightFaction.has(f))
            container.attach.parent.style.outline = "2px dashed " + colors(f)
        else
            container.attach.parent.style.outline = ""
    }

    def siteElem(s : Card) : Elem = {
        val d = game.siteData(s)
        val powers = $(d.island.?("Island"), (d.coast && d.island.not).?("Coast"), d.river.?("River"), d.mountain.?("Mountain"), d.pass.?("Pass"), s.info.homeland./(h => h.name + " Homeland")).flatten
        val extra = $(
            (d.recover > 0).?("Recover " + d.recover),
            d.forge./{ case (a, b) => "Forge " + (a > 0).??(a + " favor") + (a > 0 && b > 0).??(", ") + (b > 0).??(b + " secrets") },
        ).flatten

        val troops = game.troops.get(s) match {
            case Some(Troop(Some(f), n)) if n > 0 => badge(pieces.get(f), n.toString, false, n + " " + f.name + " warband" + (n > 1).??("s") + ", ruling")
            case Some(Troop(None, n)) if n > 0 => badge(styles.bandit, n.toString, false, n + " bandit" + (n > 1).??("s"))
            case _ => Empty
        }

        val pawns = game.pawnsAt(s)./(f => badge(pieces.get(f), f.name.take(1), true, f.name + "'s pawn"))
        val relics = game.relicsAt.getOrElse(s, $[Card]()).num
        val fv = game.favorOn.getOrElse(s, 0)
        val sc = game.secretsOn.getOrElse(s, 0)

        val onSite =
            troops ~ pawns.merge ~
            (relics > 0).?(Hint(relics + " relic" + (relics > 1).??("s"), Span(("R" + relics).txt, styles.relic))) ~
            (fv > 0).?(Hint(fv + " favor", Span(fv.toString.txt, styles.favor))) ~
            (sc > 0).?(Hint(sc + " secret" + (sc > 1).??("s"), Span(sc.toString.txt, styles.secret)))

        val denizens = game.denizensAt(s)./(c => Div(cardPic(c, styles.denizen) ~ tokens(c), styles.cardslot))
        val free = (game.capacity(s) - game.denizensAt(s).num).times(Div(Empty, $(styles.denizen, styles.emptyslot)))

        Div(
            Div(cardPic(s, styles.siteimg) ~ Div(onSite, styles.pieces), styles.sitepic) ~
            Div(s.elem.spn(styles.site) ~ " " ~ (powers ++ extra).mkString(", ").spn(styles.small), styles.sitecaption) ~
            Div((denizens ++ free).merge, styles.cardrow)
        , styles.siteBox)
    }

    def worldStatus() {
        if (game.slots.none) {
            worldPane.replace("Setting up the world...".txt, resources, onClick)
            return
        }

        val head =
            "Round " ~ game.round.hlb ~ " of " ~ FirstGame.rounds.hl ~ game.limiter.?(" (Usurper Limiter on)".txt) ~ " | Visions drawn " ~ game.visionsDrawn.hl ~
            " | World deck " ~ game.worldDeck.num.hl ~ " (Search " ~ game.searchCost.hl ~ " Supply)" ~ Break ~
            "Oathkeeper of Supremacy: " ~ game.oathkeeper./(f => f.elem ~ game.usurper.?(" (Usurper)".txt)).|("in the bank".txt) ~ Break ~
            Banner.all./(b => b.elem ~ " " ~ game.bannerValue.getOrElse(b, 0).hl ~ ": " ~ game.holder.get(b)./(_.elem).|("in the bank".txt)).join(" | ") ~ Break ~
            "Favor banks: " ~ Suit.all./(s => s.elem ~ " " ~ game.banks.getOrElse(s, 0).hl).join(", ")

        val regions = Region.all./{ r =>
            Div(r.elem ~ " (discard pile " ~ game.discards.getOrElse(r, $[Card]()).num.hl ~ ")", styles.regionHead) ~
            Div(r.slots./(i => siteElem(game.slots(i))).merge, styles.regionRow)
        }

        worldPane.replace(head ~ regions.merge, resources, onClick)
    }

    def updateStatus() {
        if (overlayShown)
            overlayPane.vis()
        else
            overlayPane.invis()

        0.until(arity).foreach { n =>
            factionStatus(game.setup(n), statuses(n))
        }
        worldStatus()
    }

    def cardOverlay(c : Card) : Elem = {
        val i = c.info
        val kind = i.kind match {
            case DenizenKind => "Denizen"
            case SiteKind => "Site"
            case RelicKind => "Relic"
            case EdificeKind => "Edifice"
            case LegacyKind => "Legacy"
            case VisionKind => "Vision"
            case BannerKind => "Banner"
            case GoalKind => "Oathkeeper goal"
        }
        Div(
            Cards.hasArt(c.id).?(Div(Image("card:" + c.id.toLowerCase, (i.kind == SiteKind).?(styles.bigsite).|(styles.bigcard), i.name), xlo.flexhcenter)) ~
            c.elem.spn(xstyles.larger125) ~ Break ~
            (kind + i.suit./(" (" + _.name + ")").|("") + i.battlePlan.??(", battle plan") + i.action./(", modifies " + _).|("")).spn(styles.dim) ~ Break ~ Break ~
            i.text.split("\n").$./(_.txt).join(Break)
        , styles.cardtext, xstyles.width60ex)
    }

    def onClick : Any => Unit = {
        case c : Card =>
            showOverlay(overlayScroll(cardOverlay(c))(xstyles.seeThrough).onClick, onClick)

        case Nil =>
            overlayShown = false
            overlayPane.invis()
            overlayPane.clear()

        case _ =>
            overlayShown = false
            overlayPane.invis()
            overlayPane.clear()
    }

    def showOverlay(e : Elem, onClick : Any => Unit) {
        overlayShown = true
        overlayPane.vis()
        overlayPane.replace(e, resources, onClick, _ => {}, _ => {})
    }

    val zoom = 0.72

    val layouts = $(Layout("base",
        $(
            BasicPane("status", 22, 14, Priorities(top = 1, left = 1, grow = 2)),
            BasicPane("world", 62, 46, Priorities(grow = 4)),
            BasicPane("log", 24, 14, Priorities(grow = 2, maxYscale = 4)),
            BasicPane("action", 26, 30, Priorities(bottom = 1, right = 1, grow = 3, maxXscale = 3, maxYscale = 3))
        )
        ./(p => p.copy(kX = p.kX * zoom, kY = p.kY * zoom))
    ))./~(l =>
        l.copy(name = l.name + "-horizontal", panes = l.panes./{
            case p : BasicPane if p.name == "status" => p.copy(name = "status-horizontal", kX = p.kX * arity)
            case p => p
        }) ::
        l.copy(name = l.name + "-vertical", panes = l.panes./{
            case p : BasicPane if p.name == "status" => p.copy(name = "status-vertical", kY = p.kY * arity)
            case p => p
        }) ::
        Nil
    )

    val layouter = Layouter(layouts,
    _./~{
        case f if f.name == "action" => $(f, f.copy(name = "undo"), f.copy(name = "settings"))
        case f if f.name == "status-horizontal" => 1.to(arity)./(n => f.copy(name = "status-" + n, x = f.x + ((n - 1) * f.width  /~/ arity), width  = (n * f.width  /~/ arity) - ((n - 1) * f.width  /~/ arity)))
        case f if f.name == "status-vertical"   => 1.to(arity)./(n => f.copy(name = "status-" + n, y = f.y + ((n - 1) * f.height /~/ arity), height = (n * f.height /~/ arity) - ((n - 1) * f.height /~/ arity)))
        case f => $(f)
    },
    ff => ff :+ {
        val ss = ff
        Fit("overlay", ss./(_.x).min, ss./(_.y).min, ss./(_.right).max - ss./(_.x).min, ss./(_.bottom).max - ss./(_.y).min)
    })

    val settingsKey = Meta.settingsKey

    val layoutKey = "v" + 1 + "." + "arity-" + arity

    override def info(self : |[Faction], aa : $[UserAction]) = {
        (currentGame.isOver && hrf.HRF.flag("replay").not).$(
            ZBasic(Break ~ Break ~ Break, "Save Replay".hh, () => {
                callbacks.saveReplay {}
            }).copy(clear = false)
        ) ++
        (currentGame.isOver && callbacks.canPlayAgain).$(
            ZBasic(Break ~ Break ~ Break, "Play Again".hh, () => {
                callbacks.playAgain()
            }).copy(clear = false)
        ) ++
        $(ZBasic(Break ~ Break, "Interface".spn, () => { callbacks.editSettings { updateStatus() } }, ZBasic.infoch).copy(clear = false)) ++
        $(ZBasic(Break ~ Break, "Notes".spn, () => { callbacks.notes() }, ZBasic.infoch).copy(clear = false)).%(_ => callbacks.canNotes) ++
        $(ZBasic(Break ~ Break, "Report a Bug".spn, () => { callbacks.reportBug() }, ZBasic.infoch).copy(clear = false)).%(_ => callbacks.canReportBug) ++
        $(ZBasic(Break ~ Break, "Main Menu".spn, () => { callbacks.returnToTitle() }, ZBasic.infoch).copy(clear = false)).%(_ => callbacks.canReturnToTitle) ++
        $(ZBasic(Break ~ Break, "My Online Games".spn, () => { callbacks.myGames() }, ZBasic.infoch).copy(clear = false)).%(_ => callbacks.canMyGames) ++
        // "Resign", last: ends an online game for everyone, the player losing (Callbacks.resign; 2026-12-11)
        $(ZBasic(Break ~ Break, "Resign".spn, () => { callbacks.resign(currentGame) }, ZBasic.infoch).copy(clear = false)).%(_ => callbacks.canResign)
    }

    override def styleAction(faction : |[Faction], actions : $[UserAction], a : UserAction, unavailable : Boolean, view : |[Any]) = {
        a @@ {
            case _ if unavailable => $(xstyles.unavailableText)
            case _ => Nil
        } ++
        a @@ {
            case _ : Info => $(xstyles.info, xstyles.xx, xstyles.thu)
            case _ => $(xstyles.choice, xstyles.xx, xstyles.thu, xstyles.thumargin)
        } ++
        a @@ {
            case _ : Extra[_] => Nil
            case _ : Choice => $(xlo.pointer)
            case _ : Cancel => $(xlo.pointer)
            case _ : ViewCardKey => $(xlo.pointer)
            case _ => Nil
        } ++
        $(xlo.fullwidth) ++
        faction @@ {
            case Some(f) => $(elem.borders.get(f))
            case _ => Nil
        }
    }
}
