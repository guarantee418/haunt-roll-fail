package cycladesle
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

import hrf.canvas._

import hrf.web._
import hrf.ui._

import hrf.elem._
import hrf.html._

import cycladesle.elem._

import hrf.ui.again._
import hrf.ui.sprites._


// a god's tile tapped on the gods board: what it does
case class GodInfo(g : God)

object UI extends BaseUI {
    val mmeta = Meta

    def create(uir : ElementAttachmentPoint, arity : Int, options : $[mmeta.O], resources : Resources, title : String, callbacks : hrf.Callbacks) = new UI(uir, arity, resources, callbacks)
}

class UI(val uir : ElementAttachmentPoint, arity : Int, val resources : Resources, callbacks : hrf.Callbacks) extends MapGUI {
    def factionElem(f : Faction) = f.name.styled(f)

    lazy val narrow = dom.window.innerWidth < 700

    val statuses = 1.to(arity)./(i => newPane("status-" + i, Content, styles.status, styles.fstatus, ExternalStyle("hide-scrollbar")))
    val statusGame = newOuterPane("status-game", Content)

    lazy val board = Boards.of(arity)

    // the land and sea areas, found by their outlines
    object regions extends Regions[Area] {
        def center(a : Area) = { val d = board.byArea(a) ; XY(d.x, d.y) }

        def regionAt(p : XY) : |[Area] = board.areaAt(p.x, p.y)

        def random(a : Area) : XY = center(a)
    }

    lazy val units = new OrderedLayer
    lazy val structures = new OrderedLayer
    lazy val highlighted = new OrderedLayer
    lazy val labels = new OrderedLayer

    lazy val width = board.width
    lazy val height = board.height
    val margins = Margins(0, 0, 0, 0)

    lazy val scene = {
        val mp = img(board.image)

        val background = new OrderedLayer
        background.add(Sprite($(ImageRect(new RawImage(mp), Rectangle(0, 0, mp.width, mp.height), 1.0)), $))(0, 0)

        val areas = new HitLayer(regions)

        new Scene($(background, highlighted, structures, areas, units, labels), mp.width, mp.height, margins)
    }

    override def adjustCenterZoomX() {
        zoomBase = zoomBase.clamp(zoomMin, zoomMax)

        val qX = (width + margins.left + margins.right) * (1 - 1 / zoom) / 2
        dX = dX.clamp(-qX + margins.right, qX - margins.left)

        val qY = (height + margins.top + margins.bottom) * (1 - 1 / zoom) / 2
        dY = dY.clamp(-qY + margins.bottom, qY - margins.top)
    }

    var lastActions : $[UserAction] = $
    var lastThen : UserAction => Unit = null

    var highlightArea : |[Area] = None
    var listedAreas = $[Area]()
    var highlightSite : |[Site] = None
    var listedSites = $[Site]()

    def sitesOf(a : UserAction) : $[Site] = a.unwrap match {
        case a : SiteKey => $(a.site)
        case _ => $
    }

    def siteActions(s : Site) = lastActions.%(a => sitesOf(a).has(s))

    def areasOf(a : UserAction) : $[Area] = a.unwrap match {
        case a : AreaKey => $(a.area)
        case _ => $
    }

    override def updateHighlight(a : |[UserAction]) {
        listedAreas = a./~(areasOf)
        listedSites = a./~(sitesOf)
        drawMap()
    }

    def areaActions(x : Area) = lastActions.%(_.unwrap @@ {
        case a : AreaKey => a.area == x
        case _ => false
    })

    def processRightClick(target : $[Any], xy : XY) {
    }

    def processHighlight(target : $[Any], xy : XY) {
        val site = target.of[Site].headOption
        if (site != highlightSite) {
            highlightSite = site
            drawMap()
        }
        highlightArea = target.of[Area].single
        mapSmall.attach.parent.style.cursor = (target.of[Site].exists(s => siteActions(s).any) || target.of[Area].exists(a => areaActions(a).any)).?("pointer").|("default")
    }

    def processTargetClick(target : $[Any], xy : XY) {
        // a site's ring picks that site's choices
        target.of[Site].foreach { s =>
            val l = siteActions(s)
            if (l.any)
                return choose(l)
        }

        target.of[Area].foreach { x =>
            val l = areaActions(x)
            if (l.any)
                return choose(l)
        }
    }

    // one action is taken at once, several are offered over the map
    def choose(l : $[UserAction]) {
        if (l.num == 1)
            onClick(l.only)
        else
            showOverlay(overlayScrollX(l./(a => (a.question(game) ~ " " ~ a.option(game)).div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth).pointer.onClick.param(a)).merge ~
                "Cancel".txt.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth).pointer.onClick.param(Nil)), onClick)
    }

    // a site's ring: gold, brighter and thicker where the mouse is or the choice is listed
    var siteRings = Map[Boolean, CanvasImage]()

    def siteRing(strong : Boolean) = siteRings.getOrElse(strong, {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 96
        canvas.height = 96
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.beginPath()
        g.arc(48, 48, 40, 0, 2 * math.Pi)
        g.fillStyle = strong.?("rgba(255, 205, 50, 0.35)").|("rgba(255, 205, 50, 0.12)")
        g.fill()
        g.lineWidth = strong.?(9).|(6)
        g.strokeStyle = strong.?("#ffcd32").|("rgba(255, 205, 50, 0.95)")
        g.stroke()
        val i = new CanvasImage(canvas)
        siteRings += strong -> i
        i
    })

    // a number on the map: white on a dark disc
    var labelImages = Map[String, CanvasImage]()

    def labelImage(s : String) = labelImages.getOrElse(s, {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 72
        canvas.height = 72
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.font = "bold 46px 'Avenir Next', 'Segoe UI', Roboto, Arial, sans-serif"
        g.textAlign = "center"
        g.textBaseline = "middle"
        g.fillStyle = "#14181f"
        g.beginPath()
        g.arc(36, 36, 32, 0, 2 * math.Pi)
        g.fill()
        g.fillStyle = "#f3eee2"
        g.fillText(s, 36, 39)
        val i = new CanvasImage(canvas)
        labelImages += s -> i
        i
    })

    def scaled(name : String, size : Double, alpha : Double = 1.0) : ImageRect = {
        val i = img(name)
        val k = size / max(i.width, i.height)
        val w = i.width * k
        val h = i.height * k
        ImageRect(new RawImage(i), Rectangle(-w / 2, -h / 2, w, h), alpha)
    }

    def count(n : Int, size : Double) = ImageRect(labelImage(n.toString), Rectangle(size * 0.15, size * 0.05, size * 0.42, size * 0.42), 0.95)

    def makeScene() : |[Scene] = {
        if (img(board.image).complete.not)
            return None

        units.clear()
        structures.clear()
        highlighted.clear()
        labels.clear()

        val d = unit

        // an outline on every choice's area, brighter where the mouse is; the battle's area in red
        val chosen = lastActions./~(areasOf).distinct
        chosen.foreach { a =>
            val strong = highlightArea.has(a) || listedAreas.has(a)
            val (i, x, y) = outline(a, strong.?("strong").|("weak"))
            highlighted.add(Sprite($(ImageRect(i._1, Rectangle(0, 0, i._2, i._3), 1.0)), $))(x, y)
        }

        game.battle.foreach { b =>
            val (i, x, y) = outline(b.area, "battle")
            highlighted.add(Sprite($(ImageRect(i._1, Rectangle(0, 0, i._2, i._3), 1.0)), $))(x, y)
        }

        // the buildings on their sites
        board.lands.foreach { l =>
            val data = board.byArea(l)
            data.sites.zipWithIndex.foreach { case ((sx, sy), n) =>
                game.structures.get(Site(l, n)).foreach {
                    case Basic(b) => structures.add(Sprite($(scaled("building:" + b.id, d * 0.62)), $))(sx, sy)
                    case Metropolis(_) => structures.add(Sprite($(scaled("building:metropolis", d * 0.9)), $))(sx, sy)
                }
            }
        }

        // the sites a choice is about: a gold ring on each, numbered when its land has more than one; tapping it picks that site
        lastActions./~(sitesOf).distinct.foreach { st =>
            val (sx, sy) = board.byArea(st.land).sites(st.n)
            val strong = highlightSite.has(st) || listedSites.has(st)
            val size = d * 0.95
            val ring = ImageRect(siteRing(strong), Rectangle(-size / 2, -size / 2, size, size), 1.0)
            val number = (board.sites(st.land) > 1).$(ImageRect(labelImage(game.siteNumber(st).toString), Rectangle(size * 0.18, -size * 0.58, size * 0.4, size * 0.4), 1.0))
            labels.add(Sprite(ring +: number, $(Rectangle(-size / 2, -size / 2, size, size)), $(st)))(sx, sy)
        }

        // Prosperity tokens, below the area's centre
        game.tokens.foreach { case (a, n) =>
            val c = board.byArea(a)
            val pr = scaled("prosperity", d * 0.42)
            structures.add(Sprite((n > 1).?($(pr, count(n, d * 0.42))).|($(pr)), $))(c.x - d * 0.55, c.y + d * 0.45)
        }

        // land areas: the Troops, mercenaries and Heroes at the centre, or the owner's Control token
        board.lands.foreach { l =>
            val c = board.byArea(l)
            game.owner.get(l).foreach { f =>
                val t = game.troopsAt(l)
                val m = game.mercsAt(l)
                val hs = game.heroesAt(l)
                val shown = (t > 0).??(1) + (m > 0).??(1) + hs.num
                if (shown == 0)
                    units.add(Sprite($(scaled("piece:territory-" + f.id, d * 0.55)), $))(c.x, c.y)
                else {
                    var k = 0
                    def at() = { val x = c.x + (k - (shown - 1) / 2.0) * d * 0.55 ; k += 1 ; x }
                    if (t > 0) {
                        val s = scaled("piece:troop-" + f.id, d * 0.7)
                        units.add(Sprite((t > 1).?($(s, count(t, d * 0.7))).|($(s)), $))(at(), c.y)
                    }
                    if (m > 0) {
                        val s = scaled("piece:mercenary", d * 0.6)
                        val ring = ImageRect(ringImage(f), Rectangle(-d * 0.3, -d * 0.3, d * 0.6, d * 0.6), 1.0)
                        units.add(Sprite((m > 1).?($(ring, s, count(m, d * 0.6))).|($(ring, s)), $))(at(), c.y)
                    }
                    hs.foreach { h =>
                        val ring = ImageRect(ringImage(f), Rectangle(-d * 0.34, -d * 0.34, d * 0.68, d * 0.68), 1.0)
                        units.add(Sprite($(ring, scaled("herofig:" + h.id, d * 0.6)), $))(at(), c.y)
                    }
                }
            }
        }

        // Fleets
        board.seas.foreach { s =>
            val c = board.byArea(s)
            game.fleets.get(s).foreach { st =>
                val t = scaled("piece:fleet-" + st.f.id, d * 0.8)
                units.add(Sprite((st.n > 1).?($(t, count(st.n, d * 0.8))).|($(t)), $))(c.x, c.y)
            }
        }

        // the Creature miniatures, up and right of the centre
        game.figures.foreach { case (cr, a) =>
            val c = board.byArea(a)
            units.add(Sprite($(scaled("figure:" + cr.id, d * 0.7)), $))(c.x + d * 0.6, c.y - d * 0.5)
        }

        |(scene)
    }

    // the size of a Troop on the map
    lazy val unit = board.width / 15.0

    // a coloured disc under a mercenary or Hero, for its owner
    var rings = Map[Faction, CanvasImage]()

    def ringImage(f : Faction) = rings.getOrElse(f, {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 72
        canvas.height = 72
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.fillStyle = factionColor(f)
        g.beginPath()
        g.arc(36, 36, 34, 0, 2 * math.Pi)
        g.fill()
        val i = new CanvasImage(canvas)
        rings += f -> i
        i
    })

    // an area's outline drawn on a canvas the size of its bounds
    var outlines = Map[(Area, String), ((CanvasImage, Double, Double), Double, Double)]()

    def outline(a : Area, kind : String) = outlines.getOrElse((a, kind), {
        val pts = board.byArea(a).points
        val pad = 8.0
        val x0 = pts.map(_._1).min - pad
        val y0 = pts.map(_._2).min - pad
        val w = pts.map(_._1).max - x0 + pad
        val h = pts.map(_._2).max - y0 + pad
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = w.ceil.toInt
        canvas.height = h.ceil.toInt
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.beginPath()
        pts.zipWithIndex.foreach { case ((x, y), i) => if (i == 0) g.moveTo(x - x0, y - y0) else g.lineTo(x - x0, y - y0) }
        g.closePath()
        val (fill, stroke, lw) = kind match {
            case "strong" => ("rgba(255, 205, 50, 0.38)", "#ffcd32", 18.0)
            case "battle" => ("rgba(240, 60, 50, 0.28)", "#f03c32", 16.0)
            case _ => ("rgba(255, 205, 50, 0.16)", "rgba(255, 205, 50, 0.95)", 11.0)
        }
        g.fillStyle = fill
        g.fill()
        g.lineWidth = lw
        g.lineJoin = "round"
        g.strokeStyle = stroke
        g.stroke()
        val r = ((new CanvasImage(canvas), w, h), x0, y0)
        outlines += (a, kind) -> r
        r
    })

    def factionColor(f : Faction) = f match {
        case Red => "#f0473f"
        case Yellow => "#f2cb2a"
        case Blue => "#5a9cff"
        case Black => "#c8c8d0"
        case Green => "#46c25a"
        case Purple => "#a874e8"
    }

    // Gold is kept behind a screen (the rulebook; GentleGerry on Discord, 2026-12-17): a player panel shows a clan's GP only to
    // its own player and teammates (the viewers: the player asked, or, while waiting, this browser's only player; none for spectators),
    // and everyone's once the game is over. Offerings, payments and revenue stay in the log, as they are public at the table.
    var viewers : $[Faction] = $

    def look(l : $[Faction]) {
        if (l != viewers) {
            viewers = l
            if (game.states.nonEmpty)
                0.until(arity).foreach(n => factionStatus(game.setup(n)))
        }
    }

    def goldShown(f : Faction) = game.isOver || viewers.exists(v => v == f || game.mates(v).has(f))

    def factionStatus(f : Faction) {
        val container = statuses(game.setup.indexOf(f))

        val name : Elem = resources.getName(f)./(hrf.Champion.mark(_)).|(f.name.txt)

        val badge = (f == game.current).?("Turn".styled(styles.badge)).|((game.highlightFaction.has(f)).?("Choosing".styled(styles.badge)).|(Empty))

        val title = Div(Span(name).styled(f) ~ badge, styles.name, styles.title) ~
            game.teams.?(Div("Shares GP with ".txt ~ game.mates(f)./(_.elem).comma.merge)(styles.small) ~ Div("Team ".txt ~ game.teamMetros(f).hl ~ ("/" + game.goal + " Metropolises").txt)(styles.small)).|(Empty)

        val p = game.states(f)

        val gold = Div(Span(goldShown(f).?(p.gold.hlb : Elem).|("?".hlb) ~ " GP", styles.stat) ~ Span(Image("card:priestess", styles.piece) ~ " " ~ p.priestesses.hlb, styles.stat) ~ Span(Image("card:philosopher", styles.piece) ~ " " ~ p.philosophers.hlb, styles.stat))

        val pieces = Div(
            Span(Image("piece:fleet-" + f.id, styles.piece) ~ " " ~ game.fleetsOn(f).hlb ~ "/8", styles.stat) ~
            Span(Image("piece:troop-" + f.id, styles.piece) ~ " " ~ game.troopsOn(f).hlb ~ "/8", styles.stat) ~
            Span(Image("piece:mercenary", styles.piece) ~ " " ~ game.lands(f)./(game.mercsAt).sum.hlb, styles.stat)
        )(styles.row)

        val heroes = p.heroes.any.?(Div(p.heroes./(h => Span(OnClick(h, Image("herofig:" + h.id, styles.piece, xlo.pointer)) ~ " " ~ h.elem, styles.stat)).merge)(styles.row)).|(Empty)

        val built = Div(
            Building.all./(b => Span(Image("building:" + b.id, styles.buildingIcon) ~ game.basicCount(f, b).hlb, styles.stat)).merge ~
            Span(Image("building:metropolis", styles.buildingIcon) ~ game.metropolisesOf(f).hlb ~ ("/" + game.goal).txt, styles.stat) ~
            Span(("Lands " ~ game.lands(f).num.hlb), styles.stat)
        )(styles.row)

        val income = Div("Revenue ".txt ~ game.revenue(f).hl ~ " GP" ~ game.eliminated.has(f).?(" — no land left".txt).|(Empty))(styles.small)

        container.replace((title ~ gold ~ pieces ~ heroes ~ built ~ income).div(xstyles.fillHeight), resources, onClick)

        if (f == game.current || game.highlightFaction.has(f))
            container.attach.parent.style.outline = "3px " + (f == game.current).?("solid").|("dashed") + " " + factionColor(f)
        else
            container.attach.parent.style.outline = ""
    }

    // THE GODS BOARD, as on the table (Marzaus on Discord, 2026-12-13: what each god does, their order, the offerings):
    // the gods' tiles numbered top to bottom in this cycle's order, each offering beside its tile, Apollo last with his markers on his
    // spaces, the face-down tiles under them and which way the row turns next cycle; the god acting is framed in gold, the gods done or
    // won by no one dimmed; a tap offers to that god when it is offered, else shows what it does
    def offerFor(g : God) : |[UserAction] = lastActions.find(_.unwrap @@ {
        case a : BidMenuAction => a.g == g
        case _ : ApolloBidAction => g == Apollo
        case _ => false
    })

    def actingGod(g : God) = game.acted.any && game.currentGod == g && game.isOver.not

    def disc(f : Faction, n : |[Int], k : Style*) : Elem =
        Span(n./(_.toString).|("").txt, $(styles.disc, discs.get(f)) ++ k.$)

    def godRow(g : God, i : Int, faceDown : Boolean) : Elem = {
        val bid = game.bids.get(g)
        val players = (g == Apollo).?(game.apollo).|(bid./(_._1).$)
        val now = actingGod(g)
        val done = game.acted.any && now.not && (players.none || players.forall(game.acted.has))
        val offer = faceDown.not.??(offerFor(g))

        val side = Div(
            Div((i + 1).toString.txt, styles.godOrder) ~
            bid./{ case (f, n) => disc(f, |(n)) }.|(Empty)
        , styles.godSide)

        // Apollo's markers on his numbered spaces, the first on the cornucopia
        val spots = (g == Apollo).??(game.apollo.take(5).zipWithIndex./{ case (f, k) => disc(f, None, styles.apolloSpot, styles.apolloSpots(k)) })

        val tile = Div(Image("god:" + g.id + faceDown.??("-down"), faceDown.?(styles.godDownTile).|(styles.godBoardTile)) ~ spots.merge, $(styles.godTileBox) ++
            now.$(styles.godActing) ++ offer.any.$(styles.godOffered) ++ (done || faceDown).$(styles.godDone))

        Div(side ~ OnClick(offer.|(GodInfo(g)), tile.pointer), styles.godRowBox)
    }

    def godsBoard : Elem = {
        val up = game.gods
        val face = up.zipWithIndex./{ case (g, i) => godRow(g, i, false) }
        val apollo = godRow(Apollo, up.num, false)
        val down = game.hidden.zipWithIndex./{ case (g, i) => godRow(g, up.num + 1 + i, true) }
        // the row turns at the start of each cycle: the first tile goes to the back, face down
        val turn = up.headOption./(first => Div(("Next cycle: " ~ first.elem ~ game.hidden.any.?(" goes to the back, face down, and " ~ game.hidden.head.elem ~ " turns face up").|(" goes to the back" : Elem)), styles.small)).|(Empty)
        Div(face.merge ~ apollo ~ game.hidden.any.?(Div("Face down".txt, styles.small)).|(Empty) ~ down.merge ~ turn, styles.godsBoard)
    }

    // what each god does, as the tiles show it
    def godText(g : God) : Elem = {
        val common = Div("Call a Creature from the track (2 to 5 GP; each Temple takes 1 GP off once a cycle), Heroic Moves (1 GP, then 2, 3 ... for that Hero; not with Ares), and sacrifice a Hero recruited before this turn.".txt)
        g match {
            case Zeus => Div("A free Temple and a free Priestess; a second Priestess for 4 GP. Look at the top Creature of the deck once and play it for 1 GP, or put it back.".txt) ~ common
            case Athena => Div("A free University and a free Philosopher; a second Philosopher for 4 GP.".txt) ~ common
            case Poseidon => Div("A free Port and a free Fleet; more Fleets for 1, 2 and 3 GP. Sea Moves, 1 GP each: some or all Fleets of a sea area to the next one, attacking an enemy Fleet there.".txt) ~ common
            case Ares => Div("A free Fortress and a free Troop; more Troops for 2, 3 and 4 GP. Land Moves, 1 GP each: Troops, mercenaries and Heroes to a neighbouring land area, or to another island along a chain of your Fleets.".txt) ~ common
            case Hera => Div("A free building of a type you have none of, and a free mercenary; more mercenaries for 1, 3 and 5 GP, and one Hero from the Hero track for 4 GP.".txt) ~ common
            case Apollo => Div("Free, and any number of players may turn to him. Take 2 GP, and put a Prosperity token on a land area and one on a sea area you control.".txt)
        }
    }

    // the gods board shrinks until the game info pane holds it all, as overlayFit doesn't scale its contents
    def fitGods() {
        val pane = statusGame.attach.parent
        pane.style.setProperty("--cyclades-tile", "100%")
        val tiles = pane.querySelectorAll("[class*='god-tile-box']")
        val inner = pane.querySelector("[class*='gstatus']")
        // measured again once a tile's picture has loaded
        val pictures = pane.querySelectorAll("[class*='god-tile-box'] img")
        0.until(pictures.length)./(i => pictures(i).asInstanceOf[dom.html.Image]).%(_.complete.not).foreach(_.addEventListener("load", (_ : dom.Event) => fitGods()))
        if (tiles.length > 0 && inner != null) {
            val tileH = 0.until(tiles.length)./(i => tiles(i).asInstanceOf[dom.html.Element].offsetHeight).sum
            val width = 0.until(tiles.length)./(i => tiles(i).asInstanceOf[dom.html.Element].offsetWidth).max
            val over = inner.asInstanceOf[dom.html.Element].scrollHeight - pane.clientHeight
            if (over > 0 && tileH > 0) {
                val k = max(0.3, (tileH - over - 4).toDouble / tileH)
                pane.style.setProperty("--cyclades-tile", (width * k).toInt + "px")
            }
        }
    }

    def gameStatus() {
        val track = Div(game.track.zipWithIndex./{ case (c, i) =>
            Span(c./(c => OnClick(c, Image("creature:" + c.id, styles.trackCard, xlo.pointer)) : Elem).|(Span(" — ".txt)) ~ Div(Creature.prices(i).hl ~ " GP")(styles.small), styles.trackSlot)
        }.merge)

        val heroes = Div(game.heroTrack./{ h =>
            Span(h./(h => OnClick(h, Image("hero:" + h.id, styles.trackCard, xlo.pointer)) : Elem).|(Span(" — ".txt)) ~ Div(h./(_.elem).|("—".txt))(styles.small), styles.trackSlot)
        }.merge)

        val dice = game.battle.any.?(Div("Dice ".txt ~ game.lastRoll./(_.hl).comma)).|(Empty)

        statusGame.replace(overlayFit(Div(Div("Cycle " ~ game.cycle.hl) ~ godsBoard ~ Div("Creatures".txt)(styles.small) ~ track ~ Div("Heroes".txt)(styles.small) ~ heroes ~ dice, styles.gstatus)), resources, onClick)

        fitGods()
    }

    def updateStatus() {
        updateMenuBar()

        0.until(arity).foreach { n =>
            factionStatus(game.setup(n))
        }

        gameStatus()

        if (overlayPane.visible)
            overlayPane.vis()
        else
            overlayPane.invis()

        drawMap()
    }

    val layoutZoom = 0.49

    val layouts = $(Layout("base",
        $(
            BasicPane("status", 14, narrow.?(22.0).|(11.5), Priorities(top = 3, right = 2, maxXscale = 1.8, maxYscale = 1.8)),
            BasicPane("status-game", 26, 58, Priorities(maxXscale = 1.2, maxYscale = 1.2)),
            BasicPane("log", 30, 13, Priorities(right = 1)),
            BasicPane("map-small", 60, 60, Priorities(top = 2, left = 1, grow = -1)),
            BasicPane("action-a", 64, 26, Priorities(bottom = 1, right = 3, grow = 1)),
            BasicPane("action-b", 52, 47, Priorities(bottom = 1, right = 3, grow = 1, maxXscale = 1.2))
        )./(p => p.copy(kX = p.kX * layoutZoom, kY = p.kY * layoutZoom))
    ))./~(l =>
        l.copy(name = l.name + "-fulldim", panes = l.panes./{
            case p : BasicPane if p.name == "map-small" => FullDimPane(p.name, p.kX, p.kY, p.pr)
            case p => p
        }, boost = 1.2) ::
        l.copy(name = l.name + "-normal")
    )./~(l =>
        l.copy(name = l.name + "-horizontal", boost = l.boost * 1.02, panes = l.panes./{
            case p : BasicPane if p.name == "status" => p.copy(name = "status-horizontal", kX = p.kX * arity)
            case p => p
        }) ::
        l.copy(name = l.name + "-vertical", panes = l.panes./{
            case p : BasicPane if p.name == "status" => p.copy(name = "status-vertical", kY = p.kY * arity)
            case p => p
        })
    )./~(l =>
        l.copy(name = l.name + "-actionA", panes = l.panes./~{
            case p : BasicPane if p.name == "action-a" => |(p.copy(name = "action"))
            case p : BasicPane if p.name == "action-b" => None
            case p => |(p)
        }) ::
        l.copy(name = l.name + "-actionB", panes = l.panes./~{
            case p : BasicPane if p.name == "action-a" => None
            case p : BasicPane if p.name == "action-b" => |(p.copy(name = "action"))
            case p => |(p)
        }) ::
        Nil
    )

    val layouter = Layouter(layouts, _./~{
        case f if f.name == "action" => $(f, f.copy(name = "undo"), f.copy(name = "settings"))
        case f if f.name == "map-small" => $(f, f.copy(name = "map-small-overlay"))
        case f if f.name == "status-horizontal" => 1.to(arity)./(n => f.copy(name = "status-" + n, x = f.x + ((n - 1) * f.width  /~/ arity), width  = (n * f.width  /~/ arity) - ((n - 1) * f.width  /~/ arity)))
        case f if f.name == "status-vertical"   => 1.to(arity)./(n => f.copy(name = "status-" + n, y = f.y + ((n - 1) * f.height /~/ arity), height = (n * f.height /~/ arity) - ((n - 1) * f.height /~/ arity)))
        case f => $(f)
    })

    val settingsKey = Meta.settingsKey

    val layoutKey = "v" + 2 + "." + "arity-" + arity + narrow.??(".narrow")

    def overlayScrollX(e : Elem) = overlayScroll(e)(styles.seeThroughInner).onClick
    def overlayFitX(e : Elem) = overlayFit(e)(styles.seeThroughInner).onClick

    def showOverlay(e : Elem, onClick : Any => Unit) {
        overlayPane.vis()
        overlayPane.replace(e, resources, onClick, _ => {}, _ => {})
    }

    def clearOverlay() {
        overlayPane.invis()
        overlayPane.clear()
    }

    override def onClick(a : Any) = a @@ {
        case ("menu-bar", "notifications") => onClick(("notifications", menuSelf))
        case ("menu-bar", "interface") => callbacks.editSettings { updateStatus() }
        case ("menu-bar", "notes") => callbacks.notes()
        case ("menu-bar", "bug") => callbacks.reportBug()
        case ("menu-bar", "title") => callbacks.returnToTitle()
        case ("menu-bar", "my-games") => callbacks.myGames()
        case ("menu-bar", "resign") => callbacks.resign(currentGame)

        case ("notifications", Some(f : Faction)) =>
            shown = $
            showNotifications($(f))

        case ("notifications", None) =>
            shown = $
            showNotifications(game.factions)

        case "creatures" =>
            showOverlay(overlayScrollX(Div("Creatures".hlb) ~
                Creature.all./{ c =>
                    Div(OnClick(c, Image("creature:" + c.id, styles.trackCard, xlo.pointer)) ~ " " ~ c.elem ~ " " ~ game.figures.get(c)./(x => "on " ~ x.elem).|(Empty) ~ Break ~ c.text.spn(styles.small))
                }.merge), onClick)

        case "heroes" =>
            showOverlay(overlayScrollX(Div("Heroes".hlb) ~
                Hero.all./{ h =>
                    Div(OnClick(h, Image("hero:" + h.id, styles.trackCard, xlo.pointer)) ~ " " ~ h.elem ~ " " ~ game.heroAt.get(h)./(x => "on " ~ x.elem).|(Empty) ~ Break ~
                        ("Military: " + h.military).spn(styles.small) ~ Break ~ ("Sacrifice: " + h.sacrifice).spn(styles.small))
                }.merge), onClick)

        case "gods" =>
            showOverlay(overlayScrollX(Div("The Gods".hlb) ~ (God.tiles :+ Apollo)./(g => Div(Image("god:" + g.id, styles.godTile)) ~ Div(godText(g), styles.godText)).merge), onClick)

        case GodInfo(g) =>
            showOverlay(overlayScrollX(Div(g.elem.hlb) ~ Div(Image("god:" + g.id, styles.godTile)) ~ Div(godText(g), styles.godText)), onClick)

        case TutorialLessonView(n) =>
            showOverlay(overlayScrollX(tutorialLesson(n)).onClick, onClick)

        case h : Hero =>
            showOverlay(overlayFitX(Image("hero:" + h.id, styles.artwork) ~ Div(h.elem ~ Break ~ ("Military: " + h.military).txt ~ Break ~ ("Sacrifice: " + h.sacrifice).txt)), onClick)

        case c : Creature =>
            showOverlay(overlayFitX(Image("creature:" + c.id, styles.artwork) ~ Div(c.elem ~ Break ~ c.text)), onClick)

        case action : UserAction if lastThen != null =>
            clearOverlay()

            val then = lastThen
            lastThen = null
            lastActions = $

            asker.clear()

            then(action)

        case Nil =>
            clearOverlay()

        case x =>
            clearOverlay()
    }

    // The Tutorial's practice game: a lesson tapped open, with the previous and next ones a tap away (a tap elsewhere closes it)
    def tutorialLesson(n : Int) : Elem = {
        val (t, body) = Tutorial.lessons(n)
        val last = Tutorial.lessons.num - 1
        val nav = (n > 0).?(("◂ " ~ Tutorial.lessons(n - 1)._1).spn(xstyles.outlined).pointer.onClick.param(TutorialLessonView(n - 1))).|(Empty) ~ " ".pre ~
            (n < last).?((Tutorial.lessons(n + 1)._1 ~ " ▸").spn(xstyles.outlined).pointer.onClick.param(TutorialLessonView(n + 1))).|(Empty)
        (("Lesson " + (n + 1) + " of " + (last + 1)).txt.div ~ t.hlb.div ~ body./(e => Div(e)).merge ~ nav.div(styles.menuText)).div(xlo.flexvcenter)
    }

    // The Tutorial's practice game: its tips, hidden by "Hide tips" (each browser remembers it)
    def tutorial = game.options.has(TutorialOption)

    val tutorialTipsKey = "cycladesle.tutorial-tips-hidden"

    def tutorialTipsHidden : Boolean = try { hrf.web.Local.get(tutorialTipsKey, "") == "yes" } catch { case _ : Throwable => false }

    def hideTutorialTips(hide : Boolean) {
        try { hrf.web.Local.set(tutorialTipsKey, hide.?("yes").|("")) } catch { case _ : Throwable => }
        if (lastThen != null) ask(lastSelf, lastActions, lastThen)
    }

    // The tip for the choices offered (Tutorial.tip), or what the bots are doing
    override def preinfo(self : |[Faction], aa : $[UserAction]) : $[ZOption] =
        if (tutorial.not || tutorialTipsHidden || currentGame.isOver)
            $
        else {
            val tip = (self match {
                case Some(f) if f == Tutorial.side => Tutorial.tip(currentGame, f, aa)
                case _ => None
            }) || aa.none.?(Tutorial.waiting(currentGame))
            tip./(t => ZOption("Tutorial tip".hl, Div(Div(t, $(styles.tutorialTip)) ~ Div(Parameter("hide", OnClick("Hide tips".spn(xstyles.outlined)(xstyles.smaller85)(xlo.pointer))), $(styles.menuText)), ZBasic.info), {
                case "hide" => hideTutorialTips(true)
                case _ =>
            }, clear = false)).$
        }

    override def info(self : |[Faction], aa : $[UserAction]) = {
        tutorial.$(ZBasic(Break ~ Break, "Tutorial Lessons".hh, () => { onClick(TutorialLessonView(0)) }).copy(clear = false)) ++
        (tutorial && tutorialTipsHidden && currentGame.isOver.not).$(ZBasic(Break, "Show tutorial tips".hh, () => { hideTutorialTips(false) }).copy(clear = false)) ++
        $(ZBasic(Break ~ Break, "The Gods".hh, () => { onClick("gods") }).copy(clear = false)) ++
            $(ZBasic(Break ~ Break, "Creatures".hh, () => { onClick("creatures") }).copy(clear = false)) ++
            $(ZBasic(Break ~ Break, "Heroes".hh, () => { onClick("heroes") }).copy(clear = false)) ++
            (currentGame.isOver && hrf.HRF.flag("replay").not).$(
                ZBasic(Break ~ Break ~ Break, "Save Replay As File".hh, () => {
                    showOverlay(overlayScrollX("Saving Replay...".hl.div).onClick, null)

                    callbacks.saveReplay {
                        overlayPane.invis()
                        overlayPane.clear()
                    }
                }).copy(clear = false)
            ) ++
            // The standard buttons are in the bar across the bottom of the window (updateMenuBar)
            { menuSelf = self ; updateMenuBar() ; $[ZOption]() }
    }

    // The standard buttons (Notifications, Interface, Report a Bug, Main Menu, My Online Games, Resign) in a bar across the
    // bottom of the window, left to right, the game's own buttons staying in the action pane (GUI.menuBarPane in grey.scala;
    // asked for on Discord, 2026-12-15). Narrow screens get shorter labels
    val menuBar = newOuterPane("menu-bar", Content)

    override def menuBarPane = |(menuBar)

    var menuSelf : |[Faction] = None

    def updateMenuBar() {
        val short = dom.window.innerWidth < 700
        val items = $(
            (menuSelf.any || game.isOver).?(("Notifications", "Alerts", "notifications")),
            |(("Interface", "Interface", "interface")),
            callbacks.canNotes.?(("Notes", "Notes", "notes")),
            callbacks.canReportBug.?(("Report a Bug", "Report Bug", "bug")),
            callbacks.canReturnToTitle.?(("Main Menu", "Main Menu", "title")),
            callbacks.canMyGames.?(("My Online Games", "My Games", "my-games")),
            // last: ends an online game for everyone, the player losing (Callbacks.resign; 2026-12-11)
            callbacks.canResign.?(("Resign", "Resign", "resign"))
        ).flatten

        menuBar.replace(Div(items./{ case (long, brief, key) => short.?(brief).|(long).spn.div(xstyles.menuBarButton).pointer.onClick.param(("menu-bar", key)) }.merge, xstyles.menuBar), resources, onClick)
    }

    var shown : $[Notification] = $
    var primed = false

    override def showNotifications(self : $[F]) : Unit = {
        if (primed.not) {
            primed = true
            shown = game.notifications
        }

        val newer = game.notifications
        val older = shown

        shown = game.notifications

        val display = newer.diff(older).%(_.factions.intersect(self).any)./~(n => convertActions(self.single, n.infos)).some./~(_ :+ ZOption(Empty, Break))

        if (display.none)
            return

        overlayPane.vis()

        overlayPane.attach.clear()

        val ol = overlayPane.attach.appendContainer(overlayScrollX(Content), resources, onClick)

        val asker = new NewAsker(ol, s => img(s))

        asker.zask(display)(resources)
    }

    override def wait(self : $[F], factions : $[F], message : Elem) {
        look(self.single.$)

        lastActions = $
        lastThen = null

        showNotifications(self)

        super.wait(self, factions, message)
    }

    // a long list of places is folded, as they are all ringed on the map, until it is asked for
    val foldFrom = 9
    var unfolded = false
    var folded = false
    var unfold : () => Unit = () => {}

    override def convertActions(faction : |[F], actions : $[UserAction], then : UserAction => Unit = null) : $[ZOption] = {
        val l = actions.%(a => a.unwrap.is[AreaKey] && a.is[Unavailable].not && a.is[Hidden].not)

        val fold = then != null && unfolded.not && l./(_.unwrap.as[AreaKey].get.area).distinct.num >= foldFrom

        if (then != null && fold != folded) {
            folded = fold
            drawMap()
        }

        if (fold.not)
            super.convertActions(faction, actions, then)
        else
            ZOption(Div(l.head.question(currentGame))(xlo.fullwidth), Div("Tap an outlined area on the map", xstyles.info, xstyles.xx, xstyles.thu, xlo.fullwidth)) ::
            ZOption(Div(l.head.question(currentGame))(xlo.fullwidth), OnClick(Div("Show the " ~ l.num.hl ~ " choices as a list", $(xstyles.choice, xstyles.xx, xstyles.thu, xlo.pointer, xlo.fullwidth) ++ faction./(f => elem.borders.get(f)).$)), _ => {
                unfolded = true
                unfold()
            }, false) ::
            super.convertActions(faction, actions.diff(l), then)
    }

    override def ask(faction : |[F], actions : $[UserAction], then : UserAction => Unit) {
        lastActions = actions
        lastThen = then
        listedAreas = $
        highlightArea = None
        listedSites = $
        highlightSite = None
        unfolded = false
        unfold = () => ask2(faction, actions, then)

        look(faction.$)

        showNotifications(faction.$)

        updateStatus()

        ask2(faction, actions, then)
    }

    def ask2(faction : |[F], actions : $[UserAction], then : UserAction => Unit) {
        super.ask(faction, actions, a => {
            clearOverlay()
            lastActions = $
            listedAreas = $
            listedSites = $
            then(a)
        })
    }

    override def styleAction(faction : |[Faction], actions : $[UserAction], a : UserAction, unavailable : Boolean, view : |[Any]) = {
        val card = view.exists(v => v.is[Creature] || v.is[Hero]) && a.is[Info]

        (unavailable && card).$(xstyles.unavailableCard) ++
        (unavailable && card.not).$(xstyles.unavailableText) ++
        (card.not).??(a @@ {
            case _ : Info => $(xstyles.info, xstyles.xx, xstyles.thu)
            case _ => $(xstyles.choice, xstyles.xx, xstyles.thu)
        }) ++
        (a @@ {
            case _ : Choice | _ : Cancel | _ : OnClickInfo => $(xlo.pointer)
            case _ => $()
        }) ++
        card.?(styles.inline).$ ++
        card.not.$(xlo.fullwidth) ++
        faction./(f => elem.borders.get(f)).$
    }
}
