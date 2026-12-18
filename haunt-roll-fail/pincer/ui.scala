package pincer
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

import pincer.elem._

import hrf.ui.again._
import hrf.ui.sprites._


object UI extends BaseUI {
    val mmeta = Meta

    def create(uir : ElementAttachmentPoint, arity : Int, options : $[mmeta.O], resources : Resources, title : String, callbacks : hrf.Callbacks) = new UI(uir, arity, options, resources, callbacks)
}

class UI(val uir : ElementAttachmentPoint, arity : Int, options : $[Meta.O], val resources : Resources, callbacks : hrf.Callbacks) extends MapGUI {
    // A Ranked game's undo stops at another person's move (2026-12-10; undoOwnMovesOnly in grey.scala)
    override def undoOwnMovesOnly = currentGame.options.has(RankedGame)
    // a card drawn from a face-down deck (Garrett, 2026-12-10)
    override def drewHidden(before : Game, now : Game) = now.hiddenDraws > before.hiddenDraws

    def factionElem(f : Faction) = f.name.styled(f)

    // on a phone the player panels are taller, for text of a readable size (index.html)
    lazy val narrow = dom.window.innerWidth < 700

    val statuses = 1.to(arity)./(i => newPane("status-" + i, Content, styles.status, styles.fstatus))
    val statusGame = newOuterPane("status-game", Content)

    // The Embassy module's court, like Arcs' and Northgard's: a strip of the row's cards with the Ambassadors on each, then each
    // player's secured Charters (2026-12-05, asked for); only in games with the Court
    val courtOn = options.has(CourtOption)
    lazy val courtPane = newPane("court", Content, styles.strip)
    if (courtOn)
        courtPane

    // the hexes of the board, found by their centers
    object regions extends Regions[Hex] {
        def center(h : Hex) = XY(Board.x(h), Board.y(h))

        def regionAt(p : XY) : |[Hex] = {
            val h = Board.hexes.minBy(h => (Board.x(h) - p.x) * (Board.x(h) - p.x) + (Board.y(h) - p.y) * (Board.y(h) - p.y))
            val d = math.sqrt((Board.x(h) - p.x) * (Board.x(h) - p.x) + (Board.y(h) - p.y) * (Board.y(h) - p.y))
            (d < 64 && p.x > 30 && p.y > 30 && p.x < Board.width - 30 && p.y < Board.height - 30).?(h)
        }

        def random(h : Hex) : XY = {
            val a = math.random() * 2 * math.Pi
            val r = math.sqrt(math.random()) * 34
            XY(Board.x(h) + r * math.cos(a), Board.y(h) + 8 + r * math.sin(a))
        }
    }

    lazy val units = new OrderedLayer
    lazy val networks = new OrderedLayer
    lazy val structures = new OrderedLayer
    lazy val highlighted = new OrderedLayer
    lazy val labels = new OrderedLayer

    val width = Board.width
    val height = Board.height
    val margins = Margins(0, 0, 0, 0)

    lazy val scene = {
        val mp = img("map")

        val background = new OrderedLayer
        background.add(Sprite($(ImageRect(new RawImage(mp), Rectangle(0, 0, mp.width, mp.height), 1.0)), $))(0, 0)

        val areas = new HitLayer(regions)

        new Scene($(background, networks, highlighted, structures, areas, units, labels), mp.width, mp.height, margins)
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

    var highlightHex : |[Hex] = None

    // the hexes of the choice the mouse is over in the list, and of the code it is over in the log
    var listedHexes = $[Hex]()
    var loggedHex : |[Hex] = None

    // the hexes a choice names
    def hexesOf(a : UserAction) : $[Hex] = a.unwrap match {
        case a : BuildRoadAction => $(a.a, a.b)
        case a : BuildBridgeAction => $(a.a, a.w, a.b)
        case a : HexKey => $(a.hex)
        case a : FigureKey => game.pos.get(a.figure).$
        case _ => $
    }

    // the codes of the hexes (D4) aren't on the board: they show on the hex the mouse is over, on those the listed choices name,
    // and on one whose code the mouse is over (or a tap is on) in the log
    var labelImages = Map[String, CanvasImage]()

    def labelImage(s : String) = labelImages.getOrElse(s, {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 128
        canvas.height = 72
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.font = "bold 46px 'Avenir Next', 'Segoe UI', Roboto, Arial, sans-serif"
        g.textAlign = "center"
        g.textBaseline = "middle"
        g.fillStyle = "#14181f"
        val w = g.measureText(s).width + 32
        g.fillRect(64 - w / 2, 6, w, 60)
        g.fillStyle = "#f3eee2"
        g.fillText(s, 64, 38)
        val i = new CanvasImage(canvas)
        labelImages += s -> i
        i
    })

    // a hex filled with a color, and a band from one hex center to another, for the road networks
    var canvasImages = Map[String, CanvasImage]()

    def canvasImage(key : String, w : Int, h : Int)(draw : dom.CanvasRenderingContext2D => Unit) = canvasImages.getOrElse(key, {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = w
        canvas.height = h
        draw(canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D])
        val i = new CanvasImage(canvas)
        canvasImages += key -> i
        i
    })

    def hexTint(color : String) = canvasImage("tint-" + color, 120, 138) { g =>
        g.fillStyle = color
        g.beginPath()
        0.until(6).foreach { k =>
            val a = math.Pi / 3 * k - math.Pi / 2
            val x = 60 + 60 * math.cos(a) / math.cos(math.Pi / 6)
            val y = 69 + 69 * math.sin(a)
            if (k == 0) g.moveTo(x, y) else g.lineTo(x, y)
        }
        g.closePath()
        g.fill()
    }

    def band(color : String, dx : Double, dy : Double) = {
        val pad = 14
        val w = dx.abs.round.toInt + 2 * pad
        val h = dy.abs.round.toInt + 2 * pad
        canvasImage("band-" + color + "-" + dx.round + "-" + dy.round, w, h) { g =>
            val (x0, x1) = (dx >= 0).?((pad.toDouble, w - pad.toDouble)).|((w - pad.toDouble, pad.toDouble))
            val (y0, y1) = (dy >= 0).?((pad.toDouble, h - pad.toDouble)).|((h - pad.toDouble, pad.toDouble))
            g.lineCap = "round"
            g.strokeStyle = "#14181f"
            g.lineWidth = 24
            g.globalAlpha = 0.5
            g.beginPath() ; g.moveTo(x0, y0) ; g.lineTo(x1, y1) ; g.stroke()
            g.strokeStyle = color
            g.lineWidth = 18
            g.globalAlpha = 1.0
            g.beginPath() ; g.moveTo(x0, y0) ; g.lineTo(x1, y1) ; g.stroke()
        }
    }

    def locate(h : |[Hex]) {
        if (h != loggedHex) {
            loggedHex = h
            drawMap()
        }
    }

    dom.document.addEventListener("pointerover", (e : dom.PointerEvent) => {
        val hex = e.target @@ {
            case t : dom.Element =>
                // (the code is in a span of its own in the styled one)
                val code = t.asInstanceOf[scalajs.js.Dynamic].closest("[class*=hrf-hanging] .pincer-hex").asInstanceOf[dom.Element]
                if (code != null) Board.hexes.find(_.name == code.textContent.trim) else None
            case _ => None
        }
        locate(hex)
    })

    override def updateHighlight(a : |[UserAction]) {
        listedHexes = a./~(hexesOf)
        drawMap()
    }

    def hexActions(h : Hex) = lastActions.%(_.unwrap @@ {
        case a : HexKey => a.hex == h
        case _ => false
    })

    // the roads and bridges offered with an end in h: tapping h shows them close up, to tap the one wanted (2026-12-04, asked for)
    def roadChoices(h : Hex) = lastActions.%(_.unwrap @@ {
        case a : BuildRoadAction => a.a == h || a.b == h
        case a : BuildBridgeAction => a.a == h || a.b == h
        case _ => false
    })

    def figureActions(u : Figure) = lastActions.%(_.unwrap @@ {
        case a : FigureKey => a.figure == u
        case _ => false
    })

    def processRightClick(target : $[Any], xy : XY) {
    }

    def processHighlight(target : $[Any], xy : XY) {
        highlightHex = target.of[Hex].single
        val any = target.exists {
            case (_ : Hex, u : Figure) => figureActions(u).any
            case h : Hex => hexActions(h).any || roadChoices(h).any
            case _ => false
        }
        mapSmall.attach.parent.style.cursor = any.?("pointer").|("default")
    }

    def processTargetClick(target : $[Any], xy : XY) {
        target.of[Hex].foreach { h =>
            val l = roadChoices(h)
            if (l.any)
                return roadZoom(h, l)
        }

        val figures = target.collect { case (_ : Hex, u : Figure) => u }

        figures.foreach { u =>
            val l = figureActions(u)
            if (l.any)
                return choose(l)
        }

        target.of[Hex].foreach { h =>
            val l = hexActions(h)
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

    def scaled(name : String, size : Double, rotate : Boolean = false, flip : Boolean = false, alpha : Double = 1.0) : ImageRect = {
        val i = img(name)
        val k = size / max(i.width, i.height)
        val w = i.width * k
        val h = i.height * k
        if (rotate)
            ImageRect(new RawImageTurned(i, 1), Rectangle(-h / 2, -w / 2, h, w), alpha)
        else
        if (flip)
            ImageRect(new RawImageRotated180(i), Rectangle(-w / 2, -h / 2, w, h), alpha)
        else
            ImageRect(new RawImage(i), Rectangle(-w / 2, -h / 2, w, h), alpha)
    }

    def makeScene() : |[Scene] = {
        if (img("map").complete.not)
            return None

        units.clear()
        networks.clear()
        structures.clear()
        highlighted.clear()
        labels.clear()

        def at(h : Hex, i : ImageRect, dx : Double = 0, dy : Double = 0) = structures.add(Sprite($(i), $))(Board.x(h) + dx, Board.y(h) + dy)

        // where the current choices are
        val hexes = lastActions./~(_.unwrap @@ {
            case a : BuildRoadAction => $(a.a, a.b)
            case a : BuildBridgeAction => $(a.a, a.b)
            case a : HexKey => $(a.hex)
            case _ => $()
        }).distinct

        val targets = lastActions./~(_.unwrap @@ {
            case a : AttackAction => $(a.target)
            case a : FigureKey => $(a.figure)
            case _ => $()
        }).distinct

        // a quiet outline on every choice, a strong one where the mouse is (on the map or in the list)
        val many = hexes.num > 8
        hexes.foreach { h =>
            val strong = highlightHex.has(h) || listedHexes.has(h)
            val select = ImageRect(new RawImage(img("hex-select")), Rectangle(-60, -69, 120, 138), (strong || many.not).?(1.0).|(0.8))
            // drawn over itself it is brighter and fills the hex
            highlighted.add(Sprite(strong.?($(select, select, select)).|($(select)), $))(Board.x(h), Board.y(h))
        }

        lastActions.collect { case a : AttackAction => a.target }.distinct.foreach { u =>
            game.pos.get(u).foreach { h =>
                highlighted.add(Sprite($(ImageRect(new RawImage(img("hex-target")), Rectangle(-60, -69, 120, 138), 0.8)), $))(Board.x(h), Board.y(h))
            }
        }

        // a complete road network is highlighted as Northgard highlights a territory (2026-12-04, asked for): its hexes tinted
        // in its owner's color, and a band of that color under its roads and bridges
        game.factions.foreach { f =>
            val l = game.networkLinks(f)
            l./~{ case (a, b) => $(a, b) ++ (Board.distance(a, b) == 2).??(game.bridges.find(x => x.a == a && x.b == b)./(_.water).$) }.distinct.foreach { h =>
                networks.add(Sprite($(ImageRect(hexTint(factionColor(f)), Rectangle(-60, -69, 120, 138), 0.3)), $))(Board.x(h), Board.y(h))
            }
            l.foreach { case (a, b) =>
                val dx = Board.x(b) - Board.x(a)
                val dy = Board.y(b) - Board.y(a)
                val i = band(factionColor(f), dx, dy)
                networks.add(Sprite($(ImageRect(i, Rectangle(-i.width / 2.0, -i.height / 2.0, i.width, i.height), 0.85)), $))((Board.x(a) + Board.x(b)) / 2, (Board.y(a) + Board.y(b)) / 2)
            }
        }

        game.bridges.foreach { b =>
            val x = (Board.x(b.a) + Board.x(b.b)) / 2
            val y = (Board.y(b.a) + Board.y(b.b)) / 2
            val name = "piece:bridge-" + b.owner.id + "-" + Board.direction(b.a, b.b)
            // a road's plank, long enough to cross the water hex, drawn at its own size like the roads
            structures.add(Sprite($(scaled(name, max(img(name).width, img(name).height))), $))(x, y)
        }

        game.ports.foreach { case (h, p) =>
            at(h, scaled("piece:port-" + p.owner.id, 96))
        }

        game.roads.foreach { r =>
            val x = (Board.x(r.a) + Board.x(r.b)) / 2
            val y = (Board.y(r.a) + Board.y(r.b)) / 2
            val name = "piece:road-" + r.owner.id + "-" + Board.direction(r.a, r.b)
            structures.add(Sprite($(scaled(name, (Board.direction(r.a, r.b) == "e").?(74).|(76))), $))(x, y)
        }

        game.colonies.foreach { case (h, f) =>
            game.forts.get(h).foreach { t =>
                at(h, scaled("piece:fort-" + t.owner.id, 129, flip = t.damaged, alpha = t.damaged.?(0.75).|(1.0)), 0, 4)
            }
            at(h, scaled("piece:colony-" + f.id, 88), -12, -16)
        }

        // the units of a hex in up to two rows, the lower one in front, beside the colony if there is one
        Board.hexes.foreach { h =>
            val l = game.on(h)
            val colony = game.colonies.contains(h) || game.ports.contains(h)
            val perRow = 3
            l.zipWithIndex.foreach { case (u, k) =>
                val injured = game.isInjured(u)
                val size = (u.kind == Frigate).?(66).|(54) * (l.num > 3).?(0.8).|(1.0)
                // an injured unit is drawn as Arcs draws its damaged pieces: triangles of it darkened, the outline kept
                val i = scaled("piece:" + u.kind.id + "-" + u.faction.id + injured.??("-damaged"), size)
                val box = Rectangle(i.rect.x, i.rect.y, i.rect.width, i.rect.height)
                val mark = if (targets.has(u)) $(ImageRect(new RawImage(img("hex-target")), Rectangle(-24, -27, 48, 54), 0.7)) else $[ImageRect]()
                val row = k / perRow
                val inRow = min(perRow, l.num - row * perRow)
                val dx = ((k % perRow) - (inRow - 1) / 2.0) * 34 + colony.?(26).|(0)
                val dy = (row == 0).?(18).|(-20) + colony.?(8).|(0) + game.embarked.contains(u).?(-10).|(0)
                units.add(Sprite(mark :+ i, $(box), $((h, u))), 1.0, 3 - row)(Board.x(h) + dx, Board.y(h) + dy)
            }
        }

        val listed = folded.?(lastActions.%(_.unwrap.is[HexKey].not)).|(lastActions)

        (highlightHex.$ ++ listedHexes ++ loggedHex.$ ++ listed./~(hexesOf)).distinct.foreach { h =>
            labels.add(Sprite($(ImageRect(labelImage(h.name), Rectangle(-32, -18, 64, 36), 0.92)), $))(Board.x(h), Board.y(h) + 40)
        }

        // a hex found from the log, marked too
        loggedHex.foreach { h =>
            val select = ImageRect(new RawImage(img("hex-select")), Rectangle(-60, -69, 120, 138), 1.0)
            highlighted.add(Sprite($(select, select, select), $))(Board.x(h), Board.y(h))
        }

        |(scene)
    }

    def factionColor(f : Faction) = f match {
        case Red => "#e0453c"
        case Green => "#3fae4f"
        case Blue => "#6f8dff"
        case Yellow => "#e8c42e"
    }

    def factionStatus(f : Faction) {
        val container = statuses(game.setup.indexOf(f))

        val name : Elem = resources.getName(f)./(hrf.Champion.mark(_)).|(f.name.txt)

        val badge = (f == game.current).?("Turn".styled(styles.badge)).|((game.highlightFaction.has(f)).?("Choosing".styled(styles.badge)).|(Empty))

        val title = Div(Span(name).styled(f) ~ badge, styles.name, styles.title)

        if (game.factions.has(f).not && game.current != null) {
            container.replace(Div(title ~ Div("Surrendered".hl)).div(xstyles.fillHeight).pointer.onClick.param("reference"), resources, onClick)
            return
        }

        val p = game.states(f)

        val seals = game.sealsOf(f)

        // As Northgard's panels (2026-12-04, asked for): each number under its icon, in rows that don't wrap
        def item(n : Elem, e : Elem) : Elem = (e.div ~ n.div).spn(styles.stackedItem)
        def tap(x : Any, e : Elem) : Elem = OnClick(x, e.spn(xlo.pointer))

        val forts = game.forts.values.$.%(_.owner == f)
        val damaged = forts.count(_.damaged)
        val ports = game.ports.values.$.%(_.owner == f)

        // the seals held, against the number that wins; tapping it shows the seals, each tappable
        val sealItem = tap(("seals", f), item(seals.num.hlb ~ ("/" + game.sealsToWin).txt, Icons.only("seal", "Royal Seals held (" + game.sealsToWin + " win)")))
        val topRow = Div(sealItem ~
            item(p.hand.num.hlb, Icons.only("cards", "Cards in hand")) ~
            item((game.rate(f) + ":1").hlb, Icons.only("trade", "Trade rate")) ~
            item(p.warCards.hlb, Icons.only("war-card", "War cards left")) ~
            // the forts (the damaged ones after the count) and ports (2026-12-04, asked for)
            item(forts.num.hlb ~ (damaged > 0).?((" (" + damaged + " dmg)").txt).|(Empty), Hint("Forts" + (damaged > 0).??(" (" + damaged + " damaged)"), Image("piece:fort-" + f.id, styles.piece, "Forts"))) ~
            item(ports.num.hlb, Hint("Ports", Image("piece:port-" + f.id, styles.piece, "Ports"))))(styles.panelLine)

        // swords, then the enemies in Gentleman's Wars; a flame, then those in Boar's Wars
        val wars = game.wars.%(w => w.declarer == f || w.target == f)

        val warGroups = $(false, true)./~{ boar =>
            wars.%(_.boar == boar)./{ w =>
                val e = (w.declarer == f).?(w.target).|(w.declarer)
                val later = game.gentleman.has((f, e))
                Hint("At war with " + e.name + boar.?(" (Boar's War)").|(" (Gentleman's War)") + later.?(" (from the next turn)").|(""),
                    Image("piece:colony-" + e.id, styles.iconOnly, e.name) ~ e.short.styled(e) ~ later.?(Image("icon:end-turn", styles.piece, "from the next turn")).|(Empty), xlo.nowrap) : Elem
            }.some./(l => Icons.only(boar.?("boar").|("war"), boar.?("Boar's War").|("Gentleman's War")) ~ l.merge)
        }

        val warRow = Div(warGroups.some./(_.join(" ")).|(Icons.only("peace", "At peace")))(styles.small)

        val units = game.units(f)

        // the colonies and each kind of unit, the injured ones under the count
        val pieceRow = Div(
            item(game.colonyOf(f).num.hlb, Image("piece:colony-" + f.id, styles.piece, "Colonies")) ~
            // the Embassy module's Ambassadors, between the colonies and the units (2026-12-05, asked for): those at court, the
            // supply in the hint
            game.court.?(Hint("Ambassadors: " + game.allEnvoys.count(_.faction == f) + " at court, " + game.supply(f, Ambassador).num + " in the supply",
                item(game.allEnvoys.count(_.faction == f).hlb, Image("piece:ambassador-" + f.id, styles.piece, "Ambassadors"))) : Elem).|(Empty) ~
            Kind.all./{ k =>
                val l = units.%(_.kind == k)
                val inj = l.count(game.isInjured)
                // tapping a kind opens what it costs, how it moves and attacks, and where it can be recruited
                tap(("unit", f, k), item(l.num.hlb ~ (inj > 0).?((" (" + inj + " hurt)").txt).|(Empty), Image("piece:" + k.id + "-" + f.id, styles.piece, k.name)))
            }.merge
        )(styles.panelLine)

        // the resources in hand, a column each with the decks' icons from the game box (a Maneuver card counted with its resource, as it
        // is one), and how many of them are Maneuver cards; only the player
        // looking at the screen sees its own counts, the others show "?" as their hands are hidden
        val own = viewers.has(f) || game.isOver
        def count(n : Int) : Elem = own.?((n > 0).?(n.hlb).|("0".spn(styles.ledgerNone))).|("?".hl)
        val maneuvers = p.hand.%(_.is[Maneuver]).num
        // a Trading Company the player holds takes its resource's place, as its seal (tapping it opens the seal), with the cards in
        // its stockpile, public, under the count in hand (2026-12-04, asked for)
        def company(r : Resource) = Seal.company(r) match { case c if game.seals.get(c).has(f) => |(c) ; case _ => None }
        def head(r : Resource) : Elem = company(r) match {
            case Some(c) => tap(c, Hint(c.name + " (" + r.name + ")", Image("seal:" + c.image, styles.ledgerSeal, c.name)))
            case None => Hint(r.name, Image("die:" + r.id, styles.ledgerIcon, r.name))
        }
        def cell(r : Resource) : Elem = count(p.hand.count(_.resource == r)) ~ company(r)./(_ => Hint(game.stockpiles(r).num + " " + r.name + " in the stockpile", (" " + game.stockpiles(r).num).spn(styles.stockpile)) : Elem).|(Empty)
        val ledger = (
            Resource.all./(r => head(r).div(styles.ledgerCell)).merge ~ Hint("Maneuver cards (each also counted with its resource)", Image("card:card-back", styles.ledgerCard, "Maneuver cards")).div(styles.ledgerCell) ~
            Resource.all./(r => cell(r).div(styles.ledgerCell)).merge ~ count(maneuvers).div(styles.ledgerCell)
        ).div(styles.ledger)

        // the prisoners, by owner and kind, each a count under its piece in its own color (the panel scrolls to them)
        val prisoners = p.captured.map(_._2).groupBy(u => (u.faction, u.kind)).toList.sortBy { case ((e, k), _) => (game.setup.indexOf(e), Kind.all.indexOf(k)) }
        val capRow = prisoners.any.?(Div("Captured".spn(styles.small).div ~ prisoners./{ case ((e, k), l) =>
            Hint(l.num + " " + e.name + " " + (l.num > 1).?(k.plural).|(k.name), item(l.num.hlb, Image("piece:" + k.id + "-" + e.id, styles.piece, e.name + " " + k.name)))
        }.merge)(styles.panelLine)).|(Empty)

        // Leaders and Lore: tapping either opens its card
        val lnlRow = (p.leader.any || p.lore.any).?(Div((p.leader.$./(l => OnClick(l, l.elem.spn(xlo.pointer)) : Elem) ++ p.lore.$./(l => OnClick(l, l.elem.spn(xlo.pointer)) : Elem)).join(" · "))(styles.small)).|(Empty)

        // the Embassy module's Court: the Charters secured (tapping one opens it)
        val courtRow = (game.court && game.chartersOf(f).any).?(Div(
            game.chartersOf(f)./(c => OnClick(c, (" " ~ c.elem ~ game.holds(f, c).not.?(" (vacant)".spn(styles.small)).|(Empty)).spn(xlo.pointer)) : Elem).merge
        )(styles.small)).|(Empty)

        // tapping the panel (but not the seals or a card on it) opens the Player Reference
        container.replace((title ~ topRow ~ pieceRow ~ ledger ~ capRow ~ courtRow ~ warRow ~ lnlRow).div(xstyles.fillHeight).pointer.onClick.param("reference"), resources, onClick)

        if (f == game.current || game.highlightFaction.has(f)) {
            container.attach.parent.style.outline = "3px " + (f == game.current).?("solid").|("dashed") + " " + factionColor(f)
        }
        else
            container.attach.parent.style.outline = ""
    }

    def gameStatus() {
        val dice = game.rolled./(r => Image("die:" + r.id, styles.infoDie)).merge

        val decks = Div(Resource.all./(r => Span(Image("die:" + r.id, styles.infoDie) ~ " " ~ game.decks(r).num.hlb, styles.deck)).merge)(styles.small)

        val companies = Seal.companies.%(c => game.seals.contains(c))./(c => Div(c.elem ~ " " ~ game.seals(c).elem ~ " (" ~ game.stockpiles(c.resource).num.hl ~ ")")(styles.small))

        // scrolls when it doesn't fit (all six companies and their stockpiles), centred when it does
        statusGame.replace(Div(Div(Div(Div("Turn " ~ game.turn.hl ~ " " ~ dice) ~ decks ~ companies.merge ~
            (Icons("seal") ~ "Royal Seals".hh).div(xlo.pointer).onClick.param("seals"), styles.gstatus, styles.statusIn),
            styles.statusScroll), xstyles.unselectable, xstyles.inner), resources, onClick)
    }

    // a cost as words, "2 Wheat or Fish, Mustang", with the cards' pictures
    def costElem(c : $[$[Resource]]) : Elem = {
        val groups = c.distinct./(alt => (alt, c.count(_ == alt)))
        groups./{ case (alt, n) =>
            val what : Elem = (alt.toSet == Resource.all.toSet).?("any resource".txt).|(alt./(r => r.elem).join(" or "))
            ((n > 1).?((n + " ").hlb).|(Empty) ~ what).spn(xlo.nowrap) : Elem
        }.join(", ")
    }

    def unitInfo(f : Faction, k : Kind) : Elem = {
        def p(e : Elem) = Div(e)
        def h(t : String) = Div(t.hlb)
        val u = Figure(f, k, 1)
        val l = game.units(f).%(_.kind == k)
        val hurt = l.count(game.isInjured)
        val held = game.states.values.$./~(_.captured.map(_._2)).%(v => v.faction == f && v.kind == k).num
        val supply = game.supply(f, k).num
        val own = viewers.has(f)
        val range = game.range(u)
        val reach = game.attackRange(u)
        val sites = game.recruitSites(f, k)
        val canPay = Costs.ways(game.states(f).hand, game.recruitCost(f, k)).any
        val badge = Seal.badges.%(_.kind == k).only

        val count = p(f.elem ~ ": " ~ l.num.hl ~ " on the map" ~ (hurt > 0).?((", " + hurt + " injured").txt).|(Empty) ~ ", " ~ supply.hl ~ " in the supply" ~ (held > 0).?(", " ~ held.hl ~ " captured by enemies").|(Empty) ~ " (" ~ k.count.hl ~ " in all).")

        val cost = h("Cost") ~ p("Recruit: " ~ costElem(game.recruitCost(f, k)) ~ (k match {
            case Cavalry if game.hasLeader(f, Rupert) => " (" ~ Rupert.elem ~ ")"
            case Cannon if game.hasLeader(f, Gustavus) => " (" ~ Gustavus.elem ~ ")"
            case _ => Empty
        })) ~ p("Revive an injured one: " ~ costElem(game.reviveCost(u)) ~
            (k == Musketeer && game.hasLore(f, Flintlock)).?(" (one a turn free with " ~ Flintlock.elem ~ ")").|(Empty) ~
            game.hasSeal(f, CrossroadsGuild).?(" (" ~ CrossroadsGuild.elem ~ ")").|(Empty)) ~
            p("A unit recruited or revived does nothing until your next turn.".spn(styles.small))

        val move = h("Movement") ~ p((k match {
            case Musketeer => "Moves 1 hex."
            case Cavalry => "Moves up to " + range + " hexes, or " + (range - 1) + " and then attacks."
            case Cannon => "Moves 1 hex."
            case Frigate => "Moves up to " + range + " water hexes. It carries one of your land units: a land unit moving onto it embarks (ending its action), and gets off on a later turn."
        }).txt ~ (k match {
            case Cavalry if game.hasSeal(f, MountedVanguard) => " (" ~ MountedVanguard.elem ~ ")"
            case Frigate if game.hasLeader(f, DeRuyter) => " (" ~ DeRuyter.elem ~ ")"
            case _ => Empty
        })) ~ k.land.?(p("Land units never enter water or mountains (a mountain only with your own colony on it, or with " ~ Hideout.elem ~ "). Along your road network a land unit goes from one of its colonies to the other for 1 move, and over a bridge for 1 move.")).|(Empty) ~
            p("Each unit has one action a turn: move, attack, or be revived. Units pass through your own units but never stop on them, and never pass through enemy units.".spn(styles.small))

        val attack = h("Attack") ~ p((k match {
            case Musketeer => "Attacks an enemy land unit next to it. Captures land units."
            case Cavalry => "Attacks an enemy land unit next to it, also after moving. Captures land units."
            case Cannon => "Attacks up to " + reach + " hexes away: land units, frigates and forts (it damages a fort). Captures land units."
            case Frigate => "Attacks up to " + reach + " hexes away: frigates, land units and forts (it damages a fort). Captures frigates only, with any passenger."
        }).txt ~ (k match {
            case Musketeer if game.hasSeal(f, RoyalMusket) => " Attacks while injured (" ~ RoyalMusket.elem ~ ")."
            case Cannon if game.hasSeal(f, BlackPowderVolley) => " Attacks twice a turn (" ~ BlackPowderVolley.elem ~ ")."
            case Cannon if game.hasLore(f, Coehoorn) => " Fires over mountains (" ~ Coehoorn.elem ~ ")."
            case Frigate if game.hasSeal(f, NavalSupremacy) => " Revived at once when hit on another player's turn (" ~ NavalSupremacy.elem ~ ")."
            case _ => Empty
        })) ~ p(("An attack injures its target (drawn on its side). A unit moving into a hex where every enemy unit is injured captures them. " +
            ((k == Cannon || k == Frigate).?("Cannons and frigates don't shoot over mountains. ").|("")) + "Only players at war attack each other.").spn(styles.small)) ~
            p("Badge: " ~ OnClick(badge, badge.elem.spn(xlo.pointer)) ~ ", to the player with the most captures by " ~ k.plural.txt ~ ": " ~ SealText.of(badge).spn(styles.small))

        val network = (k == Cavalry).?(
            h("Road network") ~
            p("A road network is two of your colonies joined by your own roads (and bridges), without passing through a third colony: three colonies in a row make two networks.") ~
            p("Roads cost 1 Stone each and join two neighboring land hexes; a bridge costs Stone and Lumber and spans one water hex. Build them from the Build menu, starting from one of your colonies.") ~
            p("Each network lets you recruit cavalry in its colonies, lowers your trade rate by 1, and moves a land unit from one of its colonies to the other for 1 move.") ~
            p("A road or bridge is cut off while one enemy has land units at both of its ends; it then joins nothing.") ~
            p("You have " ~ game.networks(f).hl ~ " road network" ~ (game.networks(f) != 1).?("s").|("") ~ " now."))
        .|(Empty)

        val why = k match {
            case Cavalry if game.networks(f) == 0 => " You have no road network yet."
            case Cannon if game.forts.values.exists(_.owner == f).not => " You have no fort yet."
            case Frigate if game.ports.values.exists(_.owner == f).not => " You have no port yet."
            case _ => ""
        }
        val pay : Elem = (own && supply > 0 && sites.any).?(canPay.?(" You can pay for it.").|(" You can't pay for it yet.").txt).|(Empty)
        val now : Elem =
            if (supply == 0) "none left in the supply.".txt
            else if (sites.any) "can be recruited in ".txt ~ sites./(_.elem).comma ~ "." ~ pay
            else ("no " + (k == Frigate).?("port").|("colony") + " of yours can take one.").txt ~ why.txt

        val where = h("Recruiting") ~ p((k match {
            case Musketeer => "Recruited in one of your colonies that has no unit in it and isn't annexed."
            case Cavalry => "Recruited in one of your colonies that is part of a road network (see below), has no unit in it and isn't annexed."
            case Cannon => "Recruited in one of your colonies that has your fort, has no unit in it and isn't annexed."
            case Frigate => "Recruited in one of your ports that has no unit in it, whose colony isn't annexed and that isn't blockaded by an enemy frigate."
        }).txt) ~ p("Now: ".txt ~ now)

        (Image("piece:" + k.id + "-" + f.id, styles.unitBig, k.name) ~ Div(k.name.hlb) ~ count ~ cost ~ where ~ network ~ move ~ attack).div(styles.unitInfo)
    }

    def sealDetails(s : Seal) : Elem = {
        def p(e : Elem) = Div(e)
        def counts(l : $[(Faction, Int)]) = l./{ case (f, n) => f.elem ~ " " ~ n.hl }.join(", ")
        game.seals.get(s) match {
            case None =>
                p("Unclaimed.".hl) ~ p(s match {
                    case c : Company => ("Found it with 5 " + c.resource.name + " cards (4 with Colbert) from a colony on its terrain" + (c.resource == Fish).?(" (a port, for Fish)").|("") + ".").txt
                    case b : Badge => "Captures by " ~ b.kind.name.txt ~ " units so far: " ~ counts(game.factions./(f => f -> game.states(f).captured.count(_._1 == b.kind))) ~ ". The most (at least 1) claims it."
                    case FoundersOath => "Colonies founded so far: " ~ counts(game.factions./(f => f -> game.states(f).coloniesFounded))
                    case MaritimeExchange => "Ports built so far: " ~ counts(game.factions./(f => f -> game.states(f).portsBuilt))
                    case StonewallSociety => "Forts built so far: " ~ counts(game.factions./(f => f -> game.states(f).fortsBuilt))
                    case CrossroadsGuild => "Complete road networks now: " ~ counts(game.factions./(f => f -> game.networks(f)))
                    case CabinetNoir => "Hostage Ambassadors held now: " ~ counts(game.factions./(f => f -> game.hostages(f))) ~ ". The most (at least 1) claims it."
                })

            case Some(h) =>
                // the players named in the text in their colors
        def named(t : String) : Elem = Faction.all.find(f => t.contains(f.name + " ")) match {
            case Some(f) => val i = t.indexOf(f.name + " ") ; named(t.take(i)) ~ f.elem ~ named(t.drop(i + f.name.length))
            case None => t.txt
        }
        val how = game.sealHow.get(s)./{ case (t, turn) => h.elem ~ " " ~ named(t) ~ " (turn " ~ turn.hl ~ ")." }.|(h.elem ~ " holds it.")

                val take : Elem = s match {
                    case FoundersOath =>
                        val cc = game.colonyOf(h)
                        "Annex every one of " ~ h.elem ~ "'s colonies, all by the same player. It has " ~ cc.num.hl ~ " colonies" ~
                            cc./~(game.annexer).some./(l => "; annexed now: " ~ counts(l.distinct./(e => e -> l.count(_ == e)))).|(Empty) ~ "."
                    case MaritimeExchange =>
                        val pp = game.ports.toList.filter(_._2.owner == h).map(_._1)
                        "Blockade every one of " ~ h.elem ~ "'s ports with your frigates, all by the same player. It has " ~ pp.num.hl ~ " ports" ~
                            pp./~(game.blockaded).some./(l => "; blockaded now: " ~ counts(l.distinct./(e => e -> l.count(_ == e)))).|(Empty) ~ "."
                    case StonewallSociety =>
                        "Destroy all of " ~ h.elem ~ "'s forts: whoever destroys the last one takes it. It has " ~ game.forts.values.count(_.owner == h).hl ~ " forts."
                    case CrossroadsGuild =>
                        "Leave " ~ h.elem ~ " with no complete road network, by cutting its roads and bridges or annexing its colonies, all by the same player. It has " ~ game.networks(h).hl ~ " complete road networks."
                    case c : Company =>
                        val n = game.stockpiles(c.resource).num
                        val bases = game.companyBases(h, c.resource)
                        "Buy it out: with a colony on its terrain" ~ (c.resource == Fish).?(" (a port, for Fish)").|("") ~ ", pay more " ~ c.resource.elem ~ " cards than its stockpile, " ~ (n + 1).hl ~ " or more (it holds " ~ n.hl ~ "; " ~ h.elem ~ " gets those). " ~
                            "Or annex or blockade every one of its bases (" ~ bases.num.hl ~ " now) and hold them until the start of your turn."
                    case CabinetNoir =>
                        "Hold more hostage Ambassadors than " ~ h.elem ~ " has: " ~ (game.hostages(h) + 1).hl ~ " or more (a tie keeps the holder); it is lost when " ~ h.elem ~ " holds none. Hostages held: " ~ counts(game.factions./(f => f -> game.hostages(f))) ~ "."
                    case b : Badge =>
                        val l = game.factions./(f => f -> game.states(f).captured.count(_._1 == b.kind))
                        val held = l.find(_._1 == h)./(_._2).|(0)
                        "Capture more enemy units with " ~ b.kind.name.txt ~ " units than " ~ h.elem ~ " has: " ~ (held + 1).hl ~ " or more (a tie keeps the holder). Captures by " ~ b.kind.name.txt ~ " units: " ~ counts(l) ~ "."
                }

                p("Held by " ~ h.elem ~ ".") ~ p(how) ~ Break ~ p("To take it away".hh) ~ p(take)
        }
    }

    // the court strip: the row (each card with the Ambassadors on it, a count under each player's figure), the deck and discard,
    // then each player's secured Charters, a vacant one dimmed; tapping a card opens it
    def courtStatus() {
        def envoys(c : CourtCard) : Elem = game.envoysOn(c).groupBy(_.faction).toList.sortBy(x => game.setup.indexOf(x._1))./{ case (e, l) =>
            Hint(l.num + " " + e.name + " " + (l.num > 1).?("Ambassadors").|("Ambassador"), (Image("piece:ambassador-" + e.id, styles.envoyIcon, e.name) ~ l.num.hlb).spn(styles.envoyItem)) : Elem
        }.merge
        def card(c : CourtCard, dim : Boolean) : Elem =
            OnClick(c, Div(Image("court:" + c.image, $(dim.?(styles.vacant).|(styles.stripCard), xlo.pointer), Some(c.name)) ~ Div(envoys(c), styles.envoyRow), styles.stripBox))
        def group(title : Elem, items : $[Elem]) : Elem =
            Div(Div(title, styles.stripTitle) ~ Div(items.any.?(items.merge).|(Div("none".txt, styles.stripEmpty)), styles.stripCards), styles.stripGroup)

        val row = group("The Court".hh ~ (" (deck " + game.courtDeck.num + ", discard " + game.courtDiscard.num + ")").spn(styles.small), game.courtRow./(card(_, false)))
        val held = game.setup./~(f => game.chartersOf(f).some./(l => group(f.elem ~ " " ~ "Charters".txt, l./(c => card(c, game.holds(f, c).not)))))

        courtPane.node.style.zIndex = courtFolded.?("300").|("")
        if (courtFolded && tall)
            courtPane.replace(OnClick("court-unfold", Div(Div("▸\u00a0The\u00a0Court".hh) ~ Div(("(" + game.courtRow.num + ")").txt), styles.courtTabSide)), resources, onClick)
        else
        if (courtFolded)
            courtPane.replace(OnClick("court-unfold", Div(Span("▸\u00a0The\u00a0Court".hh ~ ("\u00a0(" + game.courtRow.num + ")").txt), styles.courtTab)), resources, onClick)
        else
            courtPane.replace(Div(OnClick("court-fold", Div("◂".txt, styles.courtFold)) ~ (row +: held).merge, styles.stripRow), resources, onClick)
    }

    def updateStatus() {
        if (courtOn && game.current != null || courtOn && game.courtRow.any)
            courtStatus()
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

    def layoutsWith(court : Boolean) = $(Layout("base",
        $(
            BasicPane("status", 14, narrow.?(21.0).|(10.6), Priorities(top = 3, right = 2, maxXscale = 1.8, maxYscale = 1.8)),
            BasicPane("status-game", 16, 12, Priorities(maxXscale = 1.2, maxYscale = 1.2)),
            BasicPane("log", 30, 13, Priorities(right = 1)),
            BasicPane("map-small", 60, 60, Priorities(top = 2, left = 1, grow = -1)),
            BasicPane("action-a", 64, 26, Priorities(bottom = 1, right = 3, grow = 1)),
            BasicPane("action-b", 52, 47, Priorities(bottom = 1, right = 3, grow = 1, maxXscale = 1.2))
        ) ++ court.$(BasicPane("court", 56, 26, Priorities(right = 3, top = 1, maxXscale = 1.6, maxYscale = 1.5, grow = -1)))./(p => p.copy(kX = p.kX * layoutZoom, kY = p.kY * layoutZoom))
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

    // On a tall screen (a phone held upright) the player panels go in one row above the map, never in a column beside it, where
    // they squeezed the map and cut their own contents (2026-12-04, asked for); wide screens pick from every layout as before
    def tall = dom.window.innerHeight > dom.window.innerWidth

    val process : $[$[Fit] => $[Fit]] = $(_./~{
        case f if f.name == "action" => $(f, f.copy(name = "undo"), f.copy(name = "settings"))
        case f if f.name == "map-small" => $(f, f.copy(name = "map-small-overlay"))
        case f if f.name == "status-horizontal" => 1.to(arity)./(n => f.copy(name = "status-" + n, x = f.x + ((n - 1) * f.width  /~/ arity), width  = (n * f.width  /~/ arity) - ((n - 1) * f.width  /~/ arity)))
        case f if f.name == "status-vertical"   => 1.to(arity)./(n => f.copy(name = "status-" + n, y = f.y + ((n - 1) * f.height /~/ arity), height = (n * f.height /~/ arity) - ((n - 1) * f.height /~/ arity)))
        case f => $(f)
    })

    val layouts = layoutsWith(courtOn)

    val layouterWide = Layouter(layouts, process : _*)
    // the court folded into a tab over the map's corner, the map taking its room
    lazy val layouterWideFolded = Layouter(layoutsWith(false), process : _*)
    // The top row is the turn box and the player panels, together as wide as the map; under the map the log in a strip as wide as
    // the map, then the choices (2026-12-04, asked for: the log under the map, the map raised, as the panels beside the turn box
    // are shorter)
    val tallBox = 16 * 1.1
    val layouterTall = Layouter(layouts.%(_.name.contains("-horizontal"))./(l => l.copy(panes = l.panes./{
        case p : BasicPane if p.name == "status-horizontal" => p.copy(kX = (60 - tallBox) * layoutZoom, kY = p.kY * (60 - tallBox) / (p.kX / layoutZoom), pr = p.pr.copy(maxXscale = 1.2))
        case p : BasicPane if p.name == "status-game" => p.copy(kX = tallBox * layoutZoom, pr = p.pr.copy(top = 3, left = 1))
        case p : BasicPane if p.name == "log" => p.copy(kX = 60 * layoutZoom, kY = 8 * layoutZoom, pr = p.pr.copy(top = 1, right = 0))
        // the court, a strip as wide as the map under it
        case p : BasicPane if p.name == "court" => p.copy(kX = 60 * layoutZoom, kY = 19 * layoutZoom, pr = Priorities(top = 2, maxXscale = 1.3, maxYscale = 1.3))
        case p => p
    })), process : _*)

    def layouter = tall.?(layouterTall).|(courtFolded.?(layouterWideFolded).|(layouterWide))

    // The court strip folds into a small tab so the map gets its room, and back (2026-12-05, asked for); each browser remembers it
    val courtFoldKey = Meta.settingsKey + ".court-folded"
    var courtFolded : Boolean = courtOn && (try { hrf.web.Local.get(courtFoldKey, "") == "yes" } catch { case _ : Throwable => false })

    def foldCourt(fold : Boolean) {
        courtFolded = fold
        try { hrf.web.Local.set(courtFoldKey, fold.?("yes").|("")) } catch { case _ : Throwable => }
        resize()
    }

    // the folded court's tab, over the map's bottom left corner
    def courtTab(map : Rect, font : Double, height : Int) : PanePlacement = {
        // a pane's font is a percentage, font * 3612 / height, of the page's 16 px
        val em = max(12.0, font * 3612 / height / 100 * 16)
        val h = (em * 2.6).round.toInt
        val w = min(map.width - 8, (em * 12).round.toInt)
        PanePlacement("court", Rect(map.x + 4, map.y + map.height - h - 4, w, h), Some(font))
    }

    // A phone held upright gets a fixed layout, not the fitter's pick, which differed from phone to phone (2026-12-04: on one the
    // panels went under the map beside the choices, cut off): the turn box and the player panels across the top, the map under them
    // as wide as the screen, the log in a strip under the map, the choices below
    override def layout(width : Int, height : Int)(onLayout : $[PanePlacement] => Unit) {
        if (tall.not) {
            statuses.foreach(_.node.style.removeProperty("--pincer-panel-font"))
            return super.layout(width, height) { l =>
                if (courtOn && courtFolded)
                    l.find(_.name == "map-small")./(m => onLayout(l.%(_.name != "court") :+ courtTab(m.rect, m.fontSize.|(14.0), height))).|(onLayout(l))
                else
                    onLayout(l)
            }
        }

        // With four players or more the turn box goes beside the log under the map, and the panels take the whole top row (2026-12-05,
        // asked for: four panels beside the box were too narrow)
        val boxDown = arity >= 4
        val font = min(width / 32.5, height / 55.0)
        // four panels are narrower than two beside the box, so their font shrinks to fit their width
        val panelFont = boxDown.?(min(1.0, width / arity / (width * 0.375)) * font).|(font)
        val topH = boxDown.?(panelFont * 10.6).|(max(font * 10.6, width * 0.37)).round.toInt
        val logH = boxDown.?(font * 5.8).|(font * 4.6).round.toInt
        val minAction = (height * 0.2).round.toInt
        // the court, a strip under the map, or folded, a tab over its corner
        val courtH = (courtOn && courtFolded.not).?(max(font * 12, height * 0.16)).|(0.0).round.toInt
        val mapH = max(height / 3, min(width, height - topH - logH - courtH - minAction))
        val boxW = (width * 0.25).round.toInt
        val panelsX = boxDown.?(0).|(boxW)
        val panelsW = width - panelsX

        def place(name : String, x : Int, y : Int, w : Int, h : Int) = PanePlacement(name, Rect(x, y, w, h), Some(font))

        val logY = topH + mapH + courtH
        // folded, the court's tab takes the log strip's right edge, which is mostly empty, not the map's corner (2026-12-07, asked for:
        // it covered the hexes there); the log is that much narrower, so no line runs under it
        val tabW = (courtOn && courtFolded).?(min(width * 0.26, font * 8.5)).|(0.0).round.toInt
        val action = place("action", 0, logY + logH, width, height - logY - logH)

        // the phone's fixed panel font (index.html) follows the panels' width, so four panels' icons and counts fit (2026-12-05, asked for)
        statuses.foreach(_.node.style.setProperty("--pincer-panel-font", (11 * panelFont / font) + "px"))

        onLayout(
            $(boxDown.?(place("status-game", 0, logY, boxW, logH)).|(place("status-game", 0, 0, boxW, topH))) ++
            1.to(arity)./(n => PanePlacement("status-" + n, Rect(panelsX + (n - 1) * panelsW / arity, 0, n * panelsW / arity - (n - 1) * panelsW / arity, topH), Some(panelFont))) ++
            $(
                place("map-small", 0, topH, width, mapH),
                place("map-small-overlay", 0, topH, width, mapH),
                boxDown.?(place("log", boxW, logY, width - boxW - tabW, logH)).|(place("log", 0, logY, width - tabW, logH)),
                action, action.copy(name = "undo"), action.copy(name = "settings")
            ) ++
            courtOn.$(courtFolded.?(place("court", width - tabW + 3, logY + 3, tabW - 6, logH - 6)).|(place("court", 0, topH + mapH, width, courtH)))
        )
    }

    val settingsKey = Meta.settingsKey

    def layoutKey = "v" + 10 + "." + "arity-" + arity + narrow.??(".narrow") + courtOn.??(courtFolded.?(".court-folded").|(".court"))

    // A hex close up over the map, with the roads (and bridges) offered from it drawn as thick lines on its edges: a tap on one builds
    // it, a tap elsewhere closes it (2026-12-04, asked for, as the list of "Road between F9 and G9" was hard to read; like Company of
    // Heroes' sandbags, picked by the side)
    def roadZoom(h : Hex, l : $[UserAction]) {
        val host = mapSmall.attach.parent
        val size = max(220, min(host.clientWidth - 16, host.clientHeight - 120))
        val dpr = dom.window.devicePixelRatio.max(1.0)

        val R = 150.0
        val cx = Board.x(h)
        val cy = Board.y(h)

        def mid(a : Hex, b : Hex) = XY((Board.x(a) + Board.x(b)) / 2, (Board.y(a) + Board.y(b)) / 2)

        // each choice's line, in board coordinates: a road along the edge between its hexes, a bridge from edge to edge over the water
        val lines : $[(UserAction, (XY, XY, Boolean))] = l./~{ a => (a.unwrap match {
            case r : BuildRoadAction =>
                val m = mid(r.a, r.b)
                val dx = Board.x(r.b) - Board.x(r.a)
                val dy = Board.y(r.b) - Board.y(r.a)
                val d = math.sqrt(dx * dx + dy * dy)
                |((XY(m.x - dy / d * 22, m.y + dx / d * 22), XY(m.x + dy / d * 22, m.y - dx / d * 22), false))
            case b : BuildBridgeAction =>
                |((mid(b.a, b.w), mid(b.w, b.b), true))
            case _ => None
        })./(a -> _) }

        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = (size * dpr).toInt
        canvas.height = (size * dpr).toInt
        canvas.style.width = size + "px"
        canvas.style.height = size + "px"
        canvas.style.display = "block"
        canvas.style.margin = "0.5ex auto"
        canvas.style.borderRadius = "1ex"
        canvas.style.cursor = "pointer"
        canvas.style.setProperty("touch-action", "none")

        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        val k = canvas.width / (2 * R)

        def piece(name : String, size : Double, x : Double, y : Double, alpha : Double = 1.0) {
            val i = img(name)
            if (i != null && i.complete && i.width > 0) {
                val q = size / max(i.width, i.height)
                g.globalAlpha = alpha
                g.drawImage(i, x - i.width * q / 2, y - i.height * q / 2, i.width * q, i.height * q)
                g.globalAlpha = 1.0
            }
        }

        def hexPath(x : Hex, r : Double) {
            g.beginPath()
            0.until(6).foreach { n =>
                val t = math.Pi / 180 * (60 * n - 90)
                val px = Board.x(x) + r * math.cos(t)
                val py = Board.y(x) + r * math.sin(t)
                if (n == 0) g.moveTo(px, py) else g.lineTo(px, py)
            }
            g.closePath()
        }

        val near = Board.hexes.%(x => math.abs(Board.x(x) - cx) < R + 70 && math.abs(Board.y(x) - cy) < R + 70)

        def draw(hover : |[UserAction]) {
            g.setTransform(1, 0, 0, 1, 0, 0)
            g.fillStyle = "#14181f"
            g.fillRect(0, 0, canvas.width, canvas.height)
            g.setTransform(k, 0, 0, k, -(cx - R) * k, -(cy - R) * k)

            g.drawImage(img("map"), 0, 0)

            // the hexes around a little darker
            g.fillStyle = "rgba(0, 0, 0, 0.28)"
            g.beginPath()
            g.rect(cx - R - 10, cy - R - 10, 2 * R + 20, 2 * R + 20)
            0.until(6).reverse.foreach { n =>
                val t = math.Pi / 180 * (60 * n - 90)
                val px = cx + 69 * math.cos(t)
                val py = cy + 69 * math.sin(t)
                if (n == 5) g.moveTo(px, py) else g.lineTo(px, py)
            }
            g.closePath()
            g.fill()

            game.bridges.foreach { b =>
                val m = mid(b.a, b.b)
                piece("piece:bridge-" + b.owner.id + "-" + Board.direction(b.a, b.b), 180, m.x, m.y)
            }
            game.ports.foreach { case (x, p) => if (near.has(x)) piece("piece:port-" + p.owner.id, 96, Board.x(x), Board.y(x)) }
            game.roads.foreach { r =>
                val m = mid(r.a, r.b)
                piece("piece:road-" + r.owner.id + "-" + Board.direction(r.a, r.b), (Board.direction(r.a, r.b) == "e").?(74).|(76), m.x, m.y)
            }
            game.colonies.foreach { case (x, f) =>
                if (near.has(x)) {
                    game.forts.get(x).foreach { t => piece("piece:fort-" + t.owner.id, 129, Board.x(x), Board.y(x) + 4, t.damaged.?(0.75).|(1.0)) }
                    piece("piece:colony-" + f.id, 88, Board.x(x) - 12, Board.y(x) - 16)
                }
            }
            near.foreach { x =>
                val us = game.on(x)
                val colony = game.colonies.contains(x) || game.ports.contains(x)
                us.zipWithIndex.foreach { case (u, n) =>
                    val row = n / 3
                    val inRow = min(3, us.num - row * 3)
                    val dx = ((n % 3) - (inRow - 1) / 2.0) * 34 + colony.?(26).|(0)
                    val dy = (row == 0).?(18).|(-20) + colony.?(8).|(0) + game.embarked.contains(u).?(-10).|(0)
                    piece("piece:" + u.kind.id + "-" + u.faction.id, (u.kind == Frigate).?(66).|(54), Board.x(x) + dx, Board.y(x) + dy, game.isInjured(u).?(0.55).|(1.0))
                }
            }

            // the tapped hex outlined
            hexPath(h, 66)
            g.lineWidth = 4
            g.strokeStyle = "rgba(255, 236, 170, 0.9)"
            g.stroke()

            // the hexes' codes
            g.font = "bold 18px 'Avenir Next', 'Segoe UI', Roboto, Arial, sans-serif"
            g.textAlign = "center"
            g.textBaseline = "middle"
            near.foreach { x =>
                val w = g.measureText(x.name).width + 12
                g.fillStyle = "rgba(20, 24, 31, 0.8)"
                g.fillRect(Board.x(x) - w / 2, Board.y(x) + 33, w, 22)
                g.fillStyle = "#f3eee2"
                g.fillText(x.name, Board.x(x), Board.y(x) + 45)
            }

            // the choices, the one under the pointer brighter
            val color = lastSelf./(factionColor).|("#ffe08a")
            g.lineCap = "round"
            lines.foreach { case (a, (p, q, bridge)) =>
                val on = hover.has(a)
                g.setLineDash(scalajs.js.Array[Double]())
                g.beginPath()
                g.moveTo(p.x, p.y)
                g.lineTo(q.x, q.y)
                g.strokeStyle = "rgba(0, 0, 0, 0.75)"
                g.lineWidth = on.?(24).|(19)
                g.stroke()
                g.strokeStyle = on.?("#ffffff").|(color)
                g.lineWidth = on.?(15).|(11)
                if (bridge) g.setLineDash(scalajs.js.Array[Double](14, 10))
                g.stroke()
            }
            g.setLineDash(scalajs.js.Array[Double]())
        }

        // the choice nearest a point on the canvas, if near enough
        def pick(e : dom.MouseEvent) : |[UserAction] = {
            val r = canvas.getBoundingClientRect()
            val x = cx - R + (e.clientX - r.left) / r.width * 2 * R
            val y = cy - R + (e.clientY - r.top) / r.height * 2 * R
            def dist(p : XY, q : XY) = {
                val dx = q.x - p.x
                val dy = q.y - p.y
                val t = (((x - p.x) * dx + (y - p.y) * dy) / (dx * dx + dy * dy)).clamp(0.0, 1.0)
                math.sqrt((p.x + t * dx - x) * (p.x + t * dx - x) + (p.y + t * dy - y) * (p.y + t * dy - y))
            }
            lines.map { case (a, (p, q, _)) => (a, dist(p, q)) }.sortBy(_._2).headOption.%(_._2 < 42)./(_._1)
        }

        var hover : |[UserAction] = None

        canvas.addEventListener("pointermove", (e : dom.PointerEvent) => {
            val p = pick(e)
            if (p != hover) {
                hover = p
                draw(hover)
            }
        })

        canvas.addEventListener("click", (e : dom.MouseEvent) => {
            e.stopPropagation()
            pick(e).foreach(a => onClick(a))
        })

        val what = lines.exists(_._2._3).?(lines.exists(_._2._3.not).?("road or bridge").|("bridge")).|("road")

        overlayPane.vis()
        overlayPane.attach.clear()

        val ol = overlayPane.attach.appendContainer(overlayFitX(Div(("Build a " + what + " from ").txt ~ h.elem ~ ": tap a highlighted edge".txt) ~ Content ~
            "Cancel".txt.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu).pointer.onClick.param(Nil)), resources, onClick)

        ol.attach match {
            case c : CommentsAttachmentPoint => c.parent.insertBefore(canvas, c.end)
            case c => c.parent.appendChild(canvas)
        }

        draw(None)
    }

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
        case "court-fold" => foldCourt(true)
        case "court-unfold" => foldCourt(false)

        case ("notifications", Some(f : Faction)) =>
            shown = $
            showNotifications($(f))

        case ("notifications", None) =>
            shown = $
            showNotifications(game.factions)

        case "seals" =>
            showOverlay(overlayScrollX(Div("Royal Seals".hlb) ~ Div(game.sealsToWin.hl ~ " of the " ~ game.allSeals.num.hl ~ " win the game.") ~
                game.allSeals./{ s =>
                    Div(OnClick(s, Image("seal:" + s.image, styles.sealImg, xlo.pointer)) ~ " " ~ s.elem ~ " " ~ game.seals.get(s)./(f => "held by " ~ f.elem).|("unclaimed".txt) ~ Break ~ SealText.of(s).spn(styles.small))
                }.merge), onClick)

        // a player's seals, from its panel: tapping one opens it
        case ("seals", f : Faction) =>
            val held = game.sealsOf(f)
            showOverlay(overlayScrollX(Div(f.elem ~ " holds " ~ held.num.hlb ~ " of the " ~ game.sealsToWin.hl ~ " Royal Seals that win") ~
                held.none.?(Div("No Royal Seals yet.")).|(Empty) ~
                held./{ s =>
                    Div(OnClick(s, Image("seal:" + s.image, styles.sealImg, xlo.pointer)) ~ " " ~ s.elem ~ Break ~ SealText.of(s).spn(styles.small))
                }.merge ~
                OnClick("seals", Div("All Royal Seals", xstyles.choice, xlo.pointer))), onClick)

        // a kind of unit, tapped on a player panel: its cost, movement, attack and where it can be recruited (2026-12-04, asked for)
        case ("unit", f : Faction, k : Kind) =>
            showOverlay(overlayScrollX(unitInfo(f, k)), onClick)

        // touch screens have no tooltips: what every icon on the panels means (the Icons button)
        case "legend" =>
            def line(i : Elem, s : String) = Div(i ~ " " ~ s.txt)
            showOverlay(overlayScrollX(Div("Icons".hlb) ~ Div(
                line(Icons("seal"), "Royal Seals held, against the number that wins (tap it for the seals)") ~
                line(Image("seal:" + Seal.companies.head.image, styles.ledgerSeal), "In the resource grid: a Trading Company the player holds, in its resource's place, with its stockpile in gold under the cards in hand") ~
                line(Icons("cards"), "Cards in hand") ~
                line(Icons("trade"), "Cards paid for one in trade") ~
                line(Icons("war-card"), "War cards left") ~
                line(Icons("peace"), "At peace") ~
                line(Icons("war"), "Gentleman's War, with the player shown after it") ~
                line(Icons("boar"), "Boar's War, with the player shown after it") ~
                line(Icons("end-turn"), "Beside a war: attacks from the next turn") ~
                line(Icons.piece("colony", game.setup.head), "Colonies") ~
                Kind.all./(k => line(Icons.piece(k.id, game.setup.head), k.name + " (tap it on a panel for its cost, movement, attack and recruiting)")).merge ~
                Resource.all./(r => line(Image("die:" + r.id, styles.icon), r.name)).merge, styles.legend)), onClick)

        case TutorialLessonView(n) =>
            showOverlay(overlayScrollX(tutorialLesson(n)).onClick, onClick)

        // a seal, Leader or Lore tapped on a player panel comes with the panel's own "reference" (2026-12-04: a seal tap did nothing)
        case "reference" :: x :: Nil =>
            onClick(x)

        case "reference" =>
            showOverlay(overlayFitX(Image("card:reference", styles.artwork)), onClick)

        case l : Leader =>
            showOverlay(overlayFitX(Image("leader:" + game.leaderImage(l), styles.zoomCard)), onClick)

        case l : Lore =>
            showOverlay(overlayFitX(Image("lore:" + game.loreImage(l), styles.zoomCard)), onClick)

        // a court card: the card, where it is and who courts it
        case c : CourtCard =>
            val where = game.charterOwner(c)./(o => "Secured by " ~ o.elem ~ game.holds(o, c).not.?(" (vacant: no Ambassador of theirs staffs it)".txt).|(Empty) ~ ".")
                .|(game.courtRow.has(c).?("In the court row.".txt).|("Not in play.".txt))
            val on = game.envoysOn(c).groupBy(_.faction).toList.sortBy(x => game.setup.indexOf(x._1))./{ case (e, l) => (Image("piece:ambassador-" + e.id, styles.piece, e.name) ~ " " ~ l.num.hlb ~ " " ~ e.elem).spn(xlo.nowrap) : Elem }
            showOverlay(overlayScrollX(Image("court:" + c.image, styles.courtZoom) ~ Div(where) ~ on.some./(l => Div("Ambassadors on it: ".txt ~ l.join(", "))).|(Empty)), onClick)

        // a seal (on a player panel, in the Royal Seals list): what it is, who holds it and how they got it, and how to take it
        case s : Seal =>
            showOverlay(overlayScrollX(Image("seal:" + s.image, styles.sealBig) ~ Div(s.elem) ~ Div(SealText.of(s).spn(styles.small)) ~ Break ~ sealDetails(s)), onClick)

        // a card tapped (in the hand, drawn) opens full screen; a second tap closes it
        case c : Card =>
            showOverlay(overlayFitX(Image("card:" + c.image, styles.zoomCard)), onClick)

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

    val tutorialTipsKey = "pincer.tutorial-tips-hidden"

    def tutorialTipsHidden : Boolean = try { hrf.web.Local.get(tutorialTipsKey, "") == "yes" } catch { case _ : Throwable => false }

    def hideTutorialTips(hide : Boolean) {
        try { hrf.web.Local.set(tutorialTipsKey, hide.?("yes").|("")) } catch { case _ : Throwable => }
        if (lastThen != null) ask(lastSelf, lastActions, lastThen)
    }

    // The tip for the choices offered (Tutorial.tip), or what the bot is doing, above the game's own notes
    def tutorialTip(self : |[Faction], aa : $[UserAction]) : $[ZOption] =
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

    override def preinfo(self : |[Faction], aa : $[UserAction]) = {
        val ii = currentGame.preinfo($, self, aa)
        tutorialTip(self, aa) ++ ii.any.??(convertActions(self, ii))
    }

    override def info(self : |[Faction], aa : $[UserAction]) = {
        val ii = currentGame.info($, self, aa)
        ii.any.??($(ZOption(Empty, Break)) ++ convertActions(self.of[Faction], ii)) ++
            tutorial.$(ZBasic(Break ~ Break, "Tutorial Lessons".hh, () => { onClick(TutorialLessonView(0)) }).copy(clear = false)) ++
            (tutorial && tutorialTipsHidden && currentGame.isOver.not).$(ZBasic(Break, "Show tutorial tips".hh, () => { hideTutorialTips(false) }).copy(clear = false)) ++
            $(ZBasic(Break ~ Break, Icons("seal") ~ "Royal Seals".hh, () => { onClick("seals") }).copy(clear = false)) ++
            $(ZBasic(Break ~ Break, Icons("list") ~ "Icons".hh, () => { onClick("legend") }).copy(clear = false)) ++
            (currentGame.isOver && hrf.HRF.flag("replay").not).$(
                ZBasic(Break ~ Break ~ Break, "Save Replay As File".hh, () => {
                    showOverlay(overlayScrollX("Saving Replay...".hl.div).onClick, null)

                    callbacks.saveReplay {
                        overlayPane.invis()
                        overlayPane.clear()
                    }
                }).copy(clear = false)
            ) ++
            $(ZBasic(Break ~ Break, Icons("notifications") ~ "Notifications".spn, () => { onClick("notifications", self) }).copy(clear = false)).%(_ => self.any || game.isOver) ++
            $(ZBasic(Break ~ Break, Icons("interface") ~ "Interface".spn, () => { callbacks.editSettings { updateStatus() } }).copy(clear = false)) ++
            $(ZBasic(Break ~ Break, Icons("list") ~ "Notes".spn, () => { callbacks.notes() }).copy(clear = false)).%(_ => callbacks.canNotes) ++
            $(ZBasic(Break ~ Break, Icons("bug") ~ "Report a Bug".spn, () => { callbacks.reportBug() }).copy(clear = false)).%(_ => callbacks.canReportBug) ++
            $(ZBasic(Break ~ Break, Icons("home") ~ "Main Menu".spn, () => { callbacks.returnToTitle() }).copy(clear = false)).%(_ => callbacks.canReturnToTitle) ++
            $(ZBasic(Break ~ Break, "My Online Games".spn, () => { callbacks.myGames() }).copy(clear = false)).%(_ => callbacks.canMyGames) ++
            // "Resign", last: ends an online game for everyone, the player losing (Callbacks.resign; 2026-12-11)
            $(ZBasic(Break ~ Break, "Resign".spn, () => { callbacks.resign(currentGame) }).copy(clear = false)).%(_ => callbacks.canResign)
    }

    var shown : $[Notification] = $
    var primed = false

    override def showNotifications(self : $[F]) : Unit = {
        // a game loaded or replayed shows only what comes after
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

    // the players looking at this screen: the one asked, or while waiting this browser's own (none for spectators)
    var viewers : $[Faction] = $

    def look(l : $[Faction]) {
        if (l != viewers) {
            viewers = l
            if (game.states.nonEmpty)
                updateStatus()
        }
    }

    override def wait(self : $[F], factions : $[F], message : Elem) {
        lastActions = $
        lastThen = null

        look(self)

        showNotifications(self)

        super.wait(self, factions, message)
    }

    // a long list of hexes is folded, as they are all highlighted on the map, until it is asked for
    val foldFrom = 9
    var unfolded = false
    var folded = false
    var unfold : () => Unit = () => {}

    override def convertActions(faction : |[F], actions : $[UserAction], then : UserAction => Unit = null) : $[ZOption] = {
        val l = actions.%(a => a.unwrap.is[HexKey] && a.is[Unavailable].not && a.is[Hidden].not)

        // roads and bridges are picked on the map, a hex and then its edge (roadZoom), unless the list is asked for
        val roads = l.exists(a => a.unwrap.is[BuildRoadAction] || a.unwrap.is[BuildBridgeAction])

        val fold = then != null && unfolded.not && (roads || l./(_.unwrap.as[HexKey].get.hex).distinct.num >= foldFrom)

        if (then != null && fold != folded) {
            folded = fold
            drawMap()
        }

        if (fold.not)
            super.convertActions(faction, actions, then)
        else
            ZOption(Div(l.head.question(currentGame))(xlo.fullwidth), Div(Icons("hex") ~ roads.?("Tap a highlighted hex on the map, then the edge to build on".txt).|("Tap a highlighted hex on the map".txt), xstyles.info, xstyles.xx, xstyles.thu, xlo.fullwidth)) ::
            ZOption(Div(l.head.question(currentGame))(xlo.fullwidth), OnClick(Div(Icons("list") ~ "Show the " ~ l.num.hl ~ " choices as a list", $(xstyles.choice, xstyles.xx, xstyles.thu, xlo.pointer, xlo.fullwidth) ++ faction./(f => elem.borders.get(f)).$)), _ => {
                unfolded = true
                unfold()
            }, false) ::
            super.convertActions(faction, actions.diff(l), then)
    }

    override def ask(faction : |[F], actions : $[UserAction], then : UserAction => Unit) {
        lastActions = actions
        lastThen = then
        listedHexes = $
        highlightHex = None
        unfolded = false
        unfold = () => ask2(faction, actions, then)

        showNotifications(faction.$)

        viewers = faction.$

        updateStatus()

        ask2(faction, actions, then)
    }

    def ask2(faction : |[F], actions : $[UserAction], then : UserAction => Unit) {
        super.ask(faction, actions, a => {
            clearOverlay()
            lastActions = $
            listedHexes = $
            then(a)
        })
    }

    override def styleAction(faction : |[Faction], actions : $[UserAction], a : UserAction, unavailable : Boolean, view : |[Any]) = {
        val card = view.exists(_.is[Card]) || view.exists(_.is[Seal])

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

object SealText {
    def of(s : Seal) : String = s match {
        case FoundersOath => "First to found 2 colonies after the starting one. Choose either die at every harvest. Stolen by an enemy occupying all your colonies."
        case MaritimeExchange => "First to build 2 ports. Your ports keep their trade bonus while blockaded. Stolen by an enemy blockading all your ports."
        case StonewallSociety => "First to build 2 forts. Repair a damaged fort at once, even on another player's turn (as your Counter-Action). Stolen when all your forts are destroyed."
        case CrossroadsGuild => "First to complete 2 road networks. Revive units with any resource cards. Stolen when all your road networks are cut off."
        case c : Company => "Trading company for " + c.resource.name + ": founded with 5 " + c.resource.name + " from a colony on its terrain" + (c.resource == Fish).?(" (a port, for Fish)").|("") + ". Others trading for " + c.resource.name + " pay you instead of the bank. Forcible buyout with more cards than its stockpile."
        case RoyalMusket => "Most captures by Musketeers. Your musketeers may attack while injured."
        case MountedVanguard => "Most captures by Cavalry. Your cavalry moves up to 3."
        case BlackPowderVolley => "Most captures by Cannons. Your cannons may attack twice a turn."
        case NavalSupremacy => "Most captures by Frigates. Your frigates may be revived at once, at the normal cost."
        case CabinetNoir => "Most hostage Ambassadors held, at least 1 (the Embassy module's Court). Ransom: give back any captive to its owner for " + Court.ransom + " resource cards of your choice from the bank."
    }
}
