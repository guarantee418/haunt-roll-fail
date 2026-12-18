package nort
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

import nort.elem._

import hrf.ui.again._
import hrf.ui.sprites._

import hrf.tracker4.implicits._

import scalajs.js.timers.setTimeout


object UI extends BaseUI {
    val mmeta = Meta

    def create(uir : ElementAttachmentPoint, arity : Int, options : $[hrf.meta.GameOption], resources : Resources, title : String, callbacks : hrf.Callbacks) = new UI(uir, arity, options, resources, callbacks)
}

class UI(val uir : ElementAttachmentPoint, arity : Int, val options : $[hrf.meta.GameOption], val resources : Resources, callbacks : hrf.Callbacks) extends MapGUI {
    // Adset: a player shows as their clan once drafted
    def factionElem(p : Player) : Elem = p match {
        case f : Faction => f.name.styled(colorOf(f))
        case p => currentGame.?./~(_.ptf.get(p))./(f => f.name.styled(colorOf(f))).|(p.as[Seat]./(_.elem).|(Empty))
    }

    // The style of the color a clan's player picked
    def colorOf(f : Faction) : Style = elem.styles.get(game.colors.get(f)./(c => c : Styling).|(f))

    val statuses = 1.to(arity)./(i => newPane("status-" + i, Content, styles.status, styles.fstatus, ExternalStyle("hide-scrollbar")))

    val background = new OrderedLayer
    // the pieces stay upright when the board is turned (mapTurn), the board art among them (fog, arrows, icons) turns with it
    val pieces = new OrderedLayer(true)

    // Scene units per map tile
    val T = 948.0
    val margins = Margins(60, 60, 60, 60)
    zoomBase = 0

    // Scene size, updated with the map
    var sceneWidth = 3 * T
    var sceneHeight = 3 * T

    // Zoom from half size to about six times; the map can be dragged until its middle reaches the edge
    override def adjustCenterZoomX() {
        zoomBase = zoomBase.clamp(zoomMin, zoomMax)

        dX = dX.clamp(-sceneWidth / 2, sceneWidth / 2)
        dY = dY.clamp(-sceneHeight / 2, sceneHeight / 2)
    }

    // Pan and zoom: MapGUI's mapControl (PanZoom in grey.scala, made from what was here, 2026-12-08), up to about six times
    override def zoomMin : Double = -990
    override def zoomMax : Double = 2560

    // The board turned by quarter turns clockwise (asked for on 2026-12-10): the tiles and their art turn, the pieces stay upright
    // (Scene's turn, `pieces` a standing layer); display only, remembered in the browser for each online game
    def turnKey = hrf.HRF.lobby.%(_ => hrf.HRF.replay.not)./(Meta.settingsKey + ".map-turn." + _)

    var mapTurn : Int = try { turnKey./(k => hrf.web.Local.get(k, "0").toInt).|(0) } catch { case _ : Throwable => 0 }

    def setTurn(t : Int) {
        mapTurn = ((t % 4) + 4) % 4
        try { turnKey.foreach(k => hrf.web.Local.set(k, mapTurn.toString)) } catch { case _ : Throwable => }
    }

    // Turn the board keeping the board point at the middle of the map in the middle
    def turnMap(by : Int) {
        val node = mapSmall.attach.parent
        val r = node.getBoundingClientRect()
        val c = XY(r.left + r.width / 2, r.top + r.height / 2)
        val before = mapControl.scene(c, zoom, dX, dY)

        setTurn(mapTurn + by)

        drawMap()

        for (p <- before ; q <- mapControl.scene(c, zoom, 0, 0)) {
            dX = q.x - p.x
            dY = q.y - p.y
        }

        drawMap()
    }

    // Buttons over the map's bottom right corner: zoom in and out (magnifying glasses), turn the board left and right,
    // arrows to move the map, and the middle one to reset the view; the one in the corner folds them
    // all away (and back), remembered in the browser
    object mapButtons {
        val node = mapSmall.attach.parent

        def svg(body : String) = "<svg viewBox='0 0 24 24' width='70%' height='70%' fill='none' stroke='#dddddd' stroke-width='2.4' stroke-linecap='round' stroke-linejoin='round'>" + body + "</svg>"

        val glass = "<circle cx='10' cy='10' r='6.5'/><line x1='15' y1='15' x2='21' y2='21'/>"
        val plus = glass + "<line x1='7' y1='10' x2='13' y2='10'/><line x1='10' y1='7' x2='10' y2='13'/>"
        val minus = glass + "<line x1='7' y1='10' x2='13' y2='10'/>"
        def arrow(r : Int) = "<g transform='rotate(" + r + " 12 12)'><polyline points='6,14 12,8 18,14'/></g>"
        val turnRight = "<path d='M5 12 A7 7 0 1 1 12 19'/><polyline points='15,16 12,19 15,22'/>"
        val turnLeft = "<path d='M19 12 A7 7 0 1 0 12 19'/><polyline points='9,16 12,19 9,22'/>"
        val reset = "<rect x='6' y='6' width='12' height='12' rx='1.5'/><line x1='12' y1='9' x2='12' y2='15'/><line x1='9' y1='12' x2='15' y2='12'/>"
        // Folding: an arrow into the corner; folded, the four arrows of a move cross
        val fold = "<line x1='6' y1='6' x2='17' y2='17'/><polyline points='17,9 17,17 9,17'/>"
        val unfold = "<polyline points='9,5 12,2 15,5'/><polyline points='9,19 12,22 15,19'/><polyline points='5,9 2,12 5,15'/><polyline points='19,9 22,12 19,15'/><line x1='12' y1='2' x2='12' y2='22'/><line x1='2' y1='12' x2='22' y2='12'/>"

        def foldKey = Meta.settingsKey + ".map-buttons-folded"

        // Until a player folds or unfolds them, they start folded on a phone, where the seven buttons covered a third of the map's width
        var folded : Boolean = try { hrf.web.Local.get(foldKey, "") match {
            case "yes" => true
            case "no" => false
            case _ => min(dom.window.innerWidth, dom.window.innerHeight) < 600
        } } catch { case _ : Throwable => false }

        var buttons : $[dom.html.Div] = $

        val box = dom.document.createElement("div").asInstanceOf[dom.html.Div]
        box.style.position = "absolute"
        box.style.right = "1.2vmin"
        box.style.bottom = "1.2vmin"
        box.style.zIndex = "10"
        box.style.display = "grid"
        box.style.setProperty("grid-template-columns", "repeat(3, max(4.6vmin, 36px))")
        box.style.setProperty("grid-auto-rows", "max(4.6vmin, 36px)")
        box.style.setProperty("gap", "0.5vmin")
        box.style.setProperty("touch-action", "manipulation")

        // An arrow shows more of the map on its side, by a quarter of the pane
        def pan(fx : Double, fy : Double) {
            val r = node.getBoundingClientRect()
            val c = XY(r.left + r.width / 2, r.top + r.height / 2)
            val t = XY(c.x + fx * r.width / 4, c.y + fy * r.height / 4)

            for (a <- mapControl.scene(c, zoom, 0, 0) ; b <- mapControl.scene(t, zoom, 0, 0)) {
                dX -= b.x - a.x
                dY -= b.y - a.y
            }

            drawMap()
        }

        def zoomBy(d : Double) {
            val r = node.getBoundingClientRect()
            val c = XY(r.left + r.width / 2, r.top + r.height / 2)
            mapControl.zoomAt(c, c, zoomBase + d)
        }

        def button(icon : String, title : String, col : Int, row : Int)(action : => Unit) : dom.html.Div = {
            val b = dom.document.createElement("div").asInstanceOf[dom.html.Div]
            b.innerHTML = svg(icon)
            b.title = title
            b.style.setProperty("grid-column", col.toString)
            b.style.setProperty("grid-row", row.toString)
            b.style.display = "flex"
            b.style.setProperty("align-items", "center")
            b.style.setProperty("justify-content", "center")
            b.style.background = "#222222c0"
            b.style.border = "1px solid #aaaaaa80"
            b.style.borderRadius = "0.8vmin"
            b.style.cursor = "pointer"
            b.style.setProperty("user-select", "none")

            // Don't let the map take these as drags or clicks on it
            b.onpointerdown = (e : dom.PointerEvent) => e.stopPropagation()
            b.onpointerup = (e : dom.PointerEvent) => e.stopPropagation()
            b.onwheel = (e : dom.WheelEvent) => e.stopPropagation()
            b.ontouchmove = (e : dom.TouchEvent) => e.stopPropagation()
            b.onclick = (e : dom.MouseEvent) => {
                e.stopPropagation()
                action
            }

            box.appendChild(b)
            buttons :+= b
            b
        }

        button(plus, "Zoom in", 1, 1)(zoomBy(350))
        button(minus, "Zoom out", 3, 1)(zoomBy(-350))
        button(turnLeft, "Turn the board left", 1, 2)(turnMap(-1))
        button(arrow(0), "Move up", 2, 2)(pan(0, -1))
        button(turnRight, "Turn the board right", 3, 2)(turnMap(1))
        button(arrow(270), "Move left", 1, 3)(pan(-1, 0))
        button(reset, "Reset the view", 2, 3) { zoomBase = 0 ; dX = 0 ; dY = 0 ; setTurn(0) ; drawMap() }
        button(arrow(90), "Move right", 3, 3)(pan(1, 0))
        button(arrow(180), "Move down", 2, 4)(pan(0, 1))

        val toggle = button(fold, "Hide the map buttons", 3, 4)(toggleFold())

        // Folded, only the toggle is left, in the corner
        def show() {
            buttons.but(toggle).foreach(_.style.display = folded.?("none").|("flex"))
            box.style.setProperty("grid-template-columns", folded.?("max(4.6vmin, 36px)").|("repeat(3, max(4.6vmin, 36px))"))
            toggle.style.setProperty("grid-column", folded.?("1").|("3"))
            toggle.style.setProperty("grid-row", folded.?("1").|("4"))
            toggle.innerHTML = svg(folded.?(unfold).|(fold))
            toggle.title = folded.?("Show the map buttons").|("Hide the map buttons")
        }

        def toggleFold() {
            folded = folded.not
            try { hrf.web.Local.set(foldKey, folded.?("yes").|("no")) } catch { case _ : Throwable => }
            show()
        }

        show()

        node.appendChild(box)
    }

    mapButtons

    class Highlights {
        var coordinates : |[XY] = None
        var target : $[Any] = $
    }

    var highlight = new Highlights

    def processRightClick(target : $[Any], xy : XY) {
        lastActions.of[Cancel].single.foreach(onClick)
    }

    def processHighlight(target : $[Any], xy : XY) {
        highlight.coordinates = |(xy)
        highlight.target = target

        mapSmall.attach.parent.style.cursor = (clickable(target).any || pieceInfo(target).any).?("pointer").|("default")
    }

    // The piece on top where the map was tapped (a creature, Blainn, a Raid card, a warchief or a clan token), whose card or info opens when the tap does nothing else
    def pieceInfo(target : $[Any]) : |[Any] = target.headOption.%(x => x.is[Card] || x.is[WarchiefInfo] || x.is[ClanAbilityInfo] || x.is[GearTokenInfo] || x.is[TileAbilityInfo] || x.is[TownHallInfo] || x.is[FameUpgradesView])

    // The single offered action a click on the map stands for (the cross on a building or tile being confirmed cancels)
    def clickable(target : $[Any]) : |[UserAction] = {
        target.foreach { t =>
            if (t == CancelMark)
                return lastActions.of[Cancel].single
            val l = lastActions.%(a => a.unwrap.as[MapTarget].exists(_.target == t))
            if (l.num == 1)
                return l.headOption
        }
        None
    }

    def processTargetClick(target : $[Any], xy : XY) {
        clickable(target).orElse(pieceInfo(target)).foreach(onClick)
    }

    // Rotated tile images, made once
    val rotated = scala.collection.mutable.Map[(String, Int), hrf.ui.sprites.Image]()

    // Turned as it is drawn, not into a canvas per tile and rotation: a PC version map's dozens of turned tiles took more
    // canvas memory than a phone gives, and every canvas after that drew nothing, the turned tiles, the tints and the fog of
    // war (2026-11-14: only the unturned tiles showed, his own home black and the enemy's in plain view)
    def tileImage(tile : String, r : Int) : hrf.ui.sprites.Image = rotated.getOrElseUpdate((tile, r % 4), new RawImageTurned(img("tile-" + tile), r % 4))

    // How big a building is drawn: its space's printed octagon, so a large building fills its large space
    val smallBuilding = 190.0
    val largeBuilding = 240.0
    def buildingSize(b : Building) = b.large.?(largeBuilding).|(smallBuilding)

    def at(image : String, size : Double, alpha : Double = 1.0) : ImageRect = ImageRect(new RawImage(img(image)), Rectangle(-size / 2, -size / 2, size, size), alpha)

    // Territory tints: an area's mask (webp2/nort/images/tile/mask/) filled with a colour and turned with its tile, made once
    val tints = scala.collection.mutable.Map[(String, String, Int, String), hrf.ui.sprites.Image]()

    def tint(tile : String, area : String, r : Int, color : String) : |[hrf.ui.sprites.Image] = {
        val key = (tile, area, r % 4, color)

        if (tints.contains(key).not) {
            val m = img("mask-" + tile + "-" + area)

            // Not loaded yet; try again on the next drawing
            if (m.complete.not || m.width == 0)
                return None

            val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
            canvas.width = m.width
            canvas.height = m.height

            val c = new CanvasImage(canvas)
            val g = c.context
            g.translate(m.width / 2, m.height / 2)
            g.rotate(math.Pi / 2 * (r % 4))
            g.translate(-m.width / 2, -m.height / 2)
            g.drawImage(m, 0, 0)
            g.setTransform(1, 0, 0, 1, 0, 0)
            g.globalCompositeOperation = "source-in"
            g.fillStyle = color
            g.fillRect(0, 0, m.width, m.height)

            // The resource icons and the printed building space frames stay untinted
            // (some masks only partly leave the icons out)
            g.translate(m.width / 2, m.height / 2)
            g.rotate(math.Pi / 2 * (r % 4))
            g.translate(-m.width / 2, -m.height / 2)
            g.scale(m.width, m.height)
            g.globalCompositeOperation = "destination-out"
            g.fillStyle = "black"
            g.beginPath()
            TileIcons.icons.get(tile).|($).foreach { i =>
                g.moveTo(i.x + i.r, i.y)
                g.arc(i.x, i.y, i.r, 0, 2 * math.Pi)
            }
            // and the centrepiece of a tile with a rule of its own (the Vedrfolnir eagle, ...)
            TileAbilities.features.get(tile).foreach { i =>
                g.moveTo(i.x + i.r, i.y)
                g.arc(i.x, i.y, i.r, 0, 2 * math.Pi)
            }
            // and the printed fame icons (the Ruins' and the Dens' crowns, ...)
            TileAbilities.fame.get(tile).|($).foreach { i =>
                g.moveTo(i.x + i.r, i.y)
                g.arc(i.x, i.y, i.r, 0, 2 * math.Pi)
            }
            Tiles.byId(tile).areas./~(_.spaces).foreach { s =>
                if (s.kind == LargeSpace) {
                    val (h, c) = (0.145, 0.065)
                    g.moveTo(s.x - h + c, s.y - h)
                    g.lineTo(s.x + h - c, s.y - h)
                    g.lineTo(s.x + h, s.y - h + c)
                    g.lineTo(s.x + h, s.y + h - c)
                    g.lineTo(s.x + h - c, s.y + h)
                    g.lineTo(s.x - h + c, s.y + h)
                    g.lineTo(s.x - h, s.y + h - c)
                    g.lineTo(s.x - h, s.y - h + c)
                    g.closePath()
                }
                else
                    g.rect(s.x - 0.117, s.y - 0.117, 0.234, 0.234)
            }
            g.fill()
            g.setTransform(1, 0, 0, 1, 0, 0)

            tints(key) = c
        }

        tints.get(key)
    }

    // PC version: the fog of war over an area, its mask in black with the resource icons on it (the masks' holes) filled too, turned
    // with its tile, made once; and a whole tile's
    val fogs = scala.collection.mutable.Map[(String, String, Int), hrf.ui.sprites.Image]()
    val fogsFailed = scala.collection.mutable.Set[(String, String, Int)]()
    val fogColor = "#0b0d10"

    def fogImage(tile : String, area : String, r : Int) : |[hrf.ui.sprites.Image] = {
        val key = (tile, area, r % 4)

        if (fogsFailed.contains(key))
            return None

        if (fogs.contains(key).not) {
            val m = img("mask-" + tile + "-" + area)

            if (m.complete.not || m.width == 0)
                return None

            val (w, h) = (m.width, m.height)

            // Unturned: the mask, and each icon hole whose rim is this area's
            val flat = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
            flat.width = w
            flat.height = h
            val f = flat.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
            f.drawImage(m, 0, 0)
            val data = f.getImageData(0, 0, w, h).data
            def opaque(x : Double, y : Double) = {
                val (px, py) = ((x * w).toInt, (y * h).toInt)
                px >= 0 && py >= 0 && px < w && py < h && data((py * w + px) * 4 + 3) > 128
            }
            f.globalCompositeOperation = "source-in"
            f.fillStyle = fogColor
            f.fillRect(0, 0, w, h)
            f.globalCompositeOperation = "source-over"
            TileIcons.icons.get(tile).|($).foreach { i =>
                val rim = $(0, 1, 2, 3, 4, 5, 6, 7)./(k => k * math.Pi / 4)./(t => opaque(i.x + math.cos(t) * i.r * 1.25, i.y + math.sin(t) * i.r * 1.25))
                if (rim.count(x => x) >= 4) {
                    f.beginPath()
                    f.arc(i.x * w, i.y * h, i.r * w * 1.08, 0, 2 * math.Pi)
                    f.fill()
                }
            }

            val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
            canvas.width = w
            canvas.height = h
            val c = new CanvasImage(canvas)
            val g = c.context
            g.translate(w / 2, h / 2)
            g.rotate(math.Pi / 2 * (r % 4))
            g.translate(-w / 2, -h / 2)
            g.drawImage(flat, 0, 0)
            g.setTransform(1, 0, 0, 1, 0, 0)
            // (the unturned one's memory back at once)
            flat.width = 0

            // A canvas the browser had no memory for stays blank: no fog then, and the tile is covered whole instead
            val drawn = c.data.data
            if (0.until(drawn.length / 4).exists(k => drawn(k * 4 + 3) > 0))
                fogs(key) = c
            else
                fogsFailed += key
        }

        fogs.get(key)
    }

    // An image, not a canvas, so it shows even when the phone has no canvas memory left
    lazy val fogSquare : hrf.ui.sprites.Image = new RawImage(img("tile-fog"))

    // The "i" on a tile with a rule of its own (TileAbilities), drawn once: a dark disc with a light ring and a serif i
    lazy val abilityBadge : hrf.ui.sprites.Image = {
        val n = 128
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = n
        canvas.height = n
        val c = new CanvasImage(canvas)
        val g = c.context
        g.beginPath()
        g.arc(n / 2, n / 2, n / 2 - 6, 0, 2 * math.Pi)
        g.fillStyle = "#1d3557"
        g.fill()
        g.lineWidth = 8
        g.strokeStyle = "#f1e9d2"
        g.stroke()
        g.fillStyle = "#f1e9d2"
        g.font = "bold italic 92px Georgia, 'Times New Roman', serif"
        g.textAlign = "center"
        g.textBaseline = "middle"
        g.fillText("i", n / 2, n / 2 + 4)
        c
    }

    // Tint per player colour: the player's colour, as opaque as the player's Territories setting
    def tintOf(c : PlayerColor) : (String, Double) =
        (c.hex, callbacks.settings.has(CustomTerritoryColor).??(callbacks.settings.collectFirst { case TerritoryOpacity(x, p) if x == c => p }).|(50) / 100.0)

    // Border dashes of the closed territories a player controls: the player's colour, as their territories and name
    def lineOf(c : PlayerColor) : String = c.hex

    // The two lines beside a Rough border's dashes
    val roughRail = "#ffd21f"
    val roughRailOnYellow = "#ffffff"

    // A border's dashes in its sides' colours (alternating when both sides have one), rails beside a Rough one,
    // turned with its tile; in scene units from the tile's top left corner, drawn at half size, made once
    val lineImages = scala.collection.mutable.Map[(String, Int, Int, String, String, |[String]), (hrf.ui.sprites.Image, Rectangle)]()

    def lineImage(tile : String, r : Int, n : Int, ca : String, cb : String, rail : |[String]) : (hrf.ui.sprites.Image, Rectangle) = {
        val key = (tile, r % 4, n, ca, cb, rail)

        if (lineImages.size > 400)
            lineImages.clear()

        lineImages.getOrElseUpdate(key, {
            val line = BorderLines.lines(tile)(n)

            def turn(x : Double, y : Double) = {
                val (rx, ry) = game.board.rotate(x, y, r)
                (rx * T, ry * T)
            }

            // Each dash's centre line, from the end that comes first along the border
            val bars = line.dashes.map(d => ($(turn(d.x0, d.y0), turn(d.x1, d.y1), turn(d.x2, d.y2)), d.width * T))

            def dist(a : (Double, Double), b : (Double, Double)) = math.sqrt((a._1 - b._1) * (a._1 - b._1) + (a._2 - b._2) * (a._2 - b._2))

            val ordered = bars.zipWithIndex.map { case ((ps, w), i) =>
                val prev = (i > 0).?(bars(i - 1)._1(1))
                val next = (i < bars.num - 1).?(bars(i + 1)._1(1))
                val flip = prev./(p => dist(ps(0), p) > dist(ps(2), p)).|(next./(p => dist(ps(2), p) > dist(ps(0), p)).|(false))
                (flip.?(ps.reverse).|(ps), w)
            }

            // The rails follow the dashes, broken where the border has a gap (a lake, a junction)
            val runs = ordered.foldLeft(List[List[(Double, Double)]]()) { case (acc, (ps, _)) =>
                if (acc.none || dist(acc.last.last, ps.head) > 0.06 * T) acc :+ ps
                else acc.dropRight(1) :+ (acc.last ++ ps)
            }

            val offset = 26.0
            val margin = 40.0
            val all = ordered.flatMap(_._1)
            val x0 = all.map(_._1).min - margin
            val y0 = all.map(_._2).min - margin
            val x1 = all.map(_._1).max + margin
            val y1 = all.map(_._2).max + margin
            val k = 0.5

            val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
            canvas.width = ((x1 - x0) * k).ceil.toInt.max(1)
            canvas.height = ((y1 - y0) * k).ceil.toInt.max(1)

            val c = new CanvasImage(canvas)
            val g = c.context
            g.scale(k, k)
            g.translate(-x0, -y0)
            g.lineJoin = "round"

            // Dotted, with a dark rim so they show on the light art
            rail.foreach { color =>
                g.lineCap = "round"
                g.setLineDash(scalajs.js.Array[Double](0.01, 28))

                runs.foreach { ps =>
                    // Each point moved along the normal of the way through it
                    def side(s : Int) = ps.indices.toList.map { i =>
                        val (ax, ay) = ps((i - 1).max(0))
                        val (bx, by) = ps((i + 1).min(ps.num - 1))
                        val l = math.sqrt((bx - ax) * (bx - ax) + (by - ay) * (by - ay)).max(0.001)
                        (ps(i)._1 - (by - ay) / l * offset * s, ps(i)._2 + (bx - ax) / l * offset * s)
                    }

                    $(1, -1).foreach { s =>
                        val q = side(s)
                        $(("rgba(40,25,0,0.8)", 22.0), (color, 15.0)).foreach { case (stroke, width) =>
                            g.strokeStyle = stroke
                            g.lineWidth = width
                            g.beginPath()
                            g.moveTo(q.head._1, q.head._2)
                            q.drop(1).foreach { case (x, y) => g.lineTo(x, y) }
                            g.stroke()
                        }
                    }
                }

                g.setLineDash(scalajs.js.Array[Double]())
            }

            g.lineCap = "butt"

            ordered.zipWithIndex.foreach { case ((ps, w), i) =>
                // A pixel longer and wider, to cover the art's dash
                val (ax, ay) = ps(0)
                val (bx, by) = ps(2)
                val l = math.sqrt((bx - ax) * (bx - ax) + (by - ay) * (by - ay)).max(0.001)
                val ex = (bx - ax) / l * 1.5
                val ey = (by - ay) / l * 1.5

                g.strokeStyle = (i % 2 == 0).?(ca).|(cb)
                g.lineWidth = w + 2
                g.beginPath()
                g.moveTo(ax - ex, ay - ey)
                g.lineTo(ps(1)._1, ps(1)._2)
                g.lineTo(bx + ex, by + ey)
                g.stroke()
            }

            (c, Rectangle(x0, y0, x1 - x0, y1 - y0))
        })
    }

    // Solid rails beside a wall (an impassable border's orange line), turned with its tile, like lineImage
    def wallImage(tile : String, r : Int, n : Int, rail : String) : (hrf.ui.sprites.Image, Rectangle) = {
        val key = (tile + "/wall", r % 4, n, rail, rail, |(rail))

        if (lineImages.size > 400)
            lineImages.clear()

        lineImages.getOrElseUpdate(key, {
            val runs = BorderLines.walls(tile)(n).runs./(_./ { case (x, y) =>
                val (rx, ry) = game.board.rotate(x, y, r)
                (rx * T, ry * T)
            })

            val offset = 33.0
            val margin = 50.0
            val all = runs.flatten
            val x0 = all.map(_._1).min - margin
            val y0 = all.map(_._2).min - margin
            val x1 = all.map(_._1).max + margin
            val y1 = all.map(_._2).max + margin
            val k = 0.5

            val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
            canvas.width = ((x1 - x0) * k).ceil.toInt.max(1)
            canvas.height = ((y1 - y0) * k).ceil.toInt.max(1)

            val c = new CanvasImage(canvas)
            val g = c.context
            g.scale(k, k)
            g.translate(-x0, -y0)
            g.lineJoin = "round"
            g.lineCap = "round"

            runs.foreach { ps =>
                // Each point moved along the normal of the way through it
                def side(s : Int) = ps.indices.toList.map { i =>
                    val (ax, ay) = ps((i - 1).max(0))
                    val (bx, by) = ps((i + 1).min(ps.num - 1))
                    val l = math.sqrt((bx - ax) * (bx - ax) + (by - ay) * (by - ay)).max(0.001)
                    (ps(i)._1 - (by - ay) / l * offset * s, ps(i)._2 + (bx - ax) / l * offset * s)
                }

                $(1, -1).foreach { s =>
                    val q = side(s)
                    $(("rgba(40,25,0,0.8)", 16.0), (rail, 10.0)).foreach { case (stroke, width) =>
                        g.strokeStyle = stroke
                        g.lineWidth = width
                        g.beginPath()
                        g.moveTo(q.head._1, q.head._2)
                        q.drop(1).foreach { case (x, y) => g.lineTo(x, y) }
                        g.stroke()
                    }
                }
            }

            (c, Rectangle(x0, y0, x1 - x0, y1 - y0))
        })
    }

    // Invaded, waiting for its fight
    val contestedTint = ("#8c8c8c", 0.45)

    // The fight being resolved, like Root's red cloud
    val battleTint = ("#ff3f9f", 0.42)

    // Free ground for tokens, from TileGrid: the area and clutter (0-9) at a map point in tile units;
    // none inside an impassable ring (a Wastelands camp, Naströnd, a central lake or volcano)
    def cellAt(fx : Double, fy : Double) : |[(AreaRef, Int)] = {
        val x = math.floor(fx).toInt
        val y = math.floor(fy).toInt

        game.board.at(x, y).flatMap { p =>
            TileGrid.cells.get(p.tile).flatMap { rows =>
                val n = TileGrid.size
                // Back to the unturned tile
                val (lx, ly) = game.board.rotate(fx - x, fy - y, 4 - p.r % 4)
                val ch = rows((ly * n).toInt.clamp(0, n - 1))((lx * n).toInt.clamp(0, n - 1))
                val g = TileGrid.groups.indexWhere(_.contains(ch))
                (g >= 0).?((AreaRef(x, y, p.spec.areas(g).id), TileGrid.groups(g).indexOf(ch)))
            }
        }
    }

    // The centres of a territory's grid cells, in tile units
    def cells(t : Territory) : $[(Double, Double)] = t.areas./~{ a =>
        val p = game.board.at(a.x, a.y).get
        val g = p.spec.areas.indexWhere(_.id == a.id)
        val n = TileGrid.size
        val rows = TileGrid.cells(p.tile)

        0.until(n).$./~(cy => 0.until(n).$.%(cx => TileGrid.groups(g).contains(rows(cy)(cx)))./{ cx =>
            val (x, y) = game.board.rotate((cx + 0.5) / n, (cy + 0.5) / n, p.r)
            (a.x + x, a.y + y)
        })
    }

    // The resource icons on the map (nort/icons.scala), and the printed fame icons: centre and radius, in tile units
    def mapIcons : $[(Double, Double, Double)] = game.board.placements./~{ p =>
        TileIcons.icons.get(p.tile).|($)./{ i =>
            val (x, y) = game.board.rotate(i.x, i.y, p.r)
            (p.x + x, p.y + y, i.r)
        } ++
        TileAbilities.fame.get(p.tile).|($)./{ i =>
            val (x, y) = game.board.rotate(i.x, i.y, p.r)
            (p.x + x, p.y + y, i.r)
        }
    }

    // A resource icon cut from its tile's art, turned with the tile, made once: the part of the circle around it
    // that no area's mask covers (the masks leave the icons out), so it matches the untinted icon exactly;
    // drawn over the pieces so a figure never hides it
    val iconImages = scala.collection.mutable.Map[(String, Int, Int), hrf.ui.sprites.Image]()

    def iconImage(tile : String, r : Int, n : Int) : |[hrf.ui.sprites.Image] = {
        val key = (tile, r % 4, n)

        if (iconImages.contains(key).not) {
            val i = img("tile-" + tile)
            val masks = Tiles.byId(tile).areas./(a => img("mask-" + tile + "-" + a.id))

            // Not loaded yet; try again on the next drawing
            if ((i +: masks).exists(m => m.complete.not || m.width == 0))
                return None

            val icon = TileIcons.icons(tile)(n)
            val (cx, cy) = game.board.rotate(icon.x, icon.y, r)
            val size = (icon.r * T * 2).ceil.toInt

            val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
            canvas.width = size
            canvas.height = size

            val c = new CanvasImage(canvas)
            val g = c.context
            // The tile's art, or its masks added up, under the circle
            def draw(g : dom.CanvasRenderingContext2D, images : $[dom.html.Image]) {
                g.translate(size / 2 - cx * T, size / 2 - cy * T)
                g.translate(T / 2, T / 2)
                g.rotate(math.Pi / 2 * (r % 4))
                g.translate(-T / 2, -T / 2)
                images.foreach(m => g.drawImage(m, 0, 0, T, T))
                g.setTransform(1, 0, 0, 1, 0, 0)
            }

            draw(g, $(i))

            val covered = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
            covered.width = size
            covered.height = size
            val h = covered.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
            h.globalCompositeOperation = "lighter"
            draw(h, masks)

            g.globalCompositeOperation = "destination-out"
            g.drawImage(covered, 0, 0)

            val fade = g.createRadialGradient(size / 2, size / 2, 0, size / 2, size / 2, size / 2)
            fade.addColorStop(0, "rgba(0,0,0,1)")
            fade.addColorStop(0.9, "rgba(0,0,0,1)")
            fade.addColorStop(1, "rgba(0,0,0,0)")
            g.globalCompositeOperation = "destination-in"
            g.fillStyle = fade
            g.fillRect(0, 0, size, size)

            iconImages(key) = c
        }

        iconImages.get(key)
    }

    val spots = scala.collection.mutable.Map[Any, (Double, Double)]()

    // Where a round token of radius r (tile units) best fits in a territory: on open ground of that territory,
    // clear of the circles already taken, and, with a pull, not far from a point (a warchief by its clan's units)
    def freeSpot(t : Territory, r : Double, taken : $[(Double, Double, Double)], near : |[(Double, Double)], pull : Double) : (Double, Double) = spots.getOrElseUpdate((t.areas, r, taken, near, pull, game.board.placements.num), {
        val gap = 0.03

        val icons = mapIcons

        // Sample points over the token: its centre, a ring halfway out and a ring near its edge
        val ring = (0.0, 0.0) +: (0.until(6).$./(i => (math.cos(i * math.Pi / 3) * r * 0.5, math.sin(i * math.Pi / 3) * r * 0.5)) ++
            0.until(12).$./(i => (math.cos(i * math.Pi / 6) * r * 0.95, math.sin(i * math.Pi / 6) * r * 0.95)))

        def score(x : Double, y : Double) : Double = {
            // Clutter counts cubed, so a resource icon, building space or number (9) costs far more than busy art;
            // off the map or over another territory costs by far the most, more than covering a piece
            val ground = ring.map { case (dx, dy) =>
                cellAt(x + dx, y + dy) match {
                    case Some((a, c)) if t.areas.contains(a) => (c * c * c).toDouble
                    case _ => 20000.0
                }
            }.sum / ring.num

            // Covering anything already drawn costs the most, with a little gap kept around it
            val overlap = taken.map { case (ox, oy, or) =>
                val d = math.sqrt((x - ox) * (x - ox) + (y - oy) * (y - oy))
                (d < r + or + gap).?(3000 * (1 - d / (r + or + gap))).|(0.0)
            }.sum

            // Covering a resource icon costs more than hanging over another territory
            val covered = icons.map { case (ix, iy, ir) =>
                val d = math.sqrt((x - ix) * (x - ix) + (y - iy) * (y - iy))
                (d < r + ir).?(20000 * (1 - d / (r + ir))).|(0.0)
            }.sum

            val distance = near.map { case (nx, ny) => pull * math.max(0, math.sqrt((x - nx) * (x - nx) + (y - ny) * (y - ny)) - r) }.|(0.0)

            ground + overlap + covered + distance
        }

        cells(t).some./(_.minBy { case (x, y) => score(x, y) }).|(game.board.unitPoint(t.anchor))
    })

    // Creature Moves, the arrows toggled by the button under the action pane; this page's view only
    var showCreatureMoves = false

    // An arrow from a to b in scene units, gold with a dark rim, its tail held back from a by near and its head 70 short of b,
    // dashed for a tie; made once each (a few at a time, small canvases)
    val arrowImages = scala.collection.mutable.Map[(Int, Int, Int, Int, Int, Boolean), (hrf.ui.sprites.Image, Rectangle)]()

    def moveArrow(a : (Double, Double), b : (Double, Double), near : Double, dashed : Boolean) : (hrf.ui.sprites.Image, Rectangle) = {
        val key = (a._1.round.toInt, a._2.round.toInt, b._1.round.toInt, b._2.round.toInt, near.round.toInt, dashed)

        if (arrowImages.size > 60)
            arrowImages.clear()

        arrowImages.getOrElseUpdate(key, {
            val (dx, dy) = (b._1 - a._1, b._2 - a._2)
            val d = math.sqrt(dx * dx + dy * dy).max(1.0)
            val (ux, uy) = (dx / d, dy / d)
            val (ax, ay) = (a._1 + ux * near.min(d / 3), a._2 + uy * near.min(d / 3))
            val (bx, by) = (b._1 - ux * 70.0.min(d / 3), b._2 - uy * 70.0.min(d / 3))

            val head = 70.0
            val margin = 60.0
            val x0 = ax.min(bx) - margin
            val y0 = ay.min(by) - margin
            val k = 0.5

            val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
            canvas.width = (((ax.max(bx) + margin) - x0) * k).ceil.toInt.max(1)
            canvas.height = (((ay.max(by) + margin) - y0) * k).ceil.toInt.max(1)

            val c = new CanvasImage(canvas)
            val g = c.context
            g.scale(k, k)
            g.translate(-x0, -y0)
            g.lineCap = "round"
            g.lineJoin = "round"

            // the shaft stops where the head starts
            val (sx1, sy1) = (bx - ux * head * 0.8, by - uy * head * 0.8)

            $(("rgba(30,20,0,0.85)", 34.0), ("#ffd21f", 20.0)).foreach { case (stroke, width) =>
                g.setLineDash(dashed.?(scalajs.js.Array[Double](40, 36)).|(scalajs.js.Array[Double]()))
                g.strokeStyle = stroke
                g.lineWidth = width
                g.beginPath()
                g.moveTo(ax, ay)
                g.lineTo(sx1, sy1)
                g.stroke()

                g.setLineDash(scalajs.js.Array[Double]())
                g.fillStyle = stroke
                val grow = (width - 20.0) / 2
                g.beginPath()
                g.moveTo(bx + ux * grow, by + uy * grow)
                g.lineTo(bx - ux * (head + grow) - uy * (head * 0.6 + grow), by - uy * (head + grow) + ux * (head * 0.6 + grow))
                g.lineTo(bx - ux * (head + grow) + uy * (head * 0.6 + grow), by - uy * (head + grow) - ux * (head * 0.6 + grow))
                g.closePath()
                g.fill()
            }

            (c, Rectangle(x0, y0, canvas.width / k, canvas.height / k))
        })
    }

    def makeScene() : |[Scene] = {
        // Adset: the map shows from the central tile on, before any clan is drafted
        if ((game.states.none && game.adset.not) || game.board.placements.none)
            return None

        val board = game.board

        // Training Fields: the whole grid, with the tiles still face down
        val (x0, y0, x1, y1) = game.training.?((0, 0, Training.width - 1, Training.height - 1)).|(board.bounds)

        // One spare row and column around the map while a new tile is being placed (its spots and preview are there); otherwise a
        // thin band, so a small map isn't drawn a third of its pane's size (2026-12-18, site review: on a phone the first tiles were a
        // small strip in the middle of the map pane)
        val placing = game.training || lastActions.exists(a => a.unwrap.is[TilePreview] || a.unwrap.as[MapTarget].exists(_.target.is[Spot]))
        val ring = placing.?(1.0).|(0.25)
        def sx(x : Double) = (x - x0 + ring) * T
        def sy(y : Double) = (y - y0 + ring) * T

        sceneWidth = (x1 - x0 + 1 + 2 * ring) * T
        sceneHeight = (y1 - y0 + 1 + 2 * ring) * T

        background.clear()
        pieces.clear()

        board.placements.foreach { p =>
            background.add(Sprite($(ImageRect(tileImage(p.tile, p.r), Rectangle(0, 0, T, T), 1.0)), $))(sx(p.x), sy(p.y))
        }

        game.hiddenTiles.foreach { p =>
            background.add(Sprite($(ImageRect(new RawImage(img("tile-back")), Rectangle(0, 0, T, T), 1.0)), $))(sx(p.x), sy(p.y))
        }

        // Territories in the colour of the player who controls them, gray once invaded, pink while the fight is resolved;
        // the masks leave the resource icons clear
        // (the Territory Color setting can hide the controllers' colours, or all tints)
        val territoryColor = callbacks.settings.has(HideTerritoryColor).not
        val controllerColor = territoryColor && callbacks.settings.has(FightsTerritoryColor).not

        if (territoryColor)
        board.placements.foreach { p =>
            p.spec.areas.foreach { s =>
                val t = board.territory(AreaRef(p.x, p.y, s.id))
                val color =
                    if (game.battle.exists(t.areas.contains)) battleTint
                    else
                    if (game.present(t).num > 1 || game.creatureFights.exists(x => t.areas.contains(x.area))) contestedTint
                    else
                    if (controllerColor)
                        game.present(t).single./(f => tintOf(game.colors(f))).orNull
                    else
                        null

                if (color != null)
                    tint(p.tile, s.id, p.r, color._1).foreach { i =>
                        background.add(Sprite($(ImageRect(i, Rectangle(0, 0, T, T), color._2)), $))(sx(p.x), sy(p.y))
                    }
            }
        }

        // The borders of closed territories that give fame, in their controllers' colours: alternating between two players
        // where two such territories meet, with rails beside a Rough border (white ones when a side is yellow)
        def fameColor(t : Territory) : |[PlayerColor] =
            if (board.closed(t) && game.wolfIn(t).not) game.present(t).single./(game.colors) else None

        // (hidden with the Fame Borders setting)
        if (callbacks.settings.has(HideBorderColor).not)
        board.placements.foreach { p =>
            BorderLines.lines.get(p.tile).|($).zipWithIndex.foreach { case (line, n) =>
                val ca = fameColor(board.territory(AreaRef(p.x, p.y, line.a)))
                // A Beach's shore: the land's colour only ("sea" is no area)
                val cb = if (line.b == "sea") None else fameColor(board.territory(AreaRef(p.x, p.y, line.b)))

                if (line.dashes.any && (ca.any || cb.any)) {
                    val colors = (ca ++ cb).toList
                    val rough = p.spec.borders.exists(b => b.rough && $(b.a, b.b).toSet == $(line.a, line.b).toSet)
                    val rail = rough.?(colors.has(Yellow).?(roughRailOnYellow).|(roughRail))
                    val (i, rect) = lineImage(p.tile, p.r, n, lineOf(colors.head), lineOf(colors.last), rail)
                    background.add(Sprite($(ImageRect(i, rect, 1.0)), $))(sx(p.x), sy(p.y))
                }
            }

            // Solid rails on both sides of a wall when a side is controlled (white ones when a side is yellow)
            BorderLines.walls.get(p.tile).|($).zipWithIndex.foreach { case (wall, n) =>
                val colors = (fameColor(board.territory(AreaRef(p.x, p.y, wall.a))) ++ fameColor(board.territory(AreaRef(p.x, p.y, wall.b)))).toList

                if (wall.runs.any && colors.any) {
                    val (i, rect) = wallImage(p.tile, p.r, n, colors.has(Yellow).?(roughRailOnYellow).|(roughRail))
                    background.add(Sprite($(ImageRect(i, rect, 1.0)), $))(sx(p.x), sy(p.y))
                }
            }
        }

        val targets = lastActions./~(_.unwrap.as[MapTarget])./(_.target)

        // The tile being placed, previewed at its spot
        lastActions./~(_.unwrap.as[TilePreview]).take(1).foreach { p =>
            background.add(Sprite($(ImageRect(tileImage(p.tile, p.r), Rectangle(0, 0, T, T), 0.85)), $))(sx(p.spot.x), sy(p.spot.y))
        }

        // Empty spots offered for a new tile
        targets.of[Spot].distinct.foreach { s =>
            val n = board.spotLabel(s.x, s.y)
            if (n > 0 && n <= 40)
                pieces.add(Sprite($(at("ui-spot-" + n, T * 0.9)), $(Rectangle(-T * 0.45, -T * 0.45, T * 0.9, T * 0.9)), $(s)))(sx(s.x + 0.5), sy(s.y + 0.5))
        }

        // The centrepiece of each tile with a rule of its own, tapped: the rule (under every other piece, so a piece on it comes first)
        board.placements.foreach { p =>
            TileAbilities.features.get(p.tile).foreach { i =>
                val (x, y) = board.rotate(i.x, i.y, p.r)
                val z = i.r * T * 2 * 0.8
                pieces.addFlat(Sprite($, $(Rectangle(-z / 2, -z / 2, z, z)), $(TileAbilityInfo(p.tile))))(sx(p.x + x), sy(p.y + y))
            }
        }

        // PC version: fog of war, the territories the viewers haven't seen (spectators see everything)
        // (in pass and play, between two players' turns, all of it)
        val fogged : Set[Territory] = (game.has(PCVersion) && game.isOver.not).??(
            if (viewers.none) callbacks.hotseat.??(board.territories)
            else board.territories.%(t => PCExpansion.visible(viewers, t).not)
        ).toSet
        val foggy : Set[AreaRef] = fogged.flatMap(_.areas)

        // Buildings on their spaces: a large building fills its (bigger) space
        game.buildings.filter(x => foggy.contains(x._1.area).not).foreach { case (s, b) =>
            val (x, y) = board.point(s)
            pieces.add(Sprite($(at(b.image, buildingSize(b))), $))(sx(x), sy(y))
        }

        // PC version: each clan's Town Hall in its Port territory, upgraded or not (tapped: what it does), on the meadow left of the
        // rocks, clear of the Port in the middle of the tile and the small building space (2026-11-11: the Port stays visible)
        game.halls.foreach { case (f, a) =>
            if (foggy.contains(a).not)
                board.at(a.x, a.y).foreach { p =>
                    val (x, y) = board.rotate(0.42, 0.19, p.r)
                    val n = largeBuilding * 0.85
                    pieces.add(Sprite($(at(PCExpansion.upgraded(f).?(TownHall.upgraded).|(TownHall.image), n)), $(Rectangle(-n / 2, -n / 2, n, n)), $(TownHallInfo(f))))(sx(a.x + x), sy(a.y + y))
                }
        }

        // The Lion Kingdom: a Lord on each of its Defense Towers, in its top right corner (tapped: the clan's cards and power)
        LionExpansion.lords.foreach { s =>
            val (x, y) = board.point(s)
            val n = smallBuilding * 0.7
            pieces.addBeside(XY(sx(x), sy(y)))(Sprite($(at("token-lord", n)), $(Rectangle(-n / 2, -n / 2, n, n)), $(ClanAbilityInfo(Lion))))(sx(x) + smallBuilding * 0.4, sy(y) - smallBuilding * 0.4)
        }

        // Minerals module: a Stone on each upgraded building, in its bottom right corner
        game.upgraded.foreach { s =>
            game.buildings.get(s).foreach { b =>
                val (x, y) = board.point(s)
                val n = buildingSize(b)
                pieces.addBeside(XY(sx(x), sy(y)))(Sprite($(at("ui-stone", smallBuilding * 0.55)), $))(sx(x) + n * 0.35, sy(y) + n * 0.35)
            }
        }

        // Free building spaces offered for a building, clickable
        targets.of[SpaceRef].distinct.foreach { s =>
            val (x, y) = board.point(s)
            val n = (s.index < SpaceRef.extra && MapExpansion.spaceKind(s) == LargeSpace).?(largeBuilding).|(smallBuilding)
            pieces.add(Sprite($(at("ui-target", n)), $(Rectangle(-n / 2, -n / 2, n, n)), $(s)))(sx(x), sy(y))
        }

        // Ox Clan's Ancestral Equipment tokens on their spaces, face up; tapping one picks that token (GearTakeAction targets its space), or else says what it does
        game.gear.filter(x => foggy.contains(x._1.area).not).foreach { case (s, n) =>
            val (x, y) = board.point(s)
            pieces.add(Sprite($(at("token-ox-" + n, 170)), $(Rectangle(-85, -85, 170, 170)), $(s, GearTokenInfo(s, n))))(sx(x), sy(y))
        }

        // Territory numbers on every area of the territory, highlighted when it can be chosen; units at its first area
        // (PC version: nothing in the fog)
        // Where each creature is drawn, for the Creature Moves arrows
        val creatureSpots = scala.collection.mutable.Map[Creature, (Double, Double)]()

        board.territories.zipWithIndex.%((t, _) => fogged.contains(t).not).foreach { case (t, i) =>
            val tag = $(t.anchor)
            val box = $(Rectangle(-70, -70, 140, 140))

            t.areas.foreach { a =>
                val (x, y) = board.point(a)

                if (targets.has(t.anchor))
                    pieces.add(Sprite($(at("ui-target", 230)), box, tag))(sx(x), sy(y))

                if (i < 99)
                    pieces.add(Sprite($(at("ui-label-" + (i + 1), 110)), box, tag))(sx(x), sy(y))
            }

            // The unit point is clear of resources and buildings for one full size figure, with its count and Kaija
            // inside its outline; during a fight the clans' figures share that space at a smaller size
            val (px, py) = board.unitPoint(t.anchor)
            val present = game.present(t)
            val k = present.num
            val scale = k match { case 0 | 1 => 1.0 ; case 2 => 0.6 ; case 3 => 0.45 ; case _ => 0.36 }
            val step = 160 * scale

            // Circles (centre and radius, tile units) the warchiefs, Kaija and creatures keep clear of,
            // starting with the territory's numbers and buildings
            var taken : $[(Double, Double, Double)] = t.areas./{ a =>
                val (x, y) = board.point(a)
                (x, y, 0.06)
            } ++ game.buildings.keys.$.%(s => t.areas.contains(s.area))./{ s =>
                val (x, y) = board.point(s)
                (x, y, 0.1)
            }

            def mx(x : Double) = x / T + x0 - 1
            def my(y : Double) = y / T + y0 - 1

            present.zipWithIndex.foreach { case (f, i) =>
                val n = game.count(t, f)
                val ux = sx(px) + (k > 1).?(9 + (i - (k - 1) / 2.0) * step).|(0.0)
                val uy = sy(py) + (k > 1).?(20.0).|(0.0)
                val z = 300 * scale
                if (n > 0) {
                    pieces.add(Sprite($(at(Warchief.warrior(f, t.toString, n), z)), $(Rectangle(-z / 2, -z / 2, z, z)), tag))(ux, uy)
                    if (n <= 15)
                        pieces.addBeside(XY(ux, uy))(Sprite($(at("ui-count-" + n, 96 * scale)), $))(ux + 62 * scale, uy + 62 * scale)
                    taken :+= ((mx(ux), my(uy), 0.13 * scale))
                }
            }

            present.zipWithIndex.foreach { case (f, i) =>
                val n = game.count(t, f)
                val ux = sx(px) + (k > 1).?(9 + (i - (k - 1) / 2.0) * step).|(0.0)
                val uy = sy(py) + (k > 1).?(20.0).|(0.0)

                // Whether the figure's spot is used: without units, the first of the warchief and Kaija takes it
                var used = n > 0

                // On open ground a little apart from the clan's figure, or in its place when free
                def beside(r : Double) : (Double, Double) =
                    if (used.not) {
                        used = true
                        (ux, uy)
                    }
                    else {
                        val (x, y) = freeSpot(t, r, taken, |((mx(ux), my(uy))), 8)
                        (sx(x), sy(y))
                    }

                // The warchief (Warchiefs module), the size of a warrior
                if (game.chiefIn(t, f)) {
                    // A figure fills about three quarters of its image, like a warrior's
                    val cz = 300.0 * scale
                    val (cx, cy) = beside(0.13 * scale)
                    pieces.add(Sprite($(at(Warchief.figure(f), cz)), $(Rectangle(-cz / 2, -cz / 2, cz, cz)), tag ++ (f != Automa).$(WarchiefInfo(f))))(cx, cy)
                    taken :+= ((mx(cx), my(cy), 0.13 * scale))
                }

                // Clan Fame upgrades: Boar's tamed creature (Taming), beside the warchief
                if (f == Boar && game.chiefIn(t, f))
                    game.tamed.foreach { c =>
                        val z = 220.0 * scale
                        val (x, y) = beside(z / T / 2)
                        pieces.add(Sprite($(at(c.token, z)), $(Rectangle(-z / 2, -z / 2, z, z)), tag :+ c))(x, y)
                        taken :+= ((mx(x), my(y), z / T / 2))
                    }

                // Bear Clan's Kaija and Lynx Clan's Brundr and Kaelinn; the round token fills its box, so 230 matches a warrior's height
                // Horse Clan's second warchief, Brok, is a pawn like Eitria's; the Automa's Leader 2 is its black miniature
                if (game.kaijaIn(t, f)) {
                    val figure = f == Automa || f == Horse
                    val kz = figure.?(300.0).|(230.0) * scale
                    val image = f match {
                        case Automa => Warchief.leader2
                        case Horse => Warchief.brok
                        case Lynx => "token-lynx"
                        case _ => "token-kaija"
                    }
                    val (kx, ky) = beside(figure.?(0.13 * scale).|(kz / T / 2))
                    val info = f match {
                        case Automa => None
                        case Horse => |(WarchiefInfo(f))
                        case _ => |(ClanAbilityInfo(f))
                    }
                    pieces.add(Sprite($(at(image, kz)), $(Rectangle(-kz / 2, -kz / 2, kz, kz)), tag ++ info))(kx, ky)
                    taken :+= ((mx(kx), my(ky), kz / T / 2))
                }

                // Printed Lynx Clan: Brundr and Kaelinn are two figures, the second one here too
                if (f == Lynx && game.extraLynx(t, f) > 0) {
                    val kz = 230.0 * scale
                    val (kx, ky) = beside(kz / T / 2)
                    pieces.add(Sprite($(at("token-lynx", kz)), $(Rectangle(-kz / 2, -kz / 2, kz, kz)), tag :+ ClanAbilityInfo(f)))(kx, ky)
                    taken :+= ((mx(kx), my(ky), kz / T / 2))
                }

                // Military paths: the bodyguard beside the warchief, its own figure (a huscarl with a kite shield and a spear,
                // drawn by nort/tools/bodyguard-figure.py); the Militia, a peasant with a pitchfork and no armor the bodyguard's size, and their
                // count (nort/tools/militia-figure.py; 2026-11-06: they were the clan's warriors with a shield badge)
                if (MilitaryExpansion.guardIn(t, f)) {
                    val gz = 230.0 * scale
                    val (gx, gy) = beside(0.1 * scale)
                    pieces.add(Sprite($(at("bodyguard-" + game.colors(f).id, gz)), $(Rectangle(-gz / 2, -gz / 2, gz, gz)), tag :+ MilitaryView(f)))(gx, gy)
                    taken :+= ((mx(gx), my(gy), 0.1 * scale))
                }

                // Brok's bodyguard (HorseTwoGuards)
                if (MilitaryExpansion.brokGuardIn(t, f)) {
                    val gz = 230.0 * scale
                    val (gx, gy) = beside(0.1 * scale)
                    pieces.add(Sprite($(at("bodyguard-" + game.colors(f).id, gz)), $(Rectangle(-gz / 2, -gz / 2, gz, gz)), tag :+ MilitaryView(f)))(gx, gy)
                    taken :+= ((mx(gx), my(gy), 0.1 * scale))
                }

                val militia = MilitaryExpansion.militiaIn(t, f)
                if (militia > 0) {
                    val qz = 230.0 * scale
                    val (qx, qy) = beside(0.12 * scale)
                    pieces.add(Sprite($(at("militia-" + game.colors(f).id, qz)), $(Rectangle(-qz / 2, -qz / 2, qz, qz)), tag :+ MilitaryView(f)))(qx, qy)
                    if (militia <= 15)
                        pieces.addBeside(XY(qx, qy))(Sprite($(at("ui-count-" + militia, 90 * scale)), $))(qx + 56 * scale, qy + 56 * scale)
                    taken :+= ((mx(qx), my(qy), 0.12 * scale))
                }

                // Jötunn Blainn (Wastelands), a round token like Kaija's
                if (game.blainnIn(t, f)) {
                    val bz = 230.0 * scale
                    val (bx, by) = beside(bz / T / 2)
                    pieces.add(Sprite($(at("token-blainn", bz)), $(Rectangle(-bz / 2, -bz / 2, bz, bz)), tag :+ BlainnCard))(bx, by)
                    taken :+= ((mx(bx), my(by), bz / T / 2))
                }
            }

            // Kraken Clan's High Tide token, by the territory number
            if (game.tideIn(t)) {
                val (x, y) = board.point(t.anchor)
                pieces.add(Sprite($(at("token-high-tide", 150)), $(Rectangle(-75, -75, 150, 150)), tag :+ ClanAbilityInfo(Kraken)))(sx(x) + 40, sy(y) - 110)
                taken :+= ((x + 40 / T, y - 110 / T, 75 / T))
            }

            // Snake Clan's Scorched Earth token, by the territory number
            if (game.scorchedIn(t)) {
                val (x, y) = board.point(t.anchor)
                pieces.add(Sprite($(at("token-scorched-earth", 150)), $(Rectangle(-75, -75, 150, 150)), tag :+ ClanAbilityInfo(Snake)))(sx(x) - 40, sy(y) + 110)
                taken :+= ((x - 40 / T, y + 110 / T, 75 / T))
            }

            // Creatures on the territory's most open ground, clear of everything else, a little drawn to its first number
            game.creaturesIn(t).foreach { c =>
                val z = 220
                val (x, y) = freeSpot(t, z / T / 2, taken, |(board.point(t.anchor)), 0.5)
                pieces.add(Sprite($(at(c.token, z)), $(Rectangle(-z / 2, -z / 2, z, z)), tag :+ c))(sx(x), sy(y))
                creatureSpots += c -> ((sx(x), sy(y)))
                // its strength (combat value), the axe and the number at the bottom left corner (nort/tools/strength-badges.py;
                // Discord northgard-feedback, 2026-11-27: in place of its place in the creature line, now on the Creature Moves arrows)
                val v = c.kind.value
                if (v >= 1 && v <= 15)
                    pieces.addBeside(XY(sx(x), sy(y)))(Sprite($(ImageRect(new RawImage(img("ui-strength-" + v)), Rectangle(-75, -48, 150, 96), 1.0)), $))(sx(x) - 60, sy(y) + 85)
                taken :+= ((x, y, z / T / 2))
            }

            // Clan Fame upgrades: Goat's sheep (Shepherd), with their count (drawn by nort/tools/sheep-token.py)
            val sheep = game.sheep.count(a => t.areas.contains(a))
            if (sheep > 0) {
                val z = 170
                val (x, y) = freeSpot(t, z / T / 2, taken, |(board.point(t.anchor)), 0.5)
                pieces.add(Sprite($(at("token-sheep", z)), $(Rectangle(-z / 2, -z / 2, z, z)), tag :+ FameUpgradesView(Goat)))(sx(x), sy(y))
                if (sheep > 1 && sheep <= 15)
                    pieces.addBeside(XY(sx(x), sy(y)))(Sprite($(at("ui-count-" + sheep, 80)), $))(sx(x) + 50, sy(y) + 50)
                taken :+= ((x, y, z / T / 2))
            }

            // Clan Fame upgrades: Eagle's Boneyard token (drawn by nort/tools/boneyard-token.py)
            if (game.boneyard.exists(a => t.areas.contains(a))) {
                val z = 150
                val (x, y) = freeSpot(t, z / T / 2, taken, |(board.point(t.anchor)), 0.5)
                pieces.add(Sprite($(at("token-boneyard", z)), $(Rectangle(-z / 2, -z / 2, z, z)), tag :+ FameUpgradesView(Eagle)))(sx(x), sy(y))
                taken :+= ((x, y, z / T / 2))
            }
        }

        // "Creature Moves" (a button under the action pane that shows and hides them; Discord northgard-feedback, 2026-11-26): an arrow from each creature
        // to where the Creature phase would move it as things stand, dashed to each territory of a tie the first player breaks, a
        // Myrkalf's second step on from its first; none into or out of the fog of war
        // Each creature's place in the creature line (1 moves first) is a square badge on its first arrow, or by the token of one
        // that stays (nort/tools/order-badges.py; Discord, 2026-11-23, on the token until 2026-11-27, when the token got its strength)
        if (showCreatureMoves && game.isOver.not) {
            val badges = scala.collection.mutable.Map[Creature, (Double, Double)]()

            CreatureForecast.all.foreach { fc =>
                creatureSpots.get(fc.c).foreach { start =>
                    var from = start
                    var near = 125.0

                    fc.steps.foreach { l =>
                        val tie = l.num > 1
                        l.%(a => fogged.contains(board.territory(a)).not).foreach { a =>
                            val (x, y) = board.point(a)
                            val (i, rect) = moveArrow(from, (sx(x), sy(y)), near, tie)
                            pieces.addFlat(Sprite($(ImageRect(i, rect, 1.0)), $))(0, 0)

                            if (badges.contains(fc.c).not) {
                                val (dx, dy) = (sx(x) - from._1, sy(y) - from._2)
                                val d = math.sqrt(dx * dx + dy * dy).max(1.0)
                                val k = (near + 0.4 * (d - near - 70).max(0)) / d
                                badges += fc.c -> ((from._1 + dx * k, from._2 + dy * k))
                            }
                        }
                        l.headOption.foreach { a =>
                            val (x, y) = board.point(a)
                            from = (sx(x), sy(y))
                            near = 40.0
                        }
                    }
                }
            }

            game.creatureLine.zipWithIndex.foreach { case (c, i) =>
                val n = i + 1
                if (n <= 30)
                    badges.get(c) match {
                        case Some((x, y)) => pieces.add(Sprite($(at("ui-order-" + n, 110)), $))(x, y)
                        case None => creatureSpots.get(c).foreach { case (x, y) => pieces.addBeside(XY(x, y))(Sprite($(at("ui-order-" + n, 110)), $))(x + 80, y + 80) }
                    }
            }
        }

        // Wastelands: Jötunn Blainn waiting at his camp and Naströnd's wood not yet taken, in the impassable middle of their tiles
        if (game.has(Wastelands)) {
            game.jotnarCamp.%(_ => game.blainn.none).foreach { s =>
                pieces.add(Sprite($(at("token-blainn", 230)), $(Rectangle(-115, -115, 230, 230)), $(BlainnCard)))(sx(s.x + 0.5), sy(s.y + 0.5))
            }

            game.nastrond.foreach { s =>
                $(-55, 55).foreach { d =>
                    pieces.addBeside(XY(sx(s.x + 0.5), sy(s.y + 0.5)))(Sprite($(at("token-wood", 140)), $(Rectangle(-70, -70, 140, 140))))(sx(s.x + 0.5) + d, sy(s.y + 0.5))
                }
            }
        }

        // Sea module: each Port's Raid card on its sea, with the raiders on its left (first year) or right (second year)
        game.ports.foreach { p =>
            val r = game.raids(p)
            r.card.foreach { c =>
                val d = South.rotate(board.at(p.x, p.y).get.r)
                val (cx, cy) = (sx(p.x + d.dx + 0.5), sy(p.y + d.dy + 0.5))
                val (w, h) = (680.0, 445.0)
                pieces.add(Sprite($(ImageRect(new RawImage(img(c.info.image)), Rectangle(-w / 2, -h / 2, w, h), 1.0)), $(Rectangle(-w / 2, -h / 2, w, h)), $(c)))(cx, cy)

                r.owner.%(_ => r.units > 0).foreach { f =>
                    val z = 230
                    val ux = cx + (r.years == 1).?(-w / 2 - 120).|(w / 2 + 120)
                    pieces.addBeside(XY(cx, cy))(Sprite($(at(Warchief.warrior(f, p.toString, r.units), z)), $))(ux, cy)
                    pieces.addBeside(XY(cx, cy))(Sprite($(at("ui-count-" + r.units, 80)), $))(ux + 50, cy + 50)
                }
            }
        }

        // Robotos's border Bear (BearBorder): Kaija on the middle of a regular border between its two territories (tapped: the clan's cards)
        game.kaijaBorder.foreach { case (a, b) =>
            val (ta, tb) = (board.territory(a), board.territory(b))
            val spots = board.placements./~(p => p.spec.borders.%(_.impassable.not)./~{ d =>
                val (u, v) = (AreaRef(p.x, p.y, d.a), AreaRef(p.x, p.y, d.b))
                if ((ta.areas.has(u) && tb.areas.has(v)) || (ta.areas.has(v) && tb.areas.has(u)))
                    BorderLines.lines.get(p.tile).|($).find(l => $(l.a, l.b).toSet == $(d.a, d.b).toSet).%(_.dashes.any)./{ l =>
                        val m = l.dashes(l.dashes.num / 2)
                        val (rx, ry) = board.rotate(m.x1, m.y1, p.r)
                        (d.rough, p.x + rx, p.y + ry)
                    }.$
                else $
            })
            val (x, y) = spots.sortBy(_._1).headOption./(s => (s._2, s._3)).|{
                val ((x1, y1), (x2, y2)) = (board.point(a), board.point(b))
                ((x1 + x2) / 2, (y1 + y2) / 2)
            }
            pieces.add(Sprite($(at("token-kaija", 170)), $(Rectangle(-85, -85, 170, 170)), $(ClanAbilityInfo(Bear))))(sx(x), sy(y))
        }

        // The resource icons over everything, so a piece that has to overlap one never hides it
        board.placements.foreach { p =>
            TileIcons.icons.get(p.tile).|($).indices.foreach { n =>
                val icon = TileIcons.icons(p.tile)(n)
                val (x, y) = board.rotate(icon.x, icon.y, p.r)
                val z = (icon.r * T * 2).ceil
                iconImage(p.tile, p.r, n).foreach { i =>
                    pieces.addFlat(Sprite($(ImageRect(i, Rectangle(-z / 2, -z / 2, z, z), 1.0)), $))(sx(p.x + x), sy(p.y + y))
                }
            }
        }

        // The "i" at the top right of each such centrepiece, over the pieces like the resource icons
        board.placements.foreach { p =>
            TileAbilities.features.get(p.tile).foreach { i =>
                val (x, y) = board.rotate(i.x, i.y, p.r)
                val d = i.r * T * 0.72
                val z = 120.0
                pieces.addBeside(XY(sx(p.x + x), sy(p.y + y)))(Sprite($(ImageRect(abilityBadge, Rectangle(-z / 2, -z / 2, z, z), 1.0)), $(Rectangle(-z * 0.6, -z * 0.6, z * 1.2, z * 1.2)), $(TileAbilityInfo(p.tile))))(sx(p.x + x) + d, sy(p.y + y) - d)
            }
        }

        // PC version: the fog over every area not seen, a tile not seen at all in one black square; a territory in the fog that can be
        // chosen (scouting) shows its numbers and target rings over it
        if (fogged.any) {
            board.placements.foreach { p =>
                val areas = p.spec.areas./(a => AreaRef(p.x, p.y, a.id))
                val fogs = areas.filter(foggy.contains)./(a => fogImage(p.tile, a.id, p.r))
                // (a tile with an area whose fog didn't come out, its mask not loaded yet or its canvas blank, is covered whole:
                // a phone out of canvas memory showed the tiles under the fog, 2026-11-14)
                if (areas.any && (areas.forall(foggy.contains) || fogs.exists(_.none)))
                    pieces.addFlat(Sprite($(ImageRect(fogSquare, Rectangle(0, 0, T, T), 1.0)), $))(sx(p.x), sy(p.y))
                else
                    fogs.flatten.foreach { i =>
                        pieces.addFlat(Sprite($(ImageRect(i, Rectangle(0, 0, T, T), 1.0)), $))(sx(p.x), sy(p.y))
                    }
            }

            board.territories.filter(fogged.contains).%(t => targets.has(t.anchor)).foreach { t =>
                val tag = $(t.anchor)
                val box = $(Rectangle(-70, -70, 140, 140))
                val i = board.territories.indexOf(t)
                t.areas.foreach { a =>
                    val (x, y) = board.point(a)
                    pieces.add(Sprite($(at("ui-target", 230)), box, tag))(sx(x), sy(y))
                    if (i < 99)
                        pieces.add(Sprite($(at("ui-label-" + (i + 1), 110)), box, tag))(sx(x), sy(y))
                }
            }
        }

        // The tile being placed: one button just outside each corner, the rotate arrows at the top, the check mark (confirm) and the cross (cancel) at the bottom, on top of everything
        var margins = this.margins
        lastActions./~(_.unwrap.as[TilePreview]).take(1).foreach { p =>
            val (x, y) = (sx(p.spot.x), sy(p.spot.y))
            val d = 120
            def mark(image : String, tag : Any, dx : Double, dy : Double) = pieces.add(Sprite($(at(image, 220)), $(Rectangle(-110, -110, 220, 220)), $(tag)))(x + dx, y + dy)
            if (targets.has(RotateMark(-1)))
                mark("ui-rotate-left", RotateMark(-1), -d, -d)
            if (targets.has(RotateMark(1)))
                mark("ui-rotate-right", RotateMark(1), T + d, -d)
            mark("ui-confirm", ConfirmMark, -d, T + d)
            if (lastActions.of[Cancel].any)
                mark("ui-cancel", CancelMark, T + d, T + d)

            // A tile on the spare row or column at the edge of the scene: widen the margin there so its buttons stay in view
            val out = d + 110 + 10
            margins = Margins(
                margins.left max (out - x),
                margins.top max (out - y),
                margins.right max (x + T + out - sceneWidth),
                margins.bottom max (y + T + out - sceneHeight))
        }

        // The building being confirmed, on its space, with the check mark (confirm) and the cross (cancel) above it, on top of everything
        lastActions./~(_.unwrap.as[BuildPreview]).take(1).foreach { p =>
            val (x, y) = board.point(p.space)
            pieces.add(Sprite($(at(p.building.image, buildingSize(p.building), 0.9)), $))(sx(x), sy(y))
            pieces.addBeside(XY(sx(x), sy(y)))(Sprite($(at("ui-confirm", 220)), $(Rectangle(-110, -110, 220, 220)), $(ConfirmMark)))(sx(x) - 120, sy(y) - 225)
            pieces.addBeside(XY(sx(x), sy(y)))(Sprite($(at("ui-cancel", 220)), $(Rectangle(-110, -110, 220, 220)), $(CancelMark)))(sx(x) + 120, sy(y) - 225)
        }

        |(new Scene($(background, pieces), sceneWidth, sceneHeight, margins, Map.empty, mapTurn))
    }

    // Like the Arcs court: the cards everyone can see, always on top
    val court = newPane("court", Content, styles.strip)

    def stripCard(c : Card) : Elem = OnClick(c, Image(c.info.image, styles.stripCard, xlo.pointer))

    // The tab on the left of the court folds it into a one-line bar (and back), remembered in the browser;
    // the pane under it gets the room (foldCourt)
    def courtKey = Meta.settingsKey + ".court-folded"

    var courtFolded : Boolean = try { hrf.web.Local.get(courtKey, "") == "yes" } catch { case _ : Throwable => false }

    // Where the court is beside the player panels at the top (courtSideways), the tab swaps the row between
    // the two instead (asked for on 2026-10-12, as sharing it left both squashed): the panels across
    // the row with the court folded into a tab on the left (the default), or the court across the whole row
    // and no panels. Kept apart from courtFolded, so other screen shapes keep their own choice
    def courtWideKey = Meta.settingsKey + ".court-wide"

    var courtWide : Boolean = try { hrf.web.Local.get(courtWideKey, "") == "yes" } catch { case _ : Throwable => false }

    // Whether the court is folded (with the panels laid out again by foldCourt) in the present layout
    def folded = courtSideways.?(courtWide.not).|(courtFolded)

    def strip(groups : $[(Elem, $[Elem])]) =
        Div(OnClick(CourtToggle, Div(courtSideways.?("◂").|("▴").txt, styles.stripTab, xlo.pointer)) ~ groups./{ case (title, items) =>
            Div(Div(title, styles.stripTitle) ~ Div(items.any.?(items.merge).|(Div("none".txt, styles.stripEmpty)), styles.stripCards), styles.stripGroup)
        }.merge, styles.stripRow)

    // Folded: the year, then the groups' titles with their card counts, all of it tappable to unfold
    // (sideways: a narrow tab on the left, its text running down)
    def foldedStrip(titles : $[(String, Int)]) = {
        // in the side column (courtColumn) it is a bar across, as on other screens, with the short names
        val shortNames = this.courtSideways
        val courtSideways = this.courtSideways && courtColumn.not
        val item = courtSideways.?(styles.stripFoldedSideItem).|(styles.stripFoldedItem)
        // the sideways tab is short: shorter names
        def short(t : String) = t match {
            case "Developments" => "Dev."
            case "Achievements" => "Ach."
            case "Creatures" => "Creat."
            case "Jötunn Blainn" => "Blainn"
            case t => t
        }
        OnClick(CourtToggle, Div(Div(courtSideways.?("▸").|("▾").txt, styles.stripTab) ~ Div((game.year == 0).?("Setup".hlb.spn(item)).|(shortNames.?(("Year " ~ game.year.hlb ~ (game.year > game.lastYear).?(Empty).|("/" ~ game.lastYear.hl)).spn(item)).|(("Year " ~ game.year.hlb ~ (game.year > game.lastYear).?(" (extra)".txt).|(" of " ~ game.lastYear.hl)).spn(item))) ~ titles./{ case (t, n) => (shortNames.?(short(t)).|(t) ~ " " ~ ("(" + n + ")").hl).spn(item) }.merge, courtSideways.?(styles.stripFoldedSideText).|(styles.stripFoldedText)), courtSideways.?(styles.stripFoldedSide).|(styles.stripFolded), xlo.pointer))
    }

    // Your hand and played cards are in the action pane, like in Arcs and Root (Game.info, TurnModeAction)
    def drawCards() {
        // Adset: the first year's Development cards and the Achievements are dealt before the draft and shown during it
        val draft = game.year == 0 && game.adset && game.seats.any

        // Setup: only the Alternative victory cards and the Events, once drawn (setupCourt), else nothing
        val setup = game.year == 0 && draft.not

        if (setup && setupCourt.not)
            return

        val last = game.year == game.lastYear

        val developments = last.not.$(("Developments, year " ~ draft.?(1).|(game.year).hlb ~ " of " ~ game.lastYear.hl) -> draft.?(game.developments.take(game.devsIn(1))).|(game.display))

        val achievements = $(("Achievements" ~ last.not.?(", year " ~ game.lastYear.hl).|(Empty)) -> last.?(game.display).|(game.achievements))

        // Creatures module: the creature line, in activation order
        val creatures = (game.has(Creatures) || game.creatureLine.any).$(("Creatures" ~ " (left to right, numbered on the map)".spn(xstyles.smaller85)) -> game.creatureLine)

        // Wastelands: Jötunn Blainn's card once the Jötnar Camp is on the map, with where he is
        val blainn = game.jotnarCamp.any.$(("Jötunn Blainn" ~ game.blainn./{ case (f, _) => " (" ~ f.elem ~ ")" }.|(" (at his camp)".txt).spn(xstyles.smaller85)) -> $(BlainnCard))

        // Uncharted Horizons: this year's Event and the next one, and the Alternative victory cards
        val events = game.has(EventsModule).$(("Event" ~ " (this year, next)".spn(xstyles.smaller85)) -> (game.event.$ ++ game.eventDeck.take(1)))

        // its title opens the cards' rules and every clan's progress
        val victory = game.has(VictoryModule).$(OnClick(VictoryView, ("Victory: " ~ options.has(VictoryModeOption(true)).?("Jarl").|("Thane") ~ " ⓘ").spn(xlo.pointer)) -> game.victory)

        // Solo: the Automa's cards played this year, the last on the right
        val automa = game.setup.has(Automa).$(("Automa" ~ " (played this year)".spn(xstyles.smaller85)) -> game.automaPlayed)

        // Sea module: the Raid cards on the Ports, then the ones kept for the next Harvest or Start of Year
        val raids = (game.has(Sea) && (game.raids.values.exists(_.card.any) || game.raidKept.any)).$(("Raids" ~ " (on the Ports, then kept)".spn(xstyles.smaller85)) -> (game.ports./~(p => game.raids(p).card) ++ game.raidKept./(_.card)))

        val groups = setup.?(events ++ victory).|(automa ++ events ++ victory ++ developments ++ achievements ++ creatures ++ blainn ++ raids)

        if (folded) {
            val short = $(automa -> "Automa", events -> "Event", victory -> "Victory", developments -> "Developments", achievements -> "Achievements", creatures -> "Creatures", blainn -> "Jötunn Blainn", raids -> "Raids")
            val titles = short.flatMap { case (g, t) => g.map(x => t -> x._2.num) }
            court.replaceCached("folded " + courtSideways + " " + courtColumn + " " + game.year + " " + draft + " " + titles, foldedStrip(titles), resources, onClick)
        }
        else
            court.replaceCached((courtSideways, game.year, draft, game.display, game.achievements, game.creatureLine, game.event, game.eventDeck.num, game.victory, game.automaPlayed, game.raids, game.raidKept, game.jotnarCamp, game.blainn./(_._1)).toString, strip(groups./{ case (t, l) => t -> l./(stripCard) }), resources, onClick)
    }

    // The Winter cost chart, with each clan on its row and what f has to pay with
    def winterChart(f : Faction) : Elem = {
        val payers = game.setup.but(Automa).%(game.states.contains)

        // Harsh Winter counts 1 more unit per closed territory
        def counted(g : Faction) = game.states(g).winterUnits + game.eventIs("harsh-winter").??(game.controlled(g).%(game.board.closed).num)

        val rows = Winter.rows

        val cells = rows./{ case (lo, hi) =>
            val (food, wood) = Winter.cost(lo)
            val here = payers.%(g => counted(g) >= lo && counted(g) <= hi)
            val ss = here.has(f).$(styles.winterHere)
            val label = (hi == 99).?((lo + "+ units").txt).|((lo + "–" + hi + " units").txt)
            val cost = (food + wood == 0).?("nothing".txt).|($(food -> Food.elem, wood -> Wood.elem).filter(_._1 > 0).map { case (n, e) => Amount(n.hl, e) }.join(" "))
            val clans = here./(g => g.name.styled(colorOf(g))).join(", ")

            Div(label, styles.winterCell +: ss) ~ Div(cost, styles.winterCell +: ss) ~ Div(clans, styles.winterCell +: ss)
        }

        val state = game.states(f)
        val (food, wood) = EventsExpansion.winterCost(f)
        val next = Harvest.forecast(f)
        // After this year's harvest (trading, Winter) the stockpile already holds it
        val after = game.harvested.?((state.food, state.wood)).|((state.food + next.food, state.wood + next.wood))

        val events =
            game.eventIs("harsh-winter").?(("Harsh Winter".hl ~ ": each closed territory counts as 1 more unit").div).|(Empty) ~
            game.eventIs("blizzard").?(("Blizzard".hl ~ ": everyone pays 1 more " ~ Food.elem ~ " and 1 more " ~ Wood.elem).div).|(Empty)

        val short = after._1 < food || after._2 < wood

        ("Income".hlb.div ~
            ("Has " ~ Amount(state.food.hl, Food.elem) ~ " " ~ Amount(state.wood.hl, Wood.elem) ~ game.harvested.?(", harvest collected".txt).|(", after the harvest " ~ Amount(after._1.hl, Food.elem) ~ " " ~ Amount(after._2.hl, Wood.elem))).div ~
            (f.name.styled(colorOf(f)) ~ " pays " ~ (food + wood == 0).?("nothing".txt).|($(food -> Food.elem, wood -> Wood.elem).filter(_._1 > 0).map { case (n, e) => Amount(n.hl, e) }.join(" ")) ~ " for " ~ counted(f).hl ~ " units during winter").div ~
            short.?(("Not enough without trading: an unpaid Winter gives an " ~ UnrestCard.elem ~ " card").div).|(Empty) ~
            HorizontalBreak ~
            "Winter costs".hlb.div ~
            Div(cells.merge, styles.winterChart) ~
            events ~
            HorizontalBreak ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div
    }

    // Dragon Clan's Sacrificial Pyre: the token with the units on it drawn on its two circles, in their owners' colors
    def pyreElem(size : Style) : Elem = {
        val slots = $(styles.pyreSlot0, styles.pyreSlot1).zipWithIndex./{ case (s, i) =>
            game.pyre.lift(i)./(g => Image("unit-" + game.colors(g).id, $(s, styles.pyreUnit), |(g.name))).|(Div(Empty, s, styles.pyreEmpty))
        }
        val names = game.pyre.none.?("empty").|(game.pyre./(_.name).mkString(", "))
        Div(Image("token-pyre", styles.pyreImage, "Sacrificial Pyre: " + names) ~ slots.merge, styles.pyre, size)
    }

    def pyreView : Elem = {
        val units = game.pyre.none.?("none".txt).|(game.pyre./(g => g.name.styled(colorOf(g))).join(", "))

        ((Dragon.name.styled(colorOf(Dragon)) ~ " " ~ "Sacrificial Pyre".hl).hlb.div ~
            pyreElem(styles.pyreLarge).div ~
            ("Units on it: " ~ units ~ " (room for " ~ NewBloodExpansion.pyreSize.hl ~ ")").div ~
            NewBloodExpansion.variant.?(CombatText("Enemy casualties go on it after each combat. At the start of each Harvest, Dragon may put a unit from its reserve on an empty spot (Robotos's Dragon variant).")).|(
                CombatText("Enemy casualties go on it after each combat. To harvest, Dragon sacrifices a unit from it (back to its owner) or places one of its deployed units on it.")).spn(xstyles.smaller85).div ~
            HorizontalBreak ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div
    }

    // Ox Clan's Ancestral Equipment tokens in its panel: those ready face up, those used this year grayed out (so it still shows which)
    def gearRow : Elem = {
        val ready = game.gearReady.sorted./(n => Image("token-ox-" + n, styles.gearSmall, "Token " + n + ": " + GearName(n).text))
        val used = game.gearUsed.sorted./(n => Image("token-ox-" + n, $(styles.gearSmall, styles.offBoard), |("Token " + n + ", used this year")))
        (ready ++ used).none.?("Ancestral Equipment: none".txt).|((ready ++ used).merge)
    }

    // Kraken Clan's two High Tide tokens in its panel: those on the map in color, those in the reserve grayed out
    def tideRow : Elem = {
        val out = game.tides./(a => Image("token-high-tide", styles.gearSmall, "High Tide token in " + game.board.label(a)))
        val reserve = (2 - game.tides.num).times(Image("token-high-tide", $(styles.gearSmall, styles.offBoard), |("High Tide token in reserve")))
        (out ++ reserve).merge
    }

    // The Lion Kingdom's three Lords in its panel: those on its Defense Towers in color, those in the reserve grayed out
    def lordRow : Elem = {
        val out = LionExpansion.lords./(s => Image("token-lord", styles.gearSmall, "Lord in " + game.board.label(s.area)))
        val reserve = LionExpansion.reserve.times(Image("token-lord", $(styles.gearSmall, styles.offBoard), |("Lord in reserve")))
        (out ++ reserve).merge
    }

    // Minerals module: the supply, what each mineral does, the Mines and upgraded buildings
    def mineralsView : Elem = {
        val supply = Mineral.all./(m => Amount(MineralsExpansion.left(m).hl, m.elem)).join(" ")
        val built = game.buildings.values.count(_ == Mine)

        ("Minerals".hlb.div ~
            ("Left in the supply: ".txt ~ supply).div ~
            (Mine.elem ~ ": " ~ built.hl ~ " built, " ~ game.buildingsLeft(Mine).hl ~ " left in the supply; " ~ game.upgraded.num.hl ~ " building" ~ (game.upgraded.num != 1).??("s") ~ " upgraded with " ~ Stone.elem).div ~
            HorizontalBreak ~
            ("A " ~ Mine.elem ~ " costs " ~ Amount(1.hl, Wood.elem) ~ " and goes only in a territory with a creature lair. At the Harvest each player rolls the combat die and multiplies the result by their Mines (an upgraded one counts twice): ").spn(xstyles.smaller85).div ~
            CombatText("2 axes give a Stone, an axe and a skull an Iron, 2 skulls a Gem. The die face with a choice gives one symbol per Mine, each picked apart.").spn(xstyles.smaller85).div ~
            ("Each mineral is worth two resources of your choice for trading, Winter and the final fame. Resources can't be traded for minerals, and spent minerals leave the game.").spn(xstyles.smaller85).div ~
            (Stone.elem ~ " During a Build, upgrade one of your buildings for " ~ 1.hl ~ " (small) or " ~ 2.hl ~ " (large)" ~ game.options.has(BuildOrUpgrade).?(", instead of building").|("") ~ ": it then counts as two of its kind. Removed, it loses its Stone.").spn(xstyles.smaller85).div ~
            (game.has(PCVersion) && game.options.has(PCVersionUpdate)).?(("PC version: at the Harvest each " ~ Mine.elem ~ " gives a " ~ Stone.elem ~ " with no roll" ~ game.options.has(PCMineChoice).?(game.options.has(PCMinePerMine).?(", or its clan rolls for it instead, Mine by Mine").|(", or its clan rolls for its Mines instead")).|("") ~ "." ~ game.options.has(PCOneUpgrade).?(" A Build makes one upgrade, the Town Hall's included.").|("")).spn(xstyles.smaller85).div).|(Empty) ~
            (Iron.elem ~ CombatText(" In a fight, after the food, spend one to roll two combat dice and add them up.")).spn(xstyles.smaller85).div ~
            (Gem.elem ~ " When playing cards, before or after, spend one to gain the fame of a card in your discard pile; the card goes on top of your draw pile.").spn(xstyles.smaller85).div ~
            "Fan-made by Maciej Drewing (BoardGameGeek).".spn(xstyles.smaller85).div ~
            HorizontalBreak ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div
    }

    // Clan Fame upgrades: each clan's abilities, those unlocked marked, f's clan first
    def fameUpgradesView(f : Faction) : Elem = {
        val clans = (f +: game.factions.but(f)).%(g => FameUpgrade.in(g)(game).any)

        ("Clan Fame upgrades".hlb.div ~
            "A clan has each ability while its fame is at least the amount.".spn(xstyles.smaller85).div ~
            clans./{ g =>
                HorizontalBreak ~
                g.elem.div ~
                FameUpgrade.in(g)(game)./{ u =>
                    val st = game.fameUnlocked.has(u).?($(styles.onBoardWrap)).|($(styles.offBoardWrap))
                    (Amount(u.fame.hl, FameIcon()) ~ " " ~ u.name.hl ~ ": " ~ CombatText(u.text) ~ u.ready.not.?(" (not in the game yet)").|("") ~ (u.warchief && game.has(Warchiefs).not).?(" (needs the Warchiefs module)").|("") ~ (u.name == "Under Pressure" && PCExpansion.scorchedSeen).?(" PC version: only to a territory you see, and a neutral one (no clan there) too.").|("")).spn(xstyles.smaller85).styled(st).div
                }.merge
            }.merge ~
            "Fan-made by Marzaus (Discord, northgard-fanmade-content).".spn(xstyles.smaller85).div ~
            HorizontalBreak ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div
    }

    // Alternative fame gains: every clan's fame (hidden ones as "?") and Altar of Kings, how fame is gained and how the fame win works,
    // f's clan first (the player panel's fame tapped; asked for on 2026-11-13)
    def fameGainsView(f : Faction) : Elem = {
        val goal = FameGainsExpansion.goal
        val closed = game.options.has(FameAltarClosed)
        def small(e : Elem) = e.spn(xstyles.smaller85).div
        // An Altar of Kings the viewers can see (PC version: not under the fog of war) in a territory g controls
        def seen(t : Territory) = game.has(PCVersion).not || game.isOver || viewers.none || PCExpansion.visible(viewers, t)
        def altar(g : Faction) : Elem = {
            val altars = game.controlled(g).%(seen).%(t => game.buildingsIn(t).exists(_._2 == AltarOfKings))
            if (altars.exists(t => closed.not || game.board.closed(t))) ("controls an " ~ AltarOfKings.elem ~ closed.?(" in a closed territory").|("")).spn(styles.onBoardWrap)
            else if (altars.any) ("its " ~ AltarOfKings.elem ~ " isn't in a closed territory")
            else ("no " ~ AltarOfKings.elem)
        }
        val clans = (f +: game.factions.but(f)).but(Automa).%(game.states.contains)
        val yours = game.fameKept.get(f).%(_ => viewers.has(f))
        val domination = game.has(PCVersion) && PCExpansion.dominationWins

        ("Alternative fame gains".hlb.div ~
            clans./{ g =>
                (g.elem ~ ": " ~ Amount(fameHidden(g).?("?".hl).|(g.fame.hl), FameIcon()) ~ ", " ~ altar(g) ~
                    game.fameResolved.filter(_._1 == g).map(x => ", resolved " ~ x._2.elem).merge ~
                    game.fameKept.contains(g).?(", an Achievement kept").|("")).div
            }.merge ~
            HorizontalBreak ~
            "The fame win".hlb.div ~
            small("A clan with " ~ Amount(goal.hl, FameIcon()) ~ " or more that controls an " ~ AltarOfKings.elem ~ closed.?(" in a closed territory").|("") ~ " wins at once" ~ game.teams.?(", with its team").|("") ~ ". Several at once: the most fame wins, then the most territories controlled, units and buildings.") ~
            small(domination.?("Three closed territories with large buildings don't win. The " ~ "Domination victory".hl ~ " still does: the last clan holding its " ~ TownHall.elem ~ " wins at once.").|("It is the only way to win: three closed territories with large buildings don't.".txt)) ~
            small("If nobody has won after year " ~ game.lastYear.hl ~ ", the game goes on, year after year, until a clan does.") ~
            HorizontalBreak ~
            "Fame gained".hlb.div ~
            small("Building: " ~ Amount(1.hl, FameIcon()) ~ " for each small building placed, " ~ Amount(2.hl, FameIcon()) ~ " for each large one, and " ~ Amount(3.hl, FameIcon()) ~ " more for an " ~ AltarOfKings.elem ~ " (" ~ Amount(5.hl, FameIcon()) ~ "). Free buildings count; a replaced building doesn't.") ~
            small("Upgrades: " ~ Amount(5.hl, FameIcon()) ~ " for each clan upgrade bought.") ~
            small("Fights against a clan: " ~ Amount(1.hl, FameIcon()) ~ " for winning, " ~ Amount(1.hl, FameIcon()) ~ " for each enemy unit killed and " ~ Amount(5.hl, FameIcon()) ~ " for an enemy warchief, won or lost" ~ game.options.has(FameRetreatKills).?("; the loser's figures lost with nowhere to retreat count as killed").|("") ~ ". Fights against creatures give only their usual fame.") ~
            small("Development cards: their fame when taken, none at the end.") ~
            small("Achievements: each clan was dealt two and kept one face down. Once, on its turn, it may resolve it for the fame it gives then (not an action); unresolved, it gives nothing. The last year reveals no Achievements." ~ yours./(c => " Yours: " ~ c.elem ~ " (" ~ Amount(CommonExpansion.cardFame(f, c).hl, FameIcon()) ~ " now).").|(Empty)) ~
            (game.has(PCVersion) && game.options.has(PCScoutFame)).?(small("PC version: each scout gives " ~ Amount(1.hl, FameIcon()) ~ ".")).|(Empty) ~
            small("The usual fame still comes too: exploring closed territories, defeating creatures, the " ~ AltarOfKings.elem ~ " at each harvest, card effects; Unrest still costs fame.") ~
            game.has(FameUpgradesModule).?(small("Clan Fame upgrades: fame is public, Achievements and Unrest cards count when taken, and each clan has abilities while its fame is at least " ~ 20.hl ~ ", " ~ 50.hl ~ " or " ~ 100.hl ~ " (tap the upgrades line in its panel).")).|(Empty) ~
            small("Fan-made by Marzaus (Discord, northgard-fanmade-content).".txt) ~
            HorizontalBreak ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div
    }

    // Military paths module: the clan's MXP and path, how MXP is gained and the three paths, the clan's levels marked
    def militaryView(f : Faction) : Elem = {
        val path = game.paths.get(f)
        val level = MilitaryExpansion.level(f)
        val next = MilitaryExpansion.thresholds.find(_ > MilitaryExpansion.mxp(f))
        def small(e : Elem) = e.spn(xstyles.smaller85).div

        val others = game.factions.but(f).but(Automa).%(game.states.contains)./(g => (g.elem ~ ": " ~ MilitaryLabel(g).elem).div).merge

        ("Military paths".hlb.div ~
            (f.elem ~ ": " ~ MilitaryLabel(f).elem ~ next./(n => " (next level at " ~ MXP(n).elem ~ ")").|(Empty)).div ~
            others ~
            HorizontalBreak ~
            small("Military experience (" ~ MXP.icon ~ " MXP): twice the fame of each creature defeated; for winning a fight against a clan, 1 for each enemy figure it began with; in a fight against a clan, won or lost, 2 for each enemy unit killed (Militia and bodyguards too) and 10 for an enemy warchief; 3 for destroying an enemy " ~ DefenseTower.elem ~ ".") ~
            small("Level 1 at " ~ MXP(5).elem ~ ", when a path is chosen for the rest of the game; level 2 at " ~ MXP(50).elem ~ ", level 3 at " ~ MXP(100).elem ~ ".") ~
            MilitaryPath.all.%(p => p != Leadership || game.has(Warchiefs))./{ p =>
                HorizontalBreak ~
                (p.elem ~ path.has(p).?(" (" ~ f.elem ~ ")").|(Empty)).div ~
                p.levels.zipWithIndex./{ case (l, i) =>
                    val reached = path.has(p) && level > i
                    val st = reached.?($(styles.onBoardWrap)).|(path.has(p).?($(styles.offBoardWrap)).|($))
                    (("Level " + (i + 1) + ": ").hl ~ l./(s => CombatText(s)).join(" ")).spn(xstyles.smaller85).styled(st).div
                }.merge
            }.merge ~
            small("Fan-made by Marzaus (Discord, northgard-fanmade-content).".txt) ~
            HorizontalBreak ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div
    }

    // Alternative victory: f's mark for a card, ✓ when fulfilled, the validation count, or ✗
    def victoryMark(f : Faction, c : VictoryCard) : Elem =
        if (VictoryExpansion.fulfilled(f, c)) "✓".styled(styles.fame)
        else c.target./(n => game.progressOf(f, c.id).hl ~ "/" ~ n.toString : Elem).orElse(VictoryExpansion.mapCount(f, c)./ { case (k, n) => k.hl ~ "/" ~ n.toString : Elem }).|("✗".txt)

    // Alternative victory: the cards in play, what each asks, and where every clan (or team) stands
    // (the panels' "Victory:" line and the cards in the shared strip open it; asked for on 2026-11-05)
    def victoryView : Elem = {
        val jarl = options.has(VictoryModeOption(true))
        val clans = game.factions.but(Automa).%(game.states.contains)
        val how : Elem =
            if (VictoryExpansion.allCards) ((jarl.?("Jarl").|("Thane")).hl ~ ": a " ~ game.teams.?("team").|("clan") ~ " that fulfils all " ~ game.victory.num.hl ~ " cards at the end of a year wins" ~ game.teams.?(" (teammates may fulfil different cards)").|("") ~ ".")
            else ("Thane".hl ~ ": a " ~ game.teams.?("team").|("clan") ~ " that fulfils the " ~ "Map Control".hl ~ " card and one " ~ "Wealth".hl ~ " card at the end of a year wins" ~ game.teams.?(" (teammates may fulfil different cards)").|("") ~ ".")

        val rows = game.victory./{ c =>
            val marks = clans./(g => (g.elem ~ " " ~ victoryMark(g, c)).spn(styles.gearRow)).join(", ")
            OnClick(c, Image(c.info.image, styles.gearLarge, xlo.pointer).alt(c.name).div(styles.gearCell)) ~
                ((c.mapControl.?("Map Control").|("Wealth").txt.spn(xstyles.smaller85) ~ " " ~ c.elem).div ~
                    c.info.text.spn(xstyles.smaller85).div ~
                    marks.spn(xstyles.smaller85).div).div(styles.gearCell)(styles.winterCell)
        }

        ("Alternative victory".hlb.div ~
            how.spn(xstyles.smaller85).div ~
            rows.merge.div(styles.tideTable) ~
            "✓ fulfilled, 2/6 the count so far, ✗ not yet. Tap a card to see it larger.".spn(xstyles.smaller85).div ~
            HorizontalBreak ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div
    }

    // What a High Tide token does, and where each one is
    def tideView : Elem = {
        val rows = 0.until(2).$./{ n =>
            val where : Elem = game.tides.lift(n)./(a => "on the map in " ~ a.elem).|("in reserve".txt)
            (Image("token-high-tide", $(styles.gearLarge) ++ (n >= game.tides.num).$(styles.offBoard), |("High Tide token")).div(styles.gearCell) ~
                where.div(styles.gearCell)(styles.winterCell))
        }

        ((Kraken.name.styled(colorOf(Kraken)) ~ " " ~ "High Tide".hl).hlb.div ~
            rows.merge.div(styles.tideTable) ~
            ("Before playing a Kraken card, Kraken may place a High Tide token in a territory it controls (with both on the map, " ~
                "it may move one there instead). A token returns to the reserve when Kraken no longer controls its territory.").spn(xstyles.smaller85).div ~
            CombatText("Combat step 4: enemies fighting Kraken in a territory with a High Tide token suffer 1 casualty.").spn(xstyles.smaller85).div ~
            "The Kraken cards' Kraken Clan and Knowledge from Beyond use the territories with a High Tide token.".spn(xstyles.smaller85).div ~
            HorizontalBreak ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div
    }

    // All seven tokens: what each does, and where it is (ready, used, on the map or in the pile, which shows its number on top)
    def gearView : Elem = {
        val rows = 1.to(7).$./{ n =>
            val where : Elem =
                if (game.gearReady.has(n)) "ready".styled(styles.ledgerGain)
                else if (game.gearUsed.has(n)) "used this year, ready next year".txt
                else game.gear.find(_._2 == n)./{ case (s, _) => "on the map in " ~ s.area.elem }
                    .|(game.gearPile.headOption.has(n).?("in the pile, on top".txt).|("in the pile".txt))
            // Face down when used or in the pile
            val back = game.gearUsed.has(n) || (game.gear.values.$.has(n).not && game.gearReady.has(n).not)
            (Image("token-ox" + back.??("-back") + "-" + n, styles.gearLarge, "Token " + n).div(styles.gearCell) ~
                (("Token " + n).hl ~ ": " ~ CombatText(GearName(n).text)).div(styles.gearCell)(styles.winterCell) ~
                where.div(styles.gearCell)(styles.winterCell))
        }

        ((Ox.name.styled(colorOf(Ox)) ~ " " ~ "Ancestral Equipment".hl).hlb.div ~
            rows.merge.div(styles.gearTable) ~
            "One token may be used in each fight (two with Torfin); a used token turns face down until the next year.".spn(xstyles.smaller85).div ~
            HorizontalBreak ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div
    }

    // One token on the map, tapped: what it does in a fight, and how Ox Clan takes it
    def gearTokenView(s : SpaceRef, n : Int) : Elem = {
        val does = n match {
            case 1 => "Combat step 2: if Ox Clan spends food in the fight, +1 combat point."
            case 2 => "Combat step 1: +1 combat point."
            case 3 => "Combat step 4: Ox Clan may reroll its combat die."
            case 4 => "Combat step 1: +2 combat points."
            case 5 => "Combat step 2: +2 combat points for each food Ox Clan spends, instead of +1."
            case 6 => "Combat step 6: the enemy suffers 1 more casualty."
            case _ => "Combat step 6: Ox Clan ignores 1 of its casualties."
        }
        val owner = game.controlled(Ox).exists(_.areas.contains(s.area))

        ((Ox.name.styled(colorOf(Ox)) ~ " " ~ "Ancestral Equipment".hl).hlb.div ~
            Image("token-ox-" + n, styles.gearLarge, "Token " + n).div ~
            (("Token " + n).hl ~ " in " ~ s.area.elem).div ~
            CombatText(does).div ~
            HorizontalBreak ~
            ("Before playing an Ox card, Ox Clan may take one token from a territory it controls into its reserve" ~
                owner.??(" (it controls this one)") ~ ". " ~
                "It may use one token from its reserve in each fight (two with Torfin); a used token turns face down until the next year.").spn(xstyles.smaller85).div ~
            HorizontalBreak ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div(xlo.flexvcenter)
    }

    // A player's discard pile, newest card last
    def discardPile(f : Faction) : Elem = cardPile(f, " discard pile", game.states(f).discard, DiscardPile(f))

    def activeCards(f : Faction) : Elem = cardPile(f, " active cards (played this year)", game.states(f).active, ActiveCards(f))

    def loreTree(f : Faction) : Elem = cardPile(f, LionExpansion.faith(f).?(" Faith Tree").|(" Lore Tree"), game.states(f).upgrades, LoreTree(f))

    // Tapping a clan's fame: the Development cards, Achievements and clan upgrades it took, each group in the order taken (Marzaus on
    // Discord, 2026-12-03, playing several games at once: "what upgrades I bought and what devs I took, without going through the log");
    // with Alternative fame gains, its view follows
    def cardsTaken(f : Faction) : Elem = {
        val l = f.taken
        def group(title : String, cc : $[Card]) : Elem =
            (title.hl.div ~ cc.none.?("None yet".spn(xstyles.smaller85).div).|(Div(cc./(c => OnClick(PileCard(c, CardsTaken(f)), Image(c.info.image, styles.discardCard, xlo.pointer))).merge, styles.discardCards))).div

        val cards = ((f.name.styled(colorOf(f)) ~ " cards taken").hlb.div ~
            group("Development cards", l.of[Development]) ~
            (l.of[Achievement].any || game.year >= game.lastYear).?(group("Achievements", l.of[Achievement])).|(Empty) ~
            group(LionExpansion.faith(f).?("Clan upgrades (Faith Tree)").|("Clan upgrades (Lore Tree)"), l.%(c => c.is[Development].not && c.is[Achievement].not)) ~
            ("Tap the lore for the upgrades left." : Elem).spn(xstyles.smaller85).div
        ).div

        if (FameGainsExpansion.on)
            cards ~ HorizontalBreak ~ fameGainsView(f)
        else
            (cards ~ HorizontalBreak ~ "(tap to close)".spn(xstyles.smaller85).div).div
    }

    // Tapping a card opens it full screen, and tapping again comes back to the pile (PileCard), as Root does
    def cardPile(f : Faction, what : String, l : $[Card], back : Any) : Elem = {
        ((f.name.styled(colorOf(f)) ~ what).hlb.div ~
            l.none.?("No cards".txt.div).|(Div(l./(c => OnClick(PileCard(c, back), Image(c.info.image, styles.discardCard, xlo.pointer))).merge, styles.discardCards)) ~
            "(tap to close)".spn(xstyles.smaller85).div
        ).div
    }

    // The player panels left to right in turn order, from the player who went first this year (before the first year, the
    // first player once picked, else the seat order). Adset plays in its random seat order (game.seats), not the players' order
    def panelOrder : $[Player] = {
        val order = game.seats.any.?(game.seats).|(game.players)

        game.yearFirst.orElse(Option(game.first)).flatMap(game.ftp.get).filter(order.contains) match {
            case Some(p) => order.dropWhile(_ != p) ++ order.takeWhile(_ != p)
            case None => order
        }
    }

    def statusPane(p : Player) = statuses(panelOrder.indexOf(p))

    // Adset: a player who hasn't drafted a clan yet, in their color, with their seat
    def seatStatus(p : Player) {
        val container = statusPane(p)
        val color = elem.styles.get(AdsetExpansion.color(p))
        val label = p.as[Seat]./(_.name).|("")
        val name = resources.getName(p)./(n => hrf.Champion.mark(n, _.styled(color)(styles.title)) ~ " " ~ label.txt).|(label.styled(color)(styles.title))
        val seat = game.seats.indexOf(p)
        val note = (seat >= 0).?(("Seat " + (seat + 1)).hl ~ ", choosing a clan".txt).|("Seating...".txt)

        container.replace(Div(Div(name), styles.smallname) ~ note.div, resources)

        container.attach.parent.style.outline = game.highlight.faction.has(p).?("2px solid #aaaaaa").|("")
    }

    // The clans whose player looks at this screen: the one asked, or, while waiting, this browser's only player (none for spectators
    // and, between turns, for hotseat games)
    var viewers : $[Faction] = $

    def look(l : $[Faction]) {
        if (l != viewers) {
            viewers = l
            if (game.states.nonEmpty)
                game.factions.%(game.ftp.contains).foreach(factionStatus)
            // PC version: the fog of war is the viewers'
            if (game.has(PCVersion) && game.states.nonEmpty)
                drawMap()
        }
    }

    // Fame tokens are kept face down: the panels show only the viewer's and its teammates' fame, everyone's once the game is over
    // or in games set to Public fame
    // (Clan Fame upgrades: always public, 2026-11-12)
    def fameHidden(f : Faction) : Boolean = game.isOver.not && game.options.has(PublicFame).not && game.has(FameUpgradesModule).not && viewers.exists(v => v == f || game.mates(v).has(f)).not

    // The setup's Undo choice (UndoChoice in options.scala): none, or with Limited undo none past a die roll, a shuffle or a
    // random pick, or past a card, tile or token taken from a face-down pile (Game.revealedSince); the state after n actions is
    // overrideGame while the log is rewound. A Ranked game (RankedGame) always has at least Limited undo, whatever the Undo choice
    // (owner, 2026-11-29: no undoing card draws and dice rolls in ranked games); display only, so no game records change
    override def undoBlocked(n : Int, actions : $[ExternalAction]) : |[Elem] = {
        val now = currentGame
        val ranked = now.options.has(RankedGame) && now.options.has(LimitedUndo).not
        val label = ranked.?("Ranked game: ").|("Limited undo: ")

        if (now.options.has(NoUndo))
            |("No undo in this game".hl)
        else
        if (now.options.has(LimitedUndo) || ranked) {
            if (actions.drop(n).exists(_.unwrap.is[OracleAction]))
                |(label.hl ~ "can't go back past a die roll or a shuffle")
            else
            if (overrideGame.exists(now.revealedSince))
                |(label.hl ~ "can't go back past a card or tile drawn or seen")
            else
            if (othersMovedSince(now, n, actions))
                |(label.hl ~ "can't go back past another player's move")
            else
                None
        }
        else
            None
    }

    // Limited undo (and Ranked games) keep a player to their own moves (Marzaus on Discord, northgard-feedback, 2026-12-10, "limit
    // the redo one can do only up to his moves, not others"): true when an action after the first n, not undone since, was made by
    // a person this device doesn't play (undoers, set by the runner: the player's own seat online, every person here in a local
    // game). Bots' and the Automa's moves don't count, nor automatic steps; an Adset seat counts as the clan it drafted
    def othersMovedSince(now : Game, n : Int, actions : $[ExternalAction]) : Boolean = {
        val mine : Set[Any] = undoers./~(p => $(p : Any) ++ (p : Any).as[Player]./~(now.ptf.get).$).toSet

        def person(o : Any) : Boolean = o match {
            case f : Faction => now.human(f)
            case s : Seat => now.ptf.get(s)./(now.human).|(now.options.of[BotSeatOption].exists(_.seat == s).not)
            case _ => false
        }

        val undone : Set[Int] = actions.zipWithIndex./~{
            case (a, j) => a.unwrap match {
                case UndoAction(_, _, t) => t.until(j).$
                case _ => $
            }
        }.toSet

        actions.zipWithIndex.drop(n).exists { case (a, i) =>
            undone.contains(i).not && (a.unwrap match {
                case a : FactionAction => mine.contains(a.self).not && person(a.self)
                case _ => false
            })
        }
    }

    // The bot playing a clan (or its Adset seat) and its level, None for a person: the seats the game was started with know it
    // (callbacks.bot); a bot they don't know (a game opened some other way) is just "Bot"
    def playerType(f : Faction) : Option[String] =
        if (f == Automa)
            |("Level " + AutomaExpansion.level(game))
        else
            callbacks.bot(game.ftp(f)).orElse(game.human(f).not.?("Bot"))

    // the panels show the clans in place of the players' names (tapping a name swaps them all)
    var showClans = false

    def factionStatus(f : Faction) {
        val container = statusPane(game.ftp(f))

        // The player's name (human players in online games) in the player's color, after the clan's emblem without its gold ring, in a ring of the player's color as in My Online Games (2026-12-13, asked for);
        // tapping the name swaps every panel to the clans, the clan's emblem and name, and back, as in Root (2026-12-04, asked for).
        // Tapping the emblem, or the clan's name where there is no player name, shows the clan's abilities, upgrades and warchief
            val emblem = game.colors.get(f)./(c => Image("overview-clan-" + f.style, styles.nameRing, ExternalStyle("hrf-ring-ng-" + c.id))).|(Image("clan-" + f.style, styles.nameEmblem))
            val clanName = ((f != Automa).?(OnClick(ClanInfo(f), emblem(xlo.pointer)) ~ " ".txt).|(Empty) : Elem)
        val name = resources.getName(game.ftp(f))./(n =>
            if (showClans)
                clanName ~ OnClick("swap-names", f.name.styled(colorOf(f))(styles.title).spn(styles.tappable)(xlo.pointer))
            else
                clanName ~ OnClick("swap-names", hrf.Champion.mark(n, _.styled(colorOf(f))(styles.title)).spn(styles.tappable)(xlo.pointer))
        ).|(clanName ~ OnClick(ClanInfo(f), f.name.styled(colorOf(f))(styles.title).spn(styles.tappable)(xlo.pointer)))

        if (!game.states.contains(f)) {
            container.replace(Div(Div(name), styles.smallname, xlo.pointer), resources, {
                case x => onClick(x)
            })
            return
        }

        // A bot playing the clan: a robot's head before the name, tapped, its level (Easy, Hard, the Automa's; Robotos lists
        // the cheats); a person gets no icon
        val bot = game.robotos(f).?(OnClick(RobotosInfo(f), BotIcon().spn(styles.tappable)(xlo.pointer)) ~ " ".txt).|(
            playerType(f)./(_ => OnClick(PlayerTypeInfo(f), BotIcon().spn(styles.tappable)(xlo.pointer)) ~ " ".txt).|(Empty))

        // The first player marker beside the name
        val first = (game.first == f).?(" ".txt ~ FirstPlayerIcon()).|(Empty)

        val title = Div(Div(bot ~ name ~ first), styles.smallname, styles.titleLine, xlo.pointer)

        val state = game.states(f)

        // Training Fields: victory points, units, the resources and Monopolies that score when the opponent refreshes, the Action cards
        if (game.training) {
            val (food, wood, lore) = Training.resources(f)
            val vp = (state.fame.hlb ~ " of " ~ Training.goal.hl ~ " VP").div
            val units = (Amount(game.onMap(f).hl, UnitIcon()) ~ " on the map, " ~ game.reserve(f).hl ~ " in reserve").div
            val res = (Amount(food.hl, Food.elem) ~ " " ~ Amount(wood.hl, Wood.elem) ~ " " ~ Amount(lore.hl, Lore.elem) ~ " controlled").div
            val scores = ("Scores " ~ Training.score(f).hl ~ " VP on a Refresh" ~ (Training.monopolies(f) > 0).?(" (" ~ Training.monopolies(f).hl ~ " Monopol" ~ (Training.monopolies(f) > 1).?("ies").|("y") ~ ")").|(Empty)).div
            val cards = ("Cards: ".txt ~ game.drills.get(f)./(_.num).|(0).hl ~ " face up, " ~ (Drill.all.num - game.drills.get(f)./(_.num).|(0)).hl ~ " face down").div
            container.replace((title.div ~ vp ~ units ~ res ~ scores ~ cards).div(styles.statusUpper)(xlo.flexVX)(ExternalStyle("hide-scrollbar")).pointer.onClick.param(f), resources, {
                case x => onClick(x)
            })

            container.attach.parent.style.outline = game.highlight.current.has(f).?("2px solid #aaaaaa").|(game.highlight.faction.has(f).?("2px dashed #aaaaaa").|(""))

            return
        }

        // Each number with its icon: "2 [food]" in a row, with the Stacked setting the icon above the number, with Reverse Stacked the number above the icon
        val reverse = callbacks.settings.has(ReverseStackedPanels)
        val stacked = reverse || callbacks.settings.has(StackedPanels)
        def item(n : Elem, e : Elem) : Elem = stacked.?(reverse.?(n.div ~ e.div).|(e.div ~ n.div).spn(styles.stackedItem)).|(Amount(n, e))
        def row(l : $[Elem]) : Elem = stacked.?(l.merge).|(l.join(" "))

        // Sea module: the units away on Raids
        val raiding = SeaExpansion.raiders(f)
        // Units on the map, the warchief (its token and name, grayed out while in the reserve) and the units left in the supply
        val onMap = item(game.onMap(f).hl ~ (raiding > 0).?(" (" ~ raiding.hl ~ " " ~ ShipIcon() ~ ")").|(Empty), UnitIcon())
        val chief = game.has(Warchiefs).$ {
            val here = game.chiefs.contains(f)
            val token = Image(Warchief.figure(f), styles.inlineIcon).alt(Warchief.name(f))
            val name = here.?(Warchief.elem(f)).|(Warchief.name(f).txt)
            stacked.?(item(name, token)).|(token ~ name).spn(here.?(styles.onBoard).|(styles.offBoard))
        }
        val units = row(onMap +: chief :+ item(game.reserve(f).hl, SupplyIcon())).div

        // Cards to draw, in hand, played this year and discarded; tapping the white card shows the cards played this year, the red one the discards
        val cardRow = row($(
            item(state.draw.num.hl, CardIcon.draw),
            item(state.hand.num.hl, CardIcon.hand),
            OnClick(ActiveCards(f), item(state.active.num.hl, CardIcon.active).spn(xlo.pointer)),
            OnClick(DiscardPile(f), item(state.discard.num.hl, CardIcon.discard).spn(xlo.pointer))
        ))
        val cards = stacked.?(cardRow.div(styles.panelLine)).|(cardRow.div(styles.panelLine)(styles.cardLine))

        // New Blood: Kraken's High Tide tokens, Ox's Ancestral Equipment tokens
        val nb = f match {
            case Kraken => OnClick(TideView, tideRow.div(styles.gearRow)(xlo.pointer))
            case Lion => OnClick(ClanAbilityInfo(Lion), lordRow.div(styles.gearRow)(xlo.pointer))
            // no line while Ox has no token ready or used ("Ancestral Equipment: none" sat under the panel's drag handle at the start)
            case Ox if game.gearReady.any || game.gearUsed.any => OnClick(GearView, gearRow.div(styles.gearRow)(xlo.pointer))
            case Automa => ("Cards: ".txt ~ game.automaActions.num.hl ~ " to play, " ~ game.automaDeck.num.hl ~ " in its pile").div
            case _ => Empty
        }

        // Team play: the player's team
        // Dragon's Sacrificial Pyre, small, at the start of this line (tapping it shows it full size)
        val pyreMark = (f == Dragon).?(OnClick(PyreView, pyreElem(styles.pyreSmall).spn(xlo.pointer)) ~ " ").|(Empty)

        val marks = (pyreMark ~ game.teams.?(game.teamName(f) ~ " ").|(Empty) ~ (state.passed && game.isOver.not).?(" Passed".txt).|(Empty)).div

        // Alternative victory: one mark per card, in the strip's order: ✓ when fulfilled, the validation count, or ✗
        // (tapping it lists the cards with their rules and every clan's progress, VictoryView)
        val goals = game.has(VictoryModule).?(OnClick(VictoryView, ("Victory: ".txt ~ game.victory./(c => victoryMark(f, c)).join(" ")).div(xlo.pointer))).|(Empty)

        // The resources and fame, and under them the next harvest as things stand and the Winter costs, one column each (tapping them shows
        // the whole Winter chart). Compact: "2 [food]" in each cell; Stacked: the icons head the columns; Reverse Stacked: they go under the stockpile
        val next = Harvest.forecast(f)
        val (winterFood, winterWood) = EventsExpansion.winterCost(f)
        // The columns: the icon, the stockpile, the harvest's gain and the Winter cost
        // Dragon Clan: 1 more food or wood for the sacrifice, shown as a range on both, its upper end faint as only one of them gets it
        // (none in Robotos's Dragon variant)
        val pyre = (f == Dragon && NewBloodExpansion.variant.not && game.dragonHarvest.has(false).not && (game.dragonHarvest.any || NewBloodExpansion.sacrificeOptions(f))).??(NewBloodExpansion.dragonExtra(f, false))
        // Tapping the lore (its icon or stockpile) opens the clan's Lore Tree
        case class Column(icon : Elem, has : Int, gain : Int, cost : Int, extra : Boolean = false, open : |[Any] = None, hidden : Boolean = false) {
            // Another player's fame is hidden (the fame tokens are kept face down), its harvest's fame isn't
            def stock : Elem = hidden.?("?".hl).|(has.hl)
        }
        val columns = $(
            Column(Food.elem, state.has(Food), next.food, winterFood, pyre.has(Food)),
            Column(Wood.elem, state.has(Wood), next.wood, winterWood, pyre.has(Wood)),
            Column(Lore.elem, state.has(Lore), next.lore, 0, open = LionExpansion.faith(f).not.?(LoreTree(f))),
        ) ++
            // The Lion Kingdom's Faith (LionFaith); its clan upgrades cost Faith, so it opens the Lore Tree
            LionExpansion.faith(f).$(Column(Faith.elem, state.faith, next.faith, 0, open = |(LoreTree(f)))) :+
            Column(FameIcon(), state.fame, next.fame, 0, open = (f != Automa).?(CardsTaken(f)), hidden = fameHidden(f))

        // Each cell taps through to the Winter chart, the lore's to the Lore Tree (one OnClick per cell: nested ones would pass both)
        def open(o : |[Any], e : Elem) : Elem = o.orElse(if (f != Automa) |(WinterChart(f)) else None)./(x => OnClick(x, e.div(styles.ledgerCell)(xlo.pointer))).|(e.div(styles.ledgerCell))
        def cell(e : Elem) : Elem = open(None, e)
        def none : Elem = cell("–".spn(styles.ledgerNone))
        // The stockpile with its icons in the compact panels; the harvest and Winter numbers alone, under them, green and red
        def signed(n : Int, sign : String, s : Style) : Elem = (n > 0).?(cell((sign + n).styled(s))).|(none)

        val icons = cell(Empty) ~ columns./(c => open(c.open, c.icon)).merge
        val stock = cell(Empty) ~ columns./(c => open(c.open, stacked.?(c.stock).|(Amount(c.stock, c.icon)))).merge
        // Once this year's harvest is collected (trading, Winter) the row is grayed out, so it isn't taken for income still to come
        def faded(e : Elem) : Elem = game.harvested.?(e.styled(styles.ledgerPast)).|(e)
        def gain(c : Column) : Elem = cell(faded(c.extra.?((("+" + c.gain).styled(styles.ledgerGain) ~ ("-" + (c.gain + 1)).styled(styles.ledgerGain, styles.ledgerMaybe)).spn).|((c.gain > 0).?(("+" + c.gain).styled(styles.ledgerGain)).|("–".spn(styles.ledgerNone)))))
        val harvest = cell(faded(SeasonIcon.harvest)) ~ columns./(gain).merge
        val winter = (f != Automa).?(cell(SeasonIcon.winter) ~ columns./(c => signed(c.cost, "-", styles.ledgerLoss)).merge).|(Empty)

        val rows = stacked.?(reverse.?(stock ~ icons ~ harvest ~ winter).|(icons ~ stock ~ harvest ~ winter)).|(stock ~ harvest ~ winter)
        val grid = rows.div(styles.ledger)((columns.num > 4).$(styles.ledgerFaith : Style) ++ stacked.not.$(styles.ledgerCompact : Style))
        val ledger = grid

        // Minerals module: the Mines, then the Stone, Iron and Gem held (tapping them shows the supply and what each does)
        val minerals = (game.has(MineralsModule) && f != Automa).?(OnClick(MineralsView, row(item(MineralsExpansion.mines(f).hl, Image(Mine.image, styles.inlineIcon).alt("Mines")) +: Mineral.all./(m => item(state.mineral(m).hl, m.elem))).div(styles.panelLine)(xlo.pointer))).|(Empty)

        // Military paths module: the MXP, the path and its level (tapping them shows the paths)
        val military = (game.has(MilitaryModule) && f != Automa).?(OnClick(MilitaryView(f), MilitaryLabel(f).elem.div(styles.panelLine)(xlo.pointer))).|(Empty)

        // Clan Fame upgrades: the abilities unlocked (tapping them shows every clan's)
        val upgrades = (game.has(FameUpgradesModule) && FameUpgrade.in(f)(game).any).?(OnClick(FameUpgradesView(f), FameUpgradesLabel(f).elem.div(styles.panelLine)(xlo.pointer))).|(Empty)

        val content = (title.div ~ cards ~ units ~ ledger ~ minerals ~ military ~ upgrades ~ nb ~ goals ~ marks).div(styles.statusUpper)(xlo.flexVX)(ExternalStyle("hide-scrollbar")).pointer.onClick.param(f)

        container.replace(content, resources, {
            case x => onClick(x)
        })

        if (game.highlight.current.has(f))
            container.attach.parent.style.outline = "2px solid #aaaaaa"
        else
        if (game.highlight.faction.has(f))
            container.attach.parent.style.outline = "2px dashed #aaaaaa"
        else
            container.attach.parent.style.outline = ""
    }

    def updateStatus() {
        0.until(arity).foreach { n =>
            game.ptf.get(game.players(n))./(factionStatus).|(seatStatus(game.players(n)))
        }

        if (overlayPane.visible)
            overlayPane.vis()
        else
            overlayPane.invis()

        drawMap()

        drawCards()

        refitFolded()
    }

    val layoutZoom = 0.49 * 0.88

    val kkk = 1.18 / 30

    val layouts = $(Layout("base",
        $(
            BasicPane("status", 15, (arity >= 4).?(24).|(18), Priorities(top = 3, right = 2, maxXscale = 1.8, maxYscale = 1.8, grow = 1)),
            BasicPane("court", 80, 20, Priorities(top = 3, left = 3, maxXscale = 1.5, maxYscale = 1.5, grow = -2)),
            BasicPane("log", 32, 16, Priorities(right = 1)),
            BasicPane("map-small", 73, 64, Priorities(top = 2, left = 1, grow = 3)),
            BasicPane("action-a", 64/1.5, 36, Priorities(bottom = 1, right = 3, grow = 2)),
            BasicPane("action-b", 55/1.5, 47, Priorities(bottom = 1, right = 3, grow = 2, maxXscale = 1.2)),
        )
       ./(p => p.copy(kX = p.kX * layoutZoom, kY = p.kY * layoutZoom))
    ))./~(l =>
        l.copy(name = l.name + "-fulldim", panes = l.panes./{
            case p : BasicPane if p.name == "map-small" => FullDimPane(p.name, p.kX, p.kY, p.pr)
            case p => p
        }, boost = 1.2) ::
        l.copy(name = l.name + "-plus20", panes = l.panes./{
            case p : BasicPane if p.name == "map-small" => BasicPane(p.name, p.kX * 1.2, p.kY * 1.2, p.pr)
            case p => p
        }, boost = 1.1) ::
        l.copy(name = l.name + "-normal")
    )./~(l =>
        // The player panels always go in a row along the top
        l.copy(name = l.name + "-horizontal", panes = l.panes./{
            case p : BasicPane if p.name == "status" => p.copy(name = "status-horizontal", kX = p.kX * arity)
            case p => p
        }) :: Nil
    )./~(l =>
        l.copy(name = l.name + "-actionA", panes = l.panes./~{
            case p : BasicPane if p.name == "action-a" => Some(p.copy(name = "action"))
            case p : BasicPane if p.name == "action-b" => None
            case p => Some(p)
        }) ::
        l.copy(name = l.name + "-actionB", panes = l.panes./~{
            case p : BasicPane if p.name == "action-a" => None
            case p : BasicPane if p.name == "action-b" => Some(p.copy(name = "action"))
            case p => Some(p)
        }) ::
        Nil
    )

    // With the shared cards on the top left and the player panels on the top right, the log and the
    // action pane start where the player panels do, so the right column lines up with them; the map
    // below the shared cards gives up the width.
    def alignRightColumn(ff : $[Fit]) : $[Fit] = {
        def get(name : String) = ff.find(_.name == name)

        (get("status-horizontal"), get("court"), get("map-small"), get("log"), get("action")) match {
            case (Some(s), Some(c), Some(m), Some(l), Some(a))
                if s.y < c.bottom && c.right <= s.x && m.y >= c.bottom - 2 && m.x < s.x &&
                    l.y >= s.bottom - 2 && a.y >= s.bottom - 2 && l.x >= m.right - 2 && a.x >= m.right - 2 &&
                    s.x < min(l.x, a.x) =>
                ff./{
                    case f if f.name == "log" || f.name == "action" => f.copy(x = s.x, width = f.right - s.x)
                    case f if f.name == "map-small" => f.copy(width = s.x - f.x)
                    case f => f
                }
            case _ => ff
        }
    }

    val layouter = Layouter(layouts,
    // The map on the left; the player panels, the log and the action pane (choices and hand) on the right
    alignRightColumn,
    _./~{
        case f if f.name == "action" => $(f, f.copy(name = "undo"), f.copy(name = "settings"))
        case f if f.name == "status-horizontal" => 1.to(arity)./(n => f.copy(name = "status-" + n, x = f.x + ((n - 1) * f.width  /~/ arity), width  = (n * f.width  /~/ arity) - ((n - 1) * f.width  /~/ arity)))
        case f if f.name == "status-vertical"   => 1.to(arity)./(n => f.copy(name = "status-" + n, y = f.y + ((n - 1) * f.height /~/ arity), height = (n * f.height /~/ arity) - ((n - 1) * f.height /~/ arity)))
        case f => $(f)
    },
    // The overlay (zoomed cards, notifications, dialogs) covers the map, as in Root
    ff => ff ++ ff.%(_.name == "map-small")./(_.copy(name = "map-small-overlay")))

    val settingsKey = Meta.settingsKey

    val layoutKey = "v" + 12 + "." + "arity-" + arity

    // What the player panels' contents need, in em: the widest row and the rows' total height, measured on the
    // panels as they are drawn now; None when they aren't drawn yet, or their icons are still loading (an icon
    // takes no room until it has loaded)
    def panelNeed(names : $[String]) : Option[(Double, Double)] = {
        // hidden panels (the court across the whole row, courtWide) measure nothing
        val uppers = names./~(n => panes.get(n)./~(c => Option(c.node.asInstanceOf[dom.html.Element].querySelector("[class^=nort-status-upper]").asInstanceOf[dom.html.Element]))).filter(_.getClientRects().length > 0)

        def loading(upper : dom.html.Element) = {
            val images = upper.querySelectorAll("img")
            0.until(images.length).exists(i => images(i).asInstanceOf[dom.html.Image].complete.not)
        }

        val sizes = uppers./~ { upper =>
            try {
                val em = dom.window.getComputedStyle(upper).fontSize.replace("px", "").toDouble
                val rows = 0.until(upper.children.length)./(i => upper.children(i).asInstanceOf[dom.html.Element])
                val widths = rows./ { e =>
                    val range = scalajs.js.Dynamic.global.document.createRange()
                    range.selectNodeContents(e)
                    range.getBoundingClientRect().width.asInstanceOf[Double]
                }
                (em > 0 && rows.any).?(widths.max / em -> rows./(_.offsetHeight.toDouble).sum / em)
            }
            catch { case _ : Throwable => None }
        }

        (sizes.any && uppers.exists(loading).not).?((sizes.map(_._1).max, sizes.map(_._2).max))
    }

    // A pane's font size is a percentage of the font of the element the panes are in (not always 16px, and
    // when a game loads it can change after the first layout)
    def paneBasePx() : Double = panes.get("court")./~(c => try {
        Some(dom.window.getComputedStyle(c.node.asInstanceOf[dom.html.Element].parentElement).fontSize.replace("px", "").toDouble).filter(_ > 0)
    } catch { case _ : Throwable => None }).|(16.0)

    def statusNames = 1.to(arity)./("status-" + _)

    // The needs and font the folded layout was made for. The panels are often drawn after it (when a game loads,
    // or when a warchief or a goal adds a row), so updateStatus lays them out again when either changes
    var foldBasePx = 0.0
    var foldNeed : Option[(Double, Double)] = None
    var refitting = false

    // The icons load after the panels are drawn: once they have, the panels are measured again
    var refitTimer : Option[Int] = None

    dom.document.addEventListener("load", (e : dom.Event) => {
        if (foldBasePx > 0 && e.target.isInstanceOf[dom.html.Image] && statusNames.exists(n => panes.get(n).exists(_.node.contains(e.target.asInstanceOf[dom.Node])))) {
            refitTimer.foreach(dom.window.clearTimeout)
            refitTimer = Some(dom.window.setTimeout(() => { refitTimer = None; refitFolded() }, 50))
        }
    }, true)

    // The needs in em aren't quite the same at every font (the icons are whole pixels), and a panel measured
    // at a smaller font can need a little less than at the larger one it was laid out for. Taking that as a
    // change made a panel that just overflows (the Dragon's, with its sacrifice row) flip between the two
    // fonts for ever. So a need only counts as changed when it grows, or shrinks by about a row or more
    def settle(was : Option[(Double, Double)], now : Option[(Double, Double)]) : Option[(Double, Double)] = (was, now) match {
        case (Some((w0, h0)), Some((w1, h1))) =>
            def one(a : Double, b : Double) = (b - a > 0.3 || a - b > 1.0).?(b).|(a)
            Some((one(w0, w1), one(h0, h1)))
        case _ => now.orElse(was)
    }

    def refitFolded() {
        // the shared cards got something to show (or nothing any more) since logBesideAction laid them out
        if (courtEmptyLaid.exists(_ != courtEmpty) && refitting.not) {
            refitting = true
            try resize() finally refitting = false
            return
        }
        // (foldBasePx is set only by the layouts that fit the panels: folded, or open in a row above the court)
        if (foldBasePx > 0 && refitting.not) {
            val now = panelNeed(statusNames)
            val stale = now.isDefined && settle(foldNeed, now) != foldNeed
            if (stale || (paneBasePx() - foldBasePx).abs > 0.5) {
                refitting = true
                try resize() finally refitting = false
            }
        }
    }

    // The divider right of the map, the one between the log and the action pane, the bottom edge of the
    // player panels and the map's bottom edge (with panes under it, as on a phone held upright) have drag handles; each
    // browser keeps where they were dragged, as fractions of the window, for each shape of screen (tall, wide,
    // ultrawide). Double-tapping a handle puts it back
    def splitKind(width : Int, height : Int) = (width >= height * 2.1).?("ultrawide").|((width > height).?("wide").|("tall"))

    var splitLoaded = ""
    var splitX = 0.0
    var splitY = 0.0
    var splitP = 0.0
    var splitB = 0.0

    def loadSplit(kind : String) {
        if (splitLoaded != kind) {
            splitLoaded = kind
            val v = try { hrf.web.Local.get(Meta.settingsKey + ".split-" + kind, "") } catch { case _ : Throwable => "" }
            val n = v.split(",").toList./(_.toDoubleOption.|(0.0))
            splitX = n.lift(0).|(0.0)
            splitY = n.lift(1).|(0.0)
            splitP = n.lift(2).|(0.0)
            splitB = n.lift(3).|(0.0)
        }
    }

    def saveSplit() = try { hrf.web.Local.set(Meta.settingsKey + ".split-" + splitLoaded, splitX + "," + splitY + "," + splitP + "," + splitB) } catch { case _ : Throwable => }

    // The panes whose edge is at a divider move with it, each kept at least 15% of the window
    def split(width : Int, height : Int, panelsBottom : Option[Int] = None)(l0 : $[PanePlacement]) : $[PanePlacement] = {
        loadSplit(splitKind(width, height))

        def clamp(want : Int, lo : Int, hi : Int) = max(min(want, max(hi, 0)), min(lo, 0))

        var l = l0
        handleAt = $(None, None, None, None)

        l.find(_.name == "map-small").foreach { m =>
            val x = m.rect.x + m.rect.width
            def beside(p : PanePlacement) = p.rect.y >= m.rect.y - 3 && p.rect.y + p.rect.height <= m.rect.y + m.rect.height + 3
            def leftOf(p : PanePlacement) = beside(p) && (p.rect.x + p.rect.width - x).abs <= 3
            def rightOf(p : PanePlacement) = beside(p) && (p.rect.x - x).abs <= 3
            // A row above the map split at the same place (the court and the player panels, unfolded) follows
            // the divider left, the panels right of it sharing the room, so no gap opens under them
            def rowLeft(p : PanePlacement) = p.rect.y < m.rect.y - 3 && (p.rect.x + p.rect.width - x).abs <= 3
            def rowRight(p : PanePlacement) = p.rect.y < m.rect.y - 3 && p.rect.x >= x - 3
            val right = l.filter(rowRight)./(p => p.rect.x + p.rect.width).maxOption.|(x)
            if (l.exists(rightOf)) {
                val minW = width * 15 / 100
                val dx = clamp((splitX * width).round.toInt, l.filter(leftOf)./(p => minW - p.rect.width).max, l.filter(rightOf)./(p => p.rect.width - minW).min)
                splitX = dx * 1.0 / width
                // Moving right, the row stays, as the panels have no room to spare; the map just runs under their lower edge
                val row = dx < 0 && l.exists(rowLeft) && l.exists(rowRight)
                def along(right : Int)(v : Int) = x + dx + ((v - x) * 1.0 * (right - x - dx) / (right - x)).round.toInt
                def across(p : PanePlacement, right : Int) = p.copy(rect = Rect(along(right)(p.rect.x), p.rect.y, along(right)(p.rect.x + p.rect.width) - along(right)(p.rect.x), p.rect.height))
                // A row of panes beside the map starting at the divider (the player panels, ultrawide) shares the room
                def sameRow(p : PanePlacement, q : PanePlacement) = (p.rect.y - q.rect.y).abs <= 3 && (p.rect.height - q.rect.height).abs <= 3
                val rows = l.filter(rightOf)./(q => l.filter(p => beside(p) && p.rect.x >= x - 3 && sameRow(p, q))).filter(_.num > 1)
                l = l./{
                    case p if leftOf(p) || (row && rowLeft(p)) => p.copy(rect = Rect(p.rect.x, p.rect.y, p.rect.width + dx, p.rect.height))
                    case p if rows.exists(_.contains(p)) => across(p, rows.find(_.contains(p)).get./(q => q.rect.x + q.rect.width).max)
                    case p if rightOf(p) => p.copy(rect = Rect(p.rect.x + dx, p.rect.y, p.rect.width - dx, p.rect.height))
                    case p if row && rowRight(p) => across(p, right)
                    case p => p
                }
                handleAt = handleAt.updated(0, Some((x + dx, m.rect.y + m.rect.height / 2)))
            }
        }

        l.find(_.name == "log").foreach { g =>
            val y = g.rect.y + g.rect.height
            def column(p : PanePlacement) = p.rect.x >= g.rect.x - 3 && p.rect.x + p.rect.width <= g.rect.x + g.rect.width + 3
            def above(p : PanePlacement) = column(p) && (p.rect.y + p.rect.height - y).abs <= 3
            def below(p : PanePlacement) = column(p) && (p.rect.y - y).abs <= 3
            if (l.exists(below)) {
                val minH = height * 15 / 100
                val dy = clamp((splitY * height).round.toInt, l.filter(above)./(p => minH - p.rect.height).max, l.filter(below)./(p => p.rect.height - minH).min)
                splitY = dy * 1.0 / height
                l = l./{
                    case p if above(p) => p.copy(rect = Rect(p.rect.x, p.rect.y, p.rect.width, p.rect.height + dy))
                    case p if below(p) => p.copy(rect = Rect(p.rect.x, p.rect.y + dy, p.rect.width, p.rect.height - dy))
                    case p => p
                }
                handleAt = handleAt.updated(1, Some((g.rect.x + g.rect.width / 2, y + dy)))
            }
        }

        // The player panels' bottom edge: the panels (and the folded court tab beside them) stretch or shrink,
        // their font with them (as far as their measured contents fit their width), down to half their height;
        // the court right under them (the folded bar, or the cards in the ultrawide layout) moves along, and
        // the panes under that give or take the room
        val pp = l.filter(_.name.startsWith("status-"))
        if (pp.any) {
            val top = pp./(_.rect.y).min
            val y = pp./(p => p.rect.y + p.rect.height).max
            val left = pp./(_.rect.x).min
            val right = pp./(p => p.rect.x + p.rect.width).max
            def over(p : PanePlacement, a : Int, b : Int) = p.rect.x < b - 3 && p.rect.x + p.rect.width > a + 3
            def band(p : PanePlacement) = p.name.startsWith("status-") || (p.name == "court" && (p.rect.y - top).abs <= 3 && (p.rect.y + p.rect.height - y).abs <= 3)
            val bar = l.find(p => p.name == "court" && (p.rect.y - y).abs <= 3 && over(p, left, right))
            val y2 = bar./(b => b.rect.y + b.rect.height).|(y)
            val (a2, b2) = bar./(b => (b.rect.x, b.rect.x + b.rect.width)).|((left, right))
            def below(p : PanePlacement) = p.name != "court" && (p.rect.y - y2).abs <= 3 && over(p, a2, b2)
            // Under the log (16:9 unfolded), once the log is down to its least, the action pane gives the rest
            val log = l.find(p => p.name == "log" && below(p))
            def underLog(p : PanePlacement) = log.exists(g => (p.rect.y - (g.rect.y + g.rect.height)).abs <= 3 && p.rect.x >= g.rect.x - 3 && p.rect.x + p.rect.width <= g.rect.x + g.rect.width + 3)
            if (l.exists(below) && y > top) {
                val minH = height * 15 / 100
                val h = y - top
                def room(p : PanePlacement) = p.rect.height - minH + log.has(p).??(l.filter(underLog)./(_.rect.height - minH).minOption.|(0))
                // splitP is kept from where the panels end without it (folded, they may already be taller)
                val from = panelsBottom.|(y)
                val dy = max(-(h / 2), min(from + (splitP * height).round.toInt - y, l.filter(below)./(room).min))
                val push = log./(g => dy - (g.rect.height - minH)).filter(_ > 0).|(0)
                splitP = (y + dy - from) * 1.0 / height
                val ratio = (h + dy) * 1.0 / h
                def at(v : Int) = top + ((v - top) * ratio).round.toInt

                // Growing, the font stops where the widest contents fill a panel's width
                val basePx = paneBasePx()
                val k = (ratio > 1).?(foldNeed.orElse(panelNeed(statusNames))./ { case (needW, _) =>
                    min(ratio, max(1.0, pp./(p => p.rect.width / (p.fontSize./(f => basePx * f * 3612 / height / 100).|(basePx) * (needW * 1.1 + 0.6))).min))
                }.|(1.0)).|(ratio)

                l = l./{
                    case p if band(p) => p.copy(rect = Rect(p.rect.x, at(p.rect.y), p.rect.width, at(p.rect.y + p.rect.height) - at(p.rect.y)),
                        fontSize = p.name.startsWith("status-").?(p.fontSize./(_ * k)).|(p.fontSize))
                    case p if bar.has(p) => p.copy(rect = Rect(p.rect.x, p.rect.y + dy, p.rect.width, p.rect.height))
                    case p if log.has(p) && push > 0 => p.copy(rect = Rect(p.rect.x, p.rect.y + dy, p.rect.width, minH))
                    case p if below(p) => p.copy(rect = Rect(p.rect.x, p.rect.y + dy, p.rect.width, p.rect.height - dy))
                    case p if push > 0 && underLog(p) => p.copy(rect = Rect(p.rect.x, p.rect.y + push, p.rect.width, p.rect.height - push))
                    case p => p
                }
                if (push > 0)
                    handleAt = handleAt.updated(1, handleAt(1)./ { case (x, y) => (x, y + push) })
                // At the right end of the bar, clear of its text; else in the middle
                handleAt = handleAt.updated(2, Some((bar.any.?(right - 24).|((left + right) / 2), y + dy)))
            }
        }

        // The map's bottom edge, when panes are right under it and no wider than it (the log and the action pane
        // on a phone held upright): dragging it up makes them taller and their font larger, down the other way.
        // The font follows the square root of the height, so the text takes about as much of the pane as before
        l.find(_.name == "map-small").foreach { m =>
            val y = m.rect.y + m.rect.height
            def map(p : PanePlacement) = p.name == "map-small" || p.name == "map-small-overlay"
            def over(p : PanePlacement) = p.rect.x < m.rect.x + m.rect.width - 3 && p.rect.x + p.rect.width > m.rect.x + 3
            def below(p : PanePlacement) = map(p).not && (p.rect.y - y).abs <= 3 && over(p)
            val under = l.filter(below)
            if (under.any && under.forall(p => p.rect.x >= m.rect.x - 3 && p.rect.x + p.rect.width <= m.rect.x + m.rect.width + 3)) {
                val minH = height * 15 / 100
                val dy = clamp((splitB * height).round.toInt, minH - m.rect.height, under./(_.rect.height - minH).min)
                splitB = dy * 1.0 / height
                l = l./{
                    case p if map(p) => p.copy(rect = Rect(p.rect.x, p.rect.y, p.rect.width, p.rect.height + dy))
                    case p if below(p) =>
                        val k = math.sqrt((p.rect.height - dy) * 1.0 / p.rect.height)
                        p.copy(rect = Rect(p.rect.x, p.rect.y + dy, p.rect.width, p.rect.height - dy), fontSize = p.fontSize./(_ * k))
                    case p => p
                }
                handleAt = handleAt.updated(3, Some((m.rect.x + m.rect.width / 2, y + dy)))
            }
        }

        l
    }

    // Where each handle goes (map edge, log bottom, panels' bottom, map bottom), worked out by split
    var handleAt : $[Option[(Int, Int)]] = $(None, None, None, None)

    def splitGet(i : Int) = i match { case 0 => splitX case 1 => splitY case 2 => splitP case _ => splitB }
    def splitSet(i : Int, v : Double) = i match { case 0 => splitX = v case 1 => splitY = v case 2 => splitP = v case _ => splitB = v }

    // The four handles, on top of the panes; any left by an earlier game UI on the page go first, or they
    // stay where that UI put them, as a second set
    lazy val handles = {
        val old = dom.document.querySelectorAll(".nort-split-handle")
        0.until(old.length)./(old(_)).foreach(o => o.parentNode.removeChild(o))
        handles0
    }

    lazy val handles0 = $(0, 1, 2, 3)./ { i =>
        val vertical = i == 0
        val e = dom.document.createElement("div").asInstanceOf[dom.html.Element]
        e.className = "nort-split-handle"
        e.innerHTML = "<svg viewBox='0 0 24 24' width='22' height='22' style='display:block;margin:4px" + vertical.?("").|(";transform:rotate(90deg)") + "'>" +
            "<path d='M1 12 L7 6 L7 10 L17 10 L17 6 L23 12 L17 18 L17 14 L7 14 L7 18 Z' fill='#f0f0f0'/></svg>"
        val st = e.style
        st.position = "absolute"
        st.width = "30px"
        st.height = "30px"
        st.marginLeft = "-16px"
        st.marginTop = "-16px"
        st.borderRadius = "16px"
        st.background = "#2a2a2af0"
        st.border = "1px solid #c0c0c0"
        st.boxShadow = "0 0 4px #000"
        st.cursor = vertical.?("col-resize").|("row-resize")
        st.zIndex = "200"
        st.setProperty("touch-action", "none")
        st.setProperty("user-select", "none")
        st.display = "none"

        var start : Option[(Double, Double)] = None
        var frame = false

        e.addEventListener("pointerdown", (ev : dom.MouseEvent) => {
            ev.preventDefault()
            start = Some((vertical.?(ev.clientX).|(ev.clientY), splitGet(i)))
            try { e.asInstanceOf[scalajs.js.Dynamic].setPointerCapture(ev.asInstanceOf[scalajs.js.Dynamic].pointerId) } catch { case _ : Throwable => }
        })
        // On the window, so a drag held past the size limit, with the pointer off the handle, still ends (in the capture phase, as some panes stop pointer events)
        dom.window.addEventListener("pointermove", (ev : dom.MouseEvent) => start.foreach { case (from, was) =>
            val size = vertical.?(dom.window.innerWidth).|(dom.window.innerHeight)
            val now = was + (vertical.?(ev.clientX).|(ev.clientY) - from) / size
            splitSet(i, now)
            if (frame.not) {
                frame = true
                dom.window.requestAnimationFrame((_ : Double) => { frame = false; resize() })
            }
        }, true)
        def end(ev : dom.MouseEvent) {
            if (start.any) {
                start = None
                saveSplit()
                resize()
            }
        }
        dom.window.addEventListener("pointerup", end _, true)
        dom.window.addEventListener("pointercancel", end _, true)
        e.addEventListener("dblclick", (ev : dom.MouseEvent) => {
            splitSet(i, 0)
            saveSplit()
            resize()
        })

        court.node.parentElement.appendChild(e)
        e
    }

    def placeHandles(l : $[PanePlacement]) {
        handles.zip(handleAt).foreach {
            case (e, Some((x, y))) =>
                e.style.left = x + "px"
                e.style.top = y + "px"
                e.style.display = "block"
            case (e, None) =>
                e.style.display = "none"
        }
    }

    // The log folds into a narrow strip (beside the pane next to it) or a one-line bar (above or below it) with
    // a tab that unfolds it; the pane it touches (the action pane first) and the others in that row or column
    // take the room. Each browser remembers it (<settingsKey>.log-folded)
    def logKey = Meta.settingsKey + ".log-folded"

    var logFolded : Boolean = try { hrf.web.Local.get(logKey, "") == "yes" } catch { case _ : Throwable => false }

    // Where the log is (unfolded) or its strip (folded), and whether the strip runs down (beside a pane) or across
    var logAt : |[(Rect, Boolean)] = None

    val logStrip = 26

    def foldLog(l : $[PanePlacement]) : $[PanePlacement] = {
        logAt = None

        l.find(_.name == "log") match {
            case Some(g) =>
                val r = g.rect
                def rows(p : PanePlacement) = p.rect.y < r.y + r.height - 3 && p.rect.y + p.rect.height > r.y + 3
                def cols(p : PanePlacement) = p.rect.x < r.x + r.width - 3 && p.rect.x + p.rect.width > r.x + 3
                val others = l.%(_.name != "log")
                def touches(p : PanePlacement, side : Int) = side match {
                    case 0 => rows(p) && (p.rect.x - (r.x + r.width)).abs <= 3
                    case 1 => rows(p) && (p.rect.x + p.rect.width - r.x).abs <= 3
                    case 2 => cols(p) && (p.rect.y - (r.y + r.height)).abs <= 3
                    case _ => cols(p) && (p.rect.y + p.rect.height - r.y).abs <= 3
                }
                // Right, left, below, above: the side with the action pane, else the map, else any other pane
                val sides = $(0, 1, 2, 3)
                val side = sides.find(i => others.exists(p => p.name == "action" && touches(p, i)))
                    .orElse(sides.find(i => others.exists(p => p.name == "map-small" && touches(p, i))))
                    .orElse(sides.find(i => others.exists(p => touches(p, i))))

                if (logFolded.not || side.isEmpty) {
                    logAt = Some((r, false))
                    l
                }
                else {
                    val i = side.get
                    val down = i < 2
                    val s = min(logStrip, down.?(r.width).|(r.height))
                    // The panes touching the log take the room, and the others in their row or column up to their far edge
                    // (the player panels beside the cards and the hand in the ultrawide layout)
                    val touching = others.%(p => touches(p, i))
                    def stretch(a0 : Int, a1 : Int, b0 : Int, b1 : Int)(v : Int) = b0 + ((v - a0) * 1.0 * (b1 - b0) / (a1 - a0)).round.toInt
                    val result = i match {
                        case 0 =>
                            val end = touching./(p => p.rect.x + p.rect.width).max
                            val f = stretch(r.x + r.width, end, r.x + s, end) _
                            others./{
                                case p if rows(p) && p.rect.x >= r.x + r.width - 3 && p.rect.x + p.rect.width <= end + 3 => p.copy(rect = Rect(f(p.rect.x), p.rect.y, f(p.rect.x + p.rect.width) - f(p.rect.x), p.rect.height))
                                case p => p
                            }
                        case 1 =>
                            val end = touching./(_.rect.x).min
                            val f = stretch(end, r.x, end, r.x + r.width - s) _
                            others./{
                                case p if rows(p) && p.rect.x + p.rect.width <= r.x + 3 && p.rect.x >= end - 3 => p.copy(rect = Rect(f(p.rect.x), p.rect.y, f(p.rect.x + p.rect.width) - f(p.rect.x), p.rect.height))
                                case p => p
                            }
                        case 2 =>
                            val end = touching./(p => p.rect.y + p.rect.height).max
                            val f = stretch(r.y + r.height, end, r.y + s, end) _
                            others./{
                                case p if cols(p) && p.rect.y >= r.y + r.height - 3 && p.rect.y + p.rect.height <= end + 3 => p.copy(rect = Rect(p.rect.x, f(p.rect.y), p.rect.width, f(p.rect.y + p.rect.height) - f(p.rect.y)))
                                case p => p
                            }
                        case _ =>
                            val end = touching./(_.rect.y).min
                            val f = stretch(end, r.y, end, r.y + r.height - s) _
                            others./{
                                case p if cols(p) && p.rect.y + p.rect.height <= r.y + 3 && p.rect.y >= end - 3 => p.copy(rect = Rect(p.rect.x, f(p.rect.y), p.rect.width, f(p.rect.y + p.rect.height) - f(p.rect.y)))
                                case p => p
                            }
                    }
                    val strip = i match {
                        case 0 => Rect(r.x, r.y, s, r.height)
                        case 1 => Rect(r.x + r.width - s, r.y, s, r.height)
                        case 2 => Rect(r.x, r.y, r.width, s)
                        case _ => Rect(r.x, r.y + r.height - s, r.width, s)
                    }
                    logAt = Some((strip, down))
                    // The handle between the log and the pane under it goes with the log
                    handleAt = handleAt.updated(1, None)
                    result
                }
            case None => l
        }
    }

    lazy val logToggle = {
        val old = dom.document.querySelectorAll(".nort-log-toggle")
        0.until(old.length)./(old(_)).foreach(o => o.parentNode.removeChild(o))

        val e = dom.document.createElement("div").asInstanceOf[dom.html.Element]
        e.className = "nort-log-toggle"
        val st = e.style
        st.position = "absolute"
        st.boxSizing = "border-box"
        st.background = "#2a2a2af0"
        st.border = "1px solid #c0c0c0"
        st.color = "#f0f0f0"
        st.cursor = "pointer"
        st.zIndex = "199"
        st.display = "flex"
        st.setProperty("align-items", "center")
        st.setProperty("justify-content", "center")
        st.overflow = "hidden"
        st.whiteSpace = "nowrap"
        st.fontSize = "14px"
        st.lineHeight = "1"
        st.setProperty("touch-action", "manipulation")
        st.setProperty("user-select", "none")
        st.display = "none"

        e.addEventListener("click", (ev : dom.MouseEvent) => {
            ev.preventDefault()
            ev.stopPropagation()
            logFolded = logFolded.not
            try { hrf.web.Local.set(logKey, logFolded.?("yes").|("")) } catch { case _ : Throwable => }
            resize()
            if (logFolded.not)
                dom.window.requestAnimationFrame((_ : Double) => logger.scrollToBottom())
        })

        court.node.parentElement.appendChild(e)
        e
    }

    def placeLogToggle() {
        val e = logToggle
        val st = e.style
        logAt match {
            case Some((r, down)) if logFolded =>
                // The strip itself, its label running down beside a pane
                st.left = r.x + "px"
                st.top = r.y + "px"
                st.width = r.width + "px"
                st.height = r.height + "px"
                st.borderRadius = "0"
                st.boxShadow = "none"
                st.setProperty("writing-mode", down.?("vertical-rl").|("horizontal-tb"))
                // Across, the label goes at the bar's left end, clear of the panels' handle in the middle
                st.setProperty("justify-content", down.?("center").|("flex-start"))
                st.paddingLeft = down.?("0").|("10px")
                e.title = "Show the log"
                e.textContent = "+ Log"
                st.display = "flex"
            case Some((r, _)) =>
                // A small round button in the log's top right corner, or its bottom right one when a handle is there
                val x = r.x + r.width - 26
                val top = handleAt.flatten.exists { case (hx, hy) => (hx - x - 11).abs < 30 && (hy - r.y - 15).abs < 30 }.not
                st.left = x + "px"
                st.top = top.?(r.y + 4).|(r.y + r.height - 26) + "px"
                st.width = "22px"
                st.height = "22px"
                st.borderRadius = "11px"
                st.boxShadow = "0 0 4px #000"
                st.setProperty("writing-mode", "horizontal-tb")
                st.setProperty("justify-content", "center")
                st.paddingLeft = "0"
                e.title = "Fold the log"
                e.textContent = "–"
                st.display = "flex"
            case None =>
                st.display = "none"
        }
    }

    // Folded, the court shrinks to a one-line bar. When the player panels are right above it (ultrawide and
    // phone layouts), they take the room it gave, the bar goes under them, and whatever room they don't need
    // goes to the pane below (the map or the action pane); otherwise the pane below grows up into the room.
    // Either way the panels are laid out again in their area (plus that room): in one row or several (say 2x2
    // for four narrow phone panels), whichever lets their font grow the most while their contents (measured)
    // still fit, each as tall as its contents need. When even their present font doesn't fit (four panels in
    // a 16:9 or tablet layout), the arrangement that needs the least shrinking is used. Nothing else moves
    def foldCourt(height : Int, extra : Int = 0)(l : $[PanePlacement]) : $[PanePlacement] = {
        courtSideways = sideways(l)
        courtColumn = false
        foldCourt0(height, extra)(l)
    }

    def statusBottom(l : $[PanePlacement]) = l.filter(_.name.startsWith("status-"))./(p => p.rect.y + p.rect.height).maxOption

    // Whether the court is at the top with the player panels in a row right of it (16:9 and 16:10 layouts)
    def sideways(l : $[PanePlacement]) : Boolean = l.find(_.name == "court").exists { c =>
        val pp = l.filter(_.name.startsWith("status-"))
        pp.any && pp.forall(p => (p.rect.y - c.rect.y).abs <= 3) && (pp./(_.rect.x).min - (c.rect.x + c.rect.width)).abs <= 3
    }

    var courtSideways = false

    // Folded sideways into a bar at the top of the side column, over the compact player panels (foldCourt)
    var courtColumn = false

    // Two players on a tall screen (a phone held upright): the layouter puts the player panels in a row beside
    // the log (under the court or the map). Instead they go at the top, right of the shared cards, as in 16:9, so the court folds
    // sideways (foldCourt) and the folded panels get the whole width. The panes right under (or above, or beside)
    // their old place grow into it; the row is as tall as the taller of the court and the panels, and the panes
    // under the court give up the difference
    def panelsBesideCourt(width : Int, height : Int)(l : $[PanePlacement]) : $[PanePlacement] = {
        val pp = l.filter(_.name.startsWith("status-"))
        def near(a : Int, b : Int) = (a - b).abs <= 3
        l.find(_.name == "court") match {
            case Some(c) if width < height && arity <= 2 && pp.any && sideways(l).not && pp.forall(p => near(p.rect.y, pp.head.rect.y)) =>
                val (x0, y0) = (pp./(_.rect.x).min, pp./(_.rect.y).min)
                val (x1, y1) = (pp./(p => p.rect.x + p.rect.width).max, pp./(p => p.rect.y + p.rect.height).max)
                val others = l.filter(p => p.name != "court" && p.name.startsWith("status-").not)
                def spans(q : $[PanePlacement], a : Int, b : Int, lo : PanePlacement => Int, hi : PanePlacement => Int) =
                    q.any && near(q./(lo).min, a) && near(q./(hi).max, b)
                val xs = (p : PanePlacement) => p.rect.x
                val xe = (p : PanePlacement) => p.rect.x + p.rect.width
                val ys = (p : PanePlacement) => p.rect.y
                val ye = (p : PanePlacement) => p.rect.y + p.rect.height
                def inX(p : PanePlacement) = p.rect.x >= x0 - 3 && xe(p) <= x1 + 3
                def inY(p : PanePlacement) = p.rect.y >= y0 - 3 && ye(p) <= y1 + 3
                val under = others.filter(p => near(ys(p), y1) && inX(p))
                val over = others.filter(p => near(ye(p), y0) && inX(p))
                val right = others.filter(p => near(xs(p), x1) && inY(p))
                val left = others.filter(p => near(xe(p), x0) && inY(p))
                // the first of them that spans the panels' whole edge, and how each of its panes grows
                val freed : Option[($[PanePlacement], PanePlacement => PanePlacement)] = $(
                    (under, spans(under, x0, x1, xs, xe), (p : PanePlacement) => p.copy(rect = Rect(p.rect.x, y0, p.rect.width, ye(p) - y0))),
                    (over, spans(over, x0, x1, xs, xe), (p : PanePlacement) => p.copy(rect = Rect(p.rect.x, p.rect.y, p.rect.width, y1 - p.rect.y))),
                    (right, spans(right, y0, y1, ys, ye), (p : PanePlacement) => p.copy(rect = Rect(x0, p.rect.y, xe(p) - x0, p.rect.height))),
                    (left, spans(left, y0, y1, ys, ye), (p : PanePlacement) => p.copy(rect = Rect(p.rect.x, p.rect.y, x1 - p.rect.x, p.rect.height)))
                ).find(_._2).map(t => (t._1, t._3))

                freed match {
                    case None => l
                    case Some((grown, grow)) =>
                        val r = c.rect
                        val rowH = max(r.height, y1 - y0)
                        val dh = rowH - r.height
                        // the panels keep the width they had (the layouter fitted their font to it), from a third
                        // to half of the row; the court (it scrolls sideways) gets the rest
                        val pw = max(r.width / 3, min(r.width / 2, x1 - x0))
                        val cw = r.width - pw
                        val n = pp.num
                        val sorted = pp.sortBy(_.name.drop(7).toIntOption.getOrElse(0))
                        def belowCourt(p : PanePlacement) = near(p.rect.y, r.y + r.height) && p.rect.x >= r.x - 3 && xe(p) <= r.x + r.width + 3
                        l./{
                            case p if p.name == "court" => p.copy(rect = Rect(r.x, r.y, cw, rowH))
                            case p if pp.contains(p) =>
                                val i = sorted.indexOf(p)
                                val a = r.x + cw + i * pw / n
                                val b = r.x + cw + (i + 1) * pw / n
                                p.copy(rect = Rect(a, r.y, b - a, rowH))
                            case p =>
                                val q = grown.contains(p).?(grow(p)).|(p)
                                belowCourt(q).?(q.copy(rect = Rect(q.rect.x, q.rect.y + dh, q.rect.width, q.rect.height - dh))).|(q)
                        }
                }
            case _ => l
        }
    }

    // A phone held upright: the layouter puts the log in the row of the player panels, under the shared cards, far from
    // the action pane. Instead the panels take that whole row, right under the shared cards, and the log goes beside the
    // action pane at the bottom (on the side it was on), as wide as it was, up to 40% of the action pane. During setup,
    // when the shared cards have nothing to show, the panels take their room too; and the panels take what their
    // contents need (measured) from the map under them, up to a third of it, and no more: the map gets the rest (2026-10-29)
    def logBesideAction(width : Int, height : Int)(l : $[PanePlacement]) : $[PanePlacement] = {
        rowFitPx = 0
        courtEmptyLaid = None
        val pp = l.filter(_.name.startsWith("status-"))
        def near(a : Int, b : Int) = (a - b).abs <= 3
        (l.find(_.name == "log"), l.find(_.name == "action")) match {
            case (Some(g), Some(a)) if width < height && pp.any && pp.forall(p => near(p.rect.y, g.rect.y)) && a.rect.y > g.rect.y + g.rect.height - 3 =>
                val x0 = pp./(_.rect.x).min
                val x1 = pp./(p => p.rect.x + p.rect.width).max
                val leftOf = near(g.rect.x + g.rect.width, x0)
                if (leftOf.not && near(g.rect.x, x1).not)
                    l
                else {
                    val (left, right) = (min(x0, g.rect.x), max(x1, g.rect.x + g.rect.width))
                    val bottom = ((g.rect.y + g.rect.height) +: pp./(p => p.rect.y + p.rect.height)).max
                    // the shared cards right above the row, when they have nothing to show
                    val empty = courtEmpty
                    courtEmptyLaid = Some(empty)
                    val court = l.find(c => c.name == "court" && near(c.rect.y + c.rect.height, g.rect.y) && c.rect.x <= left + 3 && c.rect.x + c.rect.width >= right - 3)
                    val top = court.filter(_ => empty)./(_.rect.y).|(g.rect.y)
                    // the map right under the row gives what the panels' contents need
                    val map = l.find(m => m.name == "map-small" && near(m.rect.y, bottom))
                    val basePx = paneBasePx()
                    def px(p : PanePlacement) = p.fontSize./(f => basePx * f * 3612 / height / 100).|(basePx)
                    foldNeed = settle(foldNeed, panelNeed(statusNames))
                    // (refitFolded lays them out again once they are drawn and measured)
                    if (map.any)
                        rowFitPx = basePx
                    val h0 = bottom - g.rect.y
                    val rowH = (map, foldNeed) match {
                        case (Some(m), Some((_, needH))) =>
                            max(h0, min((px(pp.head) * (needH * 1.15 + 0.6)).ceil.toInt, h0 + m.rect.height / 3))
                        case _ => h0
                    }
                    val end = top + rowH
                    val n = pp.num
                    val sorted = pp.sortBy(_.name.drop(7).toIntOption.getOrElse(0))
                    val r = a.rect
                    val lw = min(g.rect.width, r.width * 40 / 100)
                    val ax = leftOf.?(r.x + lw).|(r.x)
                    val log = Rect(leftOf.?(r.x).|(r.x + r.width - lw), r.y, lw, r.height)
                    l./{
                        case p if p.name == "log" => p.copy(rect = log)
                        case p if p.name == "action" || ((p.name == "undo" || p.name == "settings") && p.rect == r) => p.copy(rect = Rect(ax, r.y, r.width - lw, r.height))
                        case p if pp.contains(p) =>
                            val i = sorted.indexOf(p)
                            val px = left + i * (right - left) / n
                            p.copy(rect = Rect(px, top, left + (i + 1) * (right - left) / n - px, end - top))
                        case p if court.has(p) && empty => p.copy(rect = Rect(p.rect.x, p.rect.y, p.rect.width, 0))
                        case p if (p.name == "map-small" || p.name == "map-small-overlay") && near(p.rect.y, bottom) => p.copy(rect = Rect(p.rect.x, end, p.rect.width, p.rect.y + p.rect.height - end))
                        case p => p
                    }
                }
            case _ => l
        }
    }

    // What logBesideAction fitted the panels with (as foldBasePx, for refitFolded), and whether it found the shared cards empty
    var rowFitPx = 0.0
    var courtEmptyLaid : Option[Boolean] = None

    // The shared cards show nothing during setup, except Adset's draft (drawCards), and unless folded into the bar
    def courtEmpty = try { game.year == 0 && (game.adset && game.seats.any).not && setupCourt.not && folded.not } catch { case _ : Throwable => false }

    // During setup the shared cards show the Alternative victory cards and the Events once they are drawn (2026-11-05:
    // nothing showed which victory cards were in play until the first year)
    def setupCourt = (game.has(VictoryModule) && game.victory.any) || (game.has(EventsModule) && game.event.any)

    // The player panels, when they are in one row right above the court and as wide as it
    def openPanels(l : $[PanePlacement], c : PanePlacement) : $[PanePlacement] =
        l.filter(_.name.startsWith("status-")) match {
            case pp if pp.any && pp.forall(p => p.rect.y == pp.head.rect.y && p.rect.height == pp.head.rect.height && p.rect.width == pp.head.rect.width) &&
                (pp.head.rect.y + pp.head.rect.height - c.rect.y).abs <= 3 && pp./(_.rect.x).min >= c.rect.x - 3 &&
                pp./(p => p.rect.x + p.rect.width).max <= c.rect.x + c.rect.width + 3 => pp
            case _ => $
        }

    def foldCourt0(height : Int, extra : Int = 0)(l : $[PanePlacement]) : $[PanePlacement] = l.find(_.name == "court") match {
        // Sideways and swapped: the court takes the whole row and the panels are left out (so hidden)
        case Some(c) if courtSideways && courtWide =>
            foldBasePx = 0
            val r = c.rect
            val pp = l.filter(_.name.startsWith("status-"))
            val right = pp./(p => p.rect.x + p.rect.width).maxOption.|(r.x + r.width)
            val bottom = (r.y + r.height) +: pp./(p => p.rect.y + p.rect.height)
            val rowH = bottom.max - r.y
            def under(p : PanePlacement) = bottom.exists(b => (p.rect.y - b).abs <= 3) && p.name.startsWith("status-").not &&
                p.name != "court" && p.rect.x >= r.x - 3 && p.rect.x + p.rect.width <= right + 3
            l.filter(p => pp.contains(p).not)./{
                case p if p.name == "court" => p.copy(rect = Rect(r.x, r.y, right - r.x, rowH))
                case p if under(p) => p.copy(rect = Rect(p.rect.x, r.y + rowH, p.rect.width, p.rect.y + p.rect.height - r.y - rowH))
                case p => p
            }
        // Open, with the player panels in a row right above it (a phone held upright, three players or more): panels whose
        // contents don't fit (the stockpile row was cut and the harvest and winter rows hidden, seen 2026-10-18) take room from
        // the court, up to half of it, and their font shrinks for what is still missing
        case Some(c) if folded.not && courtSideways.not && openPanels(l, c).any =>
            val r = c.rect
            val panels = openPanels(l, c)
            val basePx = paneBasePx()
            foldBasePx = basePx
            def px(p : PanePlacement) = p.fontSize./(f => basePx * f * 3612 / height / 100).|(basePx)
            foldNeed = settle(foldNeed, panelNeed(statusNames))
            foldNeed match {
                case None => l
                case Some((needW, needH)) =>
                    val f0 = px(panels.head)
                    val h0 = panels.head.rect.height
                    val w = panels.head.rect.width
                    val need = (f0 * (needH * 1.15 + 0.6)).ceil.toInt
                    val grow = max(0, min(need - h0, r.height / 2))
                    val k = min(1.0, min((h0 + grow) * 1.0 / need, w / (f0 * (needW * 1.1 + 0.6))))
                    if (grow == 0 && k >= 1.0)
                        l
                    else
                        l./{
                            case p if p.name == "court" => p.copy(rect = Rect(r.x, r.y + grow, r.width, r.height - grow))
                            case p if panels.contains(p) => p.copy(rect = Rect(p.rect.x, p.rect.y, p.rect.width, h0 + grow), fontSize = p.fontSize./(_ * k))
                            case p => p
                        }
            }
        case Some(c) if folded =>
            val r = c.rect
            val basePx = paneBasePx()
            foldBasePx = basePx
            def px(p : PanePlacement) = p.fontSize./(f => basePx * f * 3612 / height / 100).|(basePx)
            val bar = min(r.height, (px(c) * 1.9).round.toInt)
            val gain = r.height - bar

            def within(p : PanePlacement) = p.rect.x >= r.x - 3 && p.rect.x + p.rect.width <= r.x + r.width + 3
            def below(p : PanePlacement) = (p.rect.y - (r.y + r.height)).abs <= 3 && within(p)

            // The player panels, when they are in one row
            val panels : $[PanePlacement] = l.filter(_.name.startsWith("status-")).sortBy(_.name.drop(7).toIntOption.getOrElse(0)) match {
                case pp if pp.any && pp.forall(p => p.rect.y == pp.head.rect.y && p.rect.height == pp.head.rect.height) => pp
                case _ => $
            }
            val top = panels./(_.rect.y).minOption.|(0)
            val left = panels./(_.rect.x).minOption.|(0)
            val w = panels./(p => p.rect.x + p.rect.width).maxOption.|(0) - left
            val h0 = panels./(_.rect.height).maxOption.|(0)
            val above = panels.any && (top + h0 - r.y).abs <= 3 && left >= r.x - 3 && left + w <= r.x + r.width + 3

            // What the panels' contents need, in em (about 12 by 8 when they aren't drawn yet)
            foldNeed = settle(foldNeed, panelNeed(statusNames))
            val (needW, needH) = foldNeed.|((12.0, 8.0))

            // The panels laid out again in `room` pixels of height (and `w` of width from `left`); returns them and the height they use
            // (capPx: at most that font, the smaller arrangement winning a tie; for the compact panels in the side column)
            def regrid(room : Int, left : Int = left, w : Int = w, top : Int = top, capPx : Double = 0) : (Map[String, PanePlacement], Int) = {
                val f0 = px(panels.head)
                val n = panels.num
                val cellH = f0 * (needH * 1.15 + 0.6)

                // For each number of rows: how much the font can grow (k), limited by the width of a column and by the height
                def fit(rows : Int) = {
                    val cols = (n + rows - 1) / rows
                    min(w * 1.0 / cols / (f0 * (needW * 1.1 + 0.6)), room * 1.0 / rows / cellH)
                }
                // (in the side column, stacked: at most two side by side, as asked)
                val (rows, k) = (capPx > 0).?((n + 1) / 2).|(1).to(n)./(rows => rows -> fit(rows)).maxBy { case (rows, k) => (k, -rows) }

                // Never smaller than now, unless they don't fit now either; in the side column, as large as fits, up to capPx
                val (rr, kk) = (capPx > 0).?((rows, min(k, capPx / f0))).|((k < 1 && fit(1) >= 1).?((1, 1.0)).|((rows, k)))
                val cols = (n + rr - 1) / rr
                val ch = (capPx > 0).?(min(room / rr, (cellH * kk).ceil.toInt)).|((kk < 1).?(room / rr).|(min(room / rr, max((cellH * kk).ceil.toInt, (rr == 1).?(h0).|(0)))))

                panels.zipWithIndex./{ case (p, i) =>
                    val (row, col) = (i / cols, i % cols)
                    // a short last row is centered
                    val inRow = (row == rr - 1).?(n - row * cols).|(cols)
                    val shift = (cols - inRow) * w / cols / 2
                    val x0 = left + shift + col * w / cols
                    val x1 = left + shift + (col + 1) * w / cols
                    p.name -> p.copy(rect = Rect(x0, top + row * ch, x1 - x0, ch), fontSize = p.fontSize./(_ * kk))
                }.toMap -> ch * rr
            }

            // The panes in the column right of the map, under the panels' row (the log and the action pane, 16:9 and 16:10)
            val map = l.find(_.name == "map-small")
            val column = map.toList.flatMap(m => l.filter(p => p.name.startsWith("status-").not && p.name != "court" && p.name.startsWith("map-small").not &&
                p.rect.x >= m.rect.x + m.rect.width - 3 && p.rect.y >= top + h0 - 3))

            if (courtSideways && column.any) {
                // Folded, the panels go in that column, small, flush with the log and the action pane, under a one-line
                // bar of the folded court; the map takes the whole height on the left (asked for on 2026-12-08, after the
                // Company of Heroes layout). The panels are laid out in one row or several, at most at a compact font
                // (the fewest rows that reach it), taking at most 45% of the height, more as their handle is dragged
                courtColumn = true
                val cx = column./(_.rect.x).min
                val cr = column./(p => p.rect.x + p.rect.width).max
                val cy = column./(_.rect.y).min
                val bottom = (column ++ map.$)./(p => p.rect.y + p.rect.height).max
                val room = height * 45 / 100 + extra
                val capPx = max(11.0, height / 70.0) * room / (height * 45 / 100)
                val (placed, used) = regrid(room, cx, cr - cx, r.y + bar, capPx)
                val y0 = r.y + bar + used
                def along(v : Int) = y0 + ((v - cy) * 1.0 * (bottom - y0) / max(1, bottom - cy)).round.toInt
                l./{
                    case p if p.name == "court" => p.copy(rect = Rect(cx, r.y, cr - cx, bar))
                    case p if placed.contains(p.name) => placed(p.name)
                    case p if column.contains(p) => p.copy(rect = Rect(p.rect.x, along(p.rect.y), p.rect.width, along(p.rect.y + p.rect.height) - along(p.rect.y)))
                    case p if p.name.startsWith("map-small") => p.copy(rect = Rect(p.rect.x, r.y, p.rect.width, p.rect.y + p.rect.height - r.y))
                    case p => p
                }
            }
            else if (courtSideways) {
                // The court is left of the panels at the top (16:9 and 16:10): folded, it is a narrow tab on the
                // left, the panels run across the top from it, and the panes under both start under them
                // wide enough for two columns of the tab's text, running down
                val tab = (bar * 1.7).round.toInt
                val (placed, used) = regrid(h0 + extra, r.x + tab, left + w - r.x - tab)
                val bandY = r.y + used
                def under(p : PanePlacement) = ((p.rect.y - (r.y + r.height)).abs <= 3 || (p.rect.y - (top + h0)).abs <= 3) &&
                    p.rect.x >= r.x - 3 && p.rect.x + p.rect.width <= left + w + 3
                l./{
                    case p if p.name == "court" => p.copy(rect = Rect(r.x, r.y, tab, used))
                    case p if placed.contains(p.name) => placed(p.name)
                    case p if under(p) => p.copy(rect = Rect(p.rect.x, bandY, p.rect.width, p.rect.y + p.rect.height - bandY))
                    case p => p
                }
            }
            else if (above) {
                val (placed, used) = regrid(h0 + gain + extra)
                val barY = top + used
                l./{
                    case p if p.name == "court" => p.copy(rect = Rect(r.x, barY, r.width, bar))
                    case p if placed.contains(p.name) => placed(p.name)
                    case p if below(p) => p.copy(rect = Rect(p.rect.x, barY + bar, p.rect.width, p.rect.y + p.rect.height - barY - bar))
                    case p => p
                }
            }
            else {
                val placed = panels.any.?(regrid(h0)._1).|(Map[String, PanePlacement]())
                l./{
                    case p if p.name == "court" => p.copy(rect = Rect(r.x, r.y, r.width, bar))
                    case p if placed.contains(p.name) => placed(p.name)
                    case p if below(p) => p.copy(rect = Rect(p.rect.x, r.y + bar, p.rect.width, p.rect.height + gain))
                    case p => p
                }
            }
        case _ =>
            foldBasePx = 0
            l
    }

    // Hand cards (styles.handCard) at most a fifth of the action pane, so five fit on a line (and a hand of five needs no
    // scrolling); never larger than before (22ex). The ultrawide layout sizes them itself (--nort-hand-card)
    def handFive(l : $[PanePlacement]) {
        val root = dom.document.documentElement.asInstanceOf[dom.html.Element].style
        l.find(_.name == "action") match {
            // a fifth of the pane less its padding (about 24 px); styles.handCard takes off each card's frame and margins
            case Some(p) => root.setProperty("--nort-hand-five", math.max(40, ((p.rect.width - 24) / 5.0).floor.toInt) + "px")
            case None => root.removeProperty("--nort-hand-five")
        }
    }

    // Ultrawide screens (21:9 and wider): the layouter stretches the player panels to the full height
    // and leaves empty space around the map, so the hand gets a narrow column. Instead: the map on the
    // left, then short player panels in a row, the shared cards below them and the hand filling the
    // rest, wide enough to show the whole hand, and the log on the right.
    override def layout(width : Int, height : Int)(onLayout0 : $[PanePlacement] => Unit) {
        val onLayout = (l0 : $[PanePlacement]) => {
            val l = panelsBesideCourt(width, height)(logBesideAction(width, height)(l0))
            // Folded, room the player panels' handle gives them is first offered to the folded layout, which
            // may lay them out in more rows with a larger font; split then makes them as tall as asked
            loadSplit(splitKind(width, height))
            val base = foldCourt(height)(l)
            val want = (splitP * height).round.toInt
            val grown = (folded && want > 0).?(foldCourt(height, min(want, height / 2))(l)).|(base)
            if (foldBasePx == 0)
                foldBasePx = rowFitPx
            val placed = foldLog(split(width, height, statusBottom(base))(grown))
            handFive(placed)
            onLayout0(placed)
            placeHandles(placed)
            placeLogToggle()
        }

        val root = dom.document.documentElement.asInstanceOf[dom.html.Element].style

        if (width < height * 2.1) {
            root.removeProperty("--nort-hand-card")
            return super.layout(width, height)(onLayout)
        }

        val fontSize = height / 34.0

        val logW = (width * 0.16).round.toInt
        val mapW = min(width * 0.40, height * 1.1).round.toInt
        val rightX = mapW
        val rightW = width - mapW - logW

        // Room for six lines in the player panels, in a smaller font (their text lines are short)
        val statusH = (height * 0.19).round.toInt
        val courtH = min(height * 0.22, rightW / 5.5).round.toInt
        val actionY = statusH + courtH

        def place(name : String, x : Int, y : Int, w : Int, h : Int) = PanePlacement(name, Rect(x, y, w, h), Some(fontSize))

        // Hand cards (styles.handCard) sized so five or six fit in a row
        root.setProperty("--nort-hand-card", (rightW / 5.8).round + "px")

        val action = place("action", rightX, actionY, rightW, height - actionY)

        onLayout(
            1.to(arity)./(n => place("status-" + n, rightX + (n - 1) * rightW / arity, 0, n * rightW / arity - (n - 1) * rightW / arity, statusH).copy(fontSize = Some(fontSize * 0.8))) ++
            $(
                place("court", rightX, statusH, rightW, courtH),
                action, action.copy(name = "undo"), action.copy(name = "settings"),
                place("log", rightX + rightW, 0, logW, height),
                place("map-small", 0, 0, mapW, height),
                place("map-small-overlay", 0, 0, mapW, height)
            )
        )
    }

    def overlayScrollX(e : Elem) = overlayScroll(e)(styles.seeThroughInner).onClick
    def overlayFitX(e : Elem) = overlayFit(e)(styles.seeThroughInner).onClick

    def showOverlay(e : Elem, onClick : Any => Unit) {
        overlayPane.vis()
        overlayPane.replace(e, resources, onClick, _ => {}, _ => {})
    }

    override def onClick(a : Any) = a @@ {
        case Some(x) => onClick(x)

        case "swap-names" =>
            showClans = showClans.not
            updateStatus()

        case CourtToggle if courtSideways =>
            courtWide = courtWide.not
            try { hrf.web.Local.set(courtWideKey, courtWide.?("yes").|("")) } catch { case _ : Throwable => }
            resize()

        case CourtToggle =>
            courtFolded = courtFolded.not
            try { hrf.web.Local.set(courtKey, courtFolded.?("yes").|("")) } catch { case _ : Throwable => }
            resize()

        case ("notifications", Some(f : Faction)) =>
            shown = $
            showNotifications($(f))

        case ("notifications", None) =>
            shown = $
            showNotifications(game.factions)

        case $(f : Faction, x) =>
            onClick(x)

        // Anywhere else on a player panel: the clan's info, as from its name
        case f : Faction =>
            onClick(ClanInfo(f))

        case action : Action if lastThen != null =>
            clearOverlay()

            highlight = new Highlights

            val then = lastThen
            lastThen = null
            lastActions = $
            keysDirect = $
            keysExplode = $

            asker.clear()

            then(action.as[UserAction].||(action.as[ForcedAction]./(_.as("Do Action On Click"))).|(throw new Error("non-user non-forced action in on click handler")))


        // Any card on the table opens full screen; clicking again closes it
        case c : Card =>
            showOverlay(overlayFitX(Image(c.info.image, styles.zoomCard)).onClick, onClick)

        // A map tile shown in the action pane (Adset's drawn tiles, the tile being explored with) opens full screen too
        // A card in a pile (discard pile, active cards, Lore Tree) full screen: tapping it goes back to the pile
        case PileCard(c, back) =>
            showOverlay(overlayFit(Image(c.info.image, styles.zoomCard))(styles.seeThroughInner).onClick.param(back), onClick)

        case TileRef(id) =>
            showOverlay(overlayFitX(Image("tile-" + id, styles.zoomCard)).onClick, onClick)

        case WinterChart(f) =>
            showOverlay(overlayScrollX(winterChart(f)).onClick, onClick)

        case PlayerTypeInfo(f) =>
            val text = playerType(f) match {
                case Some(t) if f == Automa => f.elem ~ " is the " ~ "Automa".hl ~ " (Solo module), at " ~ t.hl ~ ", playing by its own cards."
                case Some("Easy") => f.elem ~ " is played by the " ~ "Easy".hl ~ " bot, which picks its moves at random."
                case Some("Hard") => f.elem ~ " is played by the " ~ "Hard".hl ~ " bot, which tries each choice on the game and picks the one that leaves it best placed."
                case Some(t) => f.elem ~ " is played by a bot (" ~ t.hl ~ ")."
                case None => f.elem ~ " is played by a person."
            }
            showOverlay(overlayScrollX(text.div).onClick, onClick)

        case RobotosInfo(f) =>
            showOverlay(overlayScrollX((f.elem ~ " is played by " ~ "Robotos".hl ~ ", the Hard bot with cheats:").div ~ RobotosExpansion.cheats./(_.txt.div).merge).onClick, onClick)

        case DiscardPile(f) =>
            showOverlay(overlayScrollX(discardPile(f)).onClick, onClick)

        case ActiveCards(f) =>
            showOverlay(overlayScrollX(activeCards(f)).onClick, onClick)

        case LoreTree(f) =>
            showOverlay(overlayScrollX(loreTree(f)).onClick, onClick)

        case TutorialLessonView(n) =>
            showOverlay(overlayScrollX(tutorialLesson(n)).onClick, onClick)

        case PyreView =>
            showOverlay(overlayScrollX(pyreView).onClick, onClick)

        case GearView =>
            showOverlay(overlayScrollX(gearView).onClick, onClick)

        case GearTokenInfo(s, n) =>
            showOverlay(overlayScrollX(gearTokenView(s, n)).onClick, onClick)

        case TideView =>
            showOverlay(overlayScrollX(tideView).onClick, onClick)

        case MineralsView =>
            showOverlay(overlayScrollX(mineralsView).onClick, onClick)

        case VictoryView =>
            showOverlay(overlayScrollX(victoryView).onClick, onClick)

        case MilitaryView(f) =>
            showOverlay(overlayScrollX(militaryView(f)).onClick, onClick)

        case FameUpgradesView(f) =>
            showOverlay(overlayScrollX(fameUpgradesView(f)).onClick, onClick)

        case FameGainsView(f) =>
            showOverlay(overlayScrollX(fameGainsView(f)).onClick, onClick)

        case CardsTaken(f) =>
            showOverlay(overlayScrollX(cardsTaken(f)).onClick, onClick)

        // A fight's result tapped in the log
        case FightReportView(r) =>
            showOverlay(overlayScrollX(("Combat report".hlb.div ~ CombatReport.text(r, None).div)).onClick, onClick)

        // Adset: a drafted clan's info, as behind the clan picker's i button
        case ClanInfo(f) =>
            onClick(AdsetClanInfo(f))

        // PC version: a Town Hall tapped on the map
        case TownHallInfo(f) =>
            val up = PCExpansion.upgraded(f)
            showOverlay(overlayScrollX((
                Image(up.?(TownHall.upgraded).|(TownHall.image), styles.winnerCard).div ~
                (f.elem ~ "'s " ~ up.?("upgraded ").|("") ~ TownHall.elem).div ~
                "A large building on no space, never built, moved or destroyed. A clan that ends a year without its Town Hall is out of the game.".txt.div ~
                up.?("Upgraded: the clan can scout enemy territories.".txt).|(("A Build can upgrade it for " ~ Amount(1.hl, Stone.elem) ~ " and " ~ Amount(1.hl, Wood.elem) ~ "; then the clan can scout enemy territories." ~ game.options.has(PCOneUpgrade).?(" That is the Build's one upgrade.").|(""))).div ~
                game.options.has(PCHallShield).?(CombatText("In a fight in its territory, against a clan or a creature, it ignores 1 casualty rolled against its clan.").div).|(Empty) ~
                game.options.has(PCHallSafe).?(("In years 1 and 2 no creature moves into its territory or attacks it" ~ (game.year > 2).?(" (over now)").|("") ~ ".").div).|(Empty)
            ).div(xlo.flexvcenter)).onClick, onClick)

        // A tile's centrepiece or its "i" tapped on the map: the tile's rule
        case TileAbilityInfo(tile) =>
            showOverlay(overlayScrollX(TileAbilities.view(tile)).onClick, onClick)

        // A clan token or warchief tapped on the map
        case ClanAbilityInfo(f) =>
            showOverlay(overlayScrollX((Meta.factionName(f).hlb.div ~ Meta.clanAbility(f)./(e => Div(e)).merge).div(xlo.flexvcenter)).onClick, onClick)

        case WarchiefInfo(f) =>
            showOverlay(overlayScrollX((Meta.factionName(f).hlb.div ~ Meta.warchiefInfo(f)./(e => Div(e)).merge).div(xlo.flexvcenter)).onClick, onClick)

        case AdsetClanInfo(f) =>
            Meta.factionInfo(f).foreach { case (_, title, l) => showOverlay(overlayScrollX((title.div ~ l./(e => Div(e)).merge).div(xlo.flexvcenter)).onClick, onClick) }

        case Nil =>
            clearOverlay()

        case Left(x) => onClick(x)
        case Right(x) => onClick(x)

        // A card tapped in the log comes with the log line's own parameter stripped off
        case List(x) => onClick(x)

        case x =>
            println("unknown onClick: " + x)
    }

    // The Tutorial's practice game: a lesson tapped open, with the previous and next ones a tap away (a tap elsewhere closes it)
    def tutorialLesson(n : Int) : Elem = {
        val (t, body) = Tutorial.lessons(n)
        val last = Tutorial.lessons.num - 1
        val nav = (n > 0).?(("◂ " ~ Tutorial.lessons(n - 1)._1).spn(xstyles.outlined).pointer.onClick.param(TutorialLessonView(n - 1))).|(Empty) ~ " ".pre ~
            (n < last).?((Tutorial.lessons(n + 1)._1 ~ " ▸").spn(xstyles.outlined).pointer.onClick.param(TutorialLessonView(n + 1))).|(Empty)
        (("Lesson " + (n + 1) + " of " + (last + 1)).txt.div ~ t.hlb.div ~ body./(e => Div(e)).merge ~ nav.div(styles.menuText)).div(xlo.flexvcenter)
    }

    def clearOverlay() {
        overlayPane.invis()
        overlayPane.clear()
    }

    // The Tutorial's practice game: its tips, hidden by "Hide tips" (each browser remembers it)
    def tutorial = game.options.has(TutorialOption)

    val tutorialTipsKey = "nort.tutorial-tips-hidden"

    def tutorialTipsHidden : Boolean = try { hrf.web.Local.get(tutorialTipsKey, "") == "yes" } catch { case _ : Throwable => false }

    def hideTutorialTips(hide : Boolean) {
        try { hrf.web.Local.set(tutorialTipsKey, hide.?("yes").|("")) } catch { case _ : Throwable => }
        if (lastThen != null) ask(lastSelf, lastActions, lastThen)
    }

    // The tip for the choices offered (Tutorial.tip), or what the bot is doing, above the choices
    override def preinfo(self : |[F], aa : $[UserAction]) : $[ZOption] =
        if (tutorial.not || tutorialTipsHidden || currentGame.isOver)
            $
        else {
            val tip = (self match {
                case Some(f : Faction) if f == Tutorial.clan => Tutorial.tip(currentGame, f, aa)
                case _ => None
            }) || aa.none.?(Tutorial.waiting(currentGame))
            // Only "Hide tips" hides them, so a tap on the tip itself does nothing
            tip./(t => ZOption("Tutorial tip".hl, Div(Div(t, $(styles.tutorialTip)) ~ Div(Parameter("hide", OnClick("Hide tips".spn(xstyles.outlined)(xstyles.smaller85)(xlo.pointer))), $(styles.menuText)), ZBasic.info), {
                case "hide" => hideTutorialTips(true)
                case _ =>
            }, clear = false)).$
        }

    override def info(self : |[F], aa : $[UserAction]) = {
        val ii = currentGame.info($, self, aa)
        ii.any.??($(ZOption(Empty, Break)) ++ convertActions(self, ii)) ++
            (currentGame.isOver && hrf.HRF.flag("replay").not).$(
                ZBasic(Break ~ Break ~ Break, "Save Replay As File".hh, () => {
                    showOverlay(overlayScrollX("Saving Replay...".hl.div).onClick, null)

                    callbacks.saveReplay {
                        overlayPane.invis()
                        overlayPane.clear()
                    }
                }).copy(clear = false)
            ) ++
            // A few dozen KB, small enough for Discord, opened on this site (Quine.saveSmall)
            (currentGame.isOver && hrf.HRF.flag("replay").not && hrf.HRF.offline.not).$(
                ZBasic(Break, "Save Small Replay File".hh, () => {
                    showOverlay(overlayScrollX("Saving Replay...".hl.div).onClick, null)

                    callbacks.saveSmallReplay {
                        overlayPane.invis()
                        overlayPane.clear()
                    }
                }).copy(clear = false)
            ) ++
            (hrf.HRF.param("lobby").none && hrf.HRF.offline.not).$(
                ZBasic(Break ~ Break ~ Break, "Save Game Online".hh, () => {
                    showOverlay(overlayScrollX("Save Game Online".hlb(xstyles.larger125) ~
                        ("Save".hlb).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(xstyles.width60ex).pointer.onClick.param("***") ~
                        ("Save and replace bots with humans".hh).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(xstyles.width60ex).pointer.onClick.param("///") ~
                        ("Save as a single-player multi-handed game".hh).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(xstyles.width60ex).pointer.onClick.param("###") ~
                        ("Cancel".txt).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(xstyles.width60ex).pointer.onClick.param("???")
                    ).onClick, {
                        case "***" => callbacks.saveReplayOnline(false, false) { url => onClick(Nil) }
                        case "///" => callbacks.saveReplayOnline(true , false) { url => onClick(Nil) }
                        case "###" => callbacks.saveReplayOnline(true , true ) { url => onClick(Nil) }
                        case _ => onClick(Nil)
                    })
                }).copy(clear = false)
            ) ++
            // On one row, three to a row (menuRowButton), all under one heading so they aren't spaced apart
            {
                val row = $(xstyles.choice, xstyles.xx, xstyles.chm, xstyles.chp, styles.menuRowButton, xlo.pointer)
                def b(t : String, click : () => Unit) = ZBasic(Break ~ Break, t.spn, click, row).copy(clear = false)
                tutorial.$(b("Tutorial Lessons", () => onClick(TutorialLessonView(0)))) ++
                (tutorial && tutorialTipsHidden && currentGame.isOver.not).$(b("Show tutorial tips", () => hideTutorialTips(false))) ++
                (game.creatureLine.any && currentGame.isOver.not).$(b("Creature Moves", () => {
                    showCreatureMoves = showCreatureMoves.not
                    updateStatus()
                })) ++
                $(b("Interface", () => { callbacks.editSettings { updateStatus() } })) ++
                $(b("Notes", () => { callbacks.notes() })).%(_ => callbacks.canNotes) ++
                $(b("Report a Bug", () => { callbacks.reportBug() })).%(_ => callbacks.canReportBug) ++
                $(b("Main Menu", () => { callbacks.returnToTitle() })).%(_ => callbacks.canReturnToTitle) ++
                $(b("My Online Games", () => { callbacks.myGames() })).%(_ => callbacks.canMyGames) ++
                // "Resign", last: ends an online game for everyone, the player losing (Callbacks.resign; 2026-12-11)
                $(b("Resign", () => { callbacks.resign(currentGame) })).%(_ => callbacks.canResign)
            }
    }

    var shown : $[Notification] = $

    override def showNotifications(self : $[F]) : Unit = {
        val newer = game.notifications
        val older = shown

        // In pass and play, only the notifications of the clan holding the device are marked as shown
        shown = passing.?(shown ++ newer.diff(older).%(_.factions.intersect(self).any)).|(game.notifications)

        // The "Combat Report" and "Clan Power Report" settings on Skip leave those reports out (ReportsDontWait)
        def wanted(i : Info) = i match {
            case ReportNote(_, true, _) => callbacks.settings.has(SkipCombatReport).not
            case ReportNote(_, false, _) => callbacks.settings.has(SkipClanPowerReport).not
            case _ => true
        }

        val display = newer.diff(older).%(_.factions.intersect(self).any)./(n => n.copy(infos = n.infos.%(wanted))).%(_.infos.any)./~(n => convertActions(self.single, n.infos)).some./~(_ :+ ZOption(Empty, Break))

        if (display.none)
            return

        overlayPane.vis()

        overlayPane.attach.clear()

        val ol = overlayPane.attach.appendContainer(overlayScrollX(Content), resources, onClick)

        val asker = new NewAsker(ol, s => img(s))

        asker.zask(display)(resources)
    }

    override def wait(self : $[F], factions : $[F], message : Elem) {
        look(self.single./~(game.ptf.get).$)

        lastActions = $
        lastThen = null

        drawCards()

        // In pass and play, every human player on the device is self, so notifications wait for each one's own turn
        showNotifications(passing.?($[F]()).|(self))

        super.wait(self, factions, message)
    }

    var lastActions : $[UserAction] = $
    var lastThen : UserAction => Unit = null

    var keysDirect = $[Key]()

    var keysExplode = $[Key]()

    def keys = keysDirect ++ keysExplode

    override def ask(faction : |[F], actions : $[UserAction], then : UserAction => Unit) {
        CardPreview.reset()

        lastActions = actions
        lastThen = then

        // The "Combat Report" setting on Skip: the report's only choice, OK, is taken for the player
        if (callbacks.settings.has(SkipCombatReport) && actions.exists(_.unwrap.is[CombatReportDoneAction])) {
            scalajs.js.timers.setTimeout(0) { then(actions.find(_.unwrap.is[CombatReportDoneAction]).get) }
            return
        }

        // The "Clan Power Report" setting on Skip: the same for the clan power report
        if (callbacks.settings.has(SkipClanPowerReport) && actions.exists(_.unwrap.is[ClanPowerReportDoneAction])) {
            scalajs.js.timers.setTimeout(0) { then(actions.find(_.unwrap.is[ClanPowerReportDoneAction]).get) }
            return
        }

        if (passing && game.isOver.not && faction.exists(f => passedTo.has(f).not)) {
            passTo(faction.get, () => ask(faction, actions, then))
            return
        }

        look(faction./~(game.ptf.get).$)

        showNotifications(faction.$)

        keysDirect = actions./~(a => a.as[Key] || a.unwrap.as[Key]).distinct

        keysExplode ++= actions.of[Choice].some./~(l => game.explode(actions, false, None)./~(a => a.as[Key] || a.unwrap.as[Key]).distinct)

        updateStatus()

        super.ask(faction, actions, a => {
            clearOverlay()
            keysDirect = $
            keysExplode = $
            then(a)
        })
    }

    // Pass and play: in a local game with several human players, the action pane (hand, choices, notifications) and the
    // clan's fame are hidden behind a "Pass to <clan>" screen each time another of them is asked, until that player taps it
    def passing = callbacks.hotseat && callbacks.settings.has(NoPassScreen).not

    var passedTo : |[F] = None

    def passTo(f : F, reveal : () => Unit) {
        look($)

        lastActions = $
        lastThen = null

        clearOverlay()

        preasker.zask($)(resources)
        asker.zask($(
            ZOption(Div("Pass to " ~ factionElem(f))(xlo.fullwidth), Div("Only this player should look. Their hand and choices stay hidden until they tap below.", ZBasic.info)(xlo.fullwidth)),
            ZBasic(Empty, "Show Hand and Choices".hlb, () => {
                passedTo = |(f)
                reveal()
            })
        ))(resources)
        postasker.zask($)(resources)
        hideSwitches()
    }

    // The six turn choices (Play cards, Replace, Remove, Upgrade, Wait, Pass) on one row: a short name with its cost under it,
    // the full text and why one can't be taken as a tooltip (asked for on Discord, 2026-11-22)
    def turnChoice(a : UserAction) : Boolean = a @@ {
        case UnavailableReasonAction(b, _) => b.is[TurnModeAction] || b.is[PassAction]
        case b => b.is[TurnModeAction] || b.is[PassAction]
    }

    def turnRank(a : UserAction) : Int = (a @@ {
        case UnavailableReasonAction(b, _) => b
        case b => b
    }) @@ {
        case TurnModeAction(_, PlayMode) => 0
        case TurnModeAction(_, ReplaceMode) => 1
        case TurnModeAction(_, RemoveMode) => 2
        case TurnModeAction(_, UpgradeMode) => 3
        case TurnModeAction(_, WaitMode) => 4
        case _ => 5
    }

    def turnButton(faction : |[F], actions : $[UserAction], a : UserAction, then : UserAction => Unit) : ZOption = {
        val (b, reason) = a @@ {
            case UnavailableReasonAction(b, r) => (b, |(r).%(_ != ""))
            case b => (b, None)
        }
        val unavailable = a.is[UnavailableReasonAction]
        val (name, cost, full) : (String, Elem, String) = b @@ {
            case TurnModeAction(f, PlayMode) => ("Play", 1.hl ~ " + " ~ "⚡".hl, "Play cards: one card, and any Flash cards")
            case TurnModeAction(f, ReplaceMode) => ("Replace", Amount(1.hl, LoreIcon()), "Replace a card from your hand for 1 lore")
            case TurnModeAction(f, RemoveMode) => ("Remove", Amount(2.hl, LoreIcon()), "Remove a card from the game for 2 lore")
            case TurnModeAction(f, UpgradeMode) => ("Upgrade", Amount(game.upgradeCost(f).hl, LionExpansion.upgradeResource(f).elem), "Take a clan upgrade for " + game.upgradeCost(f) + " " + LionExpansion.upgradeResource(f).name.toLowerCase)
            case TurnModeAction(f, WaitMode) => ("Wait", Empty, "Wait: put a card from your hand with your played cards")
            case _ => ("Pass", Empty, "Pass for the rest of the year")
        }
        val hint = full + reason./(" (" + _ + ")").|("")
        val body = Hint(hint, Div(Div(name.txt) ~ Div((cost == Empty).?("·".spn(xstyles.hidden)).|(cost), xstyles.smaller85), styles.turnButtonText))
        val ss = $(unavailable.?(xstyles.info).|(xstyles.choice), xstyles.chp, xstyles.chm, styles.turnButton) ++ unavailable.$(xstyles.unavailableText) ++
            faction./~(f => f.as[Faction]./(elem.borders.get)) ++ unavailable.not.$(xlo.pointer)
        val q = Div(fixActionElem(b.question(game)))(xlo.fullwidth)
        if (unavailable || then == null)
            ZOption(q, Div(body, ss))
        else
            ZOption(q, OnOverOut(OnClick(Div(body, ss))), _ => then(b.as[UserAction].get), true, _ => updateHighlight(Some(b.as[UserAction].get)), _ => updateHighlight(None))
    }

    override def convertActions(faction : |[F], actions : $[UserAction], then : UserAction => Unit = null) : $[ZOption] =
        if (actions.count(turnChoice) >= 2) {
            val (tt, rest) = actions.partition(turnChoice)
            tt.sortBy(turnRank)./(a => turnButton(faction, actions, a, then)) ++ convertActions0(faction, rest, then)
        }
        else
            convertActions0(faction, actions, then)

    // Adset: a clan's "i" button opens its info instead of choosing it
    // A card that can be chosen shows large while the mouse is over it (CardPreview)
    def convertActions0(faction : |[F], actions : $[UserAction], then : UserAction => Unit = null) : $[ZOption] =
        if (then == null)
            super.convertActions(faction, actions, then)
        else {
            val draft = actions.exists(_.is[AdsetDraftChoice])
            actions./~(a => super.convertActions(faction, $(a), then)./(z => a @@ {
                case d : AdsetDraftChoice if draft => z.copy(clear = false, click = {
                    case AdsetClanInfo(f) => onClick(AdsetClanInfo(f))
                    case x => z.click(x)
                })
                case _ => CardPreview.wrap(a, z)
            }))
        }

    // Hovering a card that can be chosen (a card to play, wait with, replace, remove, take...) with a mouse, or holding a finger on it
    // on a touch screen, shows it full screen over the map, the view a tap on a card opens, until the mouse leaves it or the finger
    // lifts; asked for on 2026-11-24. Only for choices (ViewObject[Card] actions that can be taken, not the cards shown for
    // information); the "Card Preview" setting under Interface turns it off. A hold doesn't choose the card: its tap is swallowed
    object CardPreview {
        lazy val mouse = try { dom.window.matchMedia("(hover: hover) and (pointer: fine)").matches } catch { case _ : Throwable => false }

        // The overlay shows a previewed card (and not one the player opened, which hide leaves alone)
        var shown = false

        // The cards that can be chosen now, by image, for a hold (the touch handlers find the card from the image touched)
        var choosable = Map[String, Card]()

        def on = callbacks.settings.has(NoCardPreview).not

        def wrap(a : UserAction, z : ZOption) : ZOption = (a @@ {
            case v : ViewObject[_] => v.obj @@ {
                case c : Card => Some(c)
                case _ => None
            }
            case _ => None
        }) match {
            case Some(c) if z.over != null && z.out != null && z.click != null =>
                listen()
                choosable += c.info.image -> c
                z.copy(
                    over = x => { z.over(x) ; if (mouse) show(c) },
                    out = x => { z.out(x) ; hide() },
                    click = x => { hide() ; z.click(x) })
            case _ => z
        }

        def show(c : Card) {
            if (on.not)
                return

            if (shown.not && overlayPane.visible)
                return

            showOverlay(overlayFitX(Image(c.info.image, styles.zoomCard)).onClick, x => { hide() ; onClick(x) })
            shown = true
        }

        def hide() {
            if (shown) {
                shown = false
                overlayPane.invis()
                overlayPane.clear()
            }
        }

        def reset() {
            hide()
            choosable = Map()
        }

        // Tap and hold
        var timer : |[scalajs.js.timers.SetTimeoutHandle] = None
        var held = false
        var startX = 0.0
        var startY = 0.0
        var listening = false

        def cancel() {
            timer.foreach(scalajs.js.timers.clearTimeout)
            timer = None
        }

        def listen() {
            if (listening)
                return

            listening = true

            val d = dom.document.asInstanceOf[scalajs.js.Dynamic]
            val opts = scalajs.js.Dynamic.literal(capture = true, passive = false)

            d.addEventListener("touchstart", ((e : dom.TouchEvent) => {
                cancel()
                held = false
                val t = e.target.asInstanceOf[dom.Element]
                if (on && e.touches.length == 1 && t != null && t.tagName == "IMG")
                    choosable.get(t.getAttribute("data-source")).foreach { c =>
                        startX = e.touches(0).clientX
                        startY = e.touches(0).clientY
                        timer = Some(scalajs.js.timers.setTimeout(450) {
                            timer = None
                            held = true
                            show(c)
                        })
                    }
            }) : scalajs.js.Function1[dom.TouchEvent, Unit], opts)

            d.addEventListener("touchmove", ((e : dom.TouchEvent) => {
                if (timer.any && e.touches.length > 0 && (math.abs(e.touches(0).clientX - startX) > 10 || math.abs(e.touches(0).clientY - startY) > 10))
                    cancel()
            }) : scalajs.js.Function1[dom.TouchEvent, Unit], opts)

            val end = ((e : dom.TouchEvent) => {
                cancel()
                if (held) {
                    hide()
                    e.preventDefault()
                    scalajs.js.timers.setTimeout(500) { held = false }
                }
            }) : scalajs.js.Function1[dom.TouchEvent, Unit]

            d.addEventListener("touchend", end, opts)
            d.addEventListener("touchcancel", end, opts)

            // A hold isn't a tap: no click after it, and no long-press menu for the image
            d.addEventListener("click", ((e : dom.Event) => {
                if (held) {
                    held = false
                    e.preventDefault()
                    e.stopPropagation()
                }
            }) : scalajs.js.Function1[dom.Event, Unit], opts)

            d.addEventListener("contextmenu", ((e : dom.Event) => {
                if (timer.any || held)
                    e.preventDefault()
            }) : scalajs.js.Function1[dom.Event, Unit], opts)
        }
    }

    override def styleAction(faction : |[F], actions : $[UserAction], a : UserAction, unavailable : Boolean, view : |[Any]) : $[Style] =
        if (a.is[AdsetDraftChoice])
            $(xstyles.choice, xstyles.xx, xstyles.chp, xstyles.factionTile, styles.draftTile, xlo.pointer)
        else
        // The figure picker's units counter: "−", the count and "+" side by side
        if (a.is[FigureCountAction] || a.is[FigureCountInfoAction])
            $(a.is[FigureCountInfoAction].?(xstyles.info).|(unavailable.?(xstyles.info).|(xstyles.choice)), xstyles.xx, xstyles.chp, xstyles.chm, styles.figureCount) ++
                unavailable.?(xstyles.unavailableText).$ ++ faction./~(f => f.as[Faction]./(elem.borders.get)) ++ (unavailable.not && a.is[FigureCountAction]).$(xlo.pointer)
        else
        // Adset: the seat's three map tiles side by side
        if (a.is[AdsetTileInfoAction])
            $(xstyles.info, xstyles.xx, xstyles.chp, styles.draftTile, xlo.pointer)
        else
        view @@ {
            case _ if unavailable.not => $()
            case Some(_) => $(xstyles.unavailableCard)
            case _ => $(xstyles.unavailableText)
        } ++
        a @@ {
            case _ : Info => $(xstyles.info)
            case _ if unavailable => $(xstyles.info)
            case _ => $(xstyles.choice)
        } ++
        a @@ {
            case _ => $(xstyles.xx, xstyles.chp, xstyles.chm)
        } ++
        faction @@ {
            case Some(f : Faction) => $(elem.borders.get(f))
            case Some(p) if game.ptf.contains(p) => $(elem.borders.get(game.ptf(p)))
            case _ => $()
        } ++
        a @@ {
            case a : Selectable if a.selected => $(styles.selected)
            case _ => $()
        } ++
        view @@ {
            case Some(_) => $(styles.inline)
            case _ => $(xstyles.thu, xstyles.thumargin, xlo.fullwidth)
        } ++
        a @@ {
            case _ if unavailable => $()
            case _ : Extra[_] => $()
            case _ : Choice | _ : Cancel | _ : Back | _ : OnClickInfo => $(xlo.pointer)
            case _ => $()
        }

}
