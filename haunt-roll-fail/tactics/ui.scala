package tactics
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

import tactics.elem._

import hrf.ui.again._
import hrf.ui.sprites._


object UI extends BaseUI {
    val mmeta = Meta

    // the UI is made before the game, and sizes its map pane and scene from Board: so Board takes the game's map first (Game sets
    // it again, with the hidden options' changes, none of which change its size). It was the Moro River's 2400 by 1800 until the
    // game was made, so from 2026-12-16 Lorraine's two rows of panels (and every map not of two panels in a row) were squeezed
    // into it, the hexes past it cut off (2026-12-17, a 3v3 on Lorraine)
    def create(uir : ElementAttachmentPoint, arity : Int, options : $[mmeta.O], resources : Resources, title : String, callbacks : hrf.Callbacks) = {
        Board.current = options.of[MapChoice].single./(_.map).|(MoroRiverFirst)
        new UI(uir, arity, resources, callbacks, title)
    }
}

class UI(val uir : ElementAttachmentPoint, arity : Int, val resources : Resources, callbacks : hrf.Callbacks, title : String = "") extends MapGUI {
    // A Ranked game's undo stops at another person's move (2026-12-10; undoOwnMovesOnly in grey.scala)
    override def undoOwnMovesOnly = currentGame.options.has(RankedGame)
    // a card drawn from a face-down deck (Garrett, 2026-12-10)
    override def drewHidden(before : Game, now : Game) = before.opsDeck.diff(now.opsDeck).any

    def factionElem(f : Faction) = f.name.styled(f)

    lazy val narrow = dom.window.innerWidth < 700

    val statuses = 1.to(arity)./(i => newPane("status-" + i, Content, styles.status, styles.fstatus))
    val statusGame = newOuterPane("status-game", Content)

    object regions extends Regions[Hex] {
        def center(h : Hex) = XY(Board.x(h), Board.y(h))

        def regionAt(p : XY) : |[Hex] = {
            val h = Board.hexes.minBy(h => (Board.x(h) - p.x) * (Board.x(h) - p.x) + (Board.y(h) - p.y) * (Board.y(h) - p.y))
            val d = math.sqrt((Board.x(h) - p.x) * (Board.x(h) - p.x) + (Board.y(h) - p.y) * (Board.y(h) - p.y))
            (d < 95).?(h)
        }

        def random(h : Hex) : XY = XY(Board.x(h), Board.y(h))
    }

    lazy val units = new OrderedLayer
    lazy val structures = new OrderedLayer
    lazy val highlighted = new OrderedLayer
    // the enemies' moves (Opponent Moves): under the Control Points and units
    lazy val moves = new OrderedLayer
    // Attack Lines: over the units, as each arrow runs between two tokens
    lazy val fireLines = new OrderedLayer
    lazy val labels = new OrderedLayer
    // the Attack Lines again over everything, glowing white, while the player holds the button or the L key (fireGlow)
    lazy val fireGlowLayer = new OrderedLayer
    // the Control Points and their flags again over everything, glowing white, while the player holds their button or the F key (flagGlow)
    lazy val flagGlowLayer = new OrderedLayer

    val width = Board.width
    val height = Board.height
    val margins = Margins(0, 0, 0, 0)

    lazy val scene = {
        val mp = img(game.map.image)

        // the board's own size, not the picture's: a picture a phone failed to decode is 0 by 0, and the scene was then sized
        // wrong, a few hexes filling the screen (2026-12-16, iOS on LTE)
        val background = new OrderedLayer
        background.add(Sprite($(ImageRect(new RawImage(mp), Rectangle(0, 0, width, height), 1.0)), $))(0, 0)

        // the Spawn Areas, tinted in their team's color (a layer of their own, as a layer draws its sprites by their height)
        val spawns = new OrderedLayer
        game.setup.foreach { f =>
            Board.spawn(game.team(f)).foreach { h =>
                spawns.add(Sprite($(ImageRect(new RawImage(img("hex-spawn-" + f.id)), Rectangle(-93, -101, 186, 202), 1.0)), $))(Board.x(h), Board.y(h))
            }
        }

        val areas = new HitLayer(regions)

        new Scene($(background, spawns, rangesLayer, highlighted, moves, structures, areas, units, fireLines, labels, fireGlowLayer, flagGlowLayer), width, height, margins)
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

    var listedHexes = $[Hex]()
    var loggedHex : |[Hex] = None

    def hexesOf(a : UserAction) : $[Hex] = a.unwrap match {
        case a : HexKey => $(a.hex)
        case a : SquadKey => game.pos.get(a.squad).$
        case a : TargetAction => game.pos.get(a.unit).$ ++ game.pos.get(a.target).$
        case _ => $
    }

    var textImages = Map[String, CanvasImage]()

    // a label in a dark box: the hex codes, and the units' health
    def textImage(s : String, fg : String = "#f3eee2", bg : String = "#14181f") = textImages.getOrElse(s + fg + bg, {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 128
        canvas.height = 72
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.font = "bold 46px 'Avenir Next', 'Segoe UI', Roboto, Arial, sans-serif"
        g.textAlign = "center"
        g.textBaseline = "middle"
        g.fillStyle = bg
        val w = g.measureText(s).width + 32
        g.fillRect(64 - w / 2, 6, w, 60)
        g.fillStyle = fg
        g.fillText(s, 64, 38)
        val i = new CanvasImage(canvas)
        textImages += (s + fg + bg) -> i
        i
    })

    // a unit's label: a green heart with its health, and in the Maneuver Phase a cube with the CP it may still take this round
    // (ironhide on Discord, 2026-12-01: icons for both, so the CP aren't taken for health), and for a unit with Speed Dice the die's
    // Speed face with how many are left (the Spent face once they're used, or once the unit spent a CP, as they come before any CP), and
    // with Blitz Cubes the orange cubes on the unit, the cube in the colour of the game's own with their count, in every phase (2026-12-15, asked for)
    def statWidth(cpLeft : Option[Int], speed : Option[Int], orange : Int = 0) = 160 + cpLeft.any.??(96) + speed.any.??(104) + (orange > 0).??(96)

    // the heart takes the colour the Building Boards print it in for the unit's kind (their G, Y, R and P): green Infantry, yellow
    // Light Vehicles (and planes), red Heavy Vehicles, purple Emplacements (Gman, 2026-12-01: the game's own icons wherever they can be)
    def heartColor(k : Kind) = k match {
        case LightVehicle | Plane => "heart-y"
        case HeavyVehicle => "heart-r"
        case Emplacement => "heart-p"
        case _ => "heart-g"
    }

    // the text on a label in a faction's colour: cream on the dark colours, ink on the light ones (British yellow, Wehrmacht II's off-white; 2026-12-15)
    def inkOn(bg : String) : String = {
        val c = bg.stripPrefix("#")
        if (c.length != 6) "#f3eee2" else {
            val v = List(0, 2, 4).map(i => Integer.parseInt(c.substring(i, i + 2), 16) / 255.0)
            ((0.299 * v(0) + 0.587 * v(1) + 0.114 * v(2)) > 0.62).?("#14181f").|("#f3eee2")
        }
    }

    def statImage(health : Int, max : Int, cpLeft : Option[Int], speed : Option[Int], heart : String, bg : String, orange : Int = 0) = {
        val key = "stat:" + health + "/" + max + ":" + cpLeft + ":" + speed + ":" + orange + heart + bg
        textImages.getOrElse(key, {
            val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
            canvas.width = statWidth(cpLeft, speed, orange)
            canvas.height = 72
            val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
            g.font = "bold 46px 'Avenir Next', 'Segoe UI', Roboto, Arial, sans-serif"
            g.textBaseline = "middle"
            g.textAlign = "left"
            val hs = health + "/" + max
            val cs = cpLeft./(_.toString).|("")
            val hw = 44 + 6 + g.measureText(hs).width
            val cw = cpLeft.any.?(14 + 40 + 6 + g.measureText(cs).width).|(0.0)
            val ss = speed./(_.toString).|("")
            val sw = speed.any.?(14 + 48 + 6 + g.measureText(ss).width).|(0.0)
            val os = orange.toString
            val ow = (orange > 0).?(14 + 44 + 6 + g.measureText(os).width).|(0.0)
            val w = hw + cw + sw + ow + 24
            val x0 = (canvas.width - w) / 2 + 12
            g.fillStyle = bg
            g.fillRect(x0 - 12, 6, w, 60)

            // the heart, the Building Board's own, cut out of its parchment (unit-rows.py hearts), with a light rim as the boards print it
            // on parchment and the label is in the faction's colour
            g.save()
            g.shadowColor = "#f3eee2"
            g.shadowBlur = 6
            g.drawImage(img("icon:" + heart + "-bare"), x0, 14, 44, 41)
            g.drawImage(img("icon:" + heart + "-bare"), x0, 14, 44, 41)
            g.restore()
            val ink = inkOn(bg)
            g.fillStyle = ink
            g.fillText(hs, x0 + 50, 38)

            cpLeft.foreach { n =>
                // the cube: top, left and right faces
                val cx = x0 + hw + 14 + 20
                val r = 20.0
                def face(pts : List[(Double, Double)], c : String) {
                    g.beginPath()
                    g.moveTo(pts.head._1, pts.head._2)
                    pts.tail.foreach { case (x, y) => g.lineTo(x, y) }
                    g.closePath()
                    g.fillStyle = c
                    g.fill()
                    g.lineWidth = 2
                    g.strokeStyle = "#14181f"
                    g.stroke()
                }
                val (top, left, right) = (n > 0).?(("#ffe07a", "#e0a82a", "#a8741a")).|(("#a0a0a0", "#787878", "#505050"))
                face(List((cx, 12), (cx + r, 22), (cx, 32), (cx - r, 22)), top)
                face(List((cx - r, 22), (cx, 32), (cx, 58), (cx - r, 48)), left)
                face(List((cx + r, 22), (cx, 32), (cx, 58), (cx + r, 48)), right)
                g.fillStyle = ink
                g.fillText(cs, cx + r + 6, 38)
            }

            speed.foreach { n =>
                val sx = x0 + hw + cw + 14
                g.drawImage(img((n > 0).?("face:facespeed").|("face:facespent")), sx, 12, 48, 48)
                g.fillStyle = ink
                g.fillText(ss, sx + 48 + 6, 38)
            }

            // the orange cube, drawn like the CP cube in the Blitz Cube's orange (icon/cube-blitz, from the Tabletop Simulator mod's bag)
            if (orange > 0) {
                val cx = x0 + hw + cw + sw + 14 + 22
                val r = 20.0
                def face(pts : List[(Double, Double)], c : String) {
                    g.beginPath()
                    g.moveTo(pts.head._1, pts.head._2)
                    pts.tail.foreach { case (x, y) => g.lineTo(x, y) }
                    g.closePath()
                    g.fillStyle = c
                    g.fill()
                    g.lineWidth = 2
                    g.strokeStyle = "#14181f"
                    g.stroke()
                }
                face(List((cx, 12), (cx + r, 22), (cx, 32), (cx - r, 22)), "#ff8500")
                face(List((cx - r, 22), (cx, 32), (cx, 58), (cx - r, 48)), "#d16100")
                face(List((cx + r, 22), (cx, 32), (cx, 58), (cx + r, 48)), "#9e4900")
                g.fillStyle = ink
                g.fillText(os, cx + r + 8, 38)
            }

            val i = new CanvasImage(canvas)
            // kept only once its symbols have loaded, so a label drawn before they did is drawn again (a heart went missing)
            val used = $("icon:" + heart + "-bare") ++ speed./(n => (n > 0).?("face:facespeed").|("face:facespent")).$
            if (used.forall(x => img(x).complete && img(x).naturalWidth > 0))
                textImages += key -> i
            i
        })
    }

    // a unit's upgrades on the map, under its health (Discord, 2026-12-15, asked for: see them without tapping the unit, small, as
    // space is tight): what it bought and what its Commander gives it, each by the Building Boards' own symbol (icon/), a row of
    // them on the faction's colour like the health label above; the unit's info lists them by name
    def mapUpgrades(u : Squad) : $[Effect] = { val b = game.boughtEffects(u) ; b ++ game.freeEffects(u).diff(b) }

    def upgradeIcons(e : Effect) : $[String] = e match {
        case AddAttack(a) => $((a.indirect && a.dmg == HE).?("icon:he-indirect").|("icon:" + a.dmg.id))
        case AddAttacks(a) => $("icon:" + a.dmg.id, "icon:" + a.dmg.id)
        case CloseFire => $("icon:ai", "icon:ai")
        case CloseUp => $("icon:ai")
        case MortarRefit => $("icon:he-indirect")
        case CommandMarker => $("icon:capture")
        case BusterKit => $("icon:ap")
        case PrecisionUp => $("icon:splash")
        case RetreatPointUp => $("status:retreat")
        case ReinforceUp => $("icon:reinforce")
        case _ if e.icons.any => e.icons./("icon:" + _)
        case _ => $("icon:veteran")
    }

    val upgradeIcon = 40
    def upgradeWidth(icons : $[String]) = 20 + icons.num * (upgradeIcon + 4) - 4

    def upgradeImage(effects : $[Effect], bg : String) = {
        val icons = effects./~(upgradeIcons)
        val key = "ups:" + effects.mkString(",") + bg
        textImages.getOrElse(key, {
            val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
            canvas.width = upgradeWidth(icons)
            canvas.height = 52
            val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
            g.fillStyle = bg
            g.fillRect(0, 0, canvas.width, 52)
            var x = 10.0
            effects.foreach { e =>
                upgradeIcons(e).foreach { i =>
                    g.drawImage(img(i), x, 4, upgradeIcon, upgradeIcon)
                    // Remove Slow: the boards' Slow symbol, struck through
                    if (e == RemoveSlow || (e == HealthNoSlow && i == "icon:slow")) {
                        g.strokeStyle = "#c0392b"
                        g.lineWidth = 5
                        g.lineCap = "round"
                        g.beginPath()
                        g.moveTo(x + 4, 40)
                        g.lineTo(x + upgradeIcon - 4, 8)
                        g.stroke()
                    }
                    x += upgradeIcon + 4
                }
            }
            val i = new CanvasImage(canvas)
            // kept only once every symbol has loaded, so a label drawn before one did is drawn again
            if (icons.forall(x => img(x).complete && img(x).naturalWidth > 0))
                textImages += key -> i
            i
        })
    }

    // sandbags along an edge of a hex
    var bagImages = Map[Int, CanvasImage]()

    def bagImage(e : Int) = bagImages.getOrElse(e, {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 210
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        val w = Board.dx / 2
        val s = Board.side
        val corners = $((0.0, -s), (w, -s / 2), (w, s / 2), (0.0, s), (-w, s / 2), (-w, -s / 2))
        val (ax, ay) = corners(e)
        val (bx, by) = corners((e + 1) % 6)
        g.strokeStyle = "#c8a46a"
        g.lineWidth = 14
        g.lineCap = "round"
        g.beginPath()
        g.moveTo(100 + ax * 0.82, 105 + ay * 0.82)
        g.lineTo(100 + bx * 0.82, 105 + by * 0.82)
        g.stroke()
        g.strokeStyle = "#5a4020"
        g.lineWidth = 3
        g.stroke()
        val i = new CanvasImage(canvas)
        bagImages += e -> i
        i
    })

    // a Barricade along an edge of a hex (3rd printing): dark timber with a red stripe, nearer the edge than sandbags
    var barricadeImages = Map[Int, CanvasImage]()

    def barricadeImage(e : Int) = barricadeImages.getOrElse(e, {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 210
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        val w = Board.dx / 2
        val s = Board.side
        val corners = $((0.0, -s), (w, -s / 2), (w, s / 2), (0.0, s), (-w, s / 2), (-w, -s / 2))
        val (ax, ay) = corners(e)
        val (bx, by) = corners((e + 1) % 6)
        g.lineCap = "round"
        g.strokeStyle = "#3a2a18"
        g.lineWidth = 18
        g.beginPath()
        g.moveTo(100 + ax * 0.9, 105 + ay * 0.9)
        g.lineTo(100 + bx * 0.9, 105 + by * 0.9)
        g.stroke()
        g.strokeStyle = "#c0392b"
        g.lineWidth = 5
        g.stroke()
        val i = new CanvasImage(canvas)
        barricadeImages += e -> i
        i
    })

    // built barbed wire (a coil of wire across the hex's lower half) and tank traps (three steel hedgehogs in its upper half)
    lazy val wireImage : CanvasImage = {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 210
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.lineCap = "round"
        $(("#14181f", 7.0), ("#b9bec6", 3.0)).foreach { case (c, w) =>
            g.strokeStyle = c
            g.lineWidth = w
            g.beginPath()
            0.to(56).foreach { i =>
                val t = i / 56.0
                val x = 30 + 140 * t + 9 * math.cos(t * 14 * math.Pi)
                val y = 150 + 13 * math.sin(t * 14 * math.Pi)
                if (i == 0) g.moveTo(x, y) else g.lineTo(x, y)
            }
            g.stroke()
        }
        new CanvasImage(canvas)
    }

    lazy val trapImage : CanvasImage = {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 210
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.lineCap = "round"
        $((60.0, 52.0), (100.0, 40.0), (140.0, 52.0)).foreach { case (x, y) =>
            $(("#14181f", 9.0), ("#6f747c", 5.0)).foreach { case (c, w) =>
                g.strokeStyle = c
                g.lineWidth = w
                g.beginPath()
                g.moveTo(x - 13, y - 13)
                g.lineTo(x + 13, y + 13)
                g.moveTo(x + 13, y - 13)
                g.lineTo(x - 13, y + 13)
                g.moveTo(x, y - 15)
                g.lineTo(x, y + 15)
                g.stroke()
            }
        }
        new CanvasImage(canvas)
    }

    // the side a Heavy Vehicle or set-up Weapon Team faces: an arrow, a shaft and a head, from the token's edge toward the hex side it
    // faces, in its faction's color (BadCrow Bryk on Discord, 2026-12-17: the small triangle on the token's edge read as pointing three
    // ways, and triangles already mark the flags, targets and firing arcs)
    var arrowImages = Map[(Int, String), CanvasImage]()

    def arrowImage(e : Int, color : String) = arrowImages.getOrElse((e, color), {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 200
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        val a = math.toRadians(Board.normals(e))
        val (ux, uy) = (math.cos(a), math.sin(a))
        def at(r : Double, side : Double) = (100 + r * ux - side * uy, 100 + r * uy + side * ux)
        val shaft = $(at(46, -5), at(62, -5), at(62, -15), at(80, 0), at(62, 15), at(62, 5), at(46, 5))
        g.beginPath()
        shaft.zipWithIndex.foreach { case ((x, y), i) => if (i == 0) g.moveTo(x, y) else g.lineTo(x, y) }
        g.closePath()
        g.lineJoin = "round"
        g.strokeStyle = "#14181f"
        g.lineWidth = 7
        g.stroke()
        g.strokeStyle = "#ffffff"
        g.lineWidth = 3
        g.stroke()
        g.fillStyle = color
        g.fill()
        val i = new CanvasImage(canvas)
        arrowImages += (e, color) -> i
        i
    })

    // a hex filled with a color (Smoke gray, a strike red, a Recon Sweep blue)
    var fillImages = Map[String, CanvasImage]()

    def fillImage(fill : String, stroke : String) = fillImages.getOrElse(fill + stroke, {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 210
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        val w = Board.dx / 2
        val sd = Board.side
        val corners = $((0.0, -sd), (w, -sd / 2), (w, sd / 2), (0.0, sd), (-w, sd / 2), (-w, -sd / 2))
        g.fillStyle = fill
        g.strokeStyle = stroke
        g.lineWidth = 5
        g.beginPath()
        corners.zipWithIndex.foreach { case ((x, y), i) => if (i == 0) g.moveTo(100 + x * 0.92, 105 + y * 0.92) else g.lineTo(100 + x * 0.92, 105 + y * 0.92) }
        g.closePath()
        g.fill()
        g.stroke()
        val i = new CanvasImage(canvas)
        fillImages += (fill + stroke) -> i
        i
    })

    // Opponent Moves: each enemy's moves since it began its last turn (Game.movesSince), in its color (ironhide on Discord,
    // 2026-12-01: to see them on the map, not only in the log); the hex it left outlined in dashes, the hexes it went through and
    // ended in tinted, and an arrow along the way, under the units, its head by the token that moved
    var viewer : |[Faction] = None

    def rgba(color : String, a : Double) = {
        val c = color.stripPrefix("#")
        val v = 0.until(3)./(i => Integer.parseInt(c.substring(i * 2, i * 2 + 2), 16))
        "rgba(" + v.mkString(", ") + ", " + a + ")"
    }

    var moveHexImages = Map[(String, Boolean), CanvasImage]()

    def moveHexImage(color : String, start : Boolean) = moveHexImages.getOrElse((color, start), {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 210
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        val w = Board.dx / 2
        val sd = Board.side
        val corners = $((0.0, -sd), (w, -sd / 2), (w, sd / 2), (0.0, sd), (-w, sd / 2), (-w, -sd / 2))
        g.beginPath()
        corners.zipWithIndex.foreach { case ((x, y), i) => if (i == 0) g.moveTo(100 + x * 0.88, 105 + y * 0.88) else g.lineTo(100 + x * 0.88, 105 + y * 0.88) }
        g.closePath()
        // a faint tint and a thin line, so the terrain and cover under the unit that moved stay visible (BadCrow Bryk on Discord,
        // 2026-12-17: "Hex highlighting of units is too strong, I cannot see if there is cover or not"; it was 0.22, 11 and 6)
        if (start.not) {
            g.fillStyle = rgba(color, 0.06)
            g.fill()
        }
        g.lineJoin = "round"
        if (start)
            g.asInstanceOf[scalajs.js.Dynamic].setLineDash(scalajs.js.Array(14, 10))
        g.strokeStyle = "#14181f"
        g.lineWidth = 7
        g.stroke()
        g.strokeStyle = color
        g.lineWidth = 4
        g.stroke()
        val i = new CanvasImage(canvas)
        moveHexImages += (color, start) -> i
        i
    })

    // an arrow from a hex's center toward another's (dx, dy away), with a head short of the other's token when last
    var moveArrowImages = Map[(Int, Int, String, Boolean), CanvasImage]()

    def moveArrowImage(dx : Int, dy : Int, color : String, last : Boolean) = moveArrowImages.getOrElse((dx, dy, color, last), {
        val r = math.max(dx.abs, dy.abs) + 30
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 2 * r
        canvas.height = 2 * r
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        val d = math.sqrt(dx * dx + dy * dy)
        val (ux, uy) = (dx / d, dy / d)
        val tip = last.?(d - 60).|(d)
        val base = last.?(tip - 34).|(tip)
        g.lineCap = "round"
        g.lineJoin = "round"
        $(("#14181f", 20.0), (color, 11.0)).foreach { case (c, lw) =>
            g.strokeStyle = c
            g.lineWidth = lw
            g.beginPath()
            g.moveTo(r, r)
            g.lineTo(r + ux * base, r + uy * base)
            g.stroke()
        }
        if (last) {
            g.beginPath()
            g.moveTo(r + ux * tip, r + uy * tip)
            g.lineTo(r + ux * base - uy * 24, r + uy * base + ux * 24)
            g.lineTo(r + ux * base + uy * 24, r + uy * base - ux * 24)
            g.closePath()
            g.fillStyle = color
            g.strokeStyle = "#14181f"
            g.lineWidth = 4
            g.fill()
            g.stroke()
        }
        val i = new CanvasImage(canvas)
        moveArrowImages += (dx, dy, color, last) -> i
        i
    })

    def drawOpponentMoves() {
        if (callbacks.settings.has(HideOpponentMoves) || game.phase == "Setup")
            return

        val seer = viewer.orElse(Option(game.current)).orElse(Option(game.first))

        seer.foreach { f =>
            val l = game.movesSince(f)
            // the hexes, the starts first, so a hex a unit left and another entered is tinted
            l.foreach { t =>
                val c = t.squad.faction.color
                moves.add(Sprite($(ImageRect(moveHexImage(c, true), Rectangle(-100, -105, 200, 210), 0.9)), $))(Board.x(t.hexes.head), Board.y(t.hexes.head))
            }
            l.foreach { t =>
                val c = t.squad.faction.color
                t.hexes.drop(1).foreach { h =>
                    moves.add(Sprite($(ImageRect(moveHexImage(c, false), Rectangle(-100, -105, 200, 210), 0.9)), $))(Board.x(h), Board.y(h))
                }
            }
            l.foreach { t =>
                val c = t.squad.faction.color
                t.hexes.zip(t.hexes.drop(1)).zipWithIndex.foreach { case ((a, b), i) =>
                    val dx = (Board.x(b) - Board.x(a)).round.toInt
                    val dy = (Board.y(b) - Board.y(a)).round.toInt
                    val r = math.max(dx.abs, dy.abs) + 30
                    moves.add(Sprite($(ImageRect(moveArrowImage(dx, dy, c, i == t.hexes.num - 2), Rectangle(-r, -r, 2 * r, 2 * r), 0.9)), $))(Board.x(a), Board.y(a))
                }
            }
        }
    }

    // Attack Lines (Garrett, 2026-12-17: red lines for units attacking each other, as Root and Northgard mark their battles): an
    // arrow from each unit to the unit or hex it fires at (Game.fires), from the edge of its token to short of the target's, with a
    // dot of the firing faction's color at its foot; solid red while the Damage Phase is assigned and rolled, then faint and dashed
    // until the next Damage Phase, as a recap for players who weren't there, with the Overwatch fired since (machine guns and
    // anti-air) in yellow. Every team's fire, as the Damage Phase is simultaneous; this page's view only
    var fireArrows = Map[(Int, String, Boolean, Boolean), dom.html.Canvas]()

    // a horizontal arrow of length d from its left end, drawn turned to its angle on the map (CanvasImageAngled); glowing, it is
    // drawn over a white outer glow, on a canvas taller by 2 * glowPad (and longer by glowPad at each end) to hold it
    val glowPad = 34

    def fireArrow(d : Int, color : String, live : Boolean, glow : Boolean = false) = fireArrows.getOrElse((d, color, live, glow), {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        val pad = glow.?(glowPad).|(0)
        canvas.width = d + 8 + 2 * pad
        canvas.height = 80 + 2 * pad
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.translate(pad, pad)
        val y = 40.0
        val head = live.?(50).|(40)
        val half = live.?(28).|(22)
        g.lineCap = "round"
        g.lineJoin = "round"
        if (glow) {
            // the white outer glow (Bryk of Bad Crow Games on Discord, 2026-12-18): a solid white outline under the whole arrow, blurred
            g.save()
            g.strokeStyle = "#ffffff"
            g.fillStyle = "#ffffff"
            g.shadowColor = "#ffffff"
            g.shadowBlur = 24
            g.lineWidth = live.?(50.0).|(42.0)
            g.beginPath()
            g.moveTo(10, y)
            g.lineTo(d - head + 4, y)
            g.stroke()
            g.lineWidth = 20
            g.beginPath()
            g.moveTo(d, y)
            g.lineTo(d - head, y - half)
            g.lineTo(d - head, y + half)
            g.closePath()
            g.fill()
            g.stroke()
            g.restore()
        }
        if (live.not)
            g.asInstanceOf[scalajs.js.Dynamic].setLineDash(scalajs.js.Array(22, 14))
        $(("#14181f", live.?(26.0).|(18.0)), (color, live.?(15.0).|(10.0))).foreach { case (c, lw) =>
            g.strokeStyle = c
            g.lineWidth = lw
            g.beginPath()
            g.moveTo(10, y)
            g.lineTo(d - head + 4, y)
            g.stroke()
        }
        g.asInstanceOf[scalajs.js.Dynamic].setLineDash(scalajs.js.Array())
        g.beginPath()
        g.moveTo(d, y)
        g.lineTo(d - head, y - half)
        g.lineTo(d - head, y + half)
        g.closePath()
        g.fillStyle = color
        g.strokeStyle = "#14181f"
        g.lineWidth = 4
        g.fill()
        g.stroke()
        fireArrows += (d, color, live, glow) -> canvas
        canvas
    })

    var fireDots = Map[(String, Boolean), CanvasImage]()

    def fireDot(color : String, glow : Boolean = false) = fireDots.getOrElse((color, glow), {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 64
        canvas.height = 64
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        if (glow) {
            g.save()
            g.beginPath()
            g.arc(32, 32, 29, 0, 2 * math.Pi)
            g.fillStyle = "#ffffff"
            g.shadowColor = "#ffffff"
            g.shadowBlur = 6
            g.fill()
            g.restore()
        }
        g.beginPath()
        g.arc(32, 32, 24, 0, 2 * math.Pi)
        g.fillStyle = color
        g.strokeStyle = "#14181f"
        g.lineWidth = 7
        g.fill()
        g.stroke()
        val i = new CanvasImage(canvas)
        fireDots += (color, glow) -> i
        i
    })

    // Hold to highlight the Attack Lines (Bryk of Bad Crow Games on Discord, 2026-12-18: they are under the labels and hard to
    // follow on a crowded map; "a button that makes them frontmost while you hold it and highlights them in a white outer glow"):
    // while the button in the game info box (beside Map info and Last roll info since the owner's ask, 2026-12-18; it was over the
    // map's bottom right corner), or the L key, is held, the arrows are drawn on the top layer at full
    // strength over a white glow. Display only, this page's view
    var fireGlow = false

    def setFireGlow(on : Boolean) {
        if (on != fireGlow) {
            fireGlow = on
            glowButton.style.background = on.?("#f0f0f0").|("#111111")
            drawMap()
        }
    }

    def glowOffered = callbacks.settings.has(HideAttackLines).not && game.phase != "Setup" && game.fires.any

    lazy val glowButton = holdButton("tactics-glow-button", "Hold to bring the attack lines to the front, glowing (or hold the L key)",
        "<svg viewBox='0 0 40 40' width='100%' height='100%' style='display:block'>" +
            "<path d='M7 31 L27 13' stroke='#ffffff' stroke-width='11' stroke-linecap='round' opacity='0.55'/>" +
            "<path d='M7 31 L25 15' stroke='#14181f' stroke-width='8' stroke-linecap='round'/>" +
            "<path d='M7 31 L25 15' stroke='#ff2a2a' stroke-width='4.5' stroke-linecap='round'/>" +
            "<path d='M34 6 L21 11 L29 19 Z' fill='#ff2a2a' stroke='#14181f' stroke-width='2' stroke-linejoin='round'/></svg>",
        setFireGlow)

    // a button in the game info box's row of buttons that does something while it is held (the Attack Lines' and the flags')
    def holdButton(className : String, title : String, svg : String, set : Boolean => Unit) = {
        val e = dom.document.createElement("div").asInstanceOf[dom.html.Element]
        e.className = className
        e.title = title
        e.innerHTML = svg
        val st = e.style
        st.setProperty("flex", "0 0 auto")
        st.width = "2.2em"
        st.setProperty("align-self", "stretch")
        st.minHeight = "1.6em"
        st.boxSizing = "border-box"
        st.padding = "0.1em"
        st.background = "#111111"
        st.border = "1px solid #999999"
        st.cursor = "pointer"
        st.setProperty("touch-action", "none")
        st.setProperty("user-select", "none")
        st.setProperty("-webkit-user-select", "none")
        st.setProperty("-webkit-touch-callout", "none")
        st.display = "none"

        // the map's own pan and zoom listen on the pane under it, so the presses stop here
        def stop(ev : dom.Event) { ev.stopPropagation() }
        e.addEventListener("pointerdown", (ev : dom.PointerEvent) => {
            ev.preventDefault()
            ev.stopPropagation()
            try { e.asInstanceOf[scalajs.js.Dynamic].setPointerCapture(ev.pointerId) } catch { case _ : Throwable => }
            set(true)
        })
        $("pointerup", "pointercancel", "lostpointercapture").foreach { k =>
            e.addEventListener(k, (ev : dom.Event) => { ev.stopPropagation(); set(false) })
        }
        $("pointermove", "click", "dblclick", "wheel", "touchstart", "touchmove", "touchend", "mousedown", "mouseup").foreach { k => e.addEventListener(k, stop _) }
        e.addEventListener("contextmenu", (ev : dom.Event) => { ev.preventDefault(); ev.stopPropagation() })
        e
    }

    // Hold to highlight the Control Points (Bryk of Bad Crow Games on Discord, 2026-12-18, answering the Attack Lines' button: "I'd
    // rather have control flags do this", maybe with a button of their own): while the flag button in the game info box, or the F key, is held, every Control Point's resources and the flag of the team
    // holding it are drawn on the top layer, over the units and the labels, over a white glow. The flags are drawn as before otherwise.
    // Display only, this page's view
    var flagGlow = false

    def setFlagGlow(on : Boolean) {
        if (on != flagGlow) {
            flagGlow = on
            flagButton.style.background = on.?("#f0f0f0").|("#111111")
            drawMap()
        }
    }

    def flagOffered = Board.points.any

    lazy val flagButton = holdButton("tactics-flag-button", "Hold to bring the Control Points and their flags to the front, glowing (or hold the F key)",
        "<svg viewBox='0 0 40 40' width='100%' height='100%' style='display:block'>" +
            "<path d='M11 35 L11 6 L32 11 L11 21' stroke='#ffffff' stroke-width='8' stroke-linejoin='round' stroke-linecap='round' fill='#ffffff' opacity='0.55'/>" +
            "<path d='M11 35 L11 6' stroke='#14181f' stroke-width='5' stroke-linecap='round'/>" +
            "<path d='M11 35 L11 6' stroke='#e0e0e0' stroke-width='2.5' stroke-linecap='round'/>" +
            "<path d='M12 6.5 L31 11 L12 20 Z' fill='#e8c040' stroke='#14181f' stroke-width='2' stroke-linejoin='round'/></svg>",
        setFlagGlow)

    // an icon drawn over a white outer glow, its picture's size plus 2 * flagPad each way
    val flagPad = 16
    var glowIcons = Map[(String, Int), CanvasImage]()

    def glowIcon(name : String, size : Int) = glowIcons.getOrElse((name, size), {
        val i = img(name)
        val k = size * 1.0 / max(i.width, i.height)
        val w = (i.width * k).round.toInt
        val h = (i.height * k).round.toInt
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = w + 2 * flagPad
        canvas.height = h + 2 * flagPad
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.save()
        g.shadowColor = "#ffffff"
        g.shadowBlur = 12
        // the shadow of the picture drawn a few times over, so the glow is solid next to its edge and fades out
        (1 to 4).foreach { _ => g.drawImage(i, flagPad, flagPad, w, h) }
        g.restore()
        g.drawImage(i, flagPad, flagPad, w, h)
        val c = new CanvasImage(canvas)
        if (i.complete && i.width > 0)
            glowIcons += (name, size) -> c
        c
    })

    def glowRect(name : String, size : Int) = {
        val c = glowIcon(name, size)
        val w = c.width - 2 * flagPad
        val h = c.height - 2 * flagPad
        ImageRect(c, Rectangle(-w / 2.0 - flagPad, -h / 2.0 - flagPad, w + 2 * flagPad, h + 2 * flagPad), 1.0)
    }

    // the two hold buttons go after Map info and Last roll info in the game info box's row (owner, 2026-12-18: they sat over the
    // map's bottom right corner); the box is rebuilt by gameStatus, so they are put back in its row each time
    var holdRow : |[dom.Node] = None

    def placeGlowButton() {
        holdRow.foreach { row =>
            if (flagButton.parentNode != row)
                row.appendChild(flagButton)
            if (glowButton.parentNode != row)
                row.appendChild(glowButton)
        }
        glowButton.style.display = glowOffered.?("block").|("none")
        if (glowOffered.not && fireGlow)
            fireGlow = false
        flagButton.style.display = flagOffered.?("block").|("none")
        if (flagOffered.not && flagGlow)
            flagGlow = false
    }

    // the L key (and F for the flags), held anywhere on the page but in a text field (the Notes)
    dom.document.addEventListener("keydown", (e : dom.KeyboardEvent) => {
        val typing = e.target @@ {
            case t : dom.html.Element => t.tagName == "INPUT" || t.tagName == "TEXTAREA" || t.isContentEditable
            case _ => false
        }
        if (typing.not && e.ctrlKey.not && e.metaKey.not && e.altKey.not && (e.key == "l" || e.key == "L") && glowOffered)
            setFireGlow(true)
        if (typing.not && e.ctrlKey.not && e.metaKey.not && e.altKey.not && (e.key == "f" || e.key == "F") && flagOffered)
            setFlagGlow(true)
    })
    dom.document.addEventListener("keyup", (e : dom.KeyboardEvent) => {
        if (e.key == "l" || e.key == "L")
            setFireGlow(false)
        if (e.key == "f" || e.key == "F")
            setFlagGlow(false)
    })
    dom.window.addEventListener("blur", (e : dom.Event) => { setFireGlow(false); setFlagGlow(false) })

    def drawAttackLines() {
        if (callbacks.settings.has(HideAttackLines) || game.phase == "Setup")
            return

        val live = game.firesResolved.not
        // held (fireGlow), the arrows go on the top layer, over the labels and units, at full strength and glowing white
        val glow = fireGlow
        val layer = glow.?(fireGlowLayer).|(fireLines)
        // the recap first, so the live arrows are on top
        val l = game.fires.%(f => f.watch || live.not) ++ game.fires.%(f => f.watch.not && live)
        l.foreach { f =>
            val solid = live && f.watch.not
            val color = f.watch.?("#ffd21f").|("#ff2a2a")
            val (x0, y0) = (Board.x(f.from), Board.y(f.from))
            val (x1, y1) = (Board.x(f.to), Board.y(f.to))
            val dist = math.sqrt((x1 - x0) * (x1 - x0) + (y1 - y0) * (y1 - y0))
            // from the edge of the firing unit's token to short of the target's
            val start = 56.0
            val end = 54.0
            val d = (dist - start - end).round.toInt
            if (d > 24) {
                val a = math.atan2(y1 - y0, x1 - x0)
                // two units firing at each other: each arrow a little to its own right, so both show
                val side = game.fires.exists(o => o.from == f.to && o.to == f.from).?(17.0).|(0.0)
                val (ux, uy) = ((x1 - x0) / dist, (y1 - y0) / dist)
                val (ox, oy) = (-uy * side, ux * side)
                val mid = start + d / 2.0
                val pad = glow.?(glowPad).|(0)
                val arrow = ImageRect(new CanvasImageAngled(fireArrow(d, color, solid, glow), a), Rectangle(-(d + 8) / 2.0 - pad, -40 - pad, d + 8 + 2 * pad, 80 + 2 * pad), glow.?(1.0).|(solid.?(0.3).|(0.18)))
                layer.add(Sprite($(arrow), $))(x0 + ux * mid + ox, y0 + uy * mid + oy)
                layer.add(Sprite($(ImageRect(fireDot(f.attacker.faction.color, glow), Rectangle(-32, -32, 64, 64), glow.?(1.0).|(solid.?(0.4).|(0.25)))), $))(x0 + ux * (start + 12) + ox, y0 + uy * (start + 12) + oy)
            }
        }
    }

    // Attack Ranges (the Building Boards' range symbol at the top of the units table's first column, on every player panel, which
    // shows and hides them, after Northgard's Creature Moves; Garrett, 2026-12-10; it was a button under the action pane, then over the map's corner):
    // each hex a unit can fire into, tinted in its faction's color. Reworked on 2026-12-17 (Garrett: "make sure it's consistent across
    // every single unit"): a strong tint with a solid line round it where every one of its attack dice reaches, a pale tint with a
    // dashed line where only some do (a turret's dice outside a fixed gun's arc, the dice beyond the close-range ones' hex, the
    // indirect dice over a Building or Smoke when it also has direct ones); a unit firing only indirect dice is strong over Buildings
    // too, as nothing is lost there. Each hex of it that no unit of its team sees (seesHexBy), or with a Camouflaged enemy the unit
    // can't see (seenBy: no unit of its team next to it or Spotting Camo there; Garrett asked the same day), has the boards' sight
    // symbol crossed out, as it must be spotted to be fired at (5.1). A unit that can't fire now (pinned, rested, packed up, retreating, ...) gets
    // only the dashed outline of where it would reach, no tint; a packed-up unit's is all round it, where it could set up to fire.
    // Its minimum range, its Firing Arc (set up, or a fixed gun) and the range of its Commanders and upgrades count. The Overwatch
    // hatching is no longer drawn here (it meant two things). Only the unit picked (Garrett's choice): the one whose menu is open,
    // else the last one tapped on the map, any team's. This page's view only, so no game records change
    var showRanges = false
    var tappedUnit : |[Squad] = None

    def rangeUnit : |[Squad] = menuUnit.orElse(tappedUnit.%(game.pos.contains))

    lazy val rangesLayer = new OrderedLayer

    // Overwatch (Garrett, 2026-12-11: "an overwatch button in the second row on the table, unlike attack ranges, have it turn on
    // everyone's overwatch at once"): an eye under the Attack Ranges crosshair on every panel's units table shows and hides, for
    // every set-up machine gun on the map, any team's, the hexes its Overwatch covers (game.covers: range, Firing Arc and line of
    // sight, its own hex too; Smoke blocks it in games with OverwatchSmokeBlocks), hatched in its faction's color with a solid line round the area.
    // Full Game Rules only; this page's view only, so no game records change.
    // With Planes it also shows anti-air Overwatch (Garrett, 2026-12-11: "display it differently ... put the anti-air icon in each
    // tile that it applies to"): each hex an anti-air unit's Overwatch reaches (game.aaCovers; not pinned, as `overwatch` asks)
    // gets the boards' anti-air symbol, framed in the unit's faction color, one per faction, along the hex's top
    var showWatch = false

    def watchOffered = game.full && rangesOffered

    def watchers = game.setUp.$.%(m => m.utype.machineGun && game.pos.contains(m) && game.isPassenger(m).not && game.retreating.contains(m).not)

    def aaWatchers = game.planes.??(game.pos.keys.$.%(m => m.utype.antiAir && game.isPassenger(m).not && game.retreating.contains(m).not && game.pinned.contains(m).not))

    var aaBadges = Map[String, CanvasImage]()

    def aaBadge(color : String) = aaBadges.getOrElse(color, {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 60
        canvas.height = 60
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.fillStyle = "rgba(0, 0, 0, 0.45)"
        g.fillRect(0, 2, 60, 58)
        g.fillStyle = color
        g.fillRect(1, 0, 57, 57)
        val i = new CanvasImage(canvas)
        aaBadges += color -> i
        i
    })

    var watchFillImages = Map[(String, Boolean), CanvasImage]()

    // the Overwatch hatching (tinted = false: the hatching alone)
    def watchFillImage(color : String, tinted : Boolean = true) = watchFillImages.getOrElse((color, tinted), {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 210
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.beginPath()
        hexCorners(1.0).zipWithIndex.foreach { case ((x, y), i) => if (i == 0) g.moveTo(x, y) else g.lineTo(x, y) }
        g.closePath()
        if (tinted) {
            g.fillStyle = rgba(color, 0.12)
            g.fill()
        }
        g.save()
        g.clip()
        g.strokeStyle = rgba(color, 0.55)
        g.lineWidth = 9
        (-210).to(410, 30).foreach { x =>
            g.beginPath()
            g.moveTo(x, 210)
            g.lineTo(x + 210, 0)
            g.stroke()
        }
        g.restore()
        val i = new CanvasImage(canvas)
        watchFillImages += (color, tinted) -> i
        i
    })

    def drawWatch() {
        if (showWatch.not || watchOffered.not)
            return

        val ms = watchers
        game.setup.%(f => ms.exists(_.faction == f)).zipWithIndex.foreach { case (f, i) =>
            val covered : Set[Hex] = ms.%(_.faction == f)./~(m => Board.hexes.%(h => game.covers(m, h))).toSet
            val inset = i % 3
            covered.foreach { h =>
                val l = $(ImageRect(watchFillImage(f.color), Rectangle(-100, -105, 200, 210), 1.0)) ++
                    0.until(6).$./~{ e =>
                        if (Board.toward(h, e).forall(covered.contains(_).not)) $(ImageRect(rangeEdgeImage(f.color, e, false, inset), Rectangle(-100, -105, 200, 210), 1.0))
                        else $
                    }
                rangesLayer.add(Sprite(l, $))(Board.x(h), Board.y(h))
            }
        }

        val as = aaWatchers
        val byHex = game.setup.%(f => as.exists(_.faction == f))./~(f => as.%(_.faction == f)./~(m => Board.hexes.%(h => game.aaCovers(m, h))).distinct./(h => h -> f)).groupBy(_._1)
        byHex.foreach { case (h, l) =>
            val fs = l.map(_._2)
            val w = 50
            val x0 = -(fs.num * w + (fs.num - 1) * 4) / 2
            // the frame, then the symbol drawn over it (the image may not be decoded yet when a frame is first made)
            val rs = fs.zipWithIndex./~{ case (f, i) => $(ImageRect(aaBadge(f.color), Rectangle(x0 + i * (w + 4), -92, w, w), 1.0),
                ImageRect(new RawImage(img("icon:antiair")), Rectangle(x0 + i * (w + 4) + w * 0.08, -92 + w * 0.07, w * 0.82, w * 0.82), 1.0)) }
            rangesLayer.add(Sprite(rs, $))(Board.x(h), Board.y(h))
        }
    }

    def rangesOffered = game.pos.any && currentGame.isOver.not && game.phase != "Setup"

    // the attack dice of a unit that reach a hex from where it is: range and minimum range, Smoke beyond the next hex, a set-up unit's
    // or a fixed gun's Firing Arc, the close-range dice only next to it, the line (a Building or Smoke stopping all but indirect dice)
    def diceAt(u : Squad, h : Hex) : $[Attack] = {
        val from = game.where(u)
        val d = Board.distance(from, h)
        if (d < math.max(1, game.minRangeOf(u)) || d > game.rangeOf(u))
            return $
        if ((game.smoke.contains(from) || game.smoke.contains(h)) && d > 1)
            return $
        val arc = game.inArc(u, h)
        if (game.setsUp(u) && arc.not)
            return $
        val clear = if (game.full) game.lineClear(from, h) else game.buildingsClear(from, h)
        val close = game.closeAttacks(u)
        val all = (d > 1 && close.any).?(game.attacksOf(u).diff(close)).|(game.attacksOf(u))
        all.%(a => game.fixedGun(u, a).not || arc).%(a => clear || (a.indirect && game.indirectPast(from, h)))
    }

    // the hexes a unit reaches: true where every one of its dice does, false where only some do
    def reach(u : Squad) : Map[Hex, Boolean] = {
        val all = game.attacksOf(u)
        if (all.none || (game.isPassenger(u) && game.weaponTeam(u)))
            return Map()
        Board.hexes./~{ h =>
            val n = diceAt(u, h).num
            (n > 0).$(h -> (n == all.num))
        }.toMap
    }

    // the sight symbol crossed out, for a hex of the reach no unit of the team sees
    var unseenImage : |[CanvasImage] = None

    def unseenMark : CanvasImage = unseenImage.getOrElse {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 60
        canvas.height = 60
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.lineCap = "round"
        $(("#f3eee2", 11.0), ("#7a1c14", 6.0)).foreach { case (c, w) =>
            g.strokeStyle = c
            g.lineWidth = w
            g.beginPath()
            g.moveTo(10, 50)
            g.lineTo(50, 10)
            g.stroke()
        }
        val i = new CanvasImage(canvas)
        unseenImage = |(i)
        i
    }

    def hexCorners(k : Double) = {
        val w = Board.dx / 2
        val sd = Board.side
        $((0.0, -sd), (w, -sd / 2), (w, sd / 2), (0.0, sd), (-w, sd / 2), (-w, -sd / 2))./ { case (x, y) => (100 + x * k, 105 + y * k) }
    }

    var rangeFillImages = Map[(String, Boolean), CanvasImage]()

    def rangeFillImage(color : String, direct : Boolean) = rangeFillImages.getOrElse((color, direct), {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 210
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        g.beginPath()
        hexCorners(1.0).zipWithIndex.foreach { case ((x, y), i) => if (i == 0) g.moveTo(x, y) else g.lineTo(x, y) }
        g.closePath()
        g.fillStyle = rgba(color, direct.?(0.35).|(0.14))
        g.fill()
        val i = new CanvasImage(canvas)
        rangeFillImages += (color, direct) -> i
        i
    })

    // one side of a hex (0 north-east, clockwise, as Board.directions), a little inside it, so two factions' lines sit side by side
    var rangeEdgeImages = Map[(String, Int, Boolean, Int), CanvasImage]()

    def rangeEdgeImage(color : String, e : Int, dashed : Boolean, inset : Int) = rangeEdgeImages.getOrElse((color, e, dashed, inset), {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 210
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        val c = hexCorners(0.94 - inset * 0.08)
        val (ax, ay) = c(e)
        val (bx, by) = c((e + 1) % 6)
        g.lineCap = "round"
        if (dashed)
            g.asInstanceOf[scalajs.js.Dynamic].setLineDash(scalajs.js.Array(14, 12))
        $(("#f3eee2", 15.0), (color, 8.0)).foreach { case (s, lw) =>
            g.strokeStyle = s
            g.lineWidth = lw
            g.beginPath()
            g.moveTo(ax, ay)
            g.lineTo(bx, by)
            g.stroke()
        }
        val i = new CanvasImage(canvas)
        rangeEdgeImages += (color, e, dashed, inset) -> i
        i
    })

    // the unit whose menu is open (its moves all name it right after the faction), as in info
    def menuUnit : |[Squad] = lastActions./(_.unwrap).%(_.is[UnitMenuAction].not).collect { case a : Product if a.productArity > 1 => a.productElement(1) }.collect { case u : Squad => u }.distinct.single.%(game.pos.contains)

    def drawRanges() {
        rangesLayer.clear()

        drawWatch()

        if (showRanges.not || game.isOver || game.phase == "Setup")
            return

        val shown = rangeUnit.$

        game.setup.%(f => shown.exists(_.faction == f)).zipWithIndex.foreach { case (f, i) =>
            val us = shown.%(_.faction == f)
            val ready = us.exists(game.canFire)
            val rs = us./(reach)
            val strong : Set[Hex] = rs.flatMap(m => m.toList.collect { case (h, true) => h }).toSet
            val any : Set[Hex] = rs.flatMap(m => m.keys.toList).toSet
            // or where a Camouflaged enemy stands that it can't see: it needs a unit next to it, or one that Spots Camo (5.1)
            val camo : Set[Hex] = game.pos.keys.$.%(v => game.camouflaged(v) && game.isPassenger(v).not && us.exists(u => game.foe(v.faction, u.faction)) && us.forall(u => game.seenBy(u, v).not))./(game.where).toSet
            val unseen : Set[Hex] = any.%(h => camo.contains(h) || us.forall(u => game.seesHexBy(u, h).not)).toSet
            val inset = i % 3
            any.foreach { h =>
                val d = strong.contains(h) && ready
                val fill = ready.$(ImageRect(rangeFillImage(f.color, d), Rectangle(-100, -105, 200, 210), 1.0))
                val edges = 0.until(6).$./~{ e =>
                    val n = Board.toward(h, e)
                    // a solid line where the strong area ends, a dashed one where the pale area does (all dashed when it can't fire now)
                    if (d && n.forall(strong.contains(_).not)) $(ImageRect(rangeEdgeImage(f.color, e, n.exists(any.contains), inset), Rectangle(-100, -105, 200, 210), 1.0))
                    else if (d.not && n.forall(any.contains(_).not)) $(ImageRect(rangeEdgeImage(f.color, e, true, inset), Rectangle(-100, -105, 200, 210), 1.0))
                    else $
                }
                val eye = (ready && unseen.contains(h)).$(ImageRect(new RawImage(img("icon:sight")), Rectangle(-22, 46, 44, 44), 0.9), ImageRect(unseenMark, Rectangle(-22, 46, 44, 44), 1.0))
                rangesLayer.add(Sprite(fill ++ edges ++ eye, $))(Board.x(h), Board.y(h))
            }
        }
    }

    // a destroyed Building: the hex darkened
    lazy val ruinImage = {
        val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        canvas.width = 200
        canvas.height = 210
        val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        val w = Board.dx / 2
        val sd = Board.side
        val corners = $((0.0, -sd), (w, -sd / 2), (w, sd / 2), (0.0, sd), (-w, sd / 2), (-w, -sd / 2))
        g.fillStyle = "rgba(40, 30, 30, 0.45)"
        g.strokeStyle = "#8a5fb0"
        g.lineWidth = 6
        g.beginPath()
        corners.zipWithIndex.foreach { case ((x, y), i) => if (i == 0) g.moveTo(100 + x * 0.96, 105 + y * 0.96) else g.lineTo(100 + x * 0.96, 105 + y * 0.96) }
        g.closePath()
        g.fill()
        g.stroke()
        new CanvasImage(canvas)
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
                val code = t.asInstanceOf[scalajs.js.Dynamic].closest("[class*=hrf-hanging] .tactics-hex").asInstanceOf[dom.Element]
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

    def squadActions(u : Squad) = lastActions.%(_.unwrap @@ {
        case a : SquadKey => a.squad == u
        case _ => false
    })

    def processRightClick(target : $[Any], xy : XY) {
    }

    // the hex under the mouse always shows its code (D3): the map is drawn again when it changes, as the label was drawn only when
    // something else redrew the map, so it came and went (Rudy on Bad Crow Games' Discord, 2026-12-18, in the Maneuver Phase)
    def processHighlight(target : $[Any], xy : XY) {
        val hovered = target.of[Hex].single
        if (hovered != highlightHex) {
            highlightHex = hovered
            drawMap()
        }
        val any = target.exists {
            case (_ : Hex, u : Squad) => squadActions(u).any
            case h : Hex => hexActions(h).any
            case _ => false
        }
        mapSmall.attach.parent.style.cursor = any.?("pointer").|("default")
    }

    def processTargetClick(target : $[Any], xy : XY) {
        val squads = target.collect { case (_ : Hex, u : Squad) => u }

        if (showRanges && squads.any) {
            tappedUnit = squads.starting
            gameStatus()
            drawMap()
        }

        squads.foreach { u =>
            val l = squadActions(u)
            if (l.any)
                return choose(l, |(u))
        }

        target.of[Hex].foreach { h =>
            val l = hexActions(h)
            if (l.any)
                return choose(l)
        }

        // a unit with nothing to do: what it is (with Attack Ranges on, the tap only picks it, so its range isn't hidden)
        squads.starting.%(_ => showRanges.not).foreach { u =>
            onClick(u)
        }
    }

    // what a tap on the map can't do without a second tap: spend resources on a unit (Bryk on Bad Crow's Discord, 2026-12-16: in the
    // Supply Phase's upgrades a tap on his Kübelwagen, to look at it, bought its XP upgrade at once, as it was the only choice there)
    def spends(a : UserAction) = a.unwrap match {
        case _ : UpgradeAction | _ : CommandBuyAction | _ : BraceAction | _ : OberBraceAction | _ : SmokeAction => true
        case _ => false
    }

    def choose(l : $[UserAction], unit : |[Squad] = None) {
        if (l.num == 1 && spends(l.only).not)
            onClick(l.only)
        else
            showOverlay(overlayScrollX(l./(a => (a.question(game) ~ " " ~ a.option(game)).div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth).pointer.onClick.param(a)).merge ~
                unit.%(_ => l.exists(spends))./(u => ("About " + u.utype.name).txt.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth).pointer.onClick.param(u)).|(Empty) ~
                "Cancel".txt.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth).pointer.onClick.param(Nil)), onClick)
    }

    // a Control Point flag in the shape this player picked under Interface (FlagSetting in meta.scala)
    def flagOf(f : Faction) = callbacks.settings.of[FlagSetting].single.|(RectangleFlags).of(f)

    def scaled(name : String, size : Double, alpha : Double = 1.0) : ImageRect = {
        val i = img(name)
        val k = size / max(i.width, i.height)
        val w = i.width * k
        val h = i.height * k
        ImageRect(new RawImage(i), Rectangle(-w / 2, -h / 2, w, h), alpha)
    }

    def makeScene() : |[Scene] = {
        if (img(game.map.image).complete.not)
            return None

        units.clear()
        structures.clear()
        highlighted.clear()
        moves.clear()
        fireLines.clear()
        labels.clear()
        fireGlowLayer.clear()
        flagGlowLayer.clear()
        placeGlowButton()

        val hexes = lastActions./~(_.unwrap @@ {
            case a : HexKey => $(a.hex)
            case _ => $()
        }).distinct

        val many = hexes.num > 8
        hexes.foreach { h =>
            val strong = highlightHex.has(h) || listedHexes.has(h)
            val select = ImageRect(new RawImage(img("hex-select-line")), Rectangle(-90, -98, 180, 196), (strong || many.not).?(1.0).|(0.75))
            highlighted.add(Sprite(strong.?($(select, select)).|($(select)), $))(Board.x(h), Board.y(h))
        }

        // the targets on offer, and the damage already assigned (an HE Splash hits the hexes around its own too)
        val splashed = game.splashes./~(s => game.area(s.hex)) ++ game.shots./(_.hex)
        splashed.distinct.foreach { h =>
            highlighted.add(Sprite($(ImageRect(new RawImage(img("hex-target-line")), Rectangle(-90, -98, 180, 196), 0.55)), $))(Board.x(h), Board.y(h))
        }

        val targeted = (lastActions.collect { case a : TargetAction => a.target } ++ game.assignments./(_.target)).distinct
        targeted.foreach { u =>
            game.pos.get(u).foreach { h =>
                highlighted.add(Sprite($(ImageRect(new RawImage(img("hex-target-line")), Rectangle(-90, -98, 180, 196), 0.85)), $))(Board.x(h), Board.y(h))
            }
        }

        // picking a unit's targets: its hex and the hexes of the targets on offer outlined in white, as a move's hexes are, the target
        // hovered (or its choice listed) and the firing unit doubled (ironhide on Discord, 2026-12-16: on a phone he tapped the map to
        // find which hex the choice's code was)
        val firing = lastActions./~(_.unwrap @@ {
            case a : TargetAction => $(a.unit)
            case a : StrafeAction => $(a.unit)
            case a : NoStrafeAction => $(a.unit)
            case a : HoldFireAction => $(a.squad)
            case a : ShotAction => $(a.unit)
            case a : SplashAction => $(a.unit)
            case a : CoverSmokeAction => $(a.squad)
            case _ => $()
        }).distinct./~(game.pos.get)
        val aimed = lastActions./~(_.unwrap @@ {
            case a : TargetAction => $(a.target)
            case a : StrafeAction => $(a.target)
            case _ => $()
        }).distinct./~(game.pos.get).diff(firing)
        aimed.distinct.foreach { h =>
            val strong = highlightHex.has(h) || listedHexes.has(h)
            val select = ImageRect(new RawImage(img("hex-select-line")), Rectangle(-90, -98, 180, 196), 1.0)
            highlighted.add(Sprite(strong.?($(select, select)).|($(select)), $))(Board.x(h), Board.y(h))
        }
        firing.distinct.foreach { h =>
            val select = ImageRect(new RawImage(img("hex-select-line")), Rectangle(-90, -98, 180, 196), 1.0)
            highlighted.add(Sprite($(select, select), $))(Board.x(h), Board.y(h))
        }

        drawOpponentMoves()

        drawAttackLines()

        drawRanges()

        // the Control Points: their resources, and the flag of the team holding them
        Board.points.foreach { case (h, l) =>
            l.zipWithIndex.foreach { case (r, i) =>
                structures.add(Sprite($(scaled("res:" + r.id, 50)), $))(Board.x(h) - 36 + (l.num == 1).?(36).|(i * 36 * 2 / (l.num - 1)) - (l.num == 1).?(0).|(0), Board.y(h) - 70)
            }
            game.control.get(h).foreach { f =>
                // the insignia flag drawn larger, so the emblem reads
                val big = callbacks.settings.has(InsigniaFlags)
                structures.add(Sprite($(scaled("status:" + flagOf(f), big.?(124).|(92))), $))(Board.x(h) + 70 + big.?(6).|(0), Board.y(h) - 30 - big.?(10).|(0))
            }
        }

        // held (flagGlow), the Control Points again on the top layer, glowing, the same size and place
        if (flagGlow)
            Board.points.foreach { case (h, l) =>
                l.zipWithIndex.foreach { case (r, i) =>
                    flagGlowLayer.add(Sprite($(glowRect("res:" + r.id, 50)), $))(Board.x(h) - 36 + (l.num == 1).?(36).|(i * 36 * 2 / (l.num - 1)), Board.y(h) - 70)
                }
                game.control.get(h).foreach { f =>
                    val big = callbacks.settings.has(InsigniaFlags)
                    flagGlowLayer.add(Sprite($(glowRect("status:" + flagOf(f), big.?(124).|(92))), $))(Board.x(h) + 70 + big.?(6).|(0), Board.y(h) - 30 - big.?(10).|(0))
                }
            }

        // destroyed Buildings, and the damage of damaged ones
        game.ruined.foreach { h =>
            structures.add(Sprite($(ImageRect(ruinImage, Rectangle(-100, -105, 200, 210), 1.0)), $))(Board.x(h), Board.y(h))
        }

        game.buildingDamage.foreach { case (h, n) =>
            if (game.ruined.contains(h).not) {
                // a Pip Die showing the health left, as the rulebook tracks it (5.6.1; Garrett, 2026-12-11: the game's own marker, not the
                // label "Building 1/2", which was cut to "lding"; a Bunker has 4, a Building 2; `tools/pip-dice.py`), at the hex's top left, clear of the unit, the
                // Control Point's icons and flag
                val most = Board.bunkers.has(h).?(4).|(2)
                structures.add(Sprite($(ImageRect(new RawImage(img("icon:pip-" + math.max(1, most - n))), Rectangle(-21, -21, 42, 42), 1.0)), $))(Board.x(h) - 68, Board.y(h) - 46)
            }
        }

        // Commanders: Smoke, the strikes to come, the hexes a Recon Sweep shows
        game.smoke.foreach { h =>
            structures.add(Sprite($(ImageRect(fillImage("rgba(220, 220, 220, 0.55)", "#f0f0f0"), Rectangle(-100, -105, 200, 210), 1.0)), $))(Board.x(h), Board.y(h))
        }
        game.strikes./~(_.hexes).distinct.foreach { h =>
            structures.add(Sprite($(ImageRect(fillImage("rgba(220, 40, 30, 0.25)", "#ff5030"), Rectangle(-100, -105, 200, 210), 1.0)), $))(Board.x(h), Board.y(h))
        }
        game.eyes.values.toList.flatMap(_.toList).distinct.foreach { h =>
            structures.add(Sprite($(ImageRect(fillImage("rgba(60, 120, 230, 0.18)", "#5a8cff"), Rectangle(-100, -105, 200, 210), 1.0)), $))(Board.x(h), Board.y(h))
        }

        game.wire.foreach { h =>
            structures.add(Sprite($(ImageRect(wireImage, Rectangle(-100, -105, 200, 210), 1.0)), $))(Board.x(h), Board.y(h))
        }
        // the map's own tank traps are printed on it
        game.traps.foreach { h =>
            structures.add(Sprite($(ImageRect(trapImage, Rectangle(-100, -105, 200, 210), 1.0)), $))(Board.x(h), Board.y(h))
        }

        game.sandbags.foreach { case (h, l) =>
            l.foreach { e =>
                structures.add(Sprite($(ImageRect(bagImage(e), Rectangle(-100, -105, 200, 210), 1.0)), $))(Board.x(h), Board.y(h))
            }
        }

        // the mines (3rd printing Commanders): the die left, in a corner of its hex
        game.mines.foreach { case (h, (_, d)) =>
            structures.add(Sprite($(ImageRect(new RawImage(img("icon:" + d.id)), Rectangle(-24, -24, 48, 48), 1.0)), $))(Board.x(h) - 60, Board.y(h) + 55)
        }

        game.barricades.foreach { case (h, e) =>
            structures.add(Sprite($(ImageRect(barricadeImage(e), Rectangle(-100, -105, 200, 210), 1.0)), $))(Board.x(h), Board.y(h))
        }

        // the units: a token, its health, and its status (set up, packed up, pinned); a passenger small on its vehicle
        game.pos.foreach { case (u, h) =>
            val passenger = game.isPassenger(u)
            // an assaulting unit is drawn smaller at the edge of the hex it assaults
            val assaulting = game.assaulting(u)
            // one assaulting a Battlefield Defense, at the edge it came across
            val from = game.defAssaults.get(u)
            val size = passenger.?(66).|(assaulting.?(84).|(116))
            val x = Board.x(h) + passenger.?(46.0).|(from./(o => (Board.x(o) - Board.x(h)) * 0.42).|(assaulting.?(-46.0).|(0.0)))
            val y = Board.y(h) + passenger.?(-36.0).|(from./(o => (Board.y(o) - Board.y(h)) * 0.42 + 6).|(assaulting.?(40.0).|(6.0)))
            val token = scaled("token:" + u.utype.id + "-" + u.faction.id, size)
            val box = Rectangle(token.rect.x, token.rect.y, token.rect.width, token.rect.height)
            val cpLeft = (game.phase == "Maneuver" && passenger.not).?(math.max(0, game.cap(u) - game.cp.getOrElse(u, 0)))
            val speed = (game.phase == "Maneuver" && passenger.not && game.speedOf(u) > 0).?(game.speedLeft(u))
            val orange = game.blitzing.??(game.blitz.getOrElse(u, 0))
            val cw = statWidth(cpLeft, speed, orange).toDouble
            // the old 128 px label at 0.56 of the token, a little smaller
            val scale = size * 0.0042
            val hp = ImageRect(statImage(game.health(u), game.maxHealth(u), cpLeft, speed, heartColor(u.utype.kind), u.faction.color, orange), Rectangle(-cw * scale / 2, size * 0.22, cw * scale, 72 * scale), 0.95)
            val ups = mapUpgrades(u)
            val uw = upgradeWidth(ups./~(upgradeIcons)).toDouble
            val upr = ups.any.$(ImageRect(upgradeImage(ups, u.faction.color), Rectangle(-uw * scale / 2, size * 0.22 + 66 * scale, uw * scale, 52 * scale), 0.95))
            val st = $[ImageRect]() ++
                game.pinned.contains(u).$(ImageRect(new RawImage(img("icon:pinned")), Rectangle(-size / 2, -size / 2, size * 0.32, size * 0.32), 1.0)) ++
                (game.setsUp(u) && passenger.not).$(ImageRect(new RawImage(img(game.setUp.contains(u).?("status:setup").|("icon:nofire"))), Rectangle(size * 0.18, -size / 2, size * 0.32, size * 0.32), 1.0)) ++
                game.noFire.contains(u).$(ImageRect(new RawImage(img("icon:nofire")), Rectangle(size * 0.18, -size / 2, size * 0.32, size * 0.32), 1.0)) ++
                // Slow left of the health row, as at the token's corner it covered the health
                game.slowed.get(u).has(game.round).$(ImageRect(new RawImage(img("icon:slow")), Rectangle(-cw * scale / 2 - size * 0.32, size * 0.22, size * 0.3, size * 0.3), 1.0)) ++
                game.retreating.contains(u).$(ImageRect(new RawImage(img("status:retreat")), Rectangle(size * 0.18, size * 0.18, size * 0.32, size * 0.32), 1.0)) ++
                // a vehicle carrying a passenger: the Transport icon of the Building Boards
                game.passenger(u).any.$(ImageRect(new RawImage(img("status:transport")), Rectangle(-size / 2 - size * 0.06, -size * 0.17, size * 0.34, size * 0.34), 1.0)) ++
                game.facing.get(u).toList.map(e => ImageRect(arrowImage(e, u.faction.color), Rectangle(-size, -size, size * 2, size * 2), 1.0)) ++
                // a second seat's units ("Wehrmacht II") are marked II above the token, as their art is their first's
                u.faction.second.$(ImageRect(textImage("II", inkOn(u.faction.color), u.faction.color), Rectangle(-size * 0.2, -size * 0.66, size * 0.4, size * 0.225), 0.95))
            units.add(Sprite($(token, hp) ++ upr ++ st, $(box), $((h, u))), 1.0, passenger.?(2).|(assaulting.?(3).|(1)))(x, y)
        }

        val listed = folded.?(lastActions.%(_.unwrap.is[HexKey].not)).|(lastActions)

        (highlightHex.$ ++ listedHexes ++ loggedHex.$ ++ listed./~(hexesOf)).distinct.foreach { h =>
            labels.add(Sprite($(ImageRect(textImage(h.name), Rectangle(-32, -18, 64, 36), 0.92)), $))(Board.x(h), Board.y(h) + 78)
        }

        loggedHex.foreach { h =>
            val select = ImageRect(new RawImage(img("hex-select-line")), Rectangle(-90, -98, 180, 196), 1.0)
            highlighted.add(Sprite($(select, select), $))(Board.x(h), Board.y(h))
        }

        |(scene)
    }

    // the panels show the factions' names in place of the players' (tapping a name swaps them all)
    var showFactions = false

    // the bot playing a seat and its level, None for a person: Ironbotos from the game's own option, else the seats the game was
    // started with (callbacks.bot: an online game's lobby lines, a local game's save). Display only
    def botLevel(f : Faction) : |[String] = game.ironbotos.has(f).?("Ironbotos").orElse(callbacks.bot(f))

    // what a bot has in the game: its level and what it means, Ironbotos' cheats, then its Commander and the abilities unlocked, its
    // Lost Brigade and its units' upgrades
    def botInfo(f : Faction) : Elem = {
        val level = botLevel(f).|("Bot")
        val about : Elem = level match {
            case "Easy" => Div(f.elem ~ " is played by the " ~ "Easy".hl ~ " bot, which picks its moves at random.")
            case "Hard" => Div(f.elem ~ " is played by the " ~ "Hard".hl ~ " bot, which tries each choice on the game and picks the one that leaves its team best placed. It plays by the rules, with no cheats.")
            case "Ironbotos" => Div(f.elem ~ " is played by " ~ "Ironbotos".hl ~ ", the Hard bot with cheats" ~ game.options.has(IronbotosFiveCP).?(", playing to overwhelm: it pushes for the Control Points and attacks, taking risks the Hard bot won't.").|(".")) ~
                Div("Cheats".hlb) ~
                Div(("Starts with " + Ironbotos.extraInfantry + " more Infantry (" + game.startInfantryOf(f) + " in all).").txt) ~
                Div(("Gains " + Ironbotos.extraIncome + " more of each in every Supply Phase: ").txt ~ (Res.spent :+ XP)./(r => Ironbotos.extraIncome.hl ~ r.icon).join(" ")) ~
                Div("Spawns a free tier 1 Infantry squad (not a weapon team) in every Supply Phase, before the purchases, while one fits.".txt) ~
                game.options.has(IronbotosFiveCP).?(Div(("Gets " + game.turnCP(f) + " CP a turn instead of 3 (each unit still takes at most 3 a round).").txt) : Elem).|(Empty) ~
                game.options.has(IronbotosOverflow).?(Div("Places its usual starting Infantry in the Spawn Area, and its extra ones and its free squad in the empty hexes next to it, so its teammates keep their room.".txt) : Elem).|(Empty) ~
                game.options.has(IronbotosFreeSpeed).?(Div("Gives one of its units a free +1 Speed Die in every Supply Phase (one each).".txt) : Elem).|(Empty)
            case l => Div(f.elem ~ " is played by a bot (" ~ l.hl ~ ").")
        }
        val c = game.commanderOf.get(f)
        val n = game.tiersOf.getOrElse(f, 0)
        val commander : Elem = c./(c => Div("Commander: ".hlb ~ c.elem ~ " " ~ (n + "/4 unlocked").spn(styles.small)) ~
            c.tiers.zipWithIndex./{ case (t, i) => Div(((i < n).?("✔ ").|("· ")).txt ~ t.ability.elem ~ ": " ~ t.ability.text.txt ~ (i < n).not.?(" (not unlocked)".spn(styles.small)).|(Empty)) }.merge).|(
                game.commanders.?(Div("Commander: none taken yet".txt)).|(Empty))
        val brigade : Elem = game.brigadeOf.get(f)./(b => Div("Lost Brigade: ".hlb ~ b.elem) ~ b.abilities./(a => Div("✔ ".txt ~ a.elem ~ ": " ~ a.text.txt)).merge).|(Empty)
        val ups = game.units(f).filter(u => mapUpgrades(u).any).map(u => (u, mapUpgrades(u)))
        val upgrades : Elem = Div("Upgrades".hlb) ~ (ups.any.?(ups./{ case (u, l) => Div(u.elem ~ ": " ~ l./(_.elem).comma) }.merge).|(Div("None on its units yet.".txt)))
        Div(Div(f.elem ~ " · " ~ level.hl, styles.title) ~ about ~ commander ~ brigade ~ upgrades, styles.legend)
    }

    def factionStatus(f : Faction) {
        val container = statuses(game.setup.indexOf(f))

        // the player's name, tapped, the faction's, and back, as in Root (2026-12-04, asked for); with no player name, the faction's
        val name : Elem = resources.getName(f)./(n => OnClick("swap-names", Span(showFactions.?(f.name.txt : Elem).|(hrf.Champion.mark(n)), xlo.pointer)) : Elem).|(Span(f.name))

        val badge = (f == game.current).?("Turn".styled(styles.badge)).|((game.highlightFaction.has(f)).?("Choosing".styled(styles.badge)).|(Empty))

        // in a team game, the team the player picked (free since 2026-12-17, whatever the faction) as a marker before the emblem: the
        // Allies' star in a laurel wreath, the Axis' winged iron cross ("Faction symbols (allies & axis)" by jreijonen, OpenGameArt,
        // CC-BY 3.0; tools/team-markers.py); tapping it lists both teams (Garrett, 2026-12-17: a 3v3 player couldn't tell their team)
        val teamMark : Elem = game.teamGame.?(OnClick("teams", Span(Hint(SideOption.name(game.axisSide(f)) + " team: " + game.mates(f)./(_.name).mkString(", ") + " (tap for both teams)",
            Image("status:" + SideOption.marker(game.axisSide(f)), styles.teamMarker, SideOption.name(game.axisSide(f)))), xlo.pointer)) ~ " " : Elem).|(Empty)

        // a seat played by a bot: Northgard's robot head before the emblem, tapped, its level (Easy, Hard, Ironbotos) and, for every bot,
        // its cheats, Commander, Lost Brigade and upgrades (Garrett, 2026-12-19: "make it easily identify when you're playing against the bot")
        val botMark : Elem = botLevel(f)./(l => OnClick(("bot-info", f), Span(Hint(l + " bot (tap for more)", Image("status:bot", styles.teamMarker, "Bot")), xlo.pointer)) ~ " " : Elem).|(Empty)

        val title = Div(botMark ~ teamMark ~ Image("emblem:" + f.id, styles.token) ~ " " ~ Span(name).styled(f) ~ badge, styles.name, styles.title)

        val p = game.states(f)

        // the Maneuver turn, under the name of the player taking it (it was in the game info box; the other team knows only the
        // Operation's side): the CP as cubes (game.cpCubes), then the turn count and the Operation, each on its own line (2026-12-06, asked for)
        // the team that picked the Operation knows its real number of turns, so its players see it here (Discord, 2026-12-14: a
        // player picked a 4 and the panel said "Turn 1/5"); the other team, spectators and a device playing both teams see the side's max
        val opsKnown = game.full && game.opsCard.any && undoers.exists(v => game.mates(game.opsPicker).has(v)) && undoers.exists(v => game.mates(game.opsPicker).has(v).not).not
        // the turn count and the Operation also stay on the player's own panel while another player takes the turn, the cubes only
        // under the current player's (Discord, 2026-12-14, asked for)
        val maneuver = (game.phase == "Maneuver" && (f == game.current || undoers.has(f))).?(Div(
            (f == game.current).?(Div(game.cpCubes(f))).|(Empty) ~
            (game.turnNum > 0).?(Div(("Turn " ~ game.turnNum.hl ~ "/" ~ opsKnown.?(game.opsTurns).|(game.maxTurns).hl).spn(styles.small))).|(Empty) ~
            (game.full && game.opsCard.any).?(Div(opsKnown.?(("Operation " ~ game.opsUpper.?("top").|("bottom").hl ~ ": " ~ game.opsTurns.hl ~ " turns").spn(styles.small)).|(("Operation " ~ Operations.side(game.opsUpper).hl).spn(styles.small)))).|(Empty)) : Elem).|(Empty)

        // As Pincer's and Northgard's panels (2026-12-04, asked for): one grid with a column each for the three resources, the VPs, the
        // XP, the Control Points and the tier (a thumbnail of its Building Board, as the boards have no tier icon), the icon over the count, the next Supply Phase's income in green under it
        def tap(x : Any, e : Elem) : Elem = OnClick(x, e.spn(xlo.pointer))
        def gain(n : Int) : Elem = (n > 0).?(("+" + n).spn(styles.ledgerGain)).|("0".spn(styles.ledgerNone))
        def cell(e : Elem) : Elem = e.div(styles.ledgerCell)

        val points = game.pointsOf(f)
        // the VPs (in team games only the team's together, as they count together; Garrett, 2026-12-18); tapping opens what they are,
        // how many end the game and, in team games, which teammate brought in what
        val vpTip = game.teamGame.?("The team's Victory Points together (tap to see who brought in what)").|("Victory Points (tap for more)")
        // the tier unlocked; tapping opens the Building Boards
        val tierTip = "Tier " + p.tier + ", " + Tiers.name(f, p.tier) + " (tap for the Building Boards)"
        val cpTip = "Control Points held" + points.any.??(": " + points./(_.name).mkString(", "))

        // in team games with TeamPointIncome a third income row, headed by the team's marker, says what the teammates' Control Points add
        // (the resources come to this player, the VPs to the team), and the player's own income row is headed by the faction's emblem, its
        // numbers then without the teammates' part (Garrett, 2026-12-18)
        val split = game.teamGame && game.teamIncome && game.mates(f).num > 1
        def head(e : Elem) : Elem = split.?(cell(e)).|(Empty)
        def own(r : Res) = game.income(f, r) - (r != VP).??(game.mateIncome(f, r))
        val side = SideOption.name(game.axisSide(f))
        val teamRow : Elem = split.?(
            cell(Hint(side + " team: what teammates' Control Points add", Image("status:" + SideOption.marker(game.axisSide(f)), styles.ledgerHead, side))) ~
            Res.spent./(r => cell(Hint(r.name + " from teammates' Control Points in the next Supply Phase", gain(game.mateIncome(f, r))))).merge ~
                cell(Empty) ~ cell(Empty) ~ cell(Empty) ~ cell(Hint("Victory Points the teammates add to the team in the next Supply Phase", gain(game.mateIncome(f, VP))))
        ).|(Empty)

        val ledger = Div(
            head(Empty) ~ Res.spent./(r => cell(r.icon)).merge ~ cell(Hint("Experience", XP.icon)) ~
                cell(tap(("board", f), Hint(tierTip, Image("boardicon:" + Tiers.board(f, p.tier), styles.boardIcon, "Tier")))) ~
                cell(Hint(cpTip, Image("status:" + flagOf(f), styles.iconOnly, "Control Points"))) ~ cell(tap(("vp", f), Hint(vpTip, VP.icon))) ~
            head(Empty) ~ Res.spent./(r => cell(Hint(r.name, p.stock(r).hlb))).merge ~
                cell(Hint("Experience", p.stock(XP).hlb)) ~ cell(tap(("board", f), Hint(tierTip, p.tier.hlb))) ~ cell(Hint(cpTip, points.num.hlb)) ~
                cell(tap(("vp", f), Hint(vpTip, game.teamGame.?(game.teamVP(game.team(f))).|(p.stock(VP)).hlb))) ~
            head(Hint(f.name + "'s own income, from its own Control Points", Image("emblem:" + f.id, styles.ledgerHead, f.name))) ~
            Res.spent./(r => cell(Hint(r.name + split.??(" from " + f.name + "'s own Control Points") + " in the next Supply Phase", gain(own(r))))).merge ~
                cell(Empty) ~ cell(Empty) ~ cell(Empty) ~ cell(Hint("Victory Points in the next Supply Phase", gain(game.income(f, VP)))) ~
            teamRow,
            split.?($[Style](styles.ledger, styles.ledger8)).|($[Style](styles.ledger)))

        // the units as a table (2026-12-04, asked for): a column per kind, its token over the count of healthy ones, and when any are
        // hurt a row of the hurt ones in red, headed by a cracked heart, so the two rows add up to the kind's units; the health of each in the hint
        val kinds = game.units(f).groupBy(_.utype).toList.sortBy { case (t, _) => UnitType.all.indexOf(t) }
        val anyHurt = game.units(f).exists(u => game.health(u) < game.maxHealth(u))
        // the Attack Ranges toggle heads the column the cracked heart is in, on its first row, white while off and in the panel's faction color while on (Garrett, 2026-12-10)
        val rangeCell = rangesOffered.?(cell(tap("ranges-toggle", Hint(showRanges.?("Hide attack ranges").|("Show attack ranges, then pick a unit"),
            Image(showRanges.?("icon:range-" + f.short.toLowerCase).|("icon:range-bare"), styles.rangeIcon, "Attack Ranges"))))).|(cell(Empty))
        // under it, the Overwatch toggle, for every set-up machine gun at once (Garrett, 2026-12-11)
        val watchCell = watchOffered.?(cell(tap("watch-toggle", Hint(showWatch.?("Hide Overwatch").|("Show the Overwatch of every set-up machine gun" + game.planes.??(", and of every anti-air unit")),
            Image(showWatch.?("icon:overwatch-" + f.short.toLowerCase).|("icon:overwatch-bare"), styles.rangeIcon, "Overwatch"))))).|(cell(Empty))
        val heading = (anyHurt || rangesOffered).?(rangeCell ~ watchCell ~ anyHurt.?(cell(Hint("Hurt units", Image("icon:heart-cracked", styles.crackedHeart, "hurt")))).|(Empty)).|(Empty)
        val unitRow = kinds.any.?((heading ~ kinds./{ case (t, l) =>
            val hurt = l.count(u => game.health(u) < game.maxHealth(u))
            val tip = l.num + " " + t.name + (hurt > 0).??(", " + hurt + " hurt") + ": " + l./(u => game.health(u) + "/" + game.maxHealth(u)).mkString(", ") + " health"
            cell(Hint(tip, Image("token:" + t.id + "-" + f.id, styles.token, t.name))) ~ cell(Hint(tip, (l.num - hurt).hlb)) ~
                anyHurt.?(cell(Hint(tip, (hurt > 0).?(hurt.toString.spn(styles.hurtCount)).|("0".spn(styles.ledgerNone))))).|(Empty)
        }.merge).div(anyHurt.?(styles.unitTable3).|(styles.unitTable2)) : Elem).|(Empty)

        // the Commander (its name and tiers unlocked, or how many are drawn) and the Lost Brigade (its name once picked, or how many
        // are drawn) each on a line of its own, tapping shows the cards
        val commanderLine = (game.commanders && Commander.all.exists(_.faction == f.base)).?(Div(OnClick(("commander", f), Span(game.commanderOf.get(f)./(c => c.elem ~ " " ~ (game.tiersOf.getOrElse(f, 0) + "/4").hl).|(("Commander: " + game.drawn.getOrElse(f, $[Commander]()).num + " drawn").txt), xlo.pointer, styles.tappable)))(styles.small) : Elem).|(Empty)
        val brigadeLine = game.brigades.?(Div(OnClick(("brigade", f), Span(game.brigadeOf.get(f)./(b => b.elem).|(("Lost Brigades: " + game.brigadesDrawn.getOrElse(f, $[Brigade]()).num + " drawn").txt), xlo.pointer, styles.tappable)))(styles.small) : Elem).|(Empty)
        val commander = commanderLine ~ brigadeLine

        container.replace((title ~ maneuver ~ ledger ~ unitRow ~ commander).div(xstyles.fillHeight), resources, onClick)

        if (f == game.current || game.highlightFaction.has(f))
            container.attach.parent.style.outline = "3px " + (f == game.current).?("solid").|("dashed") + " " + f.color
        else
            container.attach.parent.style.outline = ""
    }

    def gameStatus() {
        // laid out on 2026-12-18 (ironhide on Discord, Garrett's go): the online game's title, the map, the round and phase, then the
        // last roll under a heading of its own, each die framed as a die (its faces, a soldier and a tank, were read as unit icons), and
        // two labeled buttons, Map info and Last roll info, the only things that open a window, so a tap on the dice opens nothing
        def die(x : Face) : Elem = Hint(x.name, Image("face:" + x.toString.toLowerCase, $[Style](styles.die, styles.boxDie), Some(x.name)))
        val dice : Elem =
            if (game.lastRollGroups.any)
                game.lastRollGroups./{ case (who, x, _) => Div(who ~ x.any.?(": ".txt ~ x./(die).merge).|(Empty)) }.merge
            else if (game.lastRolls.any)
                Div(game.lastRolls.takeRight(12)./(die).merge)
            else
                Div("No dice rolled yet".txt, styles.boxCaption)
        val diceBlock = Div(Div("Last dice rolled".txt, styles.boxCaption) ~ dice, styles.boxRolls)

        // the online game's title, above the map (Garrett, 2026-12-18); local games have none
        val titleLine = (hrf.HRF.lobby.any && title.trim.nonEmpty && title.contains("%").not).?(Div(title.trim.txt, styles.boxTitle)).|(Empty)
        val mapLine = Div(mapName.hlb)
        val roundLine = Div("Round " ~ game.round.hl ~ " · ".txt ~ (game.phase + (game.phase != "Setup").??(" Phase")).hl)

        val buttons = Div(
            Div("Map info".txt, styles.boxButton, xlo.pointer).onClick.param("map-info") ~
            Div("Last roll info".txt, styles.boxButton, xlo.pointer).onClick.param("dice-info"),
            styles.boxButtons)

        // the buttons stay at the bottom while the rest scrolls, as the box is only a few lines tall on a phone
        statusGame.replace(Div(Div(Div(titleLine ~ mapLine ~ roundLine ~ diceBlock, styles.gstatus, styles.statusIn),
            styles.statusScroll) ~ buttons, styles.boxColumn, xstyles.unselectable, xstyles.inner), resources, onClick)

        // the row holding Last roll info, where the hold buttons go
        val divs = statusGame.node.asInstanceOf[dom.Element].querySelectorAll("div")
        holdRow = 0.until(divs.length)./(i => divs(i)).find(_.textContent == "Last roll info")./(_.parentNode)
        placeGlowButton()
    }

    // the map picked (Moro River for games made before the choice) and the modifications it is played with
    def mapChoice : |[MapChoice] = game.options.of[MapChoice].single
    def mapName = mapChoice./(_.map.name).|(game.map.name)
    def mapNotes : $[String] =
        (if (game.options.has(OptionalMapFeatures) && mapChoice.exists(_.map.optional.any)) $("Optional Modular Bunkers") else $[String]())
    // the rules and the game length, shown only in the map's info
    def rulesNotes : $[String] = $(if (game.full) "Full Game Rules" else "First Game Rules", game.length.name + " (" + game.length.vp + " VP)")

    // the round's three phases step by step: the rulebook's own chart, then how each step goes here, the current phase marked
    // (2026-12-10, asked for: "does coh have any type of chart ... that explains step by step stages of a round? ... show it when you
    // tap the map name"; the rulebook prints it on page 8 and its back cover). Display only.
    def roundSteps : Elem = {
        val full = game.full
        def phase(name : String, steps : $[String]) =
            Div(((game.phase == name).?("▶ ").|("") + name + " Phase" + (game.phase == name).??(" (now)")).hlb) ~
            steps.zipWithIndex./{ case (t, i) => Div(((i + 1) + ". " + t).txt) }.merge
        Div("A round, step by step".hlb, styles.title) ~
        Div(((game.round > 0).?("Round " + game.round + ".").|("Setup, before round 1.") + " Every round has the same three phases, in this order. The rulebook's chart (its page 8 and back cover; the grey steps are " + full.?("Full Game Rules, played in this game").|("Full Game Rules only, not played in this game") + "):").txt) ~
        Div(Image("reference:round-steps", styles.boardImg)) ~
        Div("How each step goes here".hlb) ~
        phase("Maneuver", $(
            "Turn order: the team that goes first alternates every round (the game info box says who). " + full.?("The first team draws an Operation card and picks its top or bottom, which sets how many turns each team gets this round (\"Turn 3/4\" under the player's name).").|("Each team gets four turns."),
            "Turns alternate between the teams. A turn is 3 CP (the cubes under the player's name), spent on any of your units: 1 CP moves a unit one hex, sets up or packs up a Weapon Team, builds or boards. A unit takes at most 3 CP a round. CP left when you end the turn are forfeited.") ++
            full.??($("Retreats: an Infantry unit may Retreat on your turn at any time; after the last turn each team in turn order makes its final Retreats."))) ~
        phase("Damage", $(
            "Set-up Machine Guns pick their targets first and pin the Infantry they hit.",
            "Units on the enemy's Control Points neutralize them. Then every unit that can fire picks one target, in turn order, and puts all its damage on it. Each player gains 1 XP, and 1 more for each enemy unit it put damage on.",
            "The HE dice are rolled, then each target rolls its Defense Dice (tap the dice in the game info box for how they count).",
            "The damage is applied.",
            "Destroyed units are removed: 1 VP to each player who damaged it, 1 XP for its owner." + full.??(" Then the Assaults are resolved."))) ~
        phase("Supply", $(
            "Infantry (not pinned) capture the neutral Control Points they stand on, and incomes change with them.",
            "Each player collects their income (the green numbers in the player panels)" + (game.teamIncome && game.teamGame).??(", the Manpower, Munitions and Fuel of every Control Point their team holds") + ".",
            "A team at the game's VP ends the game: 3 more VP to the team holding the most Victory Point Control Points.",
            "Purchases, one at a time, the round's first team first, until everyone passes: spawn units, buy upgrades, unlock the next Tier Building.",
            "Pins" + full.??(" and Retreats") + " end, Infantry are reinforced and Vehicles repaired. Then the next round starts."))
    }

    // the map and every option the game was made with
    def mapInfo : Elem = {
        val shown = game.options.%(o => !Meta.hiddenOptions.has(o))
        val modular = game.options.has(OptionalMapFeatures) && mapChoice.exists(_.map.optional.any)
        Div(mapName.hlb, styles.gstatus) ~
        Div((mapNotes ++ rulesNotes).join(" · ").txt, styles.gstatus) ~
        mapChoice./(c => Div(Image("thumb:" + c.toString.toLowerCase, styles.boardImg)) ~ Div((c.section + ", " + c.panelsText + ", " + c.playersText + ", " + c.bestText).txt, styles.gstatus) ~ Div(c.text.txt)).|(Empty) ~
        Div("Map modifications".hlb) ~
        (modular.?(Div(OptionalMapFeatures.valueOn ~ ": " ~ OptionalMapFeatures.explain.merge)).|(Empty) ~
            (game.options.has(OptionalMapFeatures) && !modular).?(Div(OptionalMapFeatures.valueOn ~ " was picked, but this map marks no optional bunkers, so it changes nothing".txt)).|(Empty) ~
            game.options.has(BookletMaps).?(Div("Spawn Areas and Control Points as the Mission Booklet's pictures show them".txt)).|(Empty) ~
            game.options.has(NoEdgeHalfHexes).?(Div("The half hexes on the map's edges are not played".txt)).|(Empty) ~
            (!modular && !game.options.has(BookletMaps) && !game.options.has(NoEdgeHalfHexes)).?(Div("None".txt)).|(Empty)) ~
        Div("Game options".hlb) ~
        shown./(o => Div(o.group ~ ": " ~ o.valueOn)).merge
    }

    def updateStatus() {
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

    val grid = arity >= 5
    val gridColumns = (arity + 1) / 2

    def mapK = {
        val ratio = Board.width * 1.0 / Board.height
        (math.sqrt(4800 * ratio), math.sqrt(4800 / ratio))
    }

    val layouts = $(Layout("base",
        $(
            // tall enough for the resources, the unit table with its hurt row and the Commander and Lost Brigade lines (2026-12-04)
            BasicPane("status", 14, narrow.?(26.0).|(18.0), Priorities(top = 3, right = 2, maxXscale = 1.8, maxYscale = 1.8)),
            BasicPane("status-game", 16, 10, Priorities(maxXscale = 1.2, maxYscale = 1.2)),
            BasicPane("log", 30, 13, Priorities(right = 1)),
            // the map's pane has the map's shape, its area that of the two-panel maps' 80 by 60 (wider for 3 and 4 panels, taller for
            // one panel or two rows of two)
            BasicPane("map-small", mapK._1, mapK._2, Priorities(top = 2, left = 1, grow = -1)),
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
            // five players or more: two rows of panels, each as wide as with three or four players, as six in a row cut off their
            // numbers (2026-12-17, a 3v3 on Lorraine)
            case p : BasicPane if p.name == "status" && grid => p.copy(name = "status-grid", kX = p.kX * gridColumns, kY = p.kY * 2)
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
        case f if f.name == "status-grid" => 1.to(arity)./{ n =>
            val c = (n - 1) % gridColumns
            val r = (n - 1) / gridColumns
            f.copy(name = "status-" + n,
                x = f.x + (c * f.width /~/ gridColumns), width = ((c + 1) * f.width /~/ gridColumns) - (c * f.width /~/ gridColumns),
                y = f.y + (r * f.height /~/ 2), height = ((r + 1) * f.height /~/ 2) - (r * f.height /~/ 2))
        }
        case f if f.name == "status-vertical"   => 1.to(arity)./(n => f.copy(name = "status-" + n, y = f.y + ((n - 1) * f.height /~/ arity), height = (n * f.height /~/ arity) - ((n - 1) * f.height /~/ arity)))
        case f => $(f)
    })

    val settingsKey = Meta.settingsKey

    val layoutKey = "v" + 3 + "." + "arity-" + arity + narrow.??(".narrow") + (Board.width != 2400 || Board.height != 1800).??(".map-" + Board.width + "x" + Board.height)

    // A phone held upright gets a fixed layout (2026-12-17, asked for in a 3v3 on Lorraine: the game info and the log took the panels'
    // room): the player panels in one row across the top, each wide enough for its numbers, swiped left and right when they don't all
    // fit (a scrolling strip they are moved into, `panelStrip`); the map under them; the game info and the log in a row under the map
    // (or a column beside a map taller than wide), each folding to a small tab like Northgard's log (each browser remembers it), the map taking the room; the choices below
    def tall(width : Int, height : Int) = width < 900 && height > width * 1.2

    val infoFoldKey = Meta.settingsKey + ".info-folded"
    val logFoldKey = Meta.settingsKey + ".log-folded"

    def folded(key : String) = try { hrf.web.Local.get(key, "") == "yes" } catch { case _ : Throwable => false }

    var infoFolded = folded(infoFoldKey)
    var logFolded = folded(logFoldKey)

    // where the panels' panes normally live, and the strip they go into on a phone
    lazy val panesParent = statuses(0).node.parentElement

    lazy val panelStrip = {
        val e = dom.document.createElement("div").asInstanceOf[dom.html.Element]
        e.className = "tactics-panel-strip"
        val st = e.style
        st.position = "absolute"
        st.overflowX = "auto"
        st.overflowY = "hidden"
        st.zIndex = "100"
        st.setProperty("-webkit-overflow-scrolling", "touch")
        st.setProperty("overscroll-behavior-x", "contain")
        st.setProperty("touch-action", "pan-x pan-y")
        st.setProperty("scrollbar-width", "thin")
        st.display = "none"
        panesParent.appendChild(e)
        e
    }

    def foldButton(name : String, key : String, fold : Boolean => Unit, isFolded : () => Boolean) = {
        val e = dom.document.createElement("div").asInstanceOf[dom.html.Element]
        e.className = "tactics-fold-" + name
        val st = e.style
        st.position = "absolute"
        st.boxSizing = "border-box"
        st.background = "#2a2a2af0"
        st.border = "1px solid #c0c0c0"
        st.color = "#f0f0f0"
        st.cursor = "pointer"
        st.zIndex = "199"
        st.display = "none"
        st.setProperty("align-items", "center")
        st.setProperty("justify-content", "center")
        st.overflow = "hidden"
        st.whiteSpace = "nowrap"
        st.fontSize = "14px"
        st.lineHeight = "1"
        st.setProperty("touch-action", "manipulation")
        st.setProperty("user-select", "none")
        e.addEventListener("click", (ev : dom.MouseEvent) => {
            ev.preventDefault()
            ev.stopPropagation()
            val f = isFolded().not
            fold(f)
            try { hrf.web.Local.set(key, f.?("yes").|("")) } catch { case _ : Throwable => }
            resize()
            if (name == "log" && f.not)
                dom.window.requestAnimationFrame((_ : Double) => logger.scrollToBottom())
        })
        panesParent.appendChild(e)
        e
    }

    lazy val infoToggle = foldButton("info", infoFoldKey, infoFolded = _, () => infoFolded)
    lazy val logToggle = foldButton("log", logFoldKey, logFolded = _, () => logFolded)

    // a pane's toggle: the small round "–" in its top right corner, or folded, the tab that stands for it
    def placeToggle(e : dom.html.Element, r : |[Rect], isFolded : Boolean, label : String) {
        val st = e.style
        // a tab narrower than it is tall reads down its length
        st.setProperty("writing-mode", r.exists(r => isFolded && r.width < r.height).?("vertical-rl").|("horizontal-tb"))
        r match {
            case Some(r) if isFolded =>
                st.left = r.x + "px"
                st.top = r.y + "px"
                st.width = r.width + "px"
                st.height = r.height + "px"
                st.borderRadius = "0"
                st.boxShadow = "none"
                e.title = "Show the " + label.toLowerCase
                e.textContent = "+ " + label
                st.display = "flex"
            case Some(r) =>
                st.left = (r.x + r.width - 26) + "px"
                st.top = (r.y + 4) + "px"
                st.width = "22px"
                st.height = "22px"
                st.borderRadius = "11px"
                st.boxShadow = "0 0 4px #000"
                e.title = "Fold the " + label.toLowerCase
                e.textContent = "–"
                st.display = "flex"
            case None =>
                st.display = "none"
        }
    }

    // Where the game info and log stand in a column left of the player panels (16:10 and 16:9 desktops), a round
    // handle on the edge between them drags it left and right: left widens the panels, right the info and log.
    // The offset is a fraction of the window's width, remembered per screen shape; a double click puts it back.
    def splitShape(width : Int, height : Int) = "%.1f".format(width * 1.0 / height)
    def splitKey(width : Int, height : Int) = Meta.settingsKey + ".panels-split-" + splitShape(width, height)
    var splitShapeNow = ""
    var panelsShift = 0.0

    def panelsSplit(width : Int, height : Int, l : $[PanePlacement]) : $[PanePlacement] = {
        if (splitShape(width, height) != splitShapeNow) {
            splitShapeNow = splitShape(width, height)
            panelsShift = try { hrf.web.Local.get(splitKey(width, height), "").toDoubleOption.|(0.0) } catch { case _ : Throwable => 0.0 }
        }

        val panels = l.%(_.name.startsWith("status-")).%(_.name != "status-game")
        val left = l.%(p => p.name == "status-game" || p.name == "log")

        if (panels.none || left.none) {
            panelsHandle.style.display = "none"
            return l
        }

        val bx = panels./(_.rect.x).min
        val right = panels./(p => p.rect.x + p.rect.width).max
        val lx = left./(_.rect.x).min
        val top = panels./(_.rect.y).min
        val bottom = panels./(p => p.rect.y + p.rect.height).max

        // only when the info and log end where the panels start, beside them
        if (left.exists(p => (p.rect.x + p.rect.width - bx).abs > 3) || left.exists(p => p.rect.y >= bottom || p.rect.y + p.rect.height <= top)) {
            panelsHandle.style.display = "none"
            return l
        }

        val least = (width * 0.1).round.toInt
        val nx = (bx + (panelsShift * width).round.toInt).max(lx + least).min(right - least)
        val kP = (right - nx) * 1.0 / (right - bx)
        val kL = (nx - lx) * 1.0 / (bx - lx)

        panelsHandle.style.left = nx + "px"
        panelsHandle.style.top = ((top + bottom) / 2) + "px"
        panelsHandle.style.display = "block"

        l./{
            case p if panels.has(p) =>
                val x0 = nx + ((p.rect.x - bx) * kP).round.toInt
                val x1 = nx + ((p.rect.x + p.rect.width - bx) * kP).round.toInt
                p.copy(rect = Rect(x0, p.rect.y, x1 - x0, p.rect.height), fontSize = p.fontSize./(_ * math.sqrt(kP.min(1.0))))
            case p if left.has(p) =>
                p.copy(rect = Rect(p.rect.x, p.rect.y, nx - p.rect.x, p.rect.height), fontSize = p.fontSize./(_ * math.sqrt(kL.min(1.0))))
            case p => p
        }
    }

    lazy val panelsHandle = {
        val e = dom.document.createElement("div").asInstanceOf[dom.html.Element]
        e.className = "tactics-panels-handle"
        e.title = "Drag to widen the player panels or the log"
        e.innerHTML = "<svg viewBox='0 0 24 24' width='22' height='22' style='display:block;margin:4px'>" +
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
        st.cursor = "col-resize"
        st.zIndex = "200"
        st.setProperty("touch-action", "none")
        st.setProperty("user-select", "none")
        st.display = "none"

        var start : Option[(Double, Double)] = None
        var frame = false

        e.addEventListener("pointerdown", (ev : dom.MouseEvent) => {
            ev.preventDefault()
            start = Some((ev.clientX, panelsShift))
            try { e.asInstanceOf[scalajs.js.Dynamic].setPointerCapture(ev.asInstanceOf[scalajs.js.Dynamic].pointerId) } catch { case _ : Throwable => }
        })
        dom.window.addEventListener("pointermove", (ev : dom.MouseEvent) => start.foreach { case (from, was) =>
            panelsShift = was + (ev.clientX - from) / dom.window.innerWidth
            if (frame.not) {
                frame = true
                dom.window.requestAnimationFrame((_ : Double) => { frame = false; resize() })
            }
        }, true)
        def save() = try { hrf.web.Local.set(Meta.settingsKey + ".panels-split-" + splitShapeNow, panelsShift.toString) } catch { case _ : Throwable => }
        def end(ev : dom.MouseEvent) {
            if (start.any) {
                start = None
                save()
                resize()
            }
        }
        dom.window.addEventListener("pointerup", end _, true)
        dom.window.addEventListener("pointercancel", end _, true)
        e.addEventListener("dblclick", (ev : dom.MouseEvent) => {
            panelsShift = 0
            save()
            resize()
        })

        panesParent.appendChild(e)
        e
    }

    // the panels back where they live, out of the phone's strip
    def unstrip() {
        statuses.foreach(c => if (c.node.parentElement != panesParent) panesParent.appendChild(c.node))
        panelStrip.style.display = "none"
    }

    override def layout(width : Int, height : Int)(onLayout : $[PanePlacement] => Unit) {
        if (tall(width, height).not) {
            unstrip()
            placeToggle(infoToggle, None, false, "")
            placeToggle(logToggle, None, false, "")
            return super.layout(width, height)(l => onLayout(panelsSplit(width, height, l)))
        }

        panelsHandle.style.display = "none"

        val font = min(width / 32.5, height / 55.0)
        // a pane's font is a percentage, font * 3612 / height, of the page's 16 px
        val em = font * 3612 / height / 100 * 16

        // each panel as wide as its numbers need (about 18 em), one and a half showing, so the strip shows there is more to swipe to
        val panelW = max(width * 1.0 / arity, min(width * 0.62, em * 18.5)).round.toInt
        val topH = (em * 12.6).round.toInt
        val tab = 26
        val minAction = (height * 0.22).round.toInt
        val ratio = Board.width * 1.0 / Board.height
        val both = infoFolded && logFolded

        def place(name : String, x : Int, y : Int, w : Int, h : Int) = PanePlacement(name, Rect(x, y, w, h), Some(font))

        // A map taller than wide (Lorraine, the square ones) leaves room on its sides: the info and the log go in a column beside
        // it, info above, log below, so no pixel is left blank (2026-12-17, asked for). A wide map has them in a row under it.
        // A folded one is a tab at its end of the column or row, the other taking the room; both folded, the map takes it all but
        // a strip with the two tabs
        val column = ratio < 1.0

        val (mapRect, infoRect, logRect) = if (column) {
            val mapH = height - topH - minAction
            val colW = both.?(tab).|(max((em * 10).round.toInt, width - (mapH * ratio).round.toInt))
            val mapW = width - colW
            val x = mapW
            val y = topH
            val infoH = infoFolded.?(tab).|(logFolded.?(mapH - tab).|((mapH * 0.4).round.toInt))
            if (both)
                (Rect(0, y, mapW, mapH), Rect(x, y, colW, mapH / 2), Rect(x, y + mapH / 2, colW, mapH - mapH / 2))
            else
                (Rect(0, y, mapW, mapH), Rect(x, y, colW, infoH), Rect(x, y + infoH, colW, mapH - infoH))
        }
        else {
            val rowH = both.?(tab).|((em * 6.6).round.toInt)
            // no taller than the map, so no blank bands above and below it
            val mapH = min((width / ratio).round.toInt, height - topH - rowH - minAction)
            val y = topH + mapH
            val infoW = infoFolded.?(tab).|(logFolded.?(width - tab).|((width * 0.42).round.toInt))
            if (both)
                (Rect(0, topH, width, mapH), Rect(0, y, width / 2, rowH), Rect(width / 2, y, width - width / 2, rowH))
            else
                (Rect(0, topH, width, mapH), Rect(0, y, infoW, rowH), Rect(infoW, y, width - infoW, rowH))
        }

        val actionY = column.?(mapRect.y + mapRect.height).|(infoRect.y + infoRect.height)
        val action = place("action", 0, actionY, width, height - actionY)

        val strip = panelStrip
        strip.style.left = "0px"
        strip.style.top = "0px"
        strip.style.width = width + "px"
        strip.style.height = topH + "px"
        strip.style.display = "block"
        statuses.foreach(c => if (c.node.parentElement != strip) strip.appendChild(c.node))

        onLayout(
            1.to(arity)./(n => place("status-" + n, (n - 1) * panelW, 0, panelW, topH)) ++
            $(
                PanePlacement("map-small", mapRect, Some(font)),
                PanePlacement("map-small-overlay", mapRect, Some(font)),
                action, action.copy(name = "undo"), action.copy(name = "settings")
            ) ++
            infoFolded.not.$(PanePlacement("status-game", infoRect, Some(font))) ++
            logFolded.not.$(PanePlacement("log", logRect, Some(font)))
        )

        placeToggle(infoToggle, |(infoRect), infoFolded, "Info")
        placeToggle(logToggle, |(logRect), logFolded, "Log")
        if (logFolded.not)
            dom.window.requestAnimationFrame((_ : Double) => logger.scrollToBottom())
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

    // what a unit is: its row of its Building Board (or the Commander or Lost Brigade card that brings it), its stats, upgrades and
    // state; a vehicle names its passenger and a passenger its vehicle, each tappable for the other's info
    // the unit's Building Board row read symbol by symbol, for a player who has never seen one (2026-12-03, asked for as a
    // "hieroglyphic translator"): the board's own symbols (glyph/, cut by tools/unit-rows.py) beside what each means
    def rowLegend(u : Squad) : Elem = {
        val t = u.utype
        def g(n : String) : Elem = Image("glyph:" + n, styles.glyph)
        // a symbol with its number written in, as printed (the bare symbol past the numbers cut)
        def gn(n : String, k : Int) : Elem = g((k >= 1 && k <= Meta.glyphNumbers(n)).?(n + "-" + k).|(n))
        def line(i : Elem, e : Elem) : Elem = Div(Span(i, styles.glyphBox) ~ Span(e), styles.glyphLine)
        def head(s : String) : Elem = Div(s.hlb, styles.glyphHead)

        val heart = t.kind @@ {
            case Infantry => "heart-g"
            case LightVehicle | Plane => "heart-y"
            case HeavyVehicle => "heart-r"
            case Emplacement => "heart-p"
        }
        val kindText = t.kind @@ {
            case Infantry => "soldiers on foot"
            case LightVehicle => "a fast, lightly armored vehicle"
            case HeavyVehicle => "a tank or other armored vehicle"
            case Emplacement => "a fixed gun or post that never moves"
            case Plane => "an aircraft"
        }

        def dmgText(a : Attack) : String = a.dmg @@ {
            case AI => "Anti-Infantry (AI), the soldier: best against Infantry."
            case AP => "Armor Piercing (AP), the tank: best against vehicles."
            case HE => "High Explosive (HE), the blast: hurts almost anything, but it is rolled on the white die: a green face deals 2, a black face 1, a red face misses."
            case Flame => "Flame, the fire: burns Infantry and Buildings, and no Defense Die can stop it; Heavy Vehicles ignore it."
        }
        def attackGlyph(a : Attack) = a.dmg @@ {
            case AI => "atk-ai"
            case AP => "atk-ap"
            case HE => a.indirect.?("atk-he-indirect").|("atk-he")
            case Flame => "atk-flame"
        }

        // the glyph and plain words for an upgrade
        def effectGlyph(e : Effect) : |[String] = e @@ {
            case AddAttack(a) => |(attackGlyph(a))
            case AddAttacks(a) => |(attackGlyph(a))
            case DefenseUp => |("defense")
            case SpeedUp => |("speed")
            case Camouflage => |("camouflage")
            case SpotsCamo => |("spots-camo")
            case ReinforceUp => |("veteran+reinforce")
            case RangeUp => |("range-up")
            case SplashUp => |("splash")
            case HealthUp | HealthTwo => |("health-up")
            case SightUp => |("sight")
            case SightRangeUp => |("sight-range")
            case RemoveSlow => |("slow")
            case HealthNoSlow => |("health-up+slow")
            case FlameRefit | DetachmentKit => |("atk-flame")
            case _ => None
        }
        def effectText(e : Effect) : String = e @@ {
            case AddAttack(a) => "one more attack die: " + dmgText(a) + a.indirect.??(" Indirect: lobbed over Buildings.")
            case AddAttacks(a) => "two more attack dice: " + dmgText(a)
            case DefenseUp => "a Defense Die: when it is hit, it rolls one more die to block damage."
            case SpeedUp => "a Speed Die: one more free move each round."
            case Camouflage => "Camouflage: the enemy sees it only from right next to it (or with a unit that spots Camouflage)."
            case SpotsCamo => "it sees 2 hexes farther and spots Camouflaged enemies."
            case ReinforceUp => "Veteran: it Reinforces, healing the Infantry next to it in the Supply phase."
            case RangeUp => "it fires 1 hex farther."
            case SplashUp => "HE Splash: its HE hits the target hex and every hex around it."
            case HealthUp => "1 more health."
            case HealthTwo => "2 more health."
            case SightUp => "it sees 1 hex farther."
            case SightRangeUp => "it sees and fires 1 hex farther."
            case RemoveSlow => "it is no longer Slow."
            case HealthNoSlow => "1 more health, and it is no longer Slow."
            case _ => ""
        }

        val groups = t.attacks.groupBy(a => a).toList.sortBy(x => t.attacks.indexOf(x._1))

        head("Reading the board, symbol by symbol") ~
        Div("Each unit has a row on its faction's Building Boards: its picture, then its symbols from left to right, its price in the circles on the right, and its upgrades in the strip under it. Here is this row's:".txt, styles.small) ~
        line(gn(heart, t.health), "Health".hl ~ ": the number in the heart (" ~ t.health.hl ~ " here) is the damage it takes before it is destroyed. The color and letter give its kind: green G Infantry, yellow Y Light Vehicle, red R Heavy Vehicle, purple P Emplacement. This one is " ~ t.kind.elem ~ (", " + kindText + ").").txt) ~
        (t.range > 0).?(line(1.to(min(t.range, 6))./(_ => g("range")).merge, "Range".hl ~ ": each target is one hex of range (1 is the hex next to it). This one fires up to " ~ t.range.hl ~ (" hex" + (t.range != 1).??("es") + " away.").txt)).|(Empty) ~
        (t.minRange > 1).?(line(g("range-min"), "The grey target: too close. It can't fire at anything nearer than ".txt ~ t.minRange.hl ~ " hexes.".txt)).|(Empty) ~
        groups./{ case (a, l) =>
            line(g(attackGlyph(a)) ~ (l.num > 1).?(("×" + l.num).hlb).|(Empty), "Attack dice".hl ~ (": " + (l.num > 1).?("each silhouette is a die it rolls. ").|("it rolls this die. ") + dmgText(a) + a.indirect.??(" The arc above it means indirect fire: it lobs its shots over Buildings.")).txt)
        }.merge ~
        t.attacks.none.?(line(Empty, "No attack dice: it doesn't fire.".txt)).|(Empty) ~
        (t.kind == HeavyVehicle && t.attacks.any).?(
            t.attacks.%(a => t.fixed.has(a.dmg)).any.?(line(g("fixed"), "The straight arrow: a fixed gun. In the Full Game Rules it fires only at what is in front of it.".txt)).|(Empty) ~
            t.attacks.%(a => t.fixed.has(a.dmg).not).any.?(line(g("turreted"), "The curved arrow: a turret, firing in any direction.".txt)).|(Empty)
        ).|(Empty) ~
        line(Empty, "What hurts it".hl ~ " (the Defense Matrix, printed on the back of the Tier 3 boards): ".txt ~ $(AI, AP, HE, Flame)./{ d =>
            d.elem ~ " " ~ Matrix.resist(t.kind, d)./(r => r.?("blocked by a Defense Die for each die").|("full damage")).|("no effect at all").txt
        }.join("; ") ~ ".".txt ~ (t.kind == Infantry).?(" Infantry also roll Defense Dice for Cover against an attack: 1 behind a yellow line, 2 behind a green one, 3 in a Building.".txt).|(Empty)) ~
        (t.wrenches > 0).?(line(g("wrench") ~ (t.wrenches > 1).?(("×" + t.wrenches).hlb).|(Empty), "Wrench".hl ~ ": for 1 CP it builds Sandbags (in the Full Game Rules also Barbed Wire and Tank Traps) on its hex, and in the Supply phase each Wrench repairs 1 damage of a vehicle next to it.".txt)).|(Empty) ~
        t.transport.?(line(Image("status:transport", styles.glyph), "Transport".hl ~ (": it carries one " + t.is[TroopTransport].?("Vehicle or Infantry unit").|("Infantry unit") + ", which boards and leaves for 1 CP.").txt)).|(Empty) ~
        (t.vehicle && t.capture).?(line(g("capture"), "Capture".hl ~ ": it can capture Control Points, which usually only Infantry can.".txt)).|(Empty) ~
        (t.speed > 0).?(line(g("speed") ~ (t.speed > 1).?(("×" + t.speed).hlb).|(Empty), "Speed Die".hl ~ ": a free move each round, before it spends any CP.".txt)).|(Empty) ~
        (t.defense > 0).?(line(g("defense") ~ (t.defense > 1).?(("×" + t.defense).hlb).|(Empty), "Defense Die".hl ~ ": when it is hit, it rolls this many more dice to block damage.".txt)).|(Empty) ~
        t.reinforce.?(line(g("reinforce"), "Reinforce".hl ~ ": in the Supply phase it heals 1 damage of each Infantry next to it.".txt)).|(Empty) ~
        t.machineGun.?(line(g("pinned"), "Machine gun".hl ~ (": Infantry it damages are Pinned, and can't attack or capture that round." + (game.full && game.setsUp(u)).??(" Set up, it also fires Overwatch at enemy Infantry moving in its arc (see above).")).txt)).|(Empty) ~
        (t.slow > 0).?(line(g("slow"), "Slow".hl ~ ": it takes 2 CP a round at most, not 3.".txt)).|(Empty) ~
        t.splash.?(line(g("splash"), "HE Splash".hl ~ ": its HE hits the target hex and every hex around it.".txt)).|(Empty) ~
        t.innate.has(Camouflage).?(line(g("camouflage"), "Camouflage".hl ~ ": the enemy sees it only from right next to it.".txt)).|(Empty) ~
        t.innate.has(SpotsCamo).?(line(g("spots-camo"), "Spots Camouflage".hl ~ ": it sees Camouflaged enemies.".txt)).|(Empty) ~
        t.antiAir.?(line(g("antiair"), "Anti-air".hl ~ ": it can fire at planes.".txt)).|(Empty) ~
        t.weaponTeam.?(
            line(g("nofire"), "Weapon Team".hl ~ " (the mark on its picture): it must spend 1 CP to set up before it can fire, and 1 CP to pack up before it can move.".txt) ~
            line(g("no-trans"), "Cannot Setup in Transports".hl ~ ": aboard a vehicle it can't set up, so it doesn't fire.".txt)
        ).|(Empty) ~
        // an Emplacement that sets up (the Flak Gun, the Mortar and Bofors Emplacements) has the same mark on its picture
        (t.kind == Emplacement && t.setsUp && t.weaponTeam.not).?(
            line(g("nofire"), "Sets up".hl ~ " (the red mark on the boards, as on a Weapon Team): it must spend 1 CP to set up, facing one way, before it can fire. Packing up (1 CP) only lets it set up facing another way, as an Emplacement never moves.".txt)
        ).|(Empty) ~
        t.noBuildingSetup.?(line(g("no-bldg"), "Cannot Setup in Buildings".hl ~ ": it can't set up in a Building's hex.".txt)).|(Empty) ~
        t.purchasable.?(line(t.cost.list./{ case (r, n) => r @@ {
            case Manpower => gn("cost-mp", n)
            case Fuel => gn("cost-fuel", n)
            case _ => r.icon
        } }.merge, "Price".hl ~ ", in the circles: ".txt ~ t.cost.elem ~ ", paid in the Supply phase to bring it in. The olive circle is Manpower, the green one Fuel, the red one Munitions.".txt)).|(Empty) ~
        // an Emplacement another unit builds: the price on the builder's row
        (t.builtBy.any && t.cost.list.any).?(line(t.cost.list./{ case (r, n) => r @@ {
            case Manpower => gn("cost-mp", n)
            case Fuel => gn("cost-fuel", n)
            case Munitions => gn("mun", n)
            case _ => r.icon
        } }.merge, "Price".hl ~ ": ".txt ~ t.cost.elem ~ (", paid when the " + builders(t, u.faction)./(_.name).mkString(" or ") + " build it, in the Supply phase, on an empty open hex next to them (one for each Wrench a round).").txt)).|(Empty) ~
        t.upgrades.any.?(
            line(Empty, "Upgrades".hl ~ ", the strip under the row: each is bought once per unit in the Supply phase, the gold medal with XP (Experience) and the red circle with Munitions, the number on it being the price. Where the strip says OR, you pick one of them.".txt) ~
            t.upgrades./{ s =>
                line(gn(s.xp.?("xp").|("mun"), s.cost), (s.cost + " " + s.xp.?("XP").|("Munitions")).hlb ~ (s.times > 1).?(" (can be bought twice)".txt).|(Empty) ~ ": ".txt ~
                    s.options./(e => effectGlyph(e)./(x => x.split('+').$./(g).merge).|(Empty) ~ " " ~ e.elem ~ (effectText(e) != "").?((" — " + effectText(e)).txt).|(Empty)).join(game.bothSlot(t, s).?(" AND ").|(" OR ")) ~ game.bothSlot(t, s).?(" (one upgrade, both for its price)".txt).|(Empty))
            }.merge
        ).|(Empty) ~
        Div("Each unit can take 3 CP (Command Points) a round: 1 CP moves it a hex. It fires at the end of the round, in the Damage phase, at an enemy in range that your side can see (2 hexes, more with an eye symbol).".txt, styles.small)
    }

    // the heart of the Building Boards for a kind of unit (icon/)
    // the units that build an Emplacement for a faction, a Commander's (the Veteran Coastal Reserves) only once one is on the map
    def builders(t : UnitType, f : Faction) : $[UnitType] = {
        val l = t.builtBy.%(_.faction == f)
        l.%(b => b.commander.not || game.pos.keys.exists(_.utype == b)).some.|(l)
    }

    def squadInfo(u : Squad) : Elem = {
        val t = u.utype
        val f = u.faction
        val ups = game.bought.getOrElse(u, $[Bought]())./(_.effect)
        val h = game.pos.get(u)
        val passenger = game.isPassenger(u)
        def note(e : Elem) : Elem = Div(e, styles.small)
        def link(v : Squad) : Elem = OnClick(v, Span(v.elem, xlo.pointer, xstyles.outlined))

        val row = t.id + "-" + f.id
        val picture : Elem =
            // a plane is no Commander's (3rd printing Planes; 2026-12-05: its info showed the Commander's card)
            if (t.kind == Plane)
                Div(Image("token:" + row, styles.planeToken)) ~ Div(("Plane (3rd printing): unlocked once a game for 2 XP in the purchases, spawned for 2 Fuel").spn(styles.small))
            // a unit another builds, from the builder's row (the Flak Gun: "Construct Flak Gun" on the Sturmpioneers' strip; 2026-12-14,
            // tapping one showed the whole OKW HQ board)
            else if (Meta.boardRows.has(row) && t.builtBy.any)
                Div(Image("row:" + row, Meta.rowParts.has(row).?(styles.unitRowPart).|(styles.unitRow))) ~
                    Div(("Built by the " + builders(t, f)./(_.name).mkString(" or ") + " (Building Board: Tier " + t.tier + ", " + Tiers.name(f, t.tier) + ")").spn(styles.small))
            else if (Meta.boardRows.has(row))
                Div(Image("row:" + row, styles.unitRow)) ~ Div(("Building Board: Tier " + t.tier + ", " + Tiers.name(f, t.tier)).spn(styles.small))
            else if (t.commander && game.commanderOf.contains(f) && game.brigadeBrings(f, t).not)
                Div(Image(game.commanderOf(f).image, styles.unitCard)) ~ Div(("From the Commander " + game.commanderOf(f).name).spn(styles.small))
            else game.brigadeOf.get(f).%(b => game.brigadeBrings(f, t))./(b => Div(Image(b.image, styles.unitCard)) ~ Div(("From the Lost Brigade " + b.name).spn(styles.small))).|(
                Div(Image("board:" + Tiers.board(f, max(1, t.tier)), styles.unitCard)) ~ Div(("Building Board: Tier " + max(1, t.tier) + ", " + Tiers.name(f, max(1, t.tier))).spn(styles.small)))

        val where : Elem = h./{ x =>
            val terrain = game.ruined.contains(x).?(", in a Destroyed Building").|(game.inBuilding(x).?(", in a Building").|(""))
            Div("In " ~ x.name.hl ~ terrain.txt ~ game.smoke.contains(x).?(", in Smoke".txt).|(Empty) ~ Board.points.contains(x).?(", on a Control Point".txt).|(Empty))
        }.|(Div("Not on the map".txt))

        Div(u.elem ~ " " ~ ("(" + f.name + ")").spn(styles.small)) ~
        picture ~
        where ~
        // with the Building Boards' symbols (icon/; 2026-12-03)
        Div(Image("icon:" + heartColor(t.kind), styles.icon, "") ~ t.kind.elem ~ ", health " ~ game.health.get(u)./(_.hl).|(t.health.hl) ~ "/" ~ game.maxHealth(u).hl ~ ", " ~ Image("icon:range", styles.icon, "") ~ "range " ~ ((t.minRange > 1).??(t.minRange + "-") + game.rangeOf(u)).hl ~ ", " ~ Image("icon:sight", styles.icon, "") ~ "sight " ~ game.sightOf(u).hl ~
            (game.defenseOf(u) > 0).?(", ".txt ~ Image("icon:defense", styles.icon, "") ~ (game.defenseOf(u) + " Defense " + (game.defenseOf(u) > 1).?("Dice").|("Die")).txt).|(Empty) ~
            (game.speedOf(u) > 0).?(", ".txt ~ Image("icon:speed", styles.icon, "") ~ (game.speedOf(u) + " Speed " + (game.speedOf(u) > 1).?("Dice").|("Die")).txt).|(Empty)) ~
        Div("Attack " ~ game.attacksOf(u)./(a => a.icon ~ (game.full && game.fixedGun(u, a)).?("(fixed)".spn(styles.small)).|(Empty)).merge) ~
        // how a plane flies and fires (tactics/RULES.md, Planes and anti-air)
        (t.kind == Plane).?(
            t.alt.any.?(Div("Or, for " ~ "3 Munitions".hl ~ ", " ~ t.alt./(_.icon).merge ~ " (" ~ t.alt.num.hl ~ " " ~ t.alt.head.dmg.short ~ ") in place of its AI")).|(Empty) ~
            note("Flies forward only: each CP (or its Speed Die) takes it one hex, turning one hex side or not, or two hexes straight on, over Buildings, water, impassable lines and units, onto an empty hex. Fires forward only.".txt) ~
            note("Only AI from an enemy anti-air unit damages it (it rolls a Defense Die for each), and each hex it flies onto in an enemy anti-air unit's range deals it 1 damage. It never captures, neutralizes, retreats or assaults, and can't be assaulted.".txt)
        ).|(Empty) ~
        ups.any.?(Div("Upgrades: " ~ ups./(_.elem).comma)).|(Empty) ~
        game.freeEffects(u).diff(ups).any.?(Div("From the Commander: " ~ game.freeEffects(u).diff(ups)./(_.elem).comma)).|(Empty) ~
        // a transport and its passenger
        t.transport.?(game.passenger(u)./(p => Div(Image("status:transport", styles.icon, "") ~ "Carrying " ~ link(p) ~ " (tap for its info)")).|(
            game.carries(u).?(Div(Image("status:transport", styles.icon, "") ~ ("Transport: carries one " + t.is[TroopTransport].?("Vehicle or Infantry unit").|("Infantry unit") + ", empty now"))).|(Div(Image("status:transport", styles.icon, "") ~ "Transport, but carries no one now")))).|(Empty) ~
        game.carrier(u)./(v => Div(Image("status:transport", styles.icon, "") ~ "Aboard " ~ link(v) ~ " (tap for its info)") ~
            note("A passenger moves with its vehicle and can't be targeted, but is destroyed with it. It " ~ (game.weaponTeam(u).?("can't set up inside, so it doesn't fire").|("fires from inside")) ~
                ", and can't capture, Retreat, Assault or build. For 1 CP it leaves to an empty hex next to the vehicle.")).|(Empty) ~
        // its state this round
        game.pinned.contains(u).?(Div(Image("icon:pinned", styles.icon) ~ "Pinned".hl ~ ": can't attack, neutralize or capture this round")).|(Empty) ~
        game.slowed.get(u).has(game.round).?(Div(Image("icon:slow", styles.icon) ~ "Slow".hl ~ ": " ~ game.cap(u).hl ~ " CP at most this round")).|(Empty) ~
        (game.setsUp(u) && passenger.not).?(Div(Image(game.setUp.contains(u).?("status:setup").|("icon:nofire"), styles.icon) ~ game.setUp.contains(u).?("Set up".hl ~ ": fires, can't move").|((t.kind == Emplacement).?("Not set up".hl ~ ": can't fire until it spends 1 CP to set up, facing one way (an Emplacement never moves)").|("Packed up".hl ~ ": moves, can't fire")))).|(Empty) ~
        game.facing.get(u)./(e => Div("Facing " ~ Facing.elem(e))).|(Empty) ~
        game.camouflaged(u).?(Div(Image("icon:camouflage", styles.icon) ~ "Camouflage".hl ~ ": seen only from next to it, or by a unit that spots Camouflage")).|(Empty) ~
        game.spotsCamo(u).?(Div(Image("icon:spots-camo", styles.icon) ~ "Spots Camouflage".hl)).|(Empty) ~
        game.reinforces(u).?(Div(Image("icon:reinforce", styles.icon) ~ "Reinforce".hl ~ ": heals the Infantry next to it in the Supply phase")).|(Empty) ~
        // Overwatch, explained where the player looks (2026-12-10, asked for: only the tutorial mentioned it)
        (game.full && t.machineGun && game.setsUp(u)).?(Div(Image("status:setup", styles.icon) ~ "Overwatch".hl ~ (": while set up, it deals 1 damage at once, with no save, to each enemy Infantry unit that moves onto a hex in its range, line of sight and Firing Arc" + game.arcFromFront.?(" (the cone starting at the hex in front, its own hex too)").|(" (its own hex too)") + ", every hex of a move counting; a Camouflaged unit only once spotted, a unit escorted by a Light Vehicle never").txt)).|(Empty) ~
        (t.wrenches > 0).?(Div(Image("icon:wrench", styles.icon) ~ "Wrench".hl ~ ": builds Sandbags" ~ game.full.?(", Barbed Wire and Tank Traps").|("") ~ " for 1 CP")).|(Empty) ~
        game.hasSplash(u).?(Div(Image("icon:splash", styles.icon) ~ "HE Splash".hl ~ ": its HE hits the target hex and every hex around it")).|(Empty) ~
        (game.full && t.retreatPoint).?(Div("Retreat Point".hl ~ ": Infantry may Retreat to the hexes next to it")).|(Empty) ~
        game.retreating.contains(u).?(Div(Image("status:retreat", styles.icon) ~ "Retreating".hl)).|(Empty) ~
        game.stance.contains(u).?(Div("Defensive Stance".hl ~ ": Heavy Cover this round")).|(Empty) ~
        game.noFire.contains(u).?(Div("No-Fire Capture mode".hl ~ ": captures, doesn't fire (1 CP to switch back)")).|(Empty) ~
        u.utype.strafing.?(Div("Strafing Fire".hl ~ ": its damage may also go, in full, to a second unit next to its target")).|(Empty) ~
        (u.utype.tierBuilding > 0).?(Div("Tier Building".hl ~ ": its Tier's units may spawn next to it, with Slow (Double Slow if already Slow) their first round")).|(Empty) ~
        game.hullDown.contains(u).?(Div(Image("icon:defense", styles.icon) ~ "Hull Down".hl ~ ": 2 Defense Dice until it moves")).|(Empty) ~
        game.assaults.get(u)./(d => Div("Assaulting " ~ d.elem)).|(Empty) ~
        h.%(_ => game.defAssaults.contains(u))./(x => Div(("Assaulting the " + game.defenseName(u, x) + " in ").txt ~ x.elem ~ ": it holds the hex if that is destroyed this Damage Phase, else falls back".txt)).|(Empty) ~
        (h.any && game.cp.getOrElse(u, 0) > 0).?(note(("Spent " + game.cp(u) + " CP this round").txt)).|(Empty) ~
        blitzLine(u) ~
        Div(rowLegend(u), styles.legend)
    }

    // Blitz Cubes (3rd printing): the orange cubes on a unit, in its info, with the rules a tap away (2026-12-15, asked for)
    def blitzLink(e : Elem) : Elem = OnClick("blitz-info", Span(e, xlo.pointer, styles.tappable))

    def blitzLine(u : Squad) : Elem = {
        val n = game.blitzing.??(game.blitz.getOrElse(u, 0))
        (n > 0).?(Div(Image("icon:cube-blitz", styles.icon, "") ~ blitzLink((n + " orange Blitz Cube" + (n > 1).??("s")).hl) ~
            (": at most " + math.max(0, (game.rangers(u)).?(4).|(3) - game.slowOf(u) - n) + " CP a round from next round while " + (n > 1).?("they stay").|("it stays") +
                ". At the start of a Damage Phase you may take one off, but then this unit doesn't attack in that Damage Phase (tap for the rules).").txt)).|(Empty)
    }

    // the Blitz Cubes rules, as Bad Crow's 3rd printing sheet gives them, and the units carrying orange cubes now
    def blitzRules : Elem = {
        val carrying = game.blitz.%{ case (u, n) => n > 0 && game.pos.contains(u) }.toList.sortBy(_._1.faction.name)
        Div(Div(Image("icon:cube-blitz", styles.icon, "") ~ " Blitz Cubes".hlb, styles.title) ~
            Div("From Bad Crow's \"3rd printing balance changes\" sheet, a setup toggle in the 3rd printing section. On the table they are plain orange wooden cubes; here each unit carrying any shows an orange cube and their count beside its health.".txt) ~
            Div("Using them".hlb) ~
            Div("In your team's first turn of each round you may spend up to 3 orange cubes instead of your turn's regular CP (they are the same 3 cubes, not 3 more).".txt) ~
            Div("Each orange cube moves one unit up to 2 hexes, through an occupied hex onto an empty one, as two regular moves would. A Heavy Vehicle goes straight ahead, keeping its facing. Overwatch fires as usual.".txt) ~
            Div("It also counts as 1 CP on that unit this round, so the unit can still spend its other CP this round.".txt) ~
            Div("It can't build Battlefield Defenses, set up, pack up, deploy, or pay for a Commander ability.".txt) ~
            Div("Afterwards".hlb) ~
            Div("Orange cubes stay on the unit after the Maneuver Phase: they aren't cleaned up like the regular CP cubes.".txt) ~
            Div("Each one takes 1 CP off what the unit may spend in later rounds: with 1 it may spend 2, with 3 none at all.".txt) ~
            Div("At the start of each Damage Phase, before pins, each player may take one orange cube off each of its units that carry any. A unit that has a cube taken off doesn't attack in that Damage Phase.".txt) ~
            carrying.any.?(Div("On the map now".hlb) ~ carrying./{ case (u, n) => Div(Image("icon:cube-blitz", styles.icon, "") ~ (n + " ").txt ~ OnClick(u, Span(u.elem, xlo.pointer)) ~ (" in " + game.pos(u).name).txt) }.merge).|(Div("No unit carries an orange cube now.".txt)),
            styles.legend)
    }

    override def onClick(a : Any) = a @@ {
        case "swap-names" =>
            showFactions = showFactions.not
            updateStatus()

        case ("notifications", Some(f : Faction)) =>
            shown = $
            showNotifications($(f))

        case ("notifications", None) =>
            shown = $
            showNotifications(game.setup)

        case ("board", f : Faction) =>
            val e = (game.setup.dropWhile(_ != f).drop(1) ++ game.setup).head
            showOverlay(overlayScrollX(Div(f.elem ~ " Building Boards " ~ OnClick(("board", e), Span(("(" + e.name + "'s)").txt, styles.small, xlo.pointer))) ~
                1.to(3)./(t => Div(Image("board:" + Tiers.board(f, t), styles.boardImg) ~ Div(("Tier " + t + ", " + Tiers.name(f, t) + (t > 1).??(" (unlock: " + Tiers.cost(t).mp + " Manpower, " + Tiers.cost(t).fuel + " Fuel)") + (t <= game.states(f).tier).?(" - unlocked").|("")).txt))).merge), onClick)

        // what the VPs are, how many end the game and where they come from (2026-12-04, asked for: tapping the VPs in a player panel)
        case ("vp", f : Faction) =>
            val p = game.states(f)
            val team = game.teamGame.?(game.teams(game.team(f)))
            showOverlay(overlayScrollX(Div(Div(f.elem ~ " " ~ VP.icon ~ " Victory Points".txt, styles.title) ~
                Div(team./(t => "The team " + t./(_.name).mkString(", ") + " has " + game.teamVP(game.team(f)) + " VP together, " + f.name + " " + p.stock(VP) + ".").|(f.name + " has " + p.stock(VP) + " VP.").txt) ~
                Div(("The game ends when " + game.teamGame.?("a team").|("a player") + " reaches " + game.endVP + " VP, checked in the Supply Phase" + game.teamGame.??(" (teammates' VPs count together, 3 more than the game length)") + ". The most VP wins.").txt) ~
                Div("Where they come from".hlb) ~
                Div(("Each Supply Phase: 1 for each Victory Point Control Point held (" + game.income(f, VP) + " for " + f.name + " next).").txt) ~
                Div(game.freeForAll.?("Each enemy unit destroyed: 1 to every player who damaged it that Damage Phase.").|("Each enemy unit destroyed: 1 to " + game.teamGame.?("the other team").|("the other player") + ".").txt) ~
                Div(("At the end: 3 more to the " + game.teamGame.?("team").|("player") + " holding the most Victory Point Control Points (none on a tie).").txt) ~
                team./(t => Div("Who brought in what".hlb) ~ t./{ e =>
                    val s = game.states(e)
                    def from(k : String) = s.vpFrom.getOrElse(k, 0)
                    val other = s.stock(VP) - from("points") - from("kills") - from("bonus")
                    val parts = $(("from Control Points", from("points")), ("for enemy units destroyed", from("kills")), ("for the most VP Control Points", from("bonus")), ("from other effects", other)).filter(_._2 != 0)
                    Div(Image("emblem:" + e.id, styles.token) ~ " " ~ Span(resources.getName(e)./(n => n + " (" + e.name + ")").|(e.name)).styled(e) ~
                        (": " + s.stock(VP) + " VP" + parts.any.??(" (" + parts./{ case (w, n) => n + " " + w }.mkString(", ") + ")") + ", " + game.income(e, VP) + " next Supply Phase").txt)
                }.merge).|(Empty), styles.legend)), onClick)

        // the two teams of a team game, each under its marker, with the marker art's credit (2026-12-17)
        case "teams" =>
            showOverlay(overlayScrollX(Div(Div("Teams".hlb, styles.title) ~
                game.teams./(t => Div(Image("status:" + SideOption.marker(game.axisSide(t.head)), styles.teamMarkerLarge, SideOption.name(game.axisSide(t.head))) ~
                    Div(SideOption.name(game.axisSide(t.head)).hlb ~ (" (" + game.teamVP(game.team(t.head)) + " VP)").txt) ~
                    t./(f => Div(Image("emblem:" + f.id, styles.token) ~ " " ~ Span(resources.getName(f)./(n => n + " (" + f.name + ")").|(f.name)).styled(f))).merge, styles.teamBlock)).merge ~
                Div(("Team markers: \"Faction symbols (allies & axis)\" by jreijonen, OpenGameArt.org, CC-BY 3.0.").txt, styles.small), styles.legend)), onClick)

        case u : Squad =>
            showOverlay(overlayScrollX(squadInfo(u)), onClick)

        // the Damage Die, what each roll is for and how its faces count (2026-12-06, asked for: tapping the dice in the game info box)
        case "watch-toggle" =>
            showWatch = showWatch.not
            updateStatus()

        case "ranges-toggle" =>
            showRanges = showRanges.not
            tappedUnit = None
            updateStatus()

        case "dice-info" =>
            def face(f : Face, what : String) = Div(f.elem ~ " " ~ f.name.hlb ~ (" (" + f.color + "): " + what).txt)
            // the last roll again, with what it came to for each unit (2026-12-07, asked for: in this window, not in the box)
            val last = game.lastRollGroups.any.?(Div("The last roll".hlb) ~
                game.lastRollGroups./{ case (who, x, out) => Div(who ~ x.any.?(": ".txt ~ x./(_.elem).merge).|(Empty) ~ (out != Empty).?(Div(out, styles.rollOutcome)).|(Empty)) }.merge).|(Empty)
            showOverlay(overlayScrollX(Div(Div("The Damage Die".hlb, styles.title) ~ last ~
                Div("The game info box shows the dice of the latest roll, a line for each who rolled them: at the start, each team's first player roll; in a Damage Phase, each faction's HE dice, then each target's Defense Dice, under the unit's name. Only the color of a face counts; the symbol on it is just its name.".txt) ~
                Div(Tutorial.damageDie ~ ": an animated walkthrough of one roll, face by face and unit by unit.".txt) ~
                Div("The six faces".hlb) ~
                face(FaceHE, "green, a crit: 2 for an HE die, 1 saved for a Defense Die.") ~
                game.secondEditionDie.not.?(face(FaceSpeed, "green, the same as the High Explosive face (the Tabletop Simulator die this game was started with; the 2nd edition die's running man is black).")).|(Empty) ~
                face(FaceAI, "black, a hit: 1 for an HE die, 1 saved for a Defense Die.") ~
                face(FaceAP, "black, the same as the Anti-Infantry face.") ~
                game.secondEditionDie.?(face(FaceRunner, "black, the same as the Anti-Infantry face.")).|(Empty) ~
                face(FaceFlame, "red, a miss: nothing for an HE die, nothing saved for a Defense Die.") ~
                face(FaceSpent, "red, the same as the Flame face.") ~
                Div("Why the dice are rolled".hlb) ~
                Div("First player: at the start, each team rolls three dice. The most green faces goes first, then the most black; a tie rolls again.".txt) ~
                Div("High Explosive (HE): a unit with an HE attack puts a die on its target for each HE it has, and the roll decides how much damage it does: a green die is 2, a black die 1, a red die nothing. HE splash and Commander strikes roll the same way.".txt) ~
                Div("Defense Dice: after the HE dice, each target rolls one Defense Die for each die it resists (its Defense Matrix), plus Cover, Frontal Armor, Buildings and its Defense upgrades. Each green or black face saves 1 damage; red saves nothing. Flame damage can't be saved at all.".txt) ~
                Div("The log says, for each target, which attacker put which dice on it and gives the sum, \"hits - saved = damage\".".txt) ~
                Div("Under \"The last roll\" at the top, each faction's HE dice say how many hits they are worth, and each target says what the roll came to for it: the hits it took (its attackers' dice and HE), how many its Defense Dice saved, the damage it takes and the health it has left, or destroyed.".txt), styles.legend)), onClick)

        // from the unit info and the Icons, or from the log, where the line's action number comes first
        case "blitz-info" | $("blitz-info") =>
            showOverlay(overlayScrollX(blitzRules), onClick)

        case "map-info" =>
            showOverlay(overlayScrollX(Div(mapInfo ~ roundSteps, styles.legend)), onClick)

        case ("bot-info", f : Faction) =>
            showOverlay(overlayScrollX(botInfo(f)), onClick)

        // a player's Commander card (or the three drawn), its tiers marked as unlocked
        case ("commander", f : Faction) =>
            val l = game.commanderOf.get(f).$ ++ game.commanderOf.get(f).none.??(game.drawn.getOrElse(f, $[Commander]()))
            def card(c : Commander) = Div(Image(c.image, styles.boardImg)) ~ Div(c.elem) ~ c.tiers.zipWithIndex./{ case (t, i) =>
                val on = game.commanderOf.get(f).has(c) && i < game.tiersOf.getOrElse(f, 0)
                Div((on.?("✔ ").|("") + t.xp + " XP" + (t.needs > 0).??(", Tier " + t.needs)).spn(styles.small) ~ " " ~ t.ability.elem ~ ": " ~ t.ability.text.txt)
            }.merge
            showOverlay(overlayScrollX(Div(f.elem ~ " Commander" ~ (l.num > 1).?((" (" + l.num + " drawn, one to take)").txt).|(Empty)) ~ l./(card).merge ~
                (game.tiersOf.getOrElse(f, 0) >= 4).?(Div("All tiers unlocked: 2 XP trade for 1 Manpower, Munitions or Fuel in the purchases.".txt)).|(Empty)), onClick)

        // a player's Lost Brigade (or the three drawn)
        case ("brigade", f : Faction) =>
            val l = game.brigadeOf.get(f).$ ++ game.brigadeOf.get(f).none.??(game.brigadesDrawn.getOrElse(f, $[Brigade]()))
            def card(b : Brigade) = Div(Image(b.image, styles.boardImg)) ~ Div(b.elem ~ " " ~ ("(" + b.xp + " XP)").spn(styles.small) ~ ": " ~ b.text.txt)
            showOverlay(overlayScrollX(Div(f.elem ~ " Lost Brigade" ~ (l.num > 1).?((" (" + l.num + " drawn, one to pick)").txt).|(Empty)) ~ l./(card).merge), onClick)

        case "legend" =>
            def line(i : Elem, s : String) = Div(i ~ " " ~ s.txt)
            showOverlay(overlayScrollX(Div("Icons".hlb) ~ Div(
                Res.points./(r => line(r.icon, r.name + ": stockpile, and income each round")).merge ~
                line(XP.icon, "Experience: 1 a round, 1 for each enemy unit you hurt, 1 for each of your units lost") ~
                $(AI, AP, HE, Flame)./(d => line(d.icon, d.name + " damage")).merge ~
                line($("heart-g", "heart-y", "heart-r", "heart-p")./(h => Image("icon:" + h, styles.icon)).merge, "Health, under each unit: what it has left of its most; the heart green for Infantry, yellow for Light Vehicles, red for Heavy Vehicles, purple for Emplacements") ~
                line("🟨".txt, "CP, beside the health in the Maneuver Phase: how many more the unit may take this round (3, 4 for Ranger Riflemen, one less with Slow), grayed out at 0") ~
                line(Image("face:facespeed", styles.icon), "Speed Dice, beside the CP: free moves the unit may still take this round, before any CP (the Spent face once used)") ~
                game.blitzing.?(Div(Image("icon:cube-blitz", styles.icon) ~ " " ~ blitzLink("Blitz Cubes".hl) ~ ": the orange cubes on the unit, each a move of up to 2 hexes it made in a first turn; each takes a CP off what it may spend in later rounds until taken off at the start of a Damage Phase (tap for the rules)".txt)).|(Empty) ~
                line(Image("icon:pinned", styles.icon), "Pinned (by a machine gun): can't attack, neutralize or capture this round") ~
                line(Image("status:setup", styles.icon), "Set up: the weapon team can fire, not move") ~
                line(Image("icon:nofire", styles.icon), "Packed up: the weapon team can move, not fire (the boards' Weapon Team mark: it must set up to fire)") ~
                line(Image("icon:slow", styles.icon), "Slow: one CP less this round") ~
                line(Image("status:transport", styles.icon, ""), "Transport (the Building Boards' icon): on a vehicle, it carries an Infantry unit, drawn small on it; tap the vehicle for its passenger") ~
                line(Image("icon:range", styles.icon), "Attack Ranges (the crosshair heading the units table, then tap a unit): a strong tint with a solid line where all of the unit's attack dice reach, a pale tint with a dashed line where only some do (outside a fixed gun's arc, beyond the close-range dice's hex, over a Building or Smoke for its indirect dice); the crossed-out eye on a hex nobody on its team sees, or with a Camouflaged enemy not yet spotted, so it needs a spotter there first; only a dashed outline, no tint, while it can't fire (pinned, packed up, ...), all round a packed-up unit") ~
                game.full.?(
                    line(Image("status:retreat", styles.icon), "Retreating: moves up to six hexes toward a Retreat Point (a Spawn Area hex, or next to the Major), and can't attack, spot, capture or spend CP until the round ends there") ~
                    line("➤".txt, "Facing: the arrow out of the token; the side a Heavy Vehicle or set-up Weapon Team faces; " + (if (game.heavyArcFromFront) "a Weapon Team, Emplacement or fixed gun fires only into the cone that starts at the hex in front of it (only that hex at distance 1, widening 60° either side beyond), which is also a Heavy Vehicle's Frontal Armor" else if (game.arcFromFront) "a Weapon Team, Emplacement or fixed gun fires only into the cone that starts at the hex in front of it (only that hex at distance 1, widening 60° either side beyond); a Heavy Vehicle's fixed guns and Frontal Armor use the 120° in front of its own hex" else "a Weapon Team, and a fixed gun, fires only into the 120° in front, which is also a Heavy Vehicle's Frontal Armor") + " (2 Defense Dice against AP from there)") ~
                    line(Image("status:setup", styles.icon), "Overwatch: a set-up machine gun deals 1 damage at once, with no save, to each enemy Infantry unit moving onto a hex in its range, line of sight (Buildings and Smoke block it) and Firing Arc, every hex of a move counting (a Camouflaged unit only once spotted); the eye under the Attack Ranges crosshair on the units table hatches those hexes for every set-up machine gun at once, and with Planes the anti-air symbol, in its faction's color, on each hex an anti-air unit's Overwatch reaches (a Plane entering it takes 1 damage)") ~
                    line(Image("icon:splash", styles.icon), "HE Splash: the HE dice hit every unit the attacker's team sees in the target hex and around it, allies too")
                ).|(Empty) ~
                line(Image("status:" + flagOf(US), styles.icon), "Control Point held (hold the flag button in the game info box, or the F key, to bring every Control Point and flag to the front, glowing)") ~
                // the Building Boards' other symbols, used in the log, menus and unit info (2026-12-03)
                Div("Building Board symbols".hlb) ~
                line(Image("icon:he-indirect", styles.icon), "Indirect High Explosive: fired over Buildings") ~
                line(Image("icon:range", styles.icon), "Range: one target for each hex it fires") ~
                line(Image("icon:sight", styles.icon), "Sight: how far the unit sees (an eye on an upgrade, 1 hex more)") ~
                line(Image("icon:defense", styles.icon), "Defense Die: one more die to block damage") ~
                line(Image("icon:speed", styles.icon), "Speed Die: a free move each round") ~
                line(Image("icon:wrench", styles.icon), "Wrench: builds defenses for 1 CP and repairs a vehicle next to it in the Supply phase") ~
                line(Image("icon:capture", styles.icon), "Capture: a vehicle that can capture Control Points") ~
                line(Image("icon:reinforce", styles.icon), "Reinforce: heals the Infantry next to it in the Supply phase") ~
                line(Image("icon:veteran", styles.icon), "Veteran: an upgrade that makes the unit Reinforce") ~
                line(Image("icon:camouflage", styles.icon), "Camouflage: seen only from right next to it") ~
                line(Image("icon:spots-camo", styles.icon), "Spots Camouflage: sees Camouflaged enemies") ~
                line(Image("icon:health-up", styles.icon), "More health") ~
                line(Image("icon:range-up", styles.icon) ~ Image("icon:sight-range", styles.icon), "More range; more sight and range") ~
                line(Image("icon:antiair", styles.icon), "Anti-air: may fire at planes") ~
                line(Image("icon:turreted", styles.icon) ~ Image("icon:fixed", styles.icon), "A turret, firing any way; a fixed gun, firing ahead") ~
                line(Image("icon:no-bldg", styles.icon) ~ Image("icon:no-trans", styles.icon), "Can't set up in Buildings; can't set up in a transport") ~
                line(XP.icon, "The gold medal: an upgrade bought with Experience; the red Munitions circle: one bought with Munitions") ~
                Div("Hex colors".hlb) ~
                game.setup./(f => line(Image("hex-spawn-" + f.id, styles.icon), "Spawn Area of the " + f.name + " (tinted in its color): where its units come onto the map" + game.full.??(", and its Retreat Points"))).merge ~
                line(Image("hex-select-line", styles.icon), "Outlined pale yellow: a hex you can pick for the choice on offer (doubled for the one you point at or the one the log line names)") ~
                line(Image("hex-target-line", styles.icon), "Outlined red: a unit you can attack, or the damage already assigned (fainter for the hexes an HE Splash also hits)") ~
                line("⬛".txt, "Ringed black (printed on the map): a Building") ~
                line("🟪".txt, "Ringed purple (printed on the map, or drawn darkened once destroyed): a Destroyed Building") ~
                game.full.?(
                    line(Image("icon:pip-1", styles.icon), "A Pip Die on a damaged Building: the health it has left of 2 (4 for a Bunker), as the rulebook tracks it with a Pip Die; HE and Flame damage it, and at 0 it becomes a Destroyed Building, ringed purple, and nothing repairs it") ~
                    line("⬜".txt, "Filled white: Smoke, which blocks sight") ~
                    line("🟥".txt, "Filled red: a Commander's strike still to come") ~
                    line("🟦".txt, "Filled blue: the hexes a Recon Sweep shows")
                ).|(Empty) ~
                Div("Yellow lines are Light Cover (1 Defense Die), green ones Heavy Cover (2), for Infantry in the hex when an attack crosses them. Infantry in a Building gets 3 Defense Dice, in a Destroyed Building 1. Red lines and water ringed in red can't be crossed. Buildings block sight and fire, except indirect fire.".txt) ~
                game.full.?(Div(("Full Game Rules: tank traps (the map's, and the steel hedgehogs units build) keep Vehicles out of their hex, barbed wire (a coil across the hex) keeps Infantry out, and two damage to the hex destroys what was built" + game.defenseAssaults.??("; a unit may Assault an empty hex that only barbed wire or a tank trap keeps it out of, holding it if that is destroyed in the Damage Phase (the map's tank traps never are, so a Vehicle assaulting one always falls back, but fires from there meanwhile)") + "; a Building has 2 health against HE and Flame and becomes a Destroyed Building (darkened); a unit moving into an enemy's hex Assaults it; a set-up machine gun deals 1 Overwatch damage to enemy Infantry moving onto a hex in its arc.").txt)).|(Empty), styles.legend)), onClick)

        case TutorialLessonView(n) =>
            showOverlay(overlayScrollX(tutorialLesson(n)).onClick, onClick)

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

    val tutorialTipsKey = "tactics.tutorial-tips-hidden"

    def tutorialTipsHidden : Boolean = try { hrf.web.Local.get(tutorialTipsKey, "") == "yes" } catch { case _ : Throwable => false }

    def hideTutorialTips(hide : Boolean) {
        try { hrf.web.Local.set(tutorialTipsKey, hide.?("yes").|("")) } catch { case _ : Throwable => }
        if (lastThen != null) ask(lastSelf, lastActions, lastThen)
    }

    // The tip for the choices offered (Tutorial.tip), or what the bot is doing, above the choices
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
        val ii = currentGame.info($, self, aa)
        // a unit's menu open (its moves, all with the unit right after the faction): its info, as tapping it on the map picks its moves
        val menu = aa./(_.unwrap).%(_.is[UnitMenuAction].not).collect { case a : Product if a.productArity > 1 => a.productElement(1) }.collect { case u : Squad => u }.distinct
        ii.any.??($(ZOption(Empty, Break)) ++ convertActions(self.of[Faction], ii)) ++
            menu.single./(u => ZBasic(Break ~ Break, ("About " ~ u.elem).hh, () => { onClick(u) }).copy(clear = false)).$ ++
            tutorial.$(ZBasic(Break ~ Break, "Tutorial Lessons".hh, () => { onClick(TutorialLessonView(Tutorial.firstLesson(game))) }).copy(clear = false)) ++
            (tutorial && tutorialTipsHidden && currentGame.isOver.not).$(ZBasic(Break, "Show tutorial tips".hh, () => { hideTutorialTips(false) }).copy(clear = false)) ++
            $(ZBasic(Break ~ Break, "Building Boards".hh, () => { onClick(("board", self.|(game.setup.head))) }).copy(clear = false)) ++
            $(ZBasic(Break ~ Break, "Icons".hh, () => { onClick("legend") }).copy(clear = false)) ++
            (currentGame.isOver && hrf.HRF.flag("replay").not).$(
                ZBasic(Break ~ Break ~ Break, "Save Replay As File".hh, () => {
                    showOverlay(overlayScrollX("Saving Replay...".hl.div).onClick, null)

                    callbacks.saveReplay {
                        overlayPane.invis()
                        overlayPane.clear()
                    }
                }).copy(clear = false)
            ) ++
            $(ZBasic(Break ~ Break, "Notifications".spn, () => { onClick("notifications", self) }).copy(clear = false)).%(_ => self.any || game.isOver) ++
            $(ZBasic(Break ~ Break, "Interface".spn, () => { callbacks.editSettings { updateStatus() } }).copy(clear = false)) ++
            $(ZBasic(Break ~ Break, "Notes".spn, () => { callbacks.notes() }).copy(clear = false)).%(_ => callbacks.canNotes) ++
            $(ZBasic(Break ~ Break, "Report a Bug".spn, () => { callbacks.reportBug() }).copy(clear = false)).%(_ => callbacks.canReportBug) ++
            $(ZBasic(Break ~ Break, "Main Menu".spn, () => { callbacks.returnToTitle() }).copy(clear = false)).%(_ => callbacks.canReturnToTitle) ++
            $(ZBasic(Break ~ Break, "My Online Games".spn, () => { callbacks.myGames() }).copy(clear = false)).%(_ => callbacks.canMyGames) ++
            // "Resign", last: ends an online game for everyone, the player losing (Callbacks.resign; 2026-12-11)
            $(ZBasic(Break ~ Break, "Resign".spn, () => { callbacks.resign(currentGame) }).copy(clear = false)).%(_ => callbacks.canResign)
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
        viewer = self.single
        lastActions = $
        lastThen = null

        showNotifications(self)

        super.wait(self, factions, message)
    }

    // (from five: a unit's moves are lit on the map, and listed they pushed its other choices away)
    val foldFrom = 5
    var unfolded = false
    var folded = false
    var unfold : () => Unit = () => {}

    override def convertActions(faction : |[F], actions : $[UserAction], then : UserAction => Unit = null) : $[ZOption] = {
        val l = actions.%(a => a.unwrap.is[HexKey] && a.is[Unavailable].not && a.is[Hidden].not)

        val fold = then != null && unfolded.not && l./(_.unwrap.as[HexKey].get.hex).distinct.num >= foldFrom

        if (then != null && fold != folded) {
            folded = fold
            drawMap()
        }

        if (fold.not)
            super.convertActions(faction, actions, then)
        else
            ZOption(Div(l.head.question(currentGame))(xlo.fullwidth), Div("Tap a highlighted hex on the map", xstyles.info, xstyles.xx, xstyles.thu, xlo.fullwidth)) ::
            ZOption(Div(l.head.question(currentGame))(xlo.fullwidth), OnClick(Div("Show the " ~ l.num.hl ~ " choices as a list", $(xstyles.choice, xstyles.xx, xstyles.thu, xlo.pointer, xlo.fullwidth) ++ faction./(f => elem.borders.get(f)).$)), _ => {
                unfolded = true
                unfold()
            }, false) ::
            super.convertActions(faction, actions.diff(l), then)
    }

    override def ask(faction : |[F], actions : $[UserAction], then : UserAction => Unit) {
        lastActions = actions
        lastThen = then
        viewer = faction
        listedHexes = $
        highlightHex = None
        unfolded = false
        unfold = () => ask2(faction, actions, then)

        showNotifications(faction.$)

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
        (unavailable).$(xstyles.unavailableText) ++
        (a @@ {
            case _ : Info => $(xstyles.info, xstyles.xx, xstyles.thu)
            case _ => $(xstyles.choice, xstyles.xx, xstyles.thu)
        }) ++
        (a @@ {
            case _ : Choice | _ : Cancel | _ : OnClickInfo => $(xlo.pointer)
            case _ => $()
        }) ++
        $(xlo.fullwidth) ++
        faction./(f => elem.borders.get(f)).$
    }
}
