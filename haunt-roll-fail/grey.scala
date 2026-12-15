package hrf.ui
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

import hrf.base._
import hrf.web._
import hrf.elem._
import hrf.html._
import hrf.meta._

import hrf.ui.sprites._

import org.scalajs.dom

import scalajs.js.timers.setTimeout

import scala.collection.mutable


trait GreyUI { gui : Gaming =>
    trait CanvasPane {
        def container : Container
        def draw() : Unit
    }

    abstract class CanvasPaneX(pane : Container, upscale : Int, touch : Touch)(implicit resources : Resources) extends CanvasPane {
        def container = pane
        def makeScene(reposition : Boolean) : |[Scene]

        var zoomBase = 0.0

        def zoom = math.pow(1.0007, zoomBase)

        var dX = 0.0
        var dY = 0.0

        var moveSpeedUp = 1.0

        def processTargetClick(target : $[Any], xy : XY) : Unit
        def processRightClick(target : $[Any], xy : XY) : Unit = {}
        def processHighlight(target : $[Any], xy : XY) : Unit

        var lastScene : |[Scene] = None

        def adjustCenterZoom() : Unit

        var moving = false
        var moved = false
        var movingFrom : |[XY] = None

        var zoomFrom : Double = 1.0
        var touchFrom : $[XY] = $

        val cachedBitmap = new hrf.canvas.CachedBitmap(pane.attach.parent)

        var lastInteraction = -1000

        def draw() {
            makeScene(hrf.HRF.uptime() - lastInteraction > 500).foreach { scene =>
                lastScene = |(scene)

                adjustCenterZoom()

                val bitmap = {
                    val width = cachedBitmap.node.clientWidth * dom.window.devicePixelRatio
                    val height = cachedBitmap.node.clientHeight * dom.window.devicePixelRatio

                    val b = cachedBitmap.get(width.~ * upscale, height.~ * upscale)

                    b.canvas.style.width = "100%"
                    b.canvas.style.height = "100%"
                    b.canvas.style.touchAction = "none"
                    b.canvas.style.pointerEvents = "none"

                    b
                }

                if (resources.images.incomplete.none)
                    scene.render(bitmap.context, bitmap.width, bitmap.height, zoom, dX, dY, touch)
            }

            if (resources.images.incomplete.any)
                setTimeout(min(25, resources.images.incomplete.num) * 20)(draw())

            resources.images.incomplete = $
        }

        pane.attach.parent.onpointerdown = (e) => {
            if (e.isPrimary) {
                val offsetX = e.offsetX * dom.window.devicePixelRatio
                val offsetY = e.offsetY * dom.window.devicePixelRatio

                val width = cachedBitmap.node.clientWidth * dom.window.devicePixelRatio * upscale
                val height = cachedBitmap.node.clientHeight * dom.window.devicePixelRatio * upscale

                lastScene.foreach { scene =>
                    pane.attach.parent.style.cursor = "grab"

                    val xy = scene.toSceneCoordinates(offsetX, offsetY, width.~, height.~, zoom, dX, dY)

                    processHighlight(scene.pick(xy), xy)

                    draw()

                    lastInteraction = hrf.HRF.uptime()

                    moving = true
                    moved = false
                    movingFrom = |(scene.toSceneCoordinates(offsetX, offsetY, width.~, height.~, zoom / moveSpeedUp, dX, dY))
                }
            }
        }

        pane.attach.parent.onpointermove = (e) => {
            if (e.isPrimary) {
                val offsetX = e.offsetX * dom.window.devicePixelRatio
                val offsetY = e.offsetY * dom.window.devicePixelRatio

                val width = cachedBitmap.node.clientWidth * dom.window.devicePixelRatio * upscale
                val height = cachedBitmap.node.clientHeight * dom.window.devicePixelRatio * upscale

                lastScene.foreach { scene =>
                    if (moving) {
                        val xy = scene.toSceneCoordinates(offsetX, offsetY, width.~, height.~, zoom / moveSpeedUp, 0, 0)

                        val movingTo = xy

                        dX = movingTo.x - movingFrom.get.x
                        dY = movingTo.y - movingFrom.get.y

                        moved = true
                    }
                    else {
                        pane.attach.parent.style.cursor = "default"

                        val xy = scene.toSceneCoordinates(offsetX, offsetY, width.~, height.~, zoom, dX, dY)

                        processHighlight(scene.pick(xy), xy)
                    }

                    draw()

                    lastInteraction = hrf.HRF.uptime()
                }
            }

        }

        pane.attach.parent.onpointerup = (e) => {
            if (e.isPrimary) {
                val offsetX = e.offsetX * dom.window.devicePixelRatio
                val offsetY = e.offsetY * dom.window.devicePixelRatio

                val width = cachedBitmap.node.clientWidth * dom.window.devicePixelRatio * upscale
                val height = cachedBitmap.node.clientHeight * dom.window.devicePixelRatio * upscale

                moving = false

                pane.attach.parent.style.cursor = "default"
            }
        }

        pane.attach.parent.onclick = (e) => {
            lastInteraction = hrf.HRF.uptime()

            val offsetX = e.offsetX * dom.window.devicePixelRatio
            val offsetY = e.offsetY * dom.window.devicePixelRatio

            val width = cachedBitmap.node.clientWidth * dom.window.devicePixelRatio * upscale
            val height = cachedBitmap.node.clientHeight * dom.window.devicePixelRatio * upscale

            lastScene.foreach { scene =>
                val xy = scene.toSceneCoordinates(offsetX, offsetY, width.~, height.~, zoom, dX, dY)

                if (moved.not)
                    processTargetClick(scene.pick(xy), xy)

                moving = false
                moved = false

                pane.attach.parent.style.cursor = "default"
            }
        }

        pane.attach.parent.onpointerout = (e) => {
            if (e.isPrimary) {
                moving = false
                moved = false

                pane.attach.parent.style.cursor = "default"
            }
        }

        pane.attach.parent.ontouchmove = (e) => {
            lastScene.foreach { scene =>
                val touchTo = e.targetTouches.iterator.$./(t => XY(t.clientX, t.clientY))

                def expanse(l : $[XY]) = {
                    val cx = l./(_.x).sum / l.num
                    val cy = l./(_.y).sum / l.num

                    math.sqrt(l./(p => (p.x - cx)*(p.x - cx) + (p.y - cy)*(p.y - cy)).sum)
                }

                if (touchTo.num != touchFrom.num) {
                    touchFrom = touchTo
                    zoomFrom = zoomBase
                }
                else {
                    if (expanse(touchTo) > 16)
                        zoomBase = zoomFrom - math.log(expanse(touchFrom) / expanse(touchTo)) / math.log(1.0007)

                    draw()

                    lastInteraction = hrf.HRF.uptime()
                }
            }
        }

        pane.attach.parent.ontouchstart = (e) => {
            touchFrom = e.targetTouches.iterator.$./(t => XY(t.clientX, t.clientY))
            zoomFrom = zoomBase
        }

        pane.attach.parent.onwheel = (e) => {
            lastScene.foreach { scene =>
                zoomBase += e.deltaY

                draw()

                lastInteraction = hrf.HRF.uptime()
            }
        }

        pane.attach.parent.oncontextmenu = (e) => {
            e.preventDefault()

            val offsetX = e.offsetX * dom.window.devicePixelRatio
            val offsetY = e.offsetY * dom.window.devicePixelRatio

            val width = cachedBitmap.node.clientWidth * dom.window.devicePixelRatio * upscale
            val height = cachedBitmap.node.clientHeight * dom.window.devicePixelRatio * upscale

            lastScene.foreach { scene =>
                val xy = scene.toSceneCoordinates(offsetX, offsetY, width.~, height.~, zoom, dX, dY)

                if (moved.not)
                    processRightClick(scene.pick(xy), xy)

                moving = false
                moved = false

                pane.attach.parent.style.cursor = "default"
            }
        }

        // A board (Arcs' map) takes the shared pinch, wheel and drag (PanZoom, below), in place of the handlers above,
        // which other panes keep (Arcs' court scrolls with the wheel)
        def panZoom : Boolean = false
        def zoomMin : Double = 0
        def zoomMax : Double = 990

        if (panZoom)
            new PanZoom(pane.attach.parent) {
                def zoomBase = CanvasPaneX.this.zoomBase
                def zoomBase_=(z : Double) { CanvasPaneX.this.zoomBase = z }
                def dX = CanvasPaneX.this.dX
                def dX_=(d : Double) { CanvasPaneX.this.dX = d }
                def dY = CanvasPaneX.this.dY
                def dY_=(d : Double) { CanvasPaneX.this.dY = d }

                def zoomMin = CanvasPaneX.this.zoomMin
                def zoomMax = CanvasPaneX.this.zoomMax

                def scene(c : XY, zoom : Double, dx : Double, dy : Double) : |[XY] = lastScene./{ scene =>
                    val r = node.getBoundingClientRect()
                    val k = dom.window.devicePixelRatio
                    scene.toSceneCoordinates((c.x - r.left) * k, (c.y - r.top) * k, (cachedBitmap.node.clientWidth * k * upscale).~, (cachedBitmap.node.clientHeight * k * upscale).~, zoom, dx, dy)
                }

                def redraw() { draw() }

                def pick(c : XY)(f : ($[Any], XY) => Unit) = scene(c, zoom, dX, dY).foreach { xy => lastScene.foreach(s => f(s.pick(xy), xy)) }

                def tap(c : XY) { lastInteraction = hrf.HRF.uptime() ; pick(c)(processTargetClick) }
                override def hover(c : XY) { pick(c)(processHighlight) ; draw() }
                override def press(c : XY) { pick(c)(processHighlight) ; draw() }
                override def interacted() { lastInteraction = hrf.HRF.uptime() }
            }.attach()
    }

    trait GUI extends GameUI {
        val uir : ElementAttachmentPoint
        val resources : Resources

        def img(s : ImageId) = resources.images.get(s.id)

        def randomTip() : |[Elem] = None


        var panes = Map[String, Container]()

        def newAbstractPane(name : String, e : Elem) : Container = {
            val c = uir.appendContainer(e, resources)
            panes += name -> c
            c
        }

        def newOuterPane(name : String, e : Elem) : Container = newAbstractPane(name, Div(Div(e, xstyles.unselectable, xstyles.outer), xstyles.pane))
        def newPane(name : String, e : Elem, styles : Style*) : Container = newOuterPane(name, Div(e, xstyles.inner +: styles.$))

        def newCanvasPane(name : String, upscale : Int)(doDraw : hrf.canvas.Bitmap => Unit) : CanvasPane = {
            val pane : Container = newPane(name, Content)

            val cachedBitmap = new hrf.canvas.CachedBitmap(pane.attach.parent)

            new CanvasPane {
                def container = pane
                def draw() {
                    val bitmap = {
                        val width = cachedBitmap.node.clientWidth * dom.window.devicePixelRatio
                        val height = cachedBitmap.node.clientHeight * dom.window.devicePixelRatio

                        val b = cachedBitmap.get(width.~ * upscale, height.~ * upscale)

                        b.canvas.style.width = "100%"
                        b.canvas.style.height = "100%"
                        b.canvas.style.touchAction = "none"
                        b.canvas.style.pointerEvents = "none"

                        b
                    }

                    doDraw(bitmap)
                }
            }
        }

        val actionPane = newPane("action", Content.div(xlo.column)(xlo.fullheight), xstyles.pane.action)
        val logDiv = newPane("log", Div(Div(Div(Empty, xstyles.halfcharline) ~ Content ~ Div(Empty, xstyles.halfcharline), xstyles.logblurhor), xstyles.logblur), xstyles.pane.log)

        val preDiv = actionPane.attach.appendContainer(Content.div(xlo.fullwidth)(xlo.flexhcenter), resources)
        val actDiv = actionPane.attach.appendContainer(Content.div(xlo.fullwidth)(xlo.flexhcenter), resources)
        val swDiv = actionPane.attach.appendContainer(Content.div(xlo.fullwidth)(xlo.flexhcenter), resources)
        val postDiv = actionPane.attach.appendContainer(Content.div(xlo.fullwidth)(xlo.flexhcenter), resources)

        val preasker = new NewAsker(preDiv, resources.images.get)
        val asker = new NewAsker(actDiv, resources.images.get, Some("Actions"))
        val swasker = new NewAsker(swDiv, resources.images.get)
        val postasker = new NewAsker(postDiv, resources.images.get)

        val logger = new LazyLogger(logDiv.attach)

        val undoPane = newPane("undo", Content.div(xlo.column)(xlo.fullheight), xstyles.pane.action)
        undoPane.invis()

        val undoAsker = new NewAsker(undoPane.attach.appendContainer(Content.div(xlo.flexhcenter)(xlo.fullwidth), resources), resources.images.get)

        val settingsPane = newPane("settings", Content.div(xlo.column)(xlo.fullheight), xstyles.pane.action)
        settingsPane.invis()

        val settingsAsker = new NewAsker(settingsPane.attach.appendContainer(Content.div(xlo.flexhcenter)(xlo.fullwidth)(xstyles.bottomPadding), resources), resources.images.get)

        def overlayScroll(e : Elem) =
            Div(
                Div(
                    Div(e,
                    xstyles.middleScrollIn),
                xstyles.middleScrollOut),
            xstyles.unselectable, xstyles.inner, xstyles.pane.action)

        def overlayFit(e : Elem) =
            Div(
                Div(
                    Div(e,
                    xstyles.middleScrollInFit),
                xstyles.middleScrollOut),
            xstyles.unselectable, xstyles.inner)

        val settingsKey : String

        def layoutKey : String

        def layouter : hrf.ui.again.Layouter

        object prevLayout {
            var panes : $[PanePlacement] = $
            var width : Int = 1
            var height : Int = 1
        }

        object newLayout {
            var width : Int = 1
            var height : Int = 1
        }

        def layout(width : Int, height : Int)(onLayout : $[PanePlacement] => Unit) {
            val panes = hrf.HRF.paramList("panes")

            if (panes.any) {
                onLayout($)

                val ll = layouter.layouts./(l => l.copy(panes = l.panes.%(l => panes.has(l.name)))).%(l => panes.diff(l.panes./(_.name)).none)

                hrf.ui.again.Layouter(ll, layouter.process : _*).get(width, height)(new hrf.Quants(500, 200, () => true).continue) { lr =>
                    +++(lr.panes)

                    val result = lr.panes./(p => PanePlacement(p.name, Rect(p.x, p.y, p.width, p.height), Some(lr.fontSize)))

                    onLayout(result)
                }

                return
            }

            val key = settingsKey + "." + "layout-" + layoutKey + "." + width + "x" + height

            newLayout.width = width
            newLayout.height = height

            hrf.serialize.DefaultSerialize.parseExpression(hrf.web.Local.get(key, "[]")) @@ {
                case Some(l : $[_]) if hrf.HRF.flag("relayout").not && l.any && l.all(_.is[PanePlacement]) => onLayout(l./~(_.as[PanePlacement]))
                case _ =>
                    onLayout(prevLayout.panes./(p => p.copy(
                        rect = Rect(
                            p.rect.x * width /\/ prevLayout.width,
                            p.rect.y * height /\/ prevLayout.height,
                            p.rect.width * width /\/ prevLayout.width,
                            p.rect.height * height /\/ prevLayout.height,
                        ),
                        fontSize = p.fontSize./(_ * (width * height) / (prevLayout.width * prevLayout.height))
                    )))

                    setTimeout(1) {
                        layouter.get(width, height)(new hrf.Quants(500, 200, () => newLayout.width == width && newLayout.height == height).continue) { lr =>
                            val result = lr.panes./(p => PanePlacement(p.name, Rect(p.x, p.y, p.width, p.height), Some(lr.fontSize)))

                            if (newLayout.width == width && newLayout.height == height) {

                                prevLayout.panes = result
                                prevLayout.width = width
                                prevLayout.height = height

                                onLayout(result)
                            }

                            if (hrf.HRF.flag("shrink").not)
                                hrf.web.Local.set(key, hrf.serialize.DefaultSerialize.write(result))
                        }
                    } : Unit
            }
        }


        def factionElem(f : F) : Elem

        case object NoDesc extends UndoDescriptor {
            def elem(count : Int) = Empty
        }

        case class AnotherUndoDesc(initiators : $[F]) extends UndoDescriptor {
            def elem(count : Int) = ("undo" + (count > 1).??("s")).hl ~ " by " ~ initiators./(factionElem).comma
        }

        case class ActionByDesc(self : F) extends UndoDescriptor {
            def elem(count : Int) = ("action" + (count > 1).??("s") + " by ") ~ factionElem(self)
        }

        case class OwnActionDesc(self : F) extends UndoDescriptor {
            def elem(count : Int) = ("own action" + (count > 1).??("s"))
        }

        case class TextDesc(text : String) extends UndoDescriptor {
            def elem(count : Int) = (text + (count > 1).??("s")).spn
        }

        case class WarningDesc(text : String) extends UndoDescriptor {
            def elem(count : Int) = (text + (count > 1).??("s")).styled(xstyles.warning)
        }

        def describeActionForUndo(a : ExternalAction, self : Option[F]) : $[UndoDescriptor] = $(
            a.unwrap @@ {
                case UndoAction(initiators : $[F], _, _) => AnotherUndoDesc(initiators)
                case _ : RolledAction[_] => WarningDesc("dice roll")
                case _ : Rolled2Action[_, _] => WarningDesc("dice roll")
                case _ : Rolled3Action[_, _, _] => WarningDesc("dice roll")
                case _ : ShuffledAction[_] => WarningDesc("shuffle")
                case _ : Shuffled2Action[_, _] => WarningDesc("shuffle")
                case _ : Shuffled3Action[_, _, _] => WarningDesc("shuffle")
                case _ : RandomAction[_] => WarningDesc("random selection")
                case _ : Random2Action[_, _] => WarningDesc("random selection")
                case _ : Random3Action[_, _, _] => WarningDesc("random selection")
                case a : FactionAction if self.has(a.self).not => ActionByDesc(a.self)
                case a : FactionAction if self.has(a.self) => OwnActionDesc(a.self)
                case a => NoDesc
            }
        ).but(NoDesc)

        def replayMenu(n : Int, playing : Boolean, speed : Int, skip : Boolean, speeds : $[(String, Int)], targets : $[(Elem, Int)], prev : () => Unit, next : () => Unit, jump : Int => Unit, play : () => Unit, pause : () => Unit, setSpeed : Int => Unit, setSkip : Boolean => Unit, cancel : () => Unit) {
            actionPane.invis()
            settingsPane.invis()
            undoPane.vis()

            undoAsker.scrollIfNeeded()

            val g = ("Replay".hl ~ " Action #".spn ~ n.hlb).div ~ HorizontalBreak

            undoAsker.zask((
                $(
                    ZBasic(g, "<".hlb, () => {
                        prev()
                    }, ZBasic.choice ++ $(xstyles.shorter)),
                ) ++
                $(if (playing)
                    ZBasic(g, "Pause".hl, () => {
                        pause()
                    }, ZBasic.choice ++ $(xstyles.short))
                else
                    ZBasic(g, "Play".hl, () => {
                        play()
                    }, ZBasic.choice ++ $(xstyles.short))
                ) ++
                $(
                    ZBasic(g, ">".hlb, () => {
                        next()
                    }, ZBasic.choice ++ $(xstyles.shorter)),
                ) ++
                speeds./((s, n) => ZBasic("Speed" ~ HorizontalBreak, (n == speed).?(s.hlb).|(s.txt), () => setSpeed(n), ZBasic.choice ++ $(xstyles.shorter))) ++
                targets./((e, n) => ZBasic("Jump To", e, () => jump(n))) ++
                // $(
                //     ZBasic("Alternative timelines", skip.?("Skip".hlb).|("Skip".txt), () => setSkip(true), ZBasic.choice ++ $()),
                //     ZBasic("Alternative timelines", skip.not.?("Enter".hlb).|("Enter".txt), () => setSkip(false), ZBasic.choice ++ $()),
                // ) ++
                $(
                    ZBasic("", "Exit", () => {
                        undoPane.invis()
                        actionPane.vis()
                        cancel()
                    })
                )
            )./(_.copy(clear = false)))(resources)
        }

        def rewindX(n : Int, description : () => Elem, undo : () => Unit, replay : () => Unit, cancel : () => Unit) {
            actionPane.invis()
            settingsPane.invis()
            undoPane.vis()

            undoAsker.scrollIfNeeded()

            val g = "Game state after".spn.div ~ " ".pre ~ n.hlb ~ " ".pre ~ "actions".spn.div

            def top() {
                undoAsker.zask($(
                    ZBasic(g, "Replay".hh, () => {
                        undoPane.invis()
                        actionPane.vis()
                        replay()
                    }),
                    ZBasic(" ", "Undo".styled(xstyles.warning), () => {
                        undoAsker.zask(
                            $(ZBasic(("Undo " ~ description()).div, "Confirm".styled(xstyles.error), () => {
                                undoPane.invis()
                                actionPane.vis()
                                undoing()
                                setTimeout(0) { undo() }
                                ()
                            }),
                            ZBasic("", "Cancel", () => {
                                top()
                            }))
                        )(resources)
                    }),
                    ZBasic("", "Back", () => {
                        undoPane.invis()
                        actionPane.vis()
                        cancel()
                    })
                ))(resources)
            }

            top()
        }

        // Why "Undo to here" isn't offered for the state after n actions (a game's undo rules); None offers it
        def undoBlocked(n : Int, actions : $[ExternalAction]) : |[Elem] = None

        // Whether "Undo to here" stops at another person's move (a game's Ranked games; Marzaus on Discord, northgard-feedback,
        // 2026-12-10: undo only one's own moves, then asked for every game). Northgard does it in its own undoBlocked
        def undoOwnMovesOnly : Boolean = false

        // what a seat's moves are recorded as: the seat itself, or the faction it drafted (Root's Advanced Setup)
        def seatSelves(p : F) : $[Any] = $(p)

        // true when an action after the first n, not undone since, was made by a seat a person plays elsewhere (remotes, set by
        // the runner: online seats not on this device; bots, automatic steps and the seats played here don't count)
        def othersMovedAfter(n : Int, actions : $[ExternalAction]) : Boolean = {
            val theirs : Set[Any] = remotes./~(seatSelves).toSet

            val undone : Set[Int] = actions.zipWithIndex./~{ case (a, j) => a.unwrap match {
                case UndoAction(_, _, t) => t.until(j).$
                case _ => $
            } }.toSet

            theirs.nonEmpty && actions.zipWithIndex.drop(n).exists { case (a, i) =>
                undone.contains(i).not && (a.unwrap match {
                    case a : FactionAction => theirs.contains(a.self)
                    case _ => false
                })
            }
        }

        // true when a card was drawn from a face-down pile between the two states (a game's Ranked games, with undoOwnMovesOnly;
        // Garrett, 2026-12-10); Root and Northgard check their own piles in their undoBlocked
        def drewHidden(before : G, now : G) : Boolean = false

        // the same games' Ranked games don't go back past a die roll, a shuffle or a random pick either (an OracleAction; Garrett,
        // 2026-12-10), as Northgard's and Root's already didn't in their own undoBlocked
        def undoRefused(n : Int, actions : $[ExternalAction]) : |[Elem] =
            undoBlocked(n, actions)
                .orElse((undoOwnMovesOnly && actions.drop(n).exists(_.unwrap.is[OracleAction])).?("Ranked game: ".hl ~ "can't go back past a die roll, a shuffle or a random pick"))
                .orElse((undoOwnMovesOnly && overrideGame.exists(before => drewHidden(before, currentGame))).?("Ranked game: ".hl ~ "can't go back past a card drawn from a face-down deck"))
                .orElse((undoOwnMovesOnly && othersMovedAfter(n, actions)).?("Ranked game: ".hl ~ "can't go back past another player's move"))

        override def rewind(n : Int, actions : $[ExternalAction], speed : Option[Int], latest : () => Unit, undoTo : (Int, Int) => Unit, playback : Int => Unit) {
            actionPane.invis()
            settingsPane.invis()
            undoPane.vis()

            undoAsker.scrollIfNeeded()

            val g = "Game state after".spn.div ~ " ".pre ~ n.hlb ~ " ".pre ~ "actions".spn.div

            // Where "Undo to here" goes: the state after n actions, or, when the game's undo rules refuse that, the earliest state
            // after it they allow, so a player can always go back as far as the rules let them (Garrett, 2026-12-14: in Northgard's
            // Limited undo the log line before his Feast was another clan's, with that clan's last recorded steps after it, so no line
            // let him take back the card he had just played). That is the state right after the random picks recorded next (the
            // log line tapped was written before them: "stole a card from" is logged before the card is picked at random, so the
            // state between the steal and the next move had no line, and a recruit right after a steal couldn't be undone; Wind
            // versus Betrayal, 2026-12-02), or right after another player's last move. Never past an undo that went back before it,
            // nor to the latest state. None when nothing may be undone
            val target : |[Int] =
                if (undoRefused(n, actions).none)
                    |(n)
                else {
                    def crossed(t : Int) = actions.drop(t).exists {
                        case UndoAction(_, _, back) => back < t
                        case _ => false
                    }

                    // the rules refuse fewer states the later they are (fewer rolls, draws and other players' moves after them), so the
                    // earliest allowed one is found by halving, each state looked at rebuilt (stateAfter), as the rules may
                    // look at it (a card drawn since)
                    val viewed = overrideGame

                    def allowed(t : Int) : Boolean = {
                        overrideGame = stateAfter(t).orElse(viewed)

                        try undoRefused(t, actions).none
                        finally overrideGame = viewed
                    }

                    var lo = n
                    var hi = actions.num
                    while (hi - lo > 1) {
                        val mid = (lo + hi) / 2
                        if (allowed(mid))
                            hi = mid
                        else
                            lo = mid
                    }

                    (hi < actions.num && crossed(hi).not && movesIn(hi, actions.num) > 0 && allowed(hi)).?(hi)
                }

            // the random picks right after n are all that was skipped
            val keepsRoll = target.exists(t => t > n && actions.drop(n).take(t - n).forall(_.unwrap.is[OracleAction]))

            def top() {
                undoAsker.zask($(
                    ZBasic(g, "Replay from here".hh, () => {
                        playback(hrf.HRF.paramInt("replay-speed").|(300))
                        top()
                    })
                ) ++ target.%(_ > n).%(_ => keepsRoll.not)./(_ => ZBasic(g, undoRefused(n, actions).get.div)).$ ++ $(
                    target./(t => ZBasic(g, (t > n).?(keepsRoll.?("Undo to here (keeping the roll or random pick)").|("Undo as far back as allowed")).|("Undo to here").styled(xstyles.warning), () => {
                        val dd = actions.drop(t)./~(describeActionForUndo(_, None))
                        val m = movesIn(t, actions.num).max(1)
                        val ee = (dd.distinct.num > 1).?(", including ").|((dd.distinct.num > 0).?(", namely ").|("")).spn ~ dd.distinct./(d => (dd.count(d) > 3).?("multiple ".spn) ~ d.elem(dd.count(d))).join(", ")

                        undoAsker.zask(
                            $(ZBasic(("Undo " ~ m.hl ~ " action".s(m) ~ ee).div, "Confirm".styled(xstyles.error), () => {
                                undoPane.invis()
                                actionPane.vis()
                                undoing()
                                setTimeout(0) { undoTo(t, actions.num) }
                                ()
                            }),
                            ZBasic("", "Cancel", () => {
                                top()
                            }))
                        )(resources)
                    })).|(ZBasic(g, undoRefused(n, actions).get.div)),
                    ZBasic(g, "Back", () => {
                        undoPane.invis()
                        actionPane.vis()
                        latest()
                    })
                ) ++ info(lastSelf || (game.as[arcs.Game]./~(_.current)).as[|[F]].get, $))(resources)
            }

            top()
        }

        override def stopRewind() {
            undoPane.invis()
            actionPane.vis()
        }

        var lastSelf : |[F] = None

        def info(self : |[F], aa : $[UserAction]) : $[ZOption] = $

        def preinfo(self : |[F], aa : $[UserAction]) : $[ZOption] = $

        def ask(faction : |[F], actions : $[UserAction], then : UserAction => Unit) {
            lastSelf = faction

            asker.scrollIfNeeded()

            preasker.zask(preinfo(faction, actions))(resources)
            asker.zask(convertActions(faction, actions, then))(resources)
            postasker.zask(info(faction, actions))(resources)

            hideSwitches()
        }

        def wait(self : $[F], factions : $[F], message : Elem) {
            lastSelf = self.single

            val m = message // (message != Empty).?(message).|("z... z... z...".txt)

            if (factions.any) {
                // A spectator never gets choices, so say why first (a player who opened the Spectator link by mistake)
                val spectating = (hrf.HRF.spectator && self.none && hrf.Resigned.note.none).$(ZOption(Div("Spectating".hl)(xlo.fullwidth), Div("You are watching this game as a spectator and can't make moves. To play, open your own player link.", ZBasic.info)(xlo.fullwidth)))

                val waiting = spectating ++ factions.any.$(ZOption(Div("Waiting for " ~ convertDesc(factions./(f => factionElem(f)).comma).apply(game))(xlo.fullwidth), Div(m, ZBasic.info)(xlo.fullwidth)))

                preasker.zask(preinfo(self.single, $))(resources)
                asker.zask(waiting)(resources)
                postasker.zask(info(self.single, $))(resources)
            }

            drawSwitches(self)
        }

        val allSwitches : $[hrf.meta.GameOption] = $

        def switchesFor(f : F) : $[hrf.meta.GameOption] = $

        def switchesOn(f : F) : $[hrf.meta.GameOption] = $

        def enableSwitch(f : F, s : hrf.meta.GameOption) {}

        def disableSwitch(f : F, s : hrf.meta.GameOption) {}

        var switchesSelf = $[F]()

        def drawSwitches(self : $[F]) {
            switchesSelf = self
            redrawSwitches()
        }

        def redrawSwitches() {
            if (game.isOver)
                return hideSwitches()

            val sw = switchesSelf./~{ f =>
                val l = switchesFor(f)

                allSwitches.diff(l).intersect(switchesOn(f)).foreach { s => disableSwitch(f, s) }

                l./(s => ZBasic((Break ~ factionElem(f) ~ " Off Turn Actions").div, switchesOn(f).has(s).?(s.valueOn).|(s.valueOff), () => {
                    switchesOn(f).has(s).?(disableSwitch(f, s)).|(enableSwitch(f, s))
                    redrawSwitches()
                }, switchesOn(f).has(s).?(ZBasic.choice).|(ZBasic.info) ++ switchesOn(f).has(s).$(xstyles.optionOn) ++ $(xstyles.optionE)))
            }
            swasker.zask(sw)(resources)
        }

        def hideSwitches() {
            swasker.zask($)(resources)
        }

        def undoing() {
            val zw = $(ZOption(Div("Undoing...")(xlo.fullwidth), Div(Text("z... z... z..."), ZBasic.info)(xlo.fullwidth)))

            preasker.zask($)(resources)
            asker.zask(zw)(resources)
            swasker.zask($)(resources)
            postasker.zask($)(resources)
        }

        def onClick(a : Any) {}

        def styleAction(faction : Option[F], actions : $[UserAction], a : UserAction, unavailable : Boolean, view : |[Any]) : $[Style] = Nil

        def fixActionElem(e : Elem) : Elem = e

        def convertActions(faction : Option[F], actions : $[UserAction], then : UserAction => Unit = null) : $[ZOption] = {
            actions./~{ a =>
                def q = {
                    val q = fixActionElem(a.question(currentGame))
                    (q == Empty).?(q).|(Div(q)(xlo.fullwidth))
                }

                def o = fixActionElem(a.option(currentGame)) ~ (a @@ {
                    case UnavailableReasonAction(a, reason) if reason != "" => reason.startsWith("|").?(Break).|(SpaceSpan) ~ Span(Text("(" + reason.substring(reason.startsWith("|").??(1)) + ")"), xstyles.smaller85)
                    case _ => Empty
                })

                def wrap(e : Elem) = a match {
                    case a : ElemWrap => a.wrap(currentGame)(e)
                    case _ if o == Empty => Empty
                    case _ => e
                }

                a @@ {
                    case u : Unavailable => (u.action, true)
                    case a => (a, false)
                } @@ { case (a, unavailable) =>

                    val view = a @@? {
                        case a : ViewObject[_] => Some(a.obj)
                        case _ => None
                    }

                    def ss = styleAction(faction, actions, a, unavailable, view)

                    def clear = a match {
                        case _ : NoClear => false
                        case _ => true
                    }

                    a match {
                        case a : Hidden => None

                        case a : OnClickInfo              => Some(ZOption(q, wrap(OnClick(Div(o, ss))), _ => { onClick(a.param) }, clear))
                        case a : Info                     => Some(ZOption(q, wrap(        Div(o, ss))))
                        case a if unavailable             => Some(ZOption(q, wrap(        Div(o, ss))))

                        case a if then == null => None

                        case a : Extra[_]                 => Some(ZOption(q, wrap(Div(o, ss)), s => {
                            val v = a.fromAny(s)./~(v => a.validate(v).?(v))
                            if (v.any)
                                then(a.update(v.get))
                            else
                                throw new Error("invalid extra value")
                        }, clear))
                        case a                            => Some(ZOption(q, wrap(OnOverOut(OnClick(Div(o, ss)))), _ => then(a), clear, _ => { updateHighlight(Some(a)) }, _ => { updateHighlight(None) } ))
                    }

                }
            }
        }

        def alog(e : Elem, n : Int, onClick : Any => Unit, delayed : Boolean = false) : LazyBlock = {
            val line = e == DottedLine || e == SingleLine || e == DoubleLine

            val fs = hrf.elem.FigureSpace.toString

            logger.alog(OnClick(n, Hint("Action #" + n, (line.not.?((fs + fs).pre) ~ e ~ line.not.?(fs.pre)).div(xstyles.hanging))), onClick, delayed)(resources)
        }

        def blog() : Container = {
            logger.blog()(resources)
        }

        // A fixed bar across the bottom of the window with the standard buttons (Notifications, Interface, Report a Bug,
        // Main Menu, My Online Games, Resign), the game's own buttons staying in the action pane: a game opts in by giving
        // its pane here and filling it (Cyclades, asked for on Discord, 2026-12-15). The panes are laid out in the height
        // above it. None: no bar, as before
        def menuBarPane : |[Container] = None

        def menuBarHeight(height : Int) : Int = menuBarPane.any.??(math.max(34, math.min(48, (height * 0.055).round.toInt)))

        def resize() {
            val width = dom.window.innerWidth.~
            val bar = menuBarHeight(dom.window.innerHeight.~)
            val height = dom.window.innerHeight.~ - bar

            layout(width, height) { l =>
                l.foreach { case PanePlacement(name, rect, fontSize) =>
                    val c = panes(name)
                    c.show()
                    c.node.style.left = rect.x + "px"
                    c.node.style.top = rect.y + "px"
                    c.node.style.width = rect.width + "px"
                    c.node.style.height = rect.height + "px"
                    fontSize.foreach { fontSize =>
                        c.node.style.fontSize = (fontSize * 3612 / height) + "%"
                    }
                }

                panes.keys.$.diff(l./(_.name)).foreach { name => panes(name).hide() }

                menuBarPane.foreach { c =>
                    c.show()
                    c.node.style.left = "0px"
                    c.node.style.top = height + "px"
                    c.node.style.width = width + "px"
                    c.node.style.height = bar + "px"
                    c.node.style.fontSize = (bar * 0.3).round + "px"
                }

                updateStatus()

                if (l.any)
                    if (dom.document.getElementById("backgroun-clouds") != null)
                        dom.document.getElementById("backgroun-clouds").remove()
            }
        }

        def start() {
            resize()

            dom.window.onresize = e => resize()
        }
    }
}


// Pan and zoom on a board, the same in every game (asked for on 2026-12-08: pinch on phones, wheel or trackpad on computers,
// no buttons; Northgard's own handlers, made shared): dragging (a mouse or one finger) pans, the wheel zooms around the cursor
// (a trackpad pinch comes as a wheel event with Ctrl held), and two fingers pinch-zoom and pan together. The view is the game
// UI's own state (zoomBase, a power of 1.0007, and dX, dY), so a reload always starts from the default view.
// `scene` turns a screen point (client coordinates) into board coordinates for a zoom and offset; a tap that didn't drag or
// pinch goes to `tap`, a mouse moving over the board to `hover`, and a press to `press`
abstract class PanZoom(val node : dom.html.Element) {
    def zoomBase : Double
    def zoomBase_=(z : Double) : Unit
    def dX : Double
    def dX_=(d : Double) : Unit
    def dY : Double
    def dY_=(d : Double) : Unit

    def zoomMin : Double
    def zoomMax : Double

    def zoom = math.pow(1.0007, zoomBase)

    def scene(c : XY, zoom : Double, dx : Double, dy : Double) : Option[XY]
    def redraw() : Unit
    def tap(c : XY) : Unit
    def hover(c : XY) : Unit = {}
    def press(c : XY) : Unit = {}
    def interacted() : Unit = {}

    // Change the zoom keeping the board point under `from` under `to`
    def zoomAt(from : XY, to : XY, base : Double) {
        scene(from, zoom, dX, dY).foreach { p =>
            zoomBase = math.max(zoomMin, math.min(zoomMax, base))
            scene(to, zoom, 0, 0).foreach { q =>
                dX = q.x - p.x
                dY = q.y - p.y
            }
        }
        interacted()
        redraw()
    }

    val pointers = scala.collection.mutable.Map[Double, XY]()

    var down : Option[XY] = None
    var grabbed : Option[XY] = None
    var dragged = false

    def center = XY(pointers.values.map(_.x).sum / pointers.size, pointers.values.map(_.y).sum / pointers.size)
    def spread = { val c = center ; pointers.values.map(p => math.sqrt((p.x - c.x) * (p.x - c.x) + (p.y - c.y) * (p.y - c.y))).sum / pointers.size }

    def regrab() {
        grabbed = if (pointers.size == 1) scene(pointers.values.head, zoom, dX, dY) else None
    }

    def attach() {
        // the board takes every touch, so a pinch on it never zooms the page
        node.style.touchAction = "none"

        node.onpointerdown = (e : dom.PointerEvent) => {
            val c = XY(e.clientX, e.clientY)
            pointers(e.pointerId) = c

            // keep getting the moves and the release when the pointer leaves the board
            try { node.setPointerCapture(e.pointerId) } catch { case _ : Throwable => }

            if (pointers.size == 1) {
                down = Some(c)
                dragged = false
                press(c)
            }
            else
                dragged = true

            regrab()
        }

        node.onpointermove = (e : dom.PointerEvent) => {
            val c = XY(e.clientX, e.clientY)

            if (pointers.contains(e.pointerId)) {
                val before = (center, spread)

                pointers(e.pointerId) = c

                if (pointers.size == 1) {
                    if (down.exists(d => math.abs(d.x - c.x) + math.abs(d.y - c.y) > 6))
                        dragged = true

                    if (dragged) {
                        grabbed.foreach { g =>
                            scene(c, zoom, 0, 0).foreach { q =>
                                dX = q.x - g.x
                                dY = q.y - g.y
                            }
                        }

                        node.style.cursor = "grabbing"

                        interacted()
                        redraw()
                    }
                }
                else {
                    val (c0, s0) = before
                    val s1 = spread

                    if (s0 > 8 && s1 > 8)
                        zoomAt(c0, center, zoomBase + math.log(s1 / s0) / math.log(1.0007))
                }
            }
            else
            if (e.pointerType == "mouse")
                hover(c)
        }

        def release(e : dom.PointerEvent) {
            pointers.remove(e.pointerId)

            if (pointers.isEmpty) {
                down = None
                node.style.cursor = "default"
            }

            regrab()
        }

        node.onpointerup = (e : dom.PointerEvent) => release(e)
        node.onpointercancel = (e : dom.PointerEvent) => release(e)
        node.onpointerout = null

        // a click that ended a drag or a pinch doesn't pick anything
        node.onclick = (e : dom.MouseEvent) => {
            if (dragged.not)
                tap(XY(e.clientX, e.clientY))

            dragged = false
        }

        node.ontouchstart = null
        node.ontouchmove = (e : dom.TouchEvent) => e.preventDefault()

        // wheel up zooms in; a trackpad pinch comes as a wheel event with Ctrl held
        node.onwheel = (e : dom.WheelEvent) => {
            e.preventDefault()

            val lines = if (e.deltaMode == 1) 40.0 else if (e.deltaMode == 2) 800.0 else 1.0
            val k = if (e.ctrlKey) 8.0 else 1.0
            val c = XY(e.clientX, e.clientY)

            zoomAt(c, c, zoomBase - math.max(-300.0, math.min(300.0, e.deltaY * lines * k)))
        }
    }

}
