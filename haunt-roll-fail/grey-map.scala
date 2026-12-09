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

import hrf.canvas._

import hrf.ui.sprites._



import org.scalajs.dom

import scalajs.js.timers.setTimeout

import scala.collection.mutable


trait GreyMapUI extends GreyUI { self : Gaming =>
    trait MapGUI extends GUI {
        // def img(s : ImageId) = resources.images.get(s.id)

        val mapSmall = newPane("map-small", Content)
        val overlayPane = newOuterPane("map-small-overlay", Content)
        overlayPane.invis()
        overlayPane.attach.parent.parentElement.style.zIndex = "300"

        var lastScene : |[Scene] = None

        val mapBitmap = new CachedBitmap(mapSmall.attach.parent)
        val upscale = 2 / 2

        var zoomBase = 0.0

        def zoom = math.pow(1.0007, zoomBase)

        var dX = 0.0
        var dY = 0.0

        def processTargetClick(target : $[Any], xy : XY) : Unit
        def processRightClick(target : $[Any], xy : XY) : Unit
        def processHighlight(target : $[Any], xy : XY) : Unit

        def makeScene() : |[Scene]

        def adjustCenterZoomX() {
        }

        def drawMap() {
            makeScene().foreach { scene =>
                lastScene = |(scene)

                adjustCenterZoomX()

                val bitmap = {
                    val width = mapBitmap.node.clientWidth * dom.window.devicePixelRatio
                    val height = mapBitmap.node.clientHeight * dom.window.devicePixelRatio

                    val b = mapBitmap.get(width.~ * upscale, height.~ * upscale)

                    b.canvas.style.width = "100%"
                    b.canvas.style.height = "100%"

                    b.canvas.style.touchAction = "none"
                    b.canvas.style.pointerEvents = "none"

                    // b.canvas.parentElement.style.touchAction = "none"
                    // b.canvas.parentElement.style.pointerEvents = "none"

                    b
                }

                if (resources.images.incomplete.none)
                    scene.render(bitmap.context, bitmap.width, bitmap.height, zoom, dX, dY, Inside)
            }

            if (resources.images.incomplete.any)
                setTimeout(min(25, resources.images.incomplete.num) * 20)(drawMap())

            resources.images.incomplete = $
        }

        // The board's zoom range (zoomBase, a power of 1.0007); adjustCenterZoomX clamps it too. 0 is the whole board fitting its pane, so zooming all the way out is the reset (Northgard goes further)
        def zoomMin : Double = 0
        def zoomMax : Double = 990

        // Pinch, wheel and drag on the board (PanZoom in grey.scala), the same in every game
        object mapControl extends PanZoom(mapSmall.attach.parent) {
            def zoomBase = MapGUI.this.zoomBase
            def zoomBase_=(z : Double) { MapGUI.this.zoomBase = z }
            def dX = MapGUI.this.dX
            def dX_=(d : Double) { MapGUI.this.dX = d }
            def dY = MapGUI.this.dY
            def dY_=(d : Double) { MapGUI.this.dY = d }

            def zoomMin = MapGUI.this.zoomMin
            def zoomMax = MapGUI.this.zoomMax

            def scene(c : XY, zoom : Double, dx : Double, dy : Double) : |[XY] = lastScene./{ scene =>
                val r = node.getBoundingClientRect()
                val k = dom.window.devicePixelRatio
                scene.toSceneCoordinates((c.x - r.left) * k, (c.y - r.top) * k, (node.clientWidth * k * upscale).~, (node.clientHeight * k * upscale).~, zoom, dx, dy)
            }

            def redraw() { drawMap() }

            def pick(c : XY)(f : ($[Any], XY) => Unit) = scene(c, zoom, dX, dY).foreach { xy => lastScene.foreach(s => f(s.pick(xy), xy)) }

            def tap(c : XY) { pick(c)(processTargetClick) }
            override def hover(c : XY) { pick(c)(processHighlight) }
            override def press(c : XY) { pick(c)(processHighlight) }
        }

        mapControl.attach()

        def moved = mapControl.dragged

        mapSmall.attach.parent.oncontextmenu = (e) => {
            e.preventDefault()

            val offsetX = e.offsetX * dom.window.devicePixelRatio
            val offsetY = e.offsetY * dom.window.devicePixelRatio

            val width = mapBitmap.node.clientWidth * dom.window.devicePixelRatio * upscale
            val height = mapBitmap.node.clientHeight * dom.window.devicePixelRatio * upscale

            lastScene.foreach { scene =>
                val xy = scene.toSceneCoordinates(offsetX, offsetY, width.~, height.~, zoom, dX, dY)

                if (moved.not)
                    processRightClick(scene.pick(xy), xy)
            }
        }
    }
}

