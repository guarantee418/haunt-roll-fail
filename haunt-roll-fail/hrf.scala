package hrf
//
//
//
//
import hrf.colmat._
import hrf.compute._
// import hrf.logger._
//
//
//
//

import hrf.elem._
import hrf.html._
import hrf.meta._
import hrf.web._
import hrf.base._
import hrf.ui._
import hrf.loader._
import hrf.options._
import hrf.quine._

import org.scalajs.dom

import scalajs.js.timers.setTimeout
import scalajs.js.Dynamic

import scala.collection.mutable


object HRF {
    val version = BuildInfo.version

    // Images are kept in Cache Storage under this name and never refetched, so bump it whenever an image
    // changes in place (same file name), or browsers keep showing the old one
    val imageDataVersion = "as-of-2026-12-18-coh-thumbs"

    def now() = new scalajs.js.Date()

    val startAt = now()

    def uptime() : Int = (now().getTime() - startAt.getTime()).toInt

    val defaultGlyph = getElem("icon").asInstanceOf[dom.html.Link].href

    // The tab's icon. Safari (iPad and Mac) keeps the first icon it saw and ignores a later change to the link's href, and
    // won't take a blob: URL or a WebP picture, so each picture is turned once into a 64x64 PNG data URL and put in a new
    // <link> that replaces the old one (2026-12-01: only the drop ever showed on an iPad).
    private var glyphShown = ""
    private val glyphPng = mutable.Map[String, String]()

    def glyph(s : String) : Unit = if (s != glyphShown) {
        glyphShown = s

        if (s.startsWith("data:"))
            setIcon(s)
        else
        glyphPng.get(s) match {
            case Some(png) => setIcon(png)
            case None =>
                val img = dom.document.createElement("img").asInstanceOf[dom.html.Image]
                img.onload = (_ : dom.Event) => {
                    val png = try {
                        val c = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
                        c.width = 64
                        c.height = 64
                        val k = math.min(64.0 / img.naturalWidth.max(1), 64.0 / img.naturalHeight.max(1))
                        val w = img.naturalWidth * k
                        val h = img.naturalHeight * k
                        c.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D].drawImage(img, (64 - w) / 2, (64 - h) / 2, w, h)
                        c.toDataURL("image/png")
                    }
                    catch { case _ : Throwable => s }
                    glyphPng(s) = png
                    if (glyphShown == s)
                        setIcon(png)
                }
                img.addEventListener("error", (_ : dom.Event) => {
                    glyphPng(s) = s
                    if (glyphShown == s)
                        setIcon(s)
                })
                img.src = s
        }
    }

    private def setIcon(href : String) {
        val old = getElem("icon")
        val link = dom.document.createElement("link").asInstanceOf[dom.html.Link]
        link.id = "icon"
        link.rel = "icon"
        link.`type` = "image/png"
        link.href = href
        old.parentNode.replaceChild(link, old)
    }

    val imageCache = new CachedBlobImageLoader("hrf-image-cache-" + imageDataVersion)

    // Drop the image caches of older versions (Cache Storage is only there in secure contexts)
    // (a webview whose Cache Storage throws or never answers mustn't stop the page: hrf.loader.CacheGuard)
    scala.util.Try(dom.window.caches.toOption).toOption.flatten.foreach { caches =>
        scala.util.Try(caches.keys().`then`[Null]({ names : scalajs.js.Array[String] =>
            names.filter(n => n.startsWith("hrf-image-cache-") && n != "hrf-image-cache-" + imageDataVersion).foreach(n => caches.delete(n))
            null
        } : scalajs.js.Function1[scalajs.js.Array[String], scalajs.js.|[Null, scalajs.js.Thenable[Null]]], hrf.loader.CacheGuard.reject(())))
    }
    val stringCache = new CachedStringLoader("hrf-page-cache")
    val stringLoader = StringLoader

    private val settings = getElem("settings").?

    def hash = dom.window.location.hash.drop(1)
    val search = dom.window.location.search.drop(1)

    private def cookieParam(p : String) = web.getCookie("hrf-param-" + p)
    private def settingsParam(p : String) = settings./~(_.getAttribute("data-" + p).?).but("")
    private def hashParam(p : String)  = hash.split('|').$./(_.split('=')).%(_(0) == p).single./(_.drop(1).join("=")).map(java.net.URLDecoder.decode(_, "UTF-8"))
    private def urlParam(p : String) = search.split('&').$./(_.split('=')).%(_(0) == p).single./(_.drop(1).join("=")).map(java.net.URLDecoder.decode(_, "UTF-8"))

    private val params = mutable.Map[String, |[String]]()

    dom.window.onhashchange = e => params.clear()

    if (cookieParam("cache-html").any)
        HRF.stringCache.queue(dom.window.location.origin + dom.window.location.pathname)

    def param(p : String) = params.getOrElseUpdate(p, hashParam(p) || urlParam(p) || cookieParam(p) || settingsParam(p))

    def flag(p : String) = param(p).but("-").but("false").but("no").any

    def paramInt(p : String) = param(p)./~(_.toIntOption)

    def paramList(p : String) = param(p)./~(_.split(' ').$)

    val versionOverride = hashParam("version") || urlParam("version")
    var lfgSent = false
    // the names this device holds with no Discord to ping, asked for once a page load (onlineGame's discordAsk; 2026-11-22)
    var discordMissing : Option[List[String]] = None

    var segments = dom.window.location.pathname.split('/').$.drop(3)

    var speed = paramInt("speed").|(640)

    var server = param("server").map(url => url.endsWith("/").?(url.dropRight(1)).|(url))
    var lobby = param("lobby")
    var user = param("user")
    var secret = param("secret")

    val offline = flag("offline") || dom.window.location.protocol == "file:"

    var offsite = server.has(dom.window.location.origin).not.?(dom.window.location.origin + dom.window.location.pathname)

    val embedded = flag("embedded-assets")
    // Lazy, as a small replay link (Quine.openSmall) sets it on the page before the game starts
    lazy val replay = flag("replay")

    // An online game opened through its Spectator link: this browser plays no clan, so the waiting pane says so
    var spectator = false

    // the games this build holds (sites/*/site.scala)
    val metaUIs : $[(MetaGame, BaseUI)] = Site.metaUIs

    val metas = metaUIs.lefts

    val rootMetas = Site.rootMetas

    val menuMetas = Site.menuMetas

    val html = dom.window.location.origin + "/play/"
    val script = dom.document.getElementById("script").asInstanceOf[dom.html.Script].src

    var originalOuterHtml : String = ""

    def onKey(filter : dom.KeyboardEvent => Boolean)(process : => Unit) {
        val old = dom.document.onkeyup
        dom.document.onkeyup = (e) => {
            if (filter(e)) {
                process
            }
            else
            if (scalajs.js.isUndefined(old).not && old != null) {
                old(e)
            }
        }
    }

    def writeOnlineGame(og : OnlineGame) : String = (
        $("version " + og.version) ++
        $("meta " + og.meta) ++
        $("title " + og.title) ++
        og.options./("option " + _) ++
        og.links./(l => "link " + l.faction + " " + l.key + " " + l.note) ++
        $("spectate " + og.spectate) ++
        og.status./("status " + _)
    ).join("\n")

    def parseOnlineGame(lobby : String, time : Double, body : String) : OnlineGame = {
        val lines = body.split('\n').$
        def p(prefix : String) = lines.%(_.startsWith(prefix))./(_.substring(prefix.length))
        def pp(prefix : String) = p(prefix)./(_.split(' ').$)

        OnlineGame(time, p("version ").single.|("unknown.version"), p("meta ").single.|("unknown-meta"), lobby, p("title ").single.|("Unnamed Game"), p("option "), pp("link ")./(l => PlayerLink(l(0), l(1), l.drop(2).join(" "))), p("spectate ").single.|("no/spectator/link"), p("status "))
    }

    def writeLocalGame(lg : LocalGame) : String = (
        $("version " + lg.version) ++
        $("title " + lg.title) ++
        $("seating " + lg.seating.join(" ")) ++
        lg.bots./(b => "bot " + b.faction + " " + b.bot) ++
        $("options " + lg.options.join(" "))
    ).join("\n")

    def parseLocalGame(kind : String, time : Double, body : String) : LocalGame = {
        val lines = body.split('\n').$
        def p(prefix : String) = lines.%(_.startsWith(prefix))./(_.substring(prefix.length))

        LocalGame(kind, time, p("version ").single.|("unknown.version"), p("title ").single.|("Unnamed Game"), p("seating ").single./(_.split(' ').$.but("")).|($), p("bot ")./(_.split(' ').$)./~(l => (l.num >= 2).?(BotAssigned(l(0), l.drop(1).join(" ")))), p("options ").single./(_.split(' ').$.but("")).|($))
    }

    def main(args : Array[String]) {
        val fonts = dom.document.fonts

        fonts.forEach { c =>
            fonts.load("20px " + c.family)
        }

        if (uptime() < 3000)
            fonts.forEach { c =>
                if (c.status != "loaded") {
                    setTimeout(20) { main(args) }
                    return
                }
            }

        if (offsite.any && lobby.none && param("play").any) {
            get(server.get + "/get-play/" + param("play").get) { r =>
                val l = r.splt("\n")

                user = l.lift(0)
                secret = l.lift(1)
                lobby = l.lift(2)

                main(args)
            }
        }
        else
        if (fonts.status == "loading" && uptime() < 3000)
            setTimeout(20) { main(args) }
        else
        if (dom.document.readyState == dom.DocumentReadyState.complete)
            onDocumentLoad()
        else
            dom.window.onload = (e) => onDocumentLoad()
    }

    private var smallReplayOpened = false

    def onDocumentLoad() {
        if (smallReplayOpened.not && getElem("lobby") == null && hashParam(Quine.smallReplayKey).any) {
            smallReplayOpened = true
            Quine.openSmall(hashParam(Quine.smallReplayKey).get) {
                params.clear()
                onDocumentLoad()
            }
            return
        }

        originalOuterHtml = "<!doctype html>\n<html>\n    " + dom.document.documentElement.innerHTML + "\n<html>"

        HRF.server.foreach(Champion.load)

        HRFR.load(resources => new HRFUI()(resources))
    }
}

// The last tournament's champion (good-game/Tournament.scala, its "champion" event): their name is drawn in gold with a 🏆 in front
// of it wherever the site shows player names (the rankings, the tournament page, My Online Games, the game panels), until the next
// tournament has a champion (pivert, Root Tournament 1, 2026-12-16, asked for). Asked of the server once a page (`/champion`); display only.
object Champion {
    var name : |[String] = None

    def load(server : String) {
        getF(server + "/champion") { text => name = Some(text.trim).filter(_.nonEmpty) } { }
    }

    def is(n : String) : Boolean = name.exists(_.toLowerCase == n.trim.toLowerCase)

    // the name as text, the trophy in front for the champion (where only text fits)
    def text(n : String) : String = is(n).?("🏆 " + n).|(n)

    // the name, golden with the trophy for the champion, else as given
    def mark(n : String, plain : String => Elem) : Elem = is(n).?(Span(Text("🏆 " + n), $(ExternalStyle("hrf-golden"))) : Elem).|(plain(n))
    def mark(n : String) : Elem = mark(n, (x : String) => Text(x))

    // a line of text with the champion's name marked wherever it stands as a whole word ("as pivert against Bapgo, ShuShuBana")
    def in(s : String) : Elem = name.%(_.nonEmpty)./{ c =>
        val lower = s.toLowerCase
        val key = c.toLowerCase
        def word(i : Int) = i >= 0 && i < s.length && s(i).isLetterOrDigit
        var parts : $[Elem] = $
        var from = 0
        var i = lower.indexOf(key)
        while (i >= 0) {
            if (word(i - 1).not && word(i + key.length).not) {
                if (i > from)
                    parts :+= Text(s.substring(from, i))
                parts :+= Span(Text("🏆 " + s.substring(i, i + key.length)), $(ExternalStyle("hrf-golden")))
                from = i + key.length
            }
            i = lower.indexOf(key, i + key.length)
        }
        if (parts.none)
            Text(s) : Elem
        else
            (parts ++ (from < s.length).$(Text(s.substring(from)) : Elem)).reduce(_ ~ _)
    }.|(Text(s))
}

class Quants(duration : Int, count : Int, onQuant : () => Boolean) {
    private var last = HRF.uptime()
    private var n = 0

    def continue(f : () => Unit) {
        val now = HRF.uptime()

        if (now - last < duration && n < count) {
            n += 1
            f()
        }
        else {
            last = now
            n = 0

            // println("quanting...")

            if (onQuant())
                setTimeout(0)(continue(f))
        }
    }
}


trait Switches {
    def canSwitches : Boolean
    def getSwitches : $[String]
    def enableSwitch(s : String)
    def disableSwitch(s : String)
}

object NoSwitches extends Switches {
    def canSwitches = false
    def getSwitches = $
    def enableSwitch(s : String) {}
    def disableSwitch(s : String) {}
}

// A game's own settings (Meta.gameSettings: Root's Live Game display; 2026-11-27): in that game they take the place of the
// player's own settings of their groups; a player changing one of those groups in the game keeps the change for that game only
// (<settingsKey>.game-settings.<lobby>, in memory for a game with no lobby), and the player's other settings stay theirs
class GameSettings(val preset : $[Setting], all : $[Setting], key : |[String]) {
    def mine(o : Setting) = preset.exists(_.group == o.group)

    var own : $[Setting] = {
        val saved : $[String] = key./(k => try { Local.get(k, "").split(' ').$ } catch { case e : Throwable => $[String]() }).|($)
        saved./~(s => all.find(_.toString == s)).%(o => mine(o))
    }

    def effective(global : $[Setting]) : $[Setting] = global.%(o => mine(o).not) ++ preset.%(p => own.exists(_.group == p.group).not) ++ own

    def save(selected : $[Setting]) {
        own = selected.%(o => mine(o))
        key.foreach(k => try { Local.set(k, own./(_.toString).mkString(" ")) } catch { case e : Throwable => })
    }

    def clear() {
        own = $
        key.foreach(k => try { Local.remove(k) } catch { case e : Throwable => })
    }
}

trait Callbacks {
    def switches : Switches
    def canPlayAgain : Boolean
    def playAgain() : Unit
    def saveReplay(onSave : => Unit) : Unit
    def saveSmallReplay(onSave : => Unit) : Unit
    def saveReplayOnline(replaceBots : Boolean, mergeHumans : Boolean)(onSave : String => Unit) : Unit
    def settings : $[Setting]
    def editSettings(onEdit : => Unit) : Unit
    def canReportBug : Boolean
    def reportBug() : Unit
    def canReturnToTitle : Boolean
    def returnToTitle() : Unit
    // "My Online Games" after "Main Menu": loads /play/my-games, the main page's list of the player's online games
    def canMyGames : Boolean = false
    def myGames() : Unit = {}
    // "Resign", last in the in-game menu of an online game the player has a seat in, until it ends (2026-12-11): it asks first,
    // then ends the game for everyone, the player's side losing (Resign in good-game); game is the game shown
    def canResign : Boolean = false
    def resign(game : Any) : Unit = {}
    // "Notes" (2026-12-18, asked for on Discord): the player's private notepad for this game (GameNotes), in an online game they
    // have a seat in, or a saved local game with one person playing
    def canNotes : Boolean = false
    def notes() : Unit = {}
    // A local game (hotseat) with more than one human player on this device
    def hotseat : Boolean
    // The bot playing a seat (its name: "Easy", "Hard", ...), from the seats the game was started with (an online game's lobby
    // lines, a local game's save); None for a person. Display only (Northgard's player panels)
    def bot(f : Any) : Option[String] = None
}

sealed trait Difficulty

case object Off extends Difficulty
case object Recorded extends Difficulty
case object Human extends Difficulty
case class BotDebug(name : String) extends Difficulty
case class Bot(name : String) extends Difficulty
case object AllVsHuman extends Difficulty

case class OnlineGame(time : Double, version : String, meta : String, lobby : String, title : String, options : $[String], links : $[PlayerLink], spectate : String, status : $[String])

case class PlayerLink(faction : String, key : String, note : String)

case class BotAssigned(faction : String, bot : String)

// A local game saved in the browser, continued from its menu; kind is "solo", "quick", "hotseat" or "tutorial"
case class LocalGame(kind : String, time : Double, version : String, title : String, seating : $[String], bots : $[BotAssigned], options : $[String])

case class HotseatGame(time : Double, version : String, meta : String, title : String, options : $[String], bots : $[BotAssigned], status : $[String])

object HRFR {
    val original = Resources(ImageResources(Map(), allImages.filter { case (_, url) => Site.pictures.forall(ps => url.startsWith("/hrf/webp2/").not || ps.exists(p => url.startsWith("/hrf/webp2/" + p + "/"))) }, HRF.imageCache), () => Map())

    // (a separate site's build keeps only its game's, Site.pictures, as its server serves no other)
    def allImages = Map[String, String](
        "question-mark" -> "/hrf/question-mark.png",
        "external-link" -> "/hrf/external-link.png",

        "home-mc" -> "/hrf/webp2/root/images/faction/feline/mc-glyph.webp",
        "home-ed" -> "/hrf/webp2/root/images/faction/aviary/ed-glyph.webp",
        "home-wa" -> "/hrf/webp2/root/images/faction/insurgent/wa-glyph.webp",
        "home-vb" -> "/hrf/webp2/root/images/faction/hero/vb-glyph.webp",
        "home-wolf" -> "/hrf/webp2/nort/images/clan/wolf.webp",
        "home-stag" -> "/hrf/webp2/nort/images/clan/stag.webp",
        "home-bear" -> "/hrf/webp2/nort/images/clan/bear.webp",
        "home-raven" -> "/hrf/webp2/nort/images/clan/raven.webp",
        "home-musketeer" -> "/hrf/webp2/pincer/images/piece/musketeer-red.webp",
        "home-cavalry" -> "/hrf/webp2/pincer/images/piece/cavalry-blue.webp",
        "home-cannon" -> "/hrf/webp2/pincer/images/piece/cannon-yellow.webp",
        "home-frigate" -> "/hrf/webp2/pincer/images/piece/frigate-green.webp",
        "home-us" -> "/hrf/webp2/tactics/images/emblem/us-home.webp",
        "home-wehrmacht" -> "/hrf/webp2/tactics/images/emblem/wehrmacht-home.webp",
        "home-british" -> "/hrf/webp2/tactics/images/emblem/british-home.webp",
        "home-soviet" -> "/hrf/webp2/tactics/images/emblem/soviet-home.webp",
        "home-poseidon" -> "/hrf/webp2/cyclades/images/god/head-poseidon.webp",
        "home-ares" -> "/hrf/webp2/cyclades/images/god/head-ares.webp",
        "home-zeus" -> "/hrf/webp2/cyclades/images/god/head-zeus.webp",
        "home-athena" -> "/hrf/webp2/cyclades/images/god/head-athena.webp",
        "home-arcane" -> "/hrf/webp2/oath/images/suit/arcane.webp",
        "home-discord" -> "/hrf/webp2/oath/images/suit/discord.webp",
        "home-hearth" -> "/hrf/webp2/oath/images/suit/hearth.webp",
        "home-order" -> "/hrf/webp2/oath/images/suit/order.webp",
        "home-arcs-anarchist" -> "/hrf/webp2/arcs/images/home/anarchist.webp",
        "home-arcs-warrior" -> "/hrf/webp2/arcs/images/home/warrior.webp",
        "home-arcs-agitator" -> "/hrf/webp2/arcs/images/home/agitator.webp",
        "home-arcs-noble" -> "/hrf/webp2/arcs/images/home/noble.webp",
        "home-arcs-steward" -> "/hrf/webp2/arcs/images/home/steward.webp",
        "home-arcs-admiral" -> "/hrf/webp2/arcs/images/home/admiral.webp",
        "home-arcs-believer" -> "/hrf/webp2/arcs/images/home/believer.webp",
        "home-arcs-partisan" -> "/hrf/webp2/arcs/images/home/partisan.webp",
        "home-arcs-blight" -> "/hrf/webp2/arcs/images/figure/blight.webp",
        "home-le-zeus" -> "/hrf/webp2/cycladesle/images/god/head-zeus.webp",
        "home-le-hera" -> "/hrf/webp2/cycladesle/images/god/head-hera.webp",
        "home-le-poseidon" -> "/hrf/webp2/cycladesle/images/god/head-poseidon.webp",
        "home-le-ares" -> "/hrf/webp2/cycladesle/images/god/head-ares.webp",

        "battle" -> "/hrf/webp2/root/images/icon/battle.webp",
        "swap" -> "/hrf/webp2/root/images/icon/swap.webp",

        "vb-title-tinker" -> "/hrf/webp2/root/images/faction/hero/vb-title-tinker.webp",
        "vb-char-tinker"  -> "/hrf/webp2/root/images/faction/hero/vb-char-tinker.webp",
        "vb-title-harrier" -> "/hrf/webp2/root/images/faction/hero/vb-title-harrier.webp",
        "vb-char-harrier"  -> "/hrf/webp2/root/images/faction/hero/vb-char-harrier.webp",
        "vb-title-scoundrel" -> "/hrf/webp2/root/images/faction/hero/vb-title-scoundrel.webp",
        "vb-char-scoundrel"  -> "/hrf/webp2/root/images/faction/hero/vb-char-scoundrel.webp",
        "vb-title-arbiter" -> "/hrf/webp2/root/images/faction/hero/vb-title-arbiter.webp",
        "vb-char-arbiter"  -> "/hrf/webp2/root/images/faction/hero/vb-char-arbiter.webp",
        "vb-title-ronin" -> "/hrf/webp2/root/images/faction/hero/vb-title-ronin.webp",
        "vb-char-ronin"  -> "/hrf/webp2/root/images/faction/hero/vb-char-ronin.webp",
        "vb-title-folk-hero" -> "/hrf/webp2/root/images/faction/hero/vb-title-folk-hero.webp",
        "vb-char-folk-hero"  -> "/hrf/webp2/root/images/faction/hero/vb-char-folk-hero.webp",

        "item-boots"     -> "/hrf/webp2/root/images/item/item-boots.webp",
        "item-coins"     -> "/hrf/webp2/root/images/item/item-coins.webp",
        "item-sword"     -> "/hrf/webp2/root/images/item/item-sword.webp",
        "item-torch"     -> "/hrf/webp2/root/images/item/item-torch.webp",
        "item-bag"       -> "/hrf/webp2/root/images/item/item-bag.webp",
        "item-crossbow"  -> "/hrf/webp2/root/images/item/item-crossbow.webp",
        "item-hammer"    -> "/hrf/webp2/root/images/item/item-hammer.webp",
        "item-teapot"    -> "/hrf/webp2/root/images/item/item-teapot.webp",

        "quest:errand-fox"             -> "/hrf/webp2/root/images/card/quest/revised/errand-fox.webp",
        "quest:errand-rabbit"          -> "/hrf/webp2/root/images/card/quest/revised/errand-rabbit.webp",
        "quest:escort-mouse"           -> "/hrf/webp2/root/images/card/quest/revised/escort-mouse.webp",
        "quest:repair-a-shed-rabbit"   -> "/hrf/webp2/root/images/card/quest/revised/repair-a-shed-rabbit.webp",
        "quest:fundraising-fox"        -> "/hrf/webp2/root/images/card/quest/revised/fundraising-fox.webp",
        "quest:escort-fox"             -> "/hrf/webp2/root/images/card/quest/revised/escort-fox.webp",

        // pictured by the fan decks' ? on the setup screen, before any game's assets are loaded
        "action-sword"         -> "/hrf/webp2/root/images/card/action/action-sword.webp",
        "dark-dark-dominance"  -> "/hrf/webp2/root/images/card/dark/dark-dark-dominance.webp",
        "franken-bird-ambush"  -> "/hrf/webp2/root/images/card/franken/franken-bird-ambush.webp",
        "upstarts-murder-hawk" -> "/hrf/webp2/root/images/card/upstarts/upstarts-murder-hawk.webp",
        "sorcery-wizards-tower" -> "/hrf/webp2/root/images/card/sorcery/sorcery-wizards-tower.webp",

        "borscht-kitchens"        -> "/hrf/webp2/root/images/card/deck/borscht-kitchens.webp",
    )

    val loader = HRF.embedded.?(new WrappedEmbeddedImageLoader(s => "asset-" + s)).|(HRF.imageCache)

    def load(onLoad : Resources => Unit) {
        if (HRF.replay) {
            onLoad(Resources(ImageResources(Map(), Map(), HRF.imageCache), () => Map()))
        }
        else
        {
            // only the menus' own are waited for; the pictures behind the ?s come when they are opened
            val needed = original.images.sources.$.%((_, url) => HRF.embedded || url.startsWith("/hrf/webp2/").not)

            loader.wait(needed./((key, url) => HRF.embedded.?(key).|(url))) {
            val loaded = needed./((key, url) => key -> loader.get(HRF.embedded.?(key).|(url))).toMap

            onLoad(Resources(ImageResources(loaded, original.images.sources, HRF.imageCache), () => Map()))
            }
        }
    }
}

// Who made the site, opened by About at the bottom of the main page and in every game's About menu (asked for on 2026-10-30)
// Company of Heroes shared on its own (2026-12-15, asked for: Bad Crow Games allowed it to be shared with the public, the other games
// aren't): /coh turns on, for this browser, a mode in which the pages show Company of Heroes and nothing of the other games (its menu has
// no Back to the main page, My Online Games and My Account list only its games, ladder and Discord role, About names only its publisher),
// and any other game's menu page sends the browser to Company of Heroes' menu. /play?all-games turns it off. It only hides: the other
// games are still served to anyone who types their address, and the client holds every game.
// A separate site's build (sites/<game>/site.scala, 2026-12-15) is in that mode for good, for its one game; there the client holds only
// that game and the server serves nothing of the others.
object SingleGame {
    val key = "hrf.coh-only"

    // the one game shown (its meta's name); the main site's /coh mode was taken out on 2026-12-15 (its owner couldn't get back to the
    // main page), /coh now goes to Company of Heroes' own site, and a browser still holding the mode's key is let out of it (leave)
    def only : |[String] = Site.only
    def on : Boolean = only.any
    def meta : String = only.get

    // the pages that aren't one game's, and are shown in the mode
    def pages = $(meta, "my-games", "account")

    def leave() = try { Local.remove(key) } catch { case _ : Throwable => }

    // a game (a meta's name, or a My Online Games row's) shown in the mode
    def shows(name : String) = only.forall(m => name == m || name.startsWith(m + "-"))
}

object Credits {
    def options : $[ZOption] = SingleGame.only match {
        case Some("tactics") => cohOptions
        case Some("nort") => nortOptions
        case _ => allOptions
    }

    def engine : $[ZOption] =
        $(ZOption("HRF", Link("https://hrf.im", "hrf.im".spn.div, ZBasic.choice ++ $(xstyles.link)))) ++
        $(ZOption("HRF", Link("https://ko-fi.com/hauntrollfail", "Support JT on Ko-Fi".styled(xstyles.error).div, ZBasic.choice ++ $(xstyles.link))))

    def cohOptions : $[ZOption] =
        $(ZOption("About this site", Div(
            "Company of Heroes: The Board Game belongs to Bad Crow Games, who allowed it to be shared here. This is an unofficial fan adaptation, " +
            "made with the help of AI (Claude Code, Anthropic's coding assistant) on HRF (Haunt Roll Fail), the board game engine JT created at hrf.im. Thank you, JT.",
            ZBasic.info))) ++ engine

    def nortOptions : $[ZOption] =
        $(ZOption("About this site", Div(
            "Northgard and its board game Uncharted Lands belong to Shiro Games and the board game's publishers. This is an unofficial fan adaptation, " +
            "made with the help of AI (Claude Code, Anthropic's coding assistant) on HRF (Haunt Roll Fail), the board game engine JT created at hrf.im. Thank you, JT.",
            ZBasic.info))) ++ engine

    def allOptions : $[ZOption] =
        $(ZOption("About this site", Div(
            "This site is a fan-run copy of HRF (Haunt Roll Fail), the board game engine JT created at hrf.im. " +
            "The engine, its interface and the original Root adaptation are JT's work, and none of this would exist without it. Thank you, JT.",
            ZBasic.info))) ++
        $(ZOption("About this site", Div(
            "Made with the help of AI: Claude Code, Anthropic's coding assistant, wrote most of the code added here " +
            "(Northgard: Uncharted Lands and the changes to Root), directed by geffrey. " +
            "The rules checks, playtesting and feedback come from geffrey and the players of this community, who have put a lot of work into it.",
            ZBasic.info))) ++
        $(ZOption("About this site", Div(
            "Root belongs to Leder Games, and Northgard and its board game Uncharted Lands to Shiro Games and the board game's publishers. This is an unofficial fan site.",
            ZBasic.info))) ++
        $(ZOption("HRF", Link("https://hrf.im", "hrf.im".spn.div, ZBasic.choice ++ $(xstyles.link)))) ++
        $(ZOption("HRF", Link("https://github.com/haunt-roll-fail/haunt-roll-fail", "Source Code".spn.div, ZBasic.choice ++ $(xstyles.link)))) ++
        $(ZOption("HRF", Link("https://ko-fi.com/hauntrollfail", "Support JT on Ko-Fi".styled(xstyles.error).div, ZBasic.choice ++ $(xstyles.link))))
}

// Rankings (Northgard, asked for on 2026-11-18; the server side is good-game/Ranking.scala). There are no accounts: a name typed on
// joining an online game is claimed with this browser's key, which only this browser (or one given the key as its "player code")
// can play under again. The rating is Elo, worked out here from every finished online game with people on two sides or more.
object PlayerKey {
    val key = "hrf.player-key"

    def get : String = {
        val k = try { Local.get(key, "") } catch { case _ : Throwable => "" }
        if (k.length >= 16) k
        else {
            val n = 0.until(24).map(_ => "abcdefghijklmnopqrstuvwxyz".charAt(scala.util.Random.nextInt(26))).mkString
            try { Local.set(key, n) } catch { case _ : Throwable => }
            n
        }
    }

    def set(k : String) = try { Local.set(key, k) } catch { case _ : Throwable => }

    // signing out: a new key, so this browser holds no name (Play Online's Sign out and Switch account; 2026-11-20)
    def fresh() = set(0.until(24).map(_ => "abcdefghijklmnopqrstuvwxyz".charAt(scala.util.Random.nextInt(26))).mkString)
}

object Elo {
    // a seat of a finished game: the player's name and, in games reported since 2026-11-18 (MetaGame.rankingSeat), what it played
    case class Entry(name : String, seat : |[RankingSeat])
    // a side: the seats on it and whether it won
    case class Side(entries : $[Entry], won : Boolean) {
        def names = entries./(_.name)
    }
    // fan: played with fan-made content (MetaGame.rankingFan), counted only in the stats
    // undrafted, banned: a draft's factions no seat took, and those banned from it (MetaGame.rankingDraft; reported since
    // 2026-11-22, and for the games before from good-game/ranking-drafts.tsv); drafted: the game had a draft
    // landmarks, hirelings: those in the game (MetaGame.rankingSetup; reported since 2026-11-23, asked for, and for the games before from
    // good-game/ranking-drafts.tsv); maps: the game's map, Root's map or Northgard's central tile (2026-11-23, asked for; the same way)
    case class Result(game : String, time : String, title : String, sides : $[Side], fan : Boolean = false, undrafted : $[String] = $, banned : $[String] = $, landmarks : $[String] = $, hirelings : $[String] = $, maps : $[String] = $) {
        def drafted = undrafted.any || banned.any
        // the tournament score of a winning side: the win shared between the winning sides (a coalition, ...)
        def share = 1.0 / sides.count(_.won)
        def score(s : Side) = if (s.won) share else 0.0
        // a seat "*" is no one: a game before rankings, counted only in the stats
        def rated = fan.not && sides.forall(_.names.has("*").not)
        def players = sides./~(_.entries)./~(_.seat)./(_.players).maxOption.|(sides./(_.entries.num).sum)
    }
    case class Change(result : Result, side : Side, entry : Entry, before : Double, after : Double, won : Boolean, opponents : $[String])
    case class Player(name : String, rating : Double, games : Int, wins : Int, last : String, history : $[Change]) {
        def provisional = games < Elo.provisional
        def peak = history./(_.after).max
        def lastChange = history.last.after - history.last.before
    }

    // the default start; a ladder's own is MetaGame.rankingStart (Root's 1100), passed to compute
    val start = 1000.0
    val K = 32.0
    val provisional = 5

    def unesc(s : String) = s.replace("\\t", "\t").replace("\\n", "\n").replace("\\\\", "\\")

    def entry(s : String) : Entry = s.split('/').$ match {
        case n :: f :: seat :: players :: rest if seat.toIntOption.any && players.toIntOption.any => Entry(n, |(RankingSeat(f.replace('_', ' '), seat.toInt, players.toInt, rest.headOption.filter(_.nonEmpty))))
        case n :: _ => Entry(n, None)
        case _ => Entry(s, None)
    }

    // the server's lines: game, time, title, "W:name,name;L:name", each name maybe followed by its seat (token), and ";X:fan" for a
    // game with fan content
    def parse(text : String) : $[Result] = text.split('\n').$.%(_.nonEmpty)./~{ line =>
        line.split('\t').$./(unesc) match {
            case game :: time :: title :: sides :: _ =>
                val ss = sides.split(';').$.%(_.length > 2).%(s => s.startsWith("W:") || s.startsWith("L:"))./(s => Side(s.drop(2).split(',').$.%(_.nonEmpty)./(entry).distinctBy(e => (e.name == "*").?(e.seat.toString).|(e.name.toLowerCase)), s.startsWith("W:")))
                val names = ss.flatMap(_.names).map(_.toLowerCase).but("*")
                def draft(k : String) = sides.split(';').$.%(_.startsWith(k + ":"))./~(_.drop(2).split(',').$.%(_.nonEmpty)./(_.replace('_', ' ')))
                (names.distinct.num == names.num).?(Result(game, time, title, ss, sides.split(';').$.has("X:fan"), draft("U"), draft("B"), draft("K"), draft("H"), draft("M")))
            case _ => None
        }
    }.sortBy(_.time)

    def compute(results : $[Result], start : Double = Elo.start) : $[Player] = {
        var rating = Map[String, Double]()
        var display = Map[String, String]()
        var history = Map[String, $[Change]]()

        results.%(_.rated).foreach { r =>
            r.sides.flatMap(_.names).foreach(n => display += n.toLowerCase -> n)

            def of(n : String) = rating.get(n.toLowerCase).|(start)
            def avg(l : $[String]) = l./(of).sum / l.num

            val n = r.sides.num
            var delta = Map[String, Double]()

            for (w <- r.sides.%(_.won); l <- r.sides.%(_.won.not)) {
                val e = 1 / (1 + math.pow(10, (avg(l.names) - avg(w.names)) / 400))
                val d = K / (n - 1) * (1 - e)
                w.names.foreach(x => delta += x.toLowerCase -> (delta.get(x.toLowerCase).|(0.0) + d))
                l.names.foreach(x => delta += x.toLowerCase -> (delta.get(x.toLowerCase).|(0.0) - d))
            }

            r.sides.foreach { s =>
                s.entries.foreach { e =>
                    val k = e.name.toLowerCase
                    val before = of(e.name)
                    val after = before + delta.get(k).|(0.0)
                    history += k -> (history.get(k).|($) :+ Change(r, s, e, before, after, s.won, r.sides.filter(_ != s).flatMap(_.names)))
                }
            }

            delta.foreach { case (k, d) => rating += k -> (rating.get(k).|(start) + d) }
        }

        history.keys.$./{ k =>
            val h = history(k)
            Player(display(k), rating.get(k).|(start), h.num, h.count(_.won), h.last.result.time, h)
        }.sortBy(p => (p.provisional, -p.rating))
    }

    // The faction and turn order stats, like the Root leagues': games, tournament score (a win, shared between the winning
    // sides), relative score (score per game) and the average game score
    case class Stat(key : String, games : Int, score : Double, scores : $[Int]) {
        def relative = score / games
        def average = scores.any.?(scores.sum.toDouble / scores.num)
    }

    // The draft stats (2026-11-22, asked for): in the games with a draft, how often each faction was offered (picked, left or
    // banned), picked and banned, and how picked ones did (their score, as in the faction stats)
    case class Draft(key : String, offered : Int, picked : Int, banned : Int, score : Double) {
        def pickRate = picked.toDouble / offered
        def banRate = banned.toDouble / offered
        def relative = (picked > 0).?(score / picked)
    }

    def drafts(results : $[Result]) : $[Draft] = {
        val rr = results.%(_.drafted)
        // a Vagabond's character isn't part of the faction here
        def base(f : String) = f.takeWhile(_ != '(').trim
        val picks = rr./~(r => r.sides./~(s => s.entries./~(_.seat)./(e => (base(e.faction), r.score(s)))))
        val left = rr./~(_.undrafted)./(base)
        val banned = rr./~(_.banned)./(base)
        (picks.map(_._1) ++ left ++ banned).distinct./{ k =>
            val p = picks.filter(_._1 == k)
            Draft(k, p.num + left.count(_ == k) + banned.count(_ == k), p.num, banned.count(_ == k), p.map(_._2).sum)
        }.sortBy(d => (-d.pickRate, -d.offered))
    }

    // The landmark and hireling stats (2026-11-23, asked for): in the games that say what they had (setup), how many had each
    // landmark or hireling, and which factions won those games (score as in the faction stats)
    case class Setup(key : String, kind : String, games : Int, setup : Int, wins : $[(String, Double)]) {
        def share = games.toDouble / setup
    }

    def setups(results : $[Result]) : $[Setup] = {
        def base(f : String) = f.takeWhile(_ != '(').trim
        // a game says what it had once it has either (a base game with neither landmark nor hireling then can't be told apart)
        val rr = results.%(r => r.landmarks.any || r.hirelings.any)
        // every game has a map: the share is of the games whose map is known
        val mm = results.%(_.maps.any)
        def of(kind : String, items : Result => $[String], rr : $[Result] = rr) = rr./~(items).distinct./{ k =>
            val in = rr.%(r => items(r).has(k))
            val wins = in./~(r => r.sides.%(_.won)./~(s => s.entries./~(_.seat)./(e => (base(e.faction), r.score(s))))).groupBy(_._1).toList.map { case (f, l) => (f, l.map(_._2).sum) }.sortBy(-_._2)
            Setup(k, kind, in.num, rr.num, wins)
        }.sortBy(x => (-x.games, x.key))
        of("Maps", _.maps, mm) ++ of("Landmarks", _.landmarks) ++ of("Hirelings", _.hirelings)
    }

    def seats(results : $[Result]) : $[(Result, Side, RankingSeat)] = results./~(r => r.sides./~(s => s.entries./~(_.seat)./(e => (r, s, e))))

    def stats(l : $[(Result, Side, RankingSeat)], key : RankingSeat => String) : $[Stat] =
        l.groupBy(x => key(x._3)).toList.map { case (k, xx) => Stat(k, xx.num, xx./{ case (r, s, _) => r.score(s) }.sum, xx./~(_._3.score)./~(_.toIntOption)) }.sortBy(s => (-s.relative, -s.games))
}

class HRFUI(implicit val resources : Resources) {
    StyleRegister.add($(xstyles.pane))
    StyleRegister.add($(xstyles.outer))
    StyleRegister.add($(xstyles.inner, xstyles.pane.log))
    StyleRegister.add($(xstyles.choice, xstyles.chm, xstyles.chp, xstyles.thu, xstyles.xx, xlo.pointer))
    StyleRegister.add($(xlo.fullwidth, xlo.pre))

    val uir = new ElementAttachmentPoint(getElem("root-attachment-point"))

    val guir = new ElementAttachmentPoint(getElem("game-attachment-point"))

    val logger = new NewLogger(new ElementAttachmentPoint(getElem("log")), true)

    // (an error with no error object, as some webviews give, is logged by its message: error.toString threw on it, so nothing showed)
    dom.window.onerror = (message, source, line, _, error) => {
        val text = try {
            if (error != null && !scalajs.js.isUndefined(error))
                error.toString
            else
                "" + (message : Any) + " (" + Option(source).|("").split('/').lastOption.|("").takeWhile(_ != '?') + ":" + line + ")"
        }
        catch { case e : Throwable => "" + (message : Any) }
        logger.alog(text.spn.div(xstyles.error))
    }

    object action {
        val hook = getElem("action")
        val pane = new ElementAttachmentPoint(hook.parentElement.parentElement)
        val asker = new Asker(new ElementAttachmentPoint(hook.parentElement).appendContainer(
            Div(
                Div(
                    Div(Content,
                    xstyles.middleScrollIn),
                xstyles.middleScrollOut),
            xstyles.unselectable, xstyles.inner, xstyles.pane.action
            ), resources).attach, Map())
        val scroll = hook.parentElement.children(1)
        hook.remove()
    }

    object overlay {
        val hook = getElem("overlay")
        val pane = new ElementAttachmentPoint(hook.parentElement.parentElement)
        val asker = new Asker(new ElementAttachmentPoint(hook.parentElement).appendContainer(
            Div(
                Div(
                    Div(Content,
                    xstyles.middleScrollIn),
                xstyles.middleScrollOut),
            xstyles.unselectable, xstyles.inner, xstyles.pane.action
            ), resources).attach, Map())
        val scroll = hook.parentElement.children(1)
        hook.remove()
    }

    hrf.elem.Translation.onLanguage = l => dom.document.documentElement.setAttribute("lang", (l == "").?("en").|(l))

    logger.alog(Empty ~ "John 3:16")

    def topMenu(wrong : Boolean = false) = Site.menus(this).topMenu(wrong)

    def newGameMenu(pick : |[String] = None) = Site.menus(this).newGameMenu(pick)

    def creditsMenu() {
        action.asker.zask(Credits.options :+ ZBasic(" ", "Back", () => topMenu()))
    }

    def topInfo() {
        action.asker.zask(HRF.menuMetas./(m => ZBasic("Kings and Chronicles".hh(xstyles.larger110)(ExternalStyle("consolas")), metaLabel(m), null, ZBasic.info.but(xstyles.thumargin))))
    }

    def metaLabel(m : MetaGame) : Elem =
        if (m.underConstruction)
            m.label.spn(xstyles.larger110)(ExternalStyle(m.titleFont.|(""))) ~ Break ~ "Under Construction".styled(xstyles.warning)
        else
            m.label.spn(xstyles.larger110)(ExternalStyle(m.titleFont.|("")))

    // the main site's old /coh mode (2026-12-15, taken out the same day): a browser that still remembers it is let out of it
    if (Site.only.none)
        SingleGame.leave()

    if (SingleGame.on && HRF.param("lobby").none && HRF.param("meta").forall(m => SingleGame.pages.has(m).not && SingleGame.shows(m).not))
        dom.window.location.replace("/play/" + SingleGame.meta)
    else
    // /play/my-games and /play/account, the main menu's My Online Games and My Account: pages of no one game, shown by a menu of
    // Root's, whose tournament they list too (siteWide); Company of Heroes' in its own mode (SingleGame)
    HRF.param("meta")./~(mn => HRF.metas.%(_.name == mn).single)./{m =>
        new HRFMetaUI(this, m, 800)(resources).withMeta()
    }.|{
        HRF.param("meta").filter(p => (p == "my-games" || p == "account" || p == "new-game") && HRF.server.any && HRF.offline.not) match {
            case Some("new-game") =>
                dom.document.title = "Start a New Online Game"
                newGameMenu()
            case Some(p) =>
                val site = new HRFMetaUI(this, Site.home, 0)(resources)
                site.siteWide = true
                if (p == "account") {
                    dom.document.title = "My Account"
                    site.myAccount()
                }
                else {
                    dom.document.title = "My Online Games"
                    site.onlineGame()
                }
            case None => topMenu(HRF.param("meta").exists(_ != ""))
        }
    }

}

class HRFMetaUI(val ui : HRFUI, val meta : MetaGame, delayMainMenu : Int)(baseResources : Resources) {
    implicit val resources : Resources = meta.menuImages.any.?(baseResources.copy(images = baseResources.images.copy(sources = baseResources.images.sources ++ meta.menuImages.map { case (k, v) => k.toLowerCase -> v }))).|(baseResources)

    var settings : $[Setting] = $

    var history = new web.History("/play/" + meta.name, dom.window.location.search, dom.window.location.hash)

    if (HRF.offsite.any)
        history.disable()
    else
        history.init()

    def loadSettings() : $[Setting] = {
        val key = meta.settingsKey + ".settings"

        // a saved setting moved once to another (meta.settingsMoves), as a new default would leave the old one saved by every browser that ever saved its settings
        val saved = meta.settingsMoves.foldLeft(Local.get(key, "").split(' ').$) { case (s, (name, from, to)) =>
            val done = meta.settingsKey + ".moved." + name

            if (Local.get(done, "") != "")
                s
            else {
                val moved = s./(x => (x == from).?(to).|(x))
                Local.set(key, moved.mkString(" "))
                Local.set(done, "1")
                moved
            }
        }

        val preset = HRF.paramList("settings")

        OptionsState[Setting](meta.settingsList, $, preset.some.|(saved)./~(s => meta.settingsList.find(_.toString == s)), meta.settingsDefaults).checkDimmed().selected
    }

    def applySettings(settings : $[Setting]) {
        def setBodyStyle(style : String, italic : Boolean) {
            while (dom.document.body.classList.length > 0)
                dom.document.body.classList.remove(dom.document.body.classList.item(0))

            dom.document.body.classList.add(style)
            dom.document.styleSheets(0).as[dom.CSSStyleSheet].get.cssRules.iterator.$.of[dom.CSSStyleRule].filter(_.selectorText == ".italic").foreach(_.style.fontStyle = italic.??("italic"))
        }

        if (settings.has(GameFontFace))
            setBodyStyle(meta.bodyFont.|("luminari"), meta.bodyFontSupportsItalic)
        else
        if (settings.has(CodeFontFace))
            setBodyStyle("consolas", true)
        else
        if (settings.has(SystemFontFace))
            setBodyStyle("system-ui", true)

        val (margin, padding) = settings.of[ButtonSpacingSetting].lastOption @@ {
            case Some(CondensedButtonSpacing) => ("0.4ex", "0.2ex")
            case Some(NormalSpacing) | None => ("0.8ex", "0.4ex")
            case Some(ExpandedButtonSpacing) => ("1.2ex", "1.2ex")
        }

        HRF.speed = settings.of[ScrollSpeedSetting].lastOption @@ {
            case Some(SlowestScrollSpeed) => 1920
            case Some(SlowerScrollSpeed) => 1440
            case Some(SlowScrollSpeed) => 960
            case Some(NormalScrollSpeed) | None => 640
            case Some(FastScrollSpeed) => 480
            case Some(FasterScrollSpeed) => 320
            case Some(FastestScrollSpeed) => 240
        }

        getElem("font-size-adjust").style.fontSize = settings.of[FontSizeSetting].lastOption @@ {
            case Some(SmallerFontSize) => "84%"
            case Some(SmallFontSize) => "92%"
            case Some(NormalFontSize) | None => "100%"
            case Some(LargeFontSize) => "108%"
            case Some(LargerFontSize) => "120%"
        }

        dom.document.styleSheets(0).as[dom.CSSStyleSheet].get.cssRules.iterator.$.of[dom.CSSStyleRule].filter(_.selectorText == ".thumargin").foreach { r =>
            r.style = (
                "margin-top: " + margin + " !important;" +
                "margin-bottom: " + margin + " !important;" +
                "padding-top: " + padding + " !important;" +
                "padding-bottom: " + padding + " !important;").asInstanceOf[dom.CSSStyleDeclaration]
        }

        meta.translation(settings) @@ { case (language, text, image) =>
            val changed = language != hrf.elem.Translation.language
            hrf.elem.Translation.set(language, text, image)
            if (changed)
                hrf.html.retranslate()
        }

        dom.window.asInstanceOf[Dynamic].clicksToSwitchFullScreen = settings.of[FullScreenSetting].lastOption @@? {
            case Some(AlwaysFullScreen) => requestFullScreen(); 0
            case Some(TripleClickFullScreen) | None => 3
            case Some(NeverFullScreen) => try { if (dom.document.fullscreenElement != null) dom.document.exitFullscreen(); } catch { case e : Throwable => }; 999999
        }
    }

    // Full screen where the browser allows it: iPhones and the in-app browsers on iPads (Discord's, Edge's) have no
    // requestFullscreen, and calling it threw while the settings were applied, so a player who had picked "Always" full screen
    // got a black page with only the log's first lines, the menu never shown (2026-12-18, addidinu on Discord, Northgard in
    // Discord's browser on iPad and iPhone; a Company of Heroes player on iPhone Edge). A refusal (no tap yet) is ignored too.
    def requestFullScreen() {
        try {
            val e = dom.document.documentElement.asInstanceOf[Dynamic]
            val p : Any =
                if (scalajs.js.typeOf(e.requestFullscreen) == "function") e.requestFullscreen()
                else if (scalajs.js.typeOf(e.webkitRequestFullscreen) == "function") e.webkitRequestFullscreen()
                else null
            if (p != null && scalajs.js.typeOf(p.asInstanceOf[Dynamic].`catch`) == "function")
                p.asInstanceOf[Dynamic].`catch`((_ : Any) => ())
        }
        catch { case e : Throwable => }
    }

    def saveSettings(l : $[Setting]) {
        val ll = OptionsState[Setting](meta.settingsList, $, l, meta.settingsDefaults).checkDimmed().selected

        Local.set(meta.settingsKey + ".settings", ll./(_.toString).mkString(" "))
    }

    dom.window.onhashchange = {
        val old = dom.window.onhashchange

        e => {
            println("onhashchange")
            println("settings before "+ settings)

        old(e) ; settings = loadSettings() ; applySettings(settings)

            println("settings after "+ settings)
        }
    }

    def editSettings(then : => Unit) : Unit = editSettings(then, None)

    def editSettings(then : => Unit, game : |[GameSettings]) {
        ui.overlay.pane.vis()

        var ostate = OptionsState[Setting](meta.settingsList, $, game./(_.effective(settings)).|(settings), meta.settingsDefaults).checkDimmed()

        // the settings picked: a game's own go to the game, the rest are the player's
        def keep(selected : $[Setting]) {
            settings = game./(g => { g.save(selected) ; selected.%(o => g.mine(o).not) ++ settings.%(o => g.mine(o)) }).|(selected)
            saveSettings(settings)
            applySettings(settings)
        }

        // the groups whose help (Setting.help) is shown
        var helpShown = Set[String]()

        def ask() {
            def pick(o : Setting) {
                if (ostate.enabled(o)) {
                    ostate = ostate.click(o)
                    keep(ostate.selected)
                    ask()
                }
            }

            // Consecutive compact settings of the same group share one row
            val rows = meta.settingsList.filter(_.visible(ostate.selected)).foldLeft($[$[Setting]]()) { (rows, o) =>
                (o, rows.lastOption./(_.last)) match {
                    case (c : CompactSetting, Some(p : CompactSetting)) if p.group == c.group => rows.dropRight(1) :+ (rows.last :+ o)
                    case _ => rows :+ $(o)
                }
            }

            // A foldable section (Folds) under its own group's heading shows only what is picked until the heading is tapped;
            // one made of several groups gets a heading of its own, with a summary of what is picked while folded
            def fold(s : String) = (_ : Any) => { Folds.toggle(s) ; ask() }

            ui.overlay.asker.zask(
                rows.zipWithIndex./~ { case (l, i) =>
                    val f = l.head.fold
                    val open = f.forall(Folds.isOpen)
                    val headed = f.exists(_ == l.head.group.text)
                    val group = f.%(_ => headed)./(s => Folds.heading(l.head.group, open)).|(l.head.group)
                    val first = f.any && headed.not && (i == 0 || rows(i - 1).head.fold != f)
                    val section = rows.drop(i).takeWhile(_.head.fold == f).flatten

                    first.$(ZOption(Folds.heading(f.get.txt, open), open.?(Empty).|(OnClick(Div(section.%(ostate.selected.has)./(_.foldSummary).reduceOption((a, b) => a ~ " · " ~ b).|(Empty), ZBasic.choice ++ $(xlo.fullwidth)))), fold(f.get), clear = false, groupClick = fold(f.get))) ++
                    (open || headed).??(l match {
                        case (h : CompactSetting) :: _ =>
                            val items = l./(o => OnClick(o, Div(ostate.selected.has(o).?(o.valueOn).|(o.valueOff), $(xstyles.choice, xstyles.xx, xstyles.chp, xstyles.compactChoice, xlo.pointer))))
                            $(ZOption(group, Div(items.merge, $(xlo.flexhcenter, xlo.fullwidth)), p => pick(p.asInstanceOf[Setting]), clear = false, groupClick = f./(fold).orNull))
                        case l if l.head.help.any && f.none =>
                            // a group with help: "?" after its heading, and a tap on the heading shows or hides the help above its choices
                            val key = l.head.group.text
                            val toggle = (_ : Any) => { helpShown = helpShown.contains(key).?(helpShown - key).|(helpShown + key) ; ask() }
                            val heading = OnClick(l.head.group, Span(l.head.group ~ " " ~ Image("question-mark")(xstyles.explain), $(xlo.pointer)))
                            (helpShown.contains(key) && (i == 0 || rows(i - 1).head.group.text != key)).$(ZBasic(heading, Div(l.head.help./(_.div).merge, $(xlo.fullwidth)), null, $(xlo.fullwidth)).copy(clear = false, groupClick = toggle)) ++
                            l./({ o =>
                                val state = ostate.selected.has(o)
                                val active = ostate.enabled(o)
                                ZBasic(heading, state.?(o.valueOn).|(o.valueOff), (active || state).??(() => pick(o)), ZBasic.choice ++ $(xlo.fullwidth)).copy(clear = false, groupClick = toggle)
                            })
                        case l => l.%(o => open || ostate.selected.has(o))./({ o =>
                            val state = ostate.selected.has(o)
                            val active = ostate.enabled(o)
                            ZBasic(group, state.?(o.valueOn).|(o.valueOff), (active || state).??(() => pick(o)), ZBasic.choice ++ $(xlo.fullwidth)).copy(clear = false, groupClick = f./(fold).orNull)
                        })
                    })
                } ++
                $(ZBasic("", "Reset All Settings", () => {
                    settings = OptionsState[Setting](meta.settingsList, $, $, meta.settingsDefaults).checkDimmed().selected
                    saveSettings(settings)
                    applySettings(settings)
                    game.foreach(_.clear())
                    ostate = OptionsState[Setting](meta.settingsList, $, game./(_.effective(settings)).|(settings), meta.settingsDefaults).checkDimmed()
                    ask()
                }, ZBasic.choice ++ $(xlo.fullwidth))) ++
                $(ZBasic(" ", "Done".hh, () => {
                    ui.overlay.pane.invis()
                    then
                }, ZBasic.choice ++ $(xlo.fullwidth)))
            )
        }

        ask()

        val background = dom.document.getElementById("blurred-background").asInstanceOf[dom.html.Div]

        background.onclick = (e) => {
            background.onclick = null
            ui.overlay.pane.invis()
            then
        }
    }

    def withMeta() {
        // lets index.html style one game's pages (body[data-meta=pincer])
        dom.document.body.dataset("meta") = meta.name

        ui.logger.alog(meta.label.spn.div)

        if (meta.name == "cthw" && false.not) {
            dom.document.location.assign("https://cwo.im/")
            return
        }

        settings = loadSettings()
        saveSettings(settings)
        applySettings(settings.notOf[FontSizeSetting])

        // ui.topInfo()

        dom.document.title = meta.label

        if (HRF.lobby.any || HRF.replay) {
            val (user, lj) = if (HRF.replay) {
                ("", new ReplayPhantomJournal[String](meta, getElem("lobby").textContent, identity))
            }
            else {
                val server = HRF.server.get
                val lobby = HRF.lobby.get
                val user = HRF.user.get
                val secret = HRF.secret.get

                (user, new ServerJournal[String](meta, server, user, secret, lobby, identity, identity))
            }

            var started = false

            var enteredNames = Map[String, String]()
            var preNames = Map[String, String]()
            var users = Map[meta.F, String]()
            var switches = $[String]()
            var bots = Map[meta.F, String]()
            var seating = $[meta.F]()
            var options = $[meta.O]()
            var server : |[String] = None
            var title : |[String] = None
            var version : |[String] = None
            // the seat that resigned and its user, from the lobby's "resigned <faction> <user>" (Resign in good-game; 2026-12-11)
            var resigned : |[(String, String)] = None

            var position = 0
            var cycle = false

            def reread() { lj.read(position)(readLobby) }

            def readLobby(lines : $[String]) {
                position += lines.num

                lines.foreach { line =>
                    val l = line.split(' ').$
                    l(0) match {
                        case "meta" =>
                            val m = l(1).sanitize(32)
                            if (m != meta.name) {
                                val l = dom.document.location
                                val url = l.origin + "/play/" + m + "/" + l.pathname.split('/').drop(3).join("/") + l.search + l.hash
                                ui.logger.alog(" Reload " + url)
                                dom.document.location.assign(url)
                                throw new Error("incorrect meta")
                            }
                        case "version" =>
                            version = Some(l(1))./(v => if (v == "2") "0.8.73" else v)
                        case "user" =>
                            users += meta.parseFaction(l(1)).get -> l(2)
                        case "bot" =>
                            bots += meta.parseFaction(l(1)).get -> l(2)
                        case "seating" =>
                            seating = l.drop(1)./(f => meta.parseFaction(f).get)
                        case "options" =>
                            options = l.drop(1)./~(o => meta.parseOption(o))
                        case "server" =>
                            server = Some(l(1))
                        case "title" =>
                            title = Some(l.drop(1).join(" ").sanitize(32))
                        case "name" =>
                            enteredNames += l(1) -> (l.drop(2).join(" ").sanitize(32))
                        case "prename" =>
                            preNames += l(1) -> (l.drop(2).join(" ").sanitize(32))
                        case "enable" =>
                            switches :+= l.drop(1).join(" ")
                        case "disable" =>
                            switches --= l.drop(1).join(" ")
                        case "resigned" if l.num >= 3 =>
                            resigned = |((l(1), l(2)))
                        case _ =>
                    }
                }

                if (options.none)
                    options = meta.defaultsFor(seating.num, seating)

                // (a resigned game is over: everyone only watches it)
                val self = users.keys.%(f => users(f) == user).$.%(_ => resigned.none)

                self.single.foreach { f =>
                    val assetsources = meta.assets.%(_.condition(seating, options))./~(_.get)./(a => a.name -> (meta.path + "/images/" + a.src)).toMap

                    meta.glyph(f).foreach { s =>
                        assetsources.get(s.toLowerCase).foreach { src =>
                            HRF.glyph(src)
                        }
                    }
                }

                if (version.any && version.has(HRF.version).not && HRF.flag("override").not) {
                    val q = "This game was created on " ~ "HRF".hl ~ " version " ~ version.get.hl ~ (version.get == "0.8.73").??(" or earlier")

                    ui.action.asker.zask(
                        ZBasic(q, ("Load version ".hh ~ version.get.hlb), () => {
                            val l = dom.document.location
                            val search = ("version=" + version.get) +: l.search.drop(1).split('&').$.%(_.startsWith("version").not).but("")
                            val url = l.origin + l.pathname + "?" + search.join("&") + l.hash
                            ui.logger.alog(" Reload " + url)
                            dom.document.location.assign(url)
                        }) ::
                        ZBasic(q, "Try loading version " ~ HRF.version.hh, () => {
                            version = Some(HRF.version)
                            setTimeout(0) { reread() }
                            ()
                        })
                    )
                }
                else
                if (self.any && enteredNames.contains(user).not) {
                    def randomName() {
                        val adjective = $(
                            "Ardent", "Adventurous", "Agile", "Alert", // "Ambitious",
                            "Brave", "Bold",
                            "Clever", "Cunning", "Caring", "Calm", "Curious", "Cheerful", "Compassionate", // "Confident", "Considerate", "Creative",
                            "Daring", "Diligent", "Determined", // "Dedicated",
                            "Eager", "Eloquent", "Enthusiastic",
                            "Fair", "Fearless", // "Frank",
                            "Good", "Generous", "Gentle", "Gracious", "Grateful",
                            "Honorable", "Honest", "Humble",
                            "Ingenious",
                            "Jolly", "Just",
                            "Kind",
                            "Loyal",
                            "Merciful", "Modest",
                            "Noble", "Nice",
                            "Observant",
                            "Proud", "Patient", "Prudent", "Principled", "Passionate", // "Persistent",
                            "Quick",
                            "Righteous", "Resolute", "Resilient",
                            "Selfless", "Sincere",
                            "Tough", "Tenacious",
                            "Unyielding",
                            "Vigorous", "Valiant",
                            "Wholesome", "Wise",
                            "Xenial",
                            "Yearning",
                            "Zealous")
                        val animal = $(
                            "Armadillo", "Albatross", "Ant", "Ape", "Alligator", "Antelope",
                            "Badger", "Barracuda", "Bear", "Beaver", "Bat", "Bee", "Boar", "Butterfly", "Baboon",
                            "Camel", "Cat", "Cow", "Cheetah", "Crab", "Crane", "Crocodile", "Crow",
                            "Dog", "Deer", "Duck", "Dolphin", "Donkey", "Dragonfly",
                            "Eagle", "Elephant", "Elk", "Eel", "Emu",
                            "Fox", "Fish", "Ferret", "Falcon", "Flamingo", "Frog",
                            "Giraffe", "Gazelle", "Gecko", "Goat", "Goose", "Gopher",
                            "Hare", "Horse", "Hamster", "Hawk", "Hedgehog", "Hyena",
                            "Iguana",
                            "Jellyfish", "Jaguar",
                            "Kangaroo", "Koala",
                            "Lion", "Llama", "Lemur", "Leopard", "Lizard", "Lark",
                            "Monkey", "Mouse", "Mongoose", "Moose",
                            "Newt", "Narwhal", "Nightingale",
                            "Otter", "Octopus", "Opossum", "Ostrich", "Owl",
                            "Panda", "Pig", "Panther", "Parrot", "Pelican", "Penguin", "Porcupine",
                            "Quail",
                            "Raccoon", "Rat", "Raven", "Rhinoceros", "Rook",
                            "Sheep", "Shark", "Sloth", "Snake", "Scorpion", "Skunk", "Squirrel", "Salamander", "Seal", "Snail", "Swan", "Seagull", "Squid",
                            "Turtle", "Tiger", "Tapir", "Toad",
                            "Urchin",
                            "Vulture",
                            "Wolf", "Walrus", "Whale", "Weasel",
                            "Zebra")
                        askName(adjective.shuffle.head + " " + animal.shuffle.head)
                    }

                    def postName(value : String, retries : Int) {
                        val name = value.split(' ').filter(_ != "").join(" ").sanitize(32)
                        if (name == value && retries < 3) {
                            setCookie("name", name, Some(3650))
                            lj.append($("name", user, name).join(" "))(reread())(postName(name, retries + 1))
                        }
                        else
                            askName(name)
                    }

                    // The name is claimed with this browser's key first (Rankings); a name another player holds is refused. When
                    // the server can't be reached the name is used unclaimed. Games with no Rankings (Cyclades, Oath) claim it too
                    // since 2026-12-13, as a seat is listed in My Online Games only under a claimed name (Ranking.seatsOf): a Cyclades
                    // LFG game didn't show there for a player whose Discord wasn't linked to a ranking name
                    def claimName(value : String) {
                        val name = value.split(' ').filter(_ != "").join(" ").sanitize(32)
                        if (HRF.server.none || name != value)
                            postName(value, 0)
                        else
                            postF(HRF.server.get + "/claim-name/" + user + "/" + HRF.secret.get, name + "\n" + PlayerKey.get) { r =>
                                if (r.startsWith("ok"))
                                    postName(value, 0)
                                else
                                if (r.startsWith("taken"))
                                    askName(name, |("Taken by another player: pick another name, or sign in if " + name + " is you"), |(name))
                                else
                                    askName(name, |("Pick another name."))
                            } {
                                postName(value, 0)
                            }
                    }

                    // taken: the name is held by another device, which may be the player's own: they sign in to it here (2026-11-20)
                    def askName(name : String, problem : |[String] = None, taken : |[String] = None) {
                        ui.action.asker.iask(InputOption(problem.|(|("Name").|("What's your name, punk?")), name, Nil, v => claimName(v)) ::
                            taken./(t => BasicOption(" ", "It's me: sign in as " + t, Nil, () => signInAs(|(t), n => claimName(n), () => askName(name, problem, taken)))).$ ++
                            $(BasicOption(" ", "Generate Random", Nil, () => randomName())))
                    }

                    askName(getCookie("name").|(""))
                }
                else
                if (started.not) {
                    started = true

                    dom.document.title = (self./(meta.factionName) :+ title.|("%untitled%") :+ meta.label).join(" - ")

                    var difficulties = seating./(_ -> HRF.param("debug")./(bot => BotDebug(bot)).|(Human)).toMap ++ bots./{ case (f, d) => f -> HRF.flag("debug-bot").?(BotDebug(d)).|(Bot(d)) } ++ seating.%(meta.botOnly)./(f => f -> Bot(meta.defaultBot(f)))
                    val state = OptionsState(meta.options, meta.mandatoryFor(seating.num, seating), options, $)

                    def names : Map[meta.F, String] = users.flatMap {
                        case (f, i) => preNames.get(i)./(f -> _)
                    } ++ users.flatMap {
                        case (f, i) => enteredNames.get(i)./(f -> _)
                    }

                    object ServerSwitches extends Switches {
                        def canSwitches = true
                        def getSwitches = switches
                        def enableSwitch(s : String) {
                            switches :+= s
                            lj.append($("enable", s).join(" ")){reread()}{reread()}
                        }
                        def disableSwitch(s : String) {
                            switches --= s
                            lj.append($("disable", s).join(" ")){reread()}{reread()}
                        }
                    }

                    val journal =
                        if (HRF.replay)
                            new ReplayPhantomJournal[meta.gaming.ExternalAction](meta, getElem("replay").textContent, s => meta.parseActionExternal(s), HRF.paramInt("at") | 999999)
                        else
                        if (HRF.flag("phantom"))
                            new ServerPhantomJournal[meta.gaming.ExternalAction](meta, HRF.server.get, HRF.user.get, HRF.secret.get, server.get, s => meta.parseActionExternal(s), s => meta.writeActionExternal(s), HRF.paramInt("at") | 999999)
                        else
                            new ServerJournal[meta.gaming.ExternalAction](meta, HRF.server.get, HRF.user.get, HRF.secret.get, server.get, s => meta.parseActionExternal(s), s => meta.writeActionExternal(s), HRF.paramInt("at") | 999999)

                    HRF.spectator = self.none && HRF.replay.not

                    // A seat named before rankings (or offline then, or in a game with no Rankings before 2026-12-13) claims its name
                    // now, if no one holds it, so the game shows in My Online Games
                    if (HRF.server.any && HRF.replay.not)
                        self.single.foreach { f =>
                            enteredNames.get(user).foreach { n =>
                                postF(HRF.server.get + "/claim-name/" + user + "/" + HRF.secret.get, n + "\n" + PlayerKey.get)(_ => ())(())
                            }
                        }

                    // Rankings: the first client to reach the end reports the sides, by seat, people only; the server keeps one report
                    var reported = false

                    // the rating changes the game made, as a line at the end of its log (asked for on 2026-11-18)
                    def showRatings(note : Elem => Unit) {
                        val metas = HRF.metas.%(m => m.ranking.any && m.ranking == meta.ranking)./(_.name).distinct.join(",")
                        getF(HRF.server.get + "/rankings/" + metas) { text =>
                            val changes = Elo.compute(Elo.parse(text), meta.rankingStart)./~(_.history).%(_.result.game == server.get)
                            def signed(d : Double) = { val r = d.round ; (r >= 0).?("+" + r).|(r.toString) }
                            if (changes.any)
                                note("Rankings: ".hl ~ changes.sortBy(c => -c.after)./(c => c.entry.name.hlb ~ " " ~ c.after.round.toString.hl ~ " (" ~ signed(c.after - c.before) ~ ")").join(", "))
                        }(())
                    }

                    // the draft's factions no seat took, "U <faction> ...", and those banned, "B <faction> ..." (MetaGame.rankingDraft; 2026-11-22),
                    // and the game's landmarks, "K <landmark> ...", and hirelings, "H <hireling> ..." (MetaGame.rankingSetup; 2026-11-23)
                    def draftLines(g : meta.G) : $[String] = {
                        val d : $[(String, String)] = scala.util.Try(meta.rankingDraft(g) ++ meta.rankingSetup(g)).getOrElse(Nil)
                        RankingSeat.kinds./~{ k => val l = d.filter(_._1 == k).map(x => RankingSeat.name(x._2)).filter(_.nonEmpty) ; l.any.$((k +: l).join(" ")) }
                    }

                    def reportResult(g : meta.G, winners : $[Any], note : Elem => Unit) {
                        if (reported.not && HRF.replay.not && meta.ranking.any && server.any) {
                            reported = true
                            // a bot's seat goes with no user ("/<faction>/..."), so a game against bots, or whose people are all on one
                            // team, has a result too, for its final scores in Discord; the rankings count no game with a bot (its lobby's
                            // "bot" lines), so no rating changes (2026-12-19: The River past the Chapel, two people against two Hard bots,
                            // reported nothing, as a result needed people on two sides)
                            val sides = meta.rankingSides(g, winners)./{ case (l, won) => (l./(f => users.get(f).|("") + meta.rankingSeat(g, f)./(_.token).|("")).%(_.nonEmpty), won) }.filter(_._1.any)
                            val people = sides.exists(_._1.exists(_.startsWith("/").not))
                            if (people && sides.exists(_._2) && sides.exists(_._2.not))
                                post(HRF.server.get + "/report-result/" + user + "/" + HRF.secret.get + "/" + server.get, (meta.name +: title.|("%untitled%") +: (sides./{ case (l, won) => (won.?("W").|("L") +: l).join(" ") } ++ meta.rankingFan(g).$("X fan") ++ draftLines(g))).join("\n"))(_ => showRatings(note))
                        }
                    }

                    // Resigning (2026-12-11, asked for; Resign in good-game): the game ends for everyone. With people on two sides or more,
                    // the result goes with it, the player's side (a team in a team game) losing and every other side winning, so the
                    // resigner loses to each other side and the others' ratings don't move against each other
                    resigned.foreach { case (f, u) =>
                        val who = enteredNames.get(u).orElse(preNames.get(u))
                        val faction = meta.parseFaction(f)./(meta.factionName)
                        Resigned.note = |(((u == user).?("You".hlb).|(who./(_.hlb).|("A player".hlb)) ~ faction./(x => " (" ~ x.hh ~ ")").|(Empty) ~ " resigned. The game is over.").spn)
                    }

                    if (HRF.replay.not && server.any)
                        self.single.foreach { me =>
                            notesStore = |(GameNotes.local(meta.settingsKey + ".notes." + HRF.lobby.get + "." + user))
                        }

                    if (HRF.replay.not && server.any && resigned.none)
                        self.single.foreach { me =>
                            resignGame = |({ (game : Any) =>
                                val g = game.asInstanceOf[meta.G]
                                val groups : $[($[meta.F], Boolean)] = scala.util.Try(meta.rankingSides(g, $)).getOrElse($)
                                val sides = groups./{ case (l, _) => (l./~(f => users.get(f)./(_ + scala.util.Try(meta.rankingSeat(g, f)).toOption.flatten./(_.token).|(""))), l.has(me).not) }.filter(_._1.any)
                                val rated = meta.ranking.any && sides.num >= 2 && sides.exists(_._2) && sides.exists(_._2.not)
                                val fan = scala.util.Try(meta.rankingFan(g)).getOrElse(false)
                                val result = rated.??(sides./{ case (l, won) => (won.?("W").|("L") +: l).join(" ") } ++ fan.$("X fan") ++ draftLines(g))
                                val shown = scala.util.Try(meta.rankingSeat(g, me)).toOption.flatten./(_.faction).|(meta.factionName(me))
                                val counts = rated && fan.not
                                val q = "Resign this game?\n\nThe game ends for every player" + sides.exists(s => s._2.not && s._1.num > 1).??(", and your team loses") + "." +
                                    counts.??(" It counts as your loss in the rankings.") + "\n\nThis can't be undone."
                                if (dom.window.confirm(q))
                                    postF(HRF.server.get + "/resign/" + user + "/" + HRF.secret.get + "/" + HRF.lobby.get, (meta.name +: title.|("%untitled%") +: (result :+ ("R " + shown))).join("\n")) { r =>
                                        if (r == "over")
                                            dom.window.alert("This game has already ended.")
                                        dom.document.location.reload()
                                    } {
                                        dom.window.alert("The resignation didn't go through. Please try again.")
                                    }
                            })
                        }

                    startGame(seating, difficulties, state.selected, self, journal, title.|("%untitled%"), () => names, ServerSwitches, reportResult)

                    reread()

                    if (HRF.replay.not) {
                        val lobby = HRF.lobby.get
                        val user = HRF.user.get

                        val link = HRF.offsite.any.?(HRF.param("play").get).||(dom.document.location.pathname.split('/').$.drop(3).single).|("unknown/link")
                        val faction = users.keys.$.%(k => users(k) == user).single
                        val name = preNames.get(user).|("")

                        val prefix = meta.settingsKey + ".online.game." + lobby + "."

                        val rg = OnlineGame(HRF.now().getTime(), version.|("unknown.version"), meta.name, lobby, title.|("Unknown Title"), options.of[ImportantOption]./(meta.writeOption), faction.$./(f => PlayerLink(meta.writeFaction(f), link, name)), faction.none.??(link), $)

                        val time = Local.list(prefix)./(_.drop(prefix.length).toDouble).maxOr(0)

                        val og = (time > 0).?(HRF.parseOnlineGame(lobby, time, Local.get(prefix + time, ""))).|(rg)

                        val ng = og.copy(links = (og.links ++ rg.links).distinctBy(_.key), spectate = og.spectate.some || rg.spectate.some | "")

                        Local.set(prefix + ng.time, HRF.writeOnlineGame(ng))
                    }
                }
                else {
                    if (cycle.not) {
                        cycle = true
                        setTimeout(15000) {
                            cycle = false
                            reread()
                        }
                    }
                }
            }

            reread()
        }
        else
        if (HRF.flag("quick")) {
            def generateFactions() : $[meta.F] = {
                var i = 0

                while (i < 1000) {
                    var l = HRF.paramList("factions")./(meta.parseFaction(_).get).some.|({
                        val included = HRF.paramList("include")./(meta.parseFaction(_).get)
                        val excluded = HRF.paramList("exclude")./(meta.parseFaction(_).get)
                        val total = meta.quickMin.to(meta.quickMax).$.shuffle.head
                        included ++ meta.factions.diff(excluded).diff(included).shuffle.take(total).drop(included.num)
                    })

                    if (meta.validateFactionCombination(l).is[ErrorResult].not)
                        return l

                    i += 1
                }

                throw new Error("could not generate a valid quick faction combination")
            }

            val factions = generateFactions()

            var difficulties = factions./(f => f -> Bot(meta.defaultBot(f))).toMap[meta.F, Difficulty]

            var options = OptionsState(meta.optionsFor(factions.num, factions), meta.mandatoryFor(factions.num, factions), $, meta.defaultsFor(factions.num, factions)).checkDimmed()

            HRF.paramList("human")./(meta.parseFaction(_).get).some.|($(factions.shuffle.head)).foreach { h =>
                difficulties += h -> HRF.flag("debug").?(BotDebug(meta.defaultBot(h))).|(Human)
            }

            HRF.paramList("options")./~(meta.parseOption).use { o =>
                options = OptionsState(meta.optionsFor(factions.num, factions), meta.mandatoryFor(factions.num, factions), o, meta.defaultsFor(factions.num, factions)).checkDimmed()
            }

            val journal = new MemoryJournal[meta.gaming.ExternalAction](meta)

            startGame(factions, difficulties, meta.startOptions(options.actual, factions.num), $, journal, meta.randomGameName(), () => Map(), NoSwitches)
        }
        else
            if (hrf.HRF.flag("fastsetup"))
                startSetup(meta.indistinguishableFactions.?(meta.factions.take(4)).|(meta.factions.take(10).combinations(4).$.shuffle(0)), false)
            else {
                history.pushState("/play/" + meta.name, () => {})

                if (delayMainMenu > 0)
                    setTimeout(delayMainMenu) {
                        metaMenu()
                    }
                else {
                    metaMenu()
                }
            }
    }

    def metaMenu() {
        val title = meta.label.hl.spn(xstyles.larger110)(ExternalStyle(meta.titleFont.|("")))

        // the last row's three, side by side
        val third = ZBasic.choice :+ ExternalStyle("menu-third")

        def goQuickGame() {
            history.pushState("/play/" + meta.name + "/quick", () => metaMenu())
            savedGamesMenu("quick", "New Quick Game", () => quickGame())
        }

        def goHotseat() {
            history.pushState("/play/" + meta.name + "/hotseat", () => metaMenu())
            savedGamesMenu("hotseat", "New Local Game", () => customGame(false))
        }

        def goSolo() {
            history.pushState("/play/" + meta.name + "/solo", () => metaMenu())
            savedGamesMenu("solo", "New Solo Game", () => soloGame())
        }

        def goOnline() {
            history.pushState("/play/" + meta.name + "/online", () => metaMenu())
            onlineGame()
        }

        def goTutorial() {
            history.pushState("/play/" + meta.name + "/tutorial", () => metaMenu())
            tutorialMenu()
        }

        def goHowToPlay() {
            history.pushState("/play/" + meta.name + "/how-to-play", () => metaMenu())
            howToPlayMenu()
        }

        def goMode(mode : String) {
            history.pushState("/play/" + meta.name + "/" + mode, () => metaMenu())
            modeMenu(mode)
        }

        def goRankings() {
            history.pushState("/play/" + meta.name + "/rankings", () => metaMenu())
            rankingsMenu()
        }

        def goTournament() {
            history.pushState("/play/" + meta.name + "/tournament", () => metaMenu())
            tournamentMenu()
        }

        ui.action.asker.zask(
            meta.underConstruction.$(ZOption(title, Div("This game is very much " ~ "under construction".styled(xstyles.warning) ~ "." ~ Break ~ "Expect missing rules, bugs and placeholder art.", ZBasic.info))) ++
            meta.menuAbout./(e => ZOption(title, Div(e, ZBasic.info))).$ ++
            (
                meta.tutorialLessons.any.$(ZBasic(title, "Tutorial".hlb, () => goTutorial())) ++
                $(ZBasic(title, "Quick Game".hlb, meta.factions.%(f => meta.getBots(f).has(meta.defaultBot(f))).any.??(() => goQuickGame()))) ++
                $(ZBasic(title, "Local Game".hhb, () => goHotseat())) ++
                meta.soloFaction./(s => ZBasic(title, ("Solo vs " + meta.factionName(s).split(' ').head).hhb, () => goSolo())).$ ++
                meta.modes./{ case (label, mode) => ZBasic(title, label.hhb, () => goMode(mode)) } ++
                meta.linkedModes./{ case (label, l) => ZBasic(title, label.hhb, () => {
                    HRF.metas.%(_.name == l).single./{ m =>
                        new HRFMetaUI(ui, m, 800)(baseResources).withMeta()
                    }.|(throw new Error("meta not found " + l))
                }) } ++
                $(ZBasic(title, "Play Online".hlb, (HRF.server.any && HRF.offline.not).??(() => goOnline()))) ++
                (meta.howToPlay.any || meta.howToPlayLinks.any).$(ZBasic(title, "How to Play".hhb, () => goHowToPlay())) ++
                (meta.ranking.any && HRF.server.any && HRF.offline.not).$(ZBasic("Players", "Rankings".hhb, () => goRankings())) ++
                // the site's tournament, on the menu of the game whose tournament it is (Root's, played in Advanced Setup), and on
                // the menu of the meta its games use (Root's Adset, 2026-11-20), where it opens that game's Tournament page
                (meta.tournament.exists(_ != meta.name) && HRF.server.any && HRF.offline.not).$(ZBasic("Players", "Tournament".hhb, () => goTournament())) ++
                (meta.tournament.has(meta.name) && HRF.server.any && HRF.offline.not).??(
                    HRF.metas.%(m => m.name != meta.name && m.tournament.has(meta.name)).take(1)./(m => ZBasic("Players", "Tournament".hhb, () => dom.document.location.assign("/play/" + m.name + "/tournament"))))
            ) ++
            meta.intLinks./((t, l) => ZBasic("Other ways to play", t, () => {
                HRF.metas.%(_.name == l).single./{ m =>
                    new HRFMetaUI(ui, m, 800)(baseResources).withMeta()
                }.|(throw new Error("meta not found " + l))
            })) ++
            meta.extLinks./((t, l) => ZOption(Div(meta.extLinksName), Link(l, t.div(xstyles.divint) ~ Image("external-link")(xstyles.explain)(xstyles.clickThrough), ZBasic.infoch ++ $(xstyles.link)))) ++
            // $(ZOption(Div(Empty, xlo.grow6), Empty)) ++
            $(ZBasic(" ", Div("Settings"), () => miscellaneous(), third)) ++
            meta.showAbout.$(ZBasic(" ", Div("About"), () => aboutMenu(), third)) ++
            // Back to the site's main screen (/play), or to the game whose menu links here (Northgard for its Adset);
            // loaded afresh, so nothing of this game's menus is left over
            // (in a one-game mode only a linked mode's, Adset's Back to Northgard)
            { val parent = HRF.metas.%(_.linkedModes.exists(_._2 == meta.name)).single
                (HRF.offline.not && (SingleGame.on.not || parent.any)).$(ZBasic(" ", Div("Back"), () => dom.document.location.assign("/play" + parent./("/" + _.name).|("")), third))
            }
        )

        if (HRF.segments.headOption.exists(_.startsWith("tutorial")) && meta.tutorialLessons.any)
            goTutorial()
        else
        if (HRF.segments.startsWith($("how-to-play")) && (meta.howToPlay.any || meta.howToPlayLinks.any)) {
            HRF.segments = $
            goHowToPlay()
        }
        else
        // (the segments used up, so that their pages' Back, which shows this menu again, doesn't open them again: a page opened
        // from its link, as the Tournament's from Discord, couldn't be left, 2026-11-20)
        if (HRF.segments.startsWith($("rankings")) && meta.ranking.any && HRF.server.any && HRF.offline.not) {
            HRF.segments = $
            goRankings()
        }
        else
        if (HRF.segments.startsWith($("tournament")) && meta.tournament.exists(_ != meta.name) && HRF.server.any && HRF.offline.not) {
            HRF.segments = $
            goTournament()
        }
        else
        if (HRF.segments.startsWith($("quick")))
            goQuickGame()
        else
        if (HRF.segments.startsWith($("hotseat")))
            goHotseat()
        else
        if (HRF.segments.startsWith($("solo")) && meta.soloFaction.any)
            goSolo()
        else
        if (HRF.segments.startsWith($("online")))
            goOnline()
        else
        if (meta.modes.exists(m => HRF.segments.startsWith($(m._2))))
            goMode(HRF.segments.head)
        else
            HRF.segments = $
    }

    // The menu's How to Play (Pincer's and Company of Heroes', 2026-11-24): the publisher's pages for the rules, then how to play
    // the game on this site, one section a heading
    def howToPlayMenu() {
        val label = "How to Play".hlb

        ui.action.asker.zask(
            meta.howToPlayLinks./((t, l) => ZOption(Div("Official rules"), Link(l, t.div(xstyles.divint) ~ Image("external-link")(xstyles.explain)(xstyles.clickThrough), ZBasic.infoch ++ $(xstyles.link)))) ++
            meta.howToPlay./{ case (t, body) => ZOption(t.hlb.div, Div(body./(e => Div(e, xstyles.paragraph)).merge, ZBasic.info)) } ++
            $(ZBasic(" ", "Back", () => history.popState()))
        )

        ui.action.scroll.scrollTop = 0
    }

    // The main menu's Tutorial (Northgard's): its lessons, each on its own page with the next one a tap away, and a practice game
    // against bots with the meta's options, saved in the browser like the other local games
    def tutorialMenu() {
        val label = "Tutorial".hlb
        val lessons = meta.tutorialLessons
        val games = meta.tutorialGames

        def group(i : Int) = meta.tutorialLessonGroup(i)

        // a group's practice game is offered after its last lesson
        def gameAfter(i : Int) = (i + 1 == lessons.num || group(i + 1) != group(i)).??(games.%(_._1 == group(i)))

        def goLesson(i : Int) {
            history.pushState("/play/" + meta.name + "/tutorial/lesson", () => tutorialMenu())
            lesson(i)
        }

        def lesson(i : Int) {
            val (t, body) = lessons(i)

            ui.action.asker.zask(
                $(ZOption(("Lesson " + (i + 1) + " of " + lessons.num).txt.div ~ t.hlb.div, Div(body./(e => Div(e)).merge, ZBasic.info))) ++
                gameAfter(i)./(g => ZBasic(" ", ("Start the " + (games.num > 1).?(group(i) + " ").|("") + "Practice Game").hlb, () => {
                    history.popState()
                    goPractice(g)
                })) ++
                (i + 1 < lessons.num).$(ZBasic(" ", "Next: ".txt ~ lessons(i + 1)._1.hh, () => lesson(i + 1))) ++
                (i > 0).$(ZBasic(" ", "Previous: ".txt ~ lessons(i - 1)._1, () => lesson(i - 1))) ++
                $(ZBasic(" ", "All Lessons", () => history.popState()))
            )

            ui.action.scroll.scrollTop = 0
        }

        def practice(g : (String, Elem, String, $[meta.F], Map[meta.F, String], $[meta.O])) {
            HRF.segments = $

            val (_, _, kind, seating, bots, options) = g
            val difficulties = seating./(f => f -> bots.get(f)./(b => Bot(b) : Difficulty).|(Human)).toMap

            startGame(seating, difficulties, options, $, newLocalGame(kind, seating, difficulties, options, "Tutorial"), "Tutorial", () => Map(), NoSwitches)
        }

        // the first game's address is .../tutorial/practice, as it always was; the others' .../tutorial/<kind>
        def path(g : (String, Elem, String, $[meta.F], Map[meta.F, String], $[meta.O])) = (g._3 == "tutorial").?("practice").|(g._3)

        def goPractice(g : (String, Elem, String, $[meta.F], Map[meta.F, String], $[meta.O])) {
            history.pushState("/play/" + meta.name + "/tutorial/" + path(g), () => tutorialMenu())
            savedGamesMenu(g._3, "New Practice Game", () => practice(g))
        }

        ui.action.asker.zask(
            $(ZOption(label, Div(meta.tutorialAbout, ZBasic.info))) ++
            lessons.zipWithIndex./{ case ((t, _), i) => ZBasic(group(i), ((i + 1) + ". ").txt ~ t, () => goLesson(i)) } ++
            games./(g => ZBasic("Practice", g._2, () => goPractice(g))) ++
            ZBasic(" ", "Back", () => {
                history.popState()
            }).?
        )

        // savedGamesMenu's own address for a new game is .../<kind>/new (.../tutorial/new for the first)
        games.%(g => HRF.segments.startsWith($(g._3, "new"))).take(1).foreach(goPractice)
        if (HRF.segments.any) {
            games.%(g => HRF.segments.startsWith($("tutorial", path(g)))).take(1) match {
                case List(g) =>
                    HRF.segments = $
                    goPractice(g)
                case _ =>
                    HRF.segments = $
            }
        }
    }

    // A mode from the main menu (Northgard's Training Grounds): a local or an online game, set up with the mode's factions and options
    def modeMenu(mode : String) {
        val label = meta.modes.find(_._2 == mode)./(_._1).|(mode).hlb

        def goLocal() {
            history.pushState("/play/" + meta.name + "/" + mode + "/local", () => modeMenu(mode))
            HRF.segments = $
            startSetup(meta.modeFactions(mode), false, mode = |(mode))
        }

        def goOnline() {
            history.pushState("/play/" + meta.name + "/" + mode + "/online", () => modeMenu(mode))
            HRF.segments = $
            startSetup(meta.modeFactions(mode), true, mode = |(mode))
        }

        ui.action.asker.zask(
            $(ZOption(label, Div(meta.modeAbout(mode), ZBasic.info))) ++
            $(ZBasic(label, "Local Game".hhb, () => goLocal())) ++
            $(ZBasic(label, "Play Online".hlb, (HRF.server.any && HRF.offline.not).??(() => goOnline()))) ++
            ZBasic(" ", "Back", () => {
                history.popState()
            }).?
        )

        if (HRF.segments.startsWith($(mode, "local")))
            goLocal()
        else
        if (HRF.segments.startsWith($(mode, "online")) && HRF.server.any && HRF.offline.not)
            goOnline()
        else
            HRF.segments = $
    }

    def miscellaneous(download : Boolean = false, clearing : Boolean = false) {
        val versions = $("0.8.125")

        ui.action.asker.zask(
            versions./(v => ZBasic("Previous Stable Versions", "HRF " + v, () => {
                val l = dom.document.location
                val search = ("version=" + v) +: l.search.drop(1).split('&').$.%(_.startsWith("version").not).but("")
                val url = l.origin + l.pathname + "?" + search.join("&") + l.hash
                ui.logger.alog(("Reload " + url).spn.div, _ => {})
                dom.document.location.assign(url)
            }, ZBasic.choice ++ $(xlo.fullwidth) ++ $(xstyles.link))) ++
            $(ZBasic("UI", "Interface", () => {
                editSettings {
                    miscellaneous()
                }
            }, ZBasic.choice ++ $(xlo.fullwidth))) ++
            $(ZBasic("Offline Version", download.not.?("Download".styled(xstyles.warning)).|("Preparing Download".hh ~ " (may take a few minutes)"), download.not.??(() => {
                val assets = meta.assets./~(_.get)

                val sources = assets./(a => a.name -> ("webp2/" + meta.path + "/images/" + a.copy(ext = "webp").src)).toMap
                val preload = HRF.embedded.?(assets./(a => a.name -> a.name)).|(assets.%(_.lzy == Laziness.Immediate)./(a => a.name -> sources(a.name)))
                val loader = HRF.embedded.?(new WrappedEmbeddedImageLoader(s => "asset-" + s)).|(HRF.imageCache)

                ui.logger.alog("Loading assets".spn.div)

                var i = 0

                loader.onLoad = (url, result) => {
                    i += 1

                    if (i % (preload.num / 23 + 1) == 0)
                        ui.logger.alog("*".spn)
                }

                // and the menus' pictures, which an offline copy shows without the site
                val menus = HRF.embedded.not.??(resources.images.sources.$.%((key, url) => resources.images.loaded.contains(key).not && HRFR.original.images.sources.contains(key)))

                loader.wait(preload.rights ++ menus.rights) {
                    val loaded = (menus ++ preload)./((key, url) => key -> loader.get(url)).toMap

                    val combined = Resources(ImageResources(loaded ++ resources.images.loaded, sources ++ resources.images.sources, HRF.imageCache), () => Map())

                    val filename = "hrf--" + meta.name + "--" + HRF.version + "--offline"

                    Quine.save(meta)("HRF", $, $, combined, new MemoryJournal[meta.gaming.ExternalAction](meta), filename, false, HRF.server.|(""), miscellaneous())
                }

                miscellaneous(true)
            }), ZBasic.choice ++ $(xlo.fullwidth))) ++
            clearing.$(ZOption("Local Storage", Div("This erases the local games, settings and player key kept in this browser. Without the key this device no longer holds your names: sign in again with a code.", ZBasic.info))) ++
            clearing.$(ZBasic("Local Storage", "Keep My Data".hh, () => miscellaneous(), ZBasic.choice ++ $(xlo.fullwidth))) ++
            $(ZBasic("Local Storage", clearing.?("Yes, Erase Everything").|("Clear All Data").styled(xstyles.error), () => {
                if (clearing) {
                    hrf.web.Local.clear()
                    settings = $
                    applySettings(settings)
                    miscellaneous()
                }
                else
                    miscellaneous(clearing = true)
            }, ZBasic.choice ++ $(xlo.fullwidth))) ++
            $(ZBasic(" ", "Done".hh, () => {
                metaMenu()
            }, ZBasic.choice ++ $(xlo.fullwidth)))
        )
    }

    // Rankings (Elo, PlayerKey): every rated player, tapping one shows their games; the names this browser holds and its player code.
    // The look (2026-11-18) is the rk- classes in index.html: the faction glyphs and colours, rating badges, bars and the ladder rows.
    // the server's answers to a Discord username (DiscordBot in good-game; 2026-11-20)
    def discordNotFound = "No one on the Discord server has that username. Check the spelling (it's the name under your display name in your Discord profile), and join the server first if you haven't."

    def discordNoBot = "Usernames can't be looked up yet, so give your Discord user ID for now. " + "In Discord, open Settings, then Advanced (on a phone, it's under App Settings), and turn on Developer Mode. Then tap or right-click your own name and pick Copy User ID: a long number like 123456789012345678. Your username can't ping you."

    def rankingsMenu() {
        val server = HRF.server.get
        val title = (meta.label + " Rankings").hl.spn(xstyles.larger110)
        val metas = HRF.metas.%(m => m.ranking.any && m.ranking == meta.ranking)./(_.name).distinct.join(",")

        // the faction glyphs, before the game's assets load (the same paths as the game's)
        // the metas on this ladder: Advanced Setup's factions are seats, so a seat's faction is looked up in all of them (Root's)
        val ladderMetas = (meta +: HRF.metas.%(m => m.ranking.any && m.ranking == meta.ranking)).distinct
        // where a new player's rating starts (Root's 1100 since 2026-11-27)
        val start = meta.rankingStart
        // (each meta names its own: Root's "<faction>-glyph", Northgard's "clan-<clan>")
        val glyphSources = ladderMetas./~{ m =>
            val names = (m.factions./~(f => m.glyph(f)) ++ m.rankingTiers./~(_.icon) ++ m.rankingTitles./~{ case (t, _) => m.rankingTitleIcon(t) })./(_.toLowerCase).toSet
            m.assets./~(_.get).%(a => a.name.endsWith("-glyph") || a.name.startsWith("overview-") || names.contains(a.name.toLowerCase))./(a => a.name.toLowerCase -> ("webp2/" + m.path + "/images/" + a.copy(ext = "webp").src))
        }.toMap

        implicit val resources : Resources = this.resources.copy(images = this.resources.images.copy(sources = glyphSources ++ this.resources.images.sources))

        def css(names : String*) : $[Style] = names.$./(n => ExternalStyle(n))
        def box(e : Elem, names : String*) = Div(e, css(names : _*))
        def tag(e : Elem, names : String*) = Span(e, css(names : _*))
        def num(s : String) = tag(Text(s), "rk-num")
        def heading(s : String) : Elem = tag(Text(s), "rk-h")
        // the tournament champion's name is golden on the ladder until the next champion (good-game/Tournament.scala)
        var golden : |[String] = None
        def rkName(n : String) : Elem = (golden.exists(_.toLowerCase == n.toLowerCase) || Champion.is(n)).?(tag(Text("🏆 " + n), "rk-name", "hrf-golden")).|(tag(Text(n), "rk-name"))

        def back = ZBasic(" ", Div("Back"), () => metaMenu())

        def rating(p : Elo.Player) = p.rating.round.toString + p.provisional.??("?")

        def signed(d : Double) = { val r = d.round ; (r >= 0).?("+" + r).|(r.toString) }

        var mine = $[String]()

        // the tiers (Root's, after rootelo): a player's tier once they're past the provisional games
        val tiers = ladderMetas./(_.rankingTiers).find(_.any).|($)

        // (all: the ladder the player is on, sorted by rating, for a tier kept to its top places)
        def tierOf(p : Elo.Player, all : $[Elo.Player]) : |[RankingTier] = if (p.provisional) None else RankingTier.of(tiers, p.rating, all.%(_.provisional.not).indexWhere(_.name == p.name))

        def tierRange(t : RankingTier) = t.min./(m => m.round + "+" + t.top./(n => " · #" + n).|("")).|("under " + tiers.flatMap(_.min).minOption./(_.round).|(0))

        // a provisional player's tier: a dash, or the game's word for it (Company of Heroes' Placement)
        def unplaced = ladderMetas./~(_.rankingUnplaced).headOption./(u => tag(Text(u), "rk-tier", "rk-tier-placement")).|(tag(Text("–"), "rk-tier", "rk-tier-none"))

        // the ladder hides the provisional players until asked, as rootelo hides its tierless ones
        var showProvisional = false

        val tierWord = ladderMetas./(_.rankingTierWord).find(_ != "Tier").|("Tier")
        val titles = ladderMetas./(_.rankingTitles).find(_.any).|($)
        val modes = ladderMetas.exists(_.rankingModes)
        // every mode its own ladder, none of them together (Company of Heroes)
        val apart = modes && ladderMetas.exists(_.rankingModesApart)
        // the Northgard ladder speaks of clans, the others of factions
        val clans = meta.ranking.has("nort")
        val codexNote = ladderMetas./~(_.rankingTiersNote(Elo.provisional, start)).headOption
        val notTracked = ladderMetas./~(_.rankingNotTracked).headOption


        val modeNames = ladderMetas./(_.rankingModeNames).headOption.|($("1v1", "2v2", "FFA", "Teams"))

        // a game's mode: one player a side, two sides (1v1) or more (free-for-all); two sides of two (2v2); other teams
        def modeOf(r : Elo.Result) : String = {
            val sizes = r.sides./(_.entries.num)
            if (sizes.forall(_ == 1)) (sizes.num == 2).?("1v1").|("FFA")
            else if (sizes == $(2, 2)) "2v2"
            else if (sizes == $(3, 3) && modeNames.has("3v3")) "3v3"
            else if (sizes == $(4, 4) && modeNames.has("4v4")) "4v4"
            else "Teams"
        }


        // the mode the ladder and the clan stats show (None: every mode)
        var mode : |[String] = None

        var results = $[Elo.Result]()

        // by wins in every mode, as the game's ranks are, whatever mode the ladder shows
        def winsOf(name : String) = results.%(_.rated).count(r => r.sides.exists(s => s.won && s.names.exists(_.toLowerCase == name.toLowerCase)))
        def titleOf(p : Elo.Player) : |[String] = titles.filter(_._2 <= winsOf(p.name)).lastOption./(_._1)
        // a rank's name, after its icon where the game has one (Northgard's, the video game's; 2026-12-18)
        def titleIcon(t : String) : |[Elem] = ladderMetas./~(_.rankingTitleIcon(t)).find(i => glyphSources.contains(i.toLowerCase))./(i => Image(i, css("rk-title-icon"), |(t)) : Elem)
        def titleElem(t : String, names : String*) : Elem = tag(titleIcon(t).|(Empty) ~ Text(t), ("rk-title" +: names) : _*)
        // in a leaderboard row, where room is short, the icon alone (its name on hover)
        def titleShort(t : String) : Elem = titleIcon(t)./(i => tag(i, "rk-title", "rk-title-only")).|(tag(Text(t), "rk-title"))

        def percent(x : Double) = (math.round(x * 1000) / 10.0).toString + "%"
        def percent0(x : Double) = math.round(x * 100) + "%"
        def plural(n : Int, s : String) = n + " " + s + (n != 1).??("s")

        // a faction as a seat records it ("Vagabond (Thief)"): its glyph and its name as the game styles it (its colour)
        // group: the picker section it is in (Root's "Fan Factions", "Mirror Factions"; Northgard's fan and prototype clans), None for the official ones
        case class Ranked(glyph : |[String], elem : Elem, group : |[String])

        val rankedCache = mutable.Map[String, |[Ranked]]()

        def factionOf(name : String) : |[Ranked] = rankedCache.getOrElseUpdate(name, {
            val base = name.takeWhile(_ != '(').trim
            ladderMetas.view.flatMap(m => m.factions.find(f => m.factionName(f) == base)./(f => Ranked(m.glyph(f), m.rankingElem(f), m.factionGroup(f)./{ case Text(t) => t ; case _ => "Other" }))).headOption
        })

        def colourStyles(e : Elem) : $[Style] = e match {
            case Span(Text(_), ss) => ss
            case Span(e, _) => colourStyles(e)
            case Div(e, _) => colourStyles(e)
            case Concat(a, _) => colourStyles(a)
            case _ => $
        }

        def colour(name : String) : $[Style] = factionOf(name)./(r => colourStyles(r.elem)).|($)

        def glyph(name : String, size : String = "rk-glyph") : Elem =
            factionOf(name).flatMap(_.glyph).filter(g => glyphSources.contains(g.toLowerCase)).map(g => Image(g, css(size), |(name)) : Elem).getOrElse(tag(Text(name.take(1)), size, "rk-glyph-none"))

        def factionName(name : String) : Elem = Span(Text(name), colour(name) ++ css("rk-fname"))

        // a rating as a badge, its ring by band: 100 over the start and up, the start and up, under the start; a provisional rating has a dashed ring
        def badge(p : Elo.Player, large : Boolean = false) =
            tag(num(p.rating.round.toString) ~ p.provisional.?(tag(Text("?"), "rk-q")).|(Empty), "rk-badge", large.?("rk-badge-large").|("rk-badge-small"), (p.rating >= start + 100).?("rk-t3").|((p.rating >= start).?("rk-t2").|("rk-t1")), p.provisional.?("rk-prov").|("rk-firm"))

        def delta(d : Double) = { val r = d.round ; tag(Text(signed(d)), "rk-num", "rk-delta", (r > 0).?("rk-up").|((r < 0).?("rk-down").|("rk-even"))) }

        // the factions a player played most, for their row
        def favourites(p : Elo.Player) : $[String] = p.history.flatMap(_.entry.seat).map(_.faction.takeWhile(_ != '(').trim).groupBy(identity).toList.sortBy(x => (-x._2.size, x._1)).map(_._1).take(3)

        // the rankings' tables (2026-12-18, asked for: tables, not pills): a header row of column names, then a row per entry,
        // each a grid of the same columns (rk-tbl-<kind> in index.html), the first column the name, the others numbers
        def cell(s : String) = num(s)(css("rk-c"))
        def headRow(group : Elem, kind : String, labels : $[String]) = ZOption(group, box(labels./(l => tag(Text(l), "rk-th")).merge, "rk-thead", "rk-tbl-" + kind))
        def round1(x : Double) = (math.round(x * 10) / 10.0).toString.stripSuffix(".0")

        // one stat (a faction, a seat): its glyph or seat number and name, then games, score, average, what a seat would expect and relative score
        def statRow(st : Elo.Stat, icon : Elem, label : Elem, expected : |[Double], withExpected : Boolean) =
            box(
                tag(icon ~ label, "rk-cname") ~
                cell(st.games.toString) ~
                cell((math.round(st.score * 100) / 100.0).toString.stripSuffix(".0")) ~
                cell(st.average./(round1).|("–")) ~
                withExpected.?(cell(expected./(percent0).|("–")) : Elem).|(Empty) ~
                num(percent(st.relative))(fewCss(st.games)),
            "rk-trow", "rk-tbl-stat" + withExpected.??("-exp"))

        def statHead(group : Elem, first : String, withExpected : Boolean) = headRow(group, "stat" + withExpected.??("-exp"), $(first, "Games", "Score", "Avg " + unit) ++ withExpected.$("Expected") ++ $("Relative"))

        // the stats split into the official factions, then each picker section (fan, mirror, prototype), a table each (2026-12-18, asked for)
        def sectionOf(name : String) : |[String] = factionOf(name)./~(_.group)
        def official = clans.?("Official Clans").|("Official Factions")
        def bySection[T](l : $[T], key : T => String) : $[(String, $[T])] = {
            val groups = l./(x => sectionOf(key(x))).distinct
            (groups.%(_.none) ++ groups.%(_.any))./(g => (g./(s => s.take(1).toUpperCase + s.drop(1)).|(official), l.%(x => sectionOf(key(x)) == g)))
        }

        def factionRows(group : Elem, l : $[Elo.Stat], expected : String => |[Double]) = {
            val withExpected = l.exists(st => expected(st.key).any)
            l.any.$(statHead(group, clans.?("Clan").|("Faction"), withExpected)) ++
            l./(st => ZOption(group, statRow(st, glyph(st.key, "rk-glyph-mini"), factionName(st.key), expected(st.key), withExpected)))
        }

        def seatRows(group : Elem, l : $[Elo.Stat], expected : String => |[Double]) = {
            val withExpected = l.exists(st => expected(st.key).any)
            l.any.$(statHead(group, "Seat", withExpected)) ++
            l./(st => ZOption(group, statRow(st, tag(num(st.key.takeWhile(_ != ' ')), "rk-seat"), tag(Text(st.key.contains(' ').?("of " + st.key.dropWhile(_ != ' ').drop(4)).|("")), "rk-fname"), expected(st.key), withExpected)))
        }

        def note(group : Elem, e : Elem) = ZOption(group, box(e, "rk-note"))

        def player(p : Elo.Player, all : $[Elo.Player]) {
            val seats = p.history./~(c => c.entry.seat./(e => (c.result, c.side, e)))
            val rank = all.indexOf(p) + 1

            def figure(n : String, label : String) = tag(num(n)(css("rk-figure-n")) ~ tag(Text(label), "rk-figure-l"), "rk-figure")

            ui.action.asker.zask(
                tabs("Player's Journey", all) ++
                $(ZOption(Empty, box(
                    box(badge(p, true) ~ tag(Text(p.name), "rk-profile-name") ~ tierOf(p, all)./(t => tierPill(t)).|(Empty) ~ titleOf(p)./(t => titleElem(t)).|(Empty) ~ tag(Text(p.provisional.?("Provisional · " + p.games + " of " + Elo.provisional + " games").|("Rank " + rank)), "rk-profile-rank"), "rk-profile-head") ~
                    box(figure(p.games.toString, "games") ~ figure(p.wins.toString, "won") ~ figure(percent0(p.wins.toDouble / p.games), "win rate") ~ figure(p.peak.round.toString, "peak"), "rk-figures"),
                "rk-profile"))) ++
                tiers.any.??(journey(p, all)) ++
                factionRows(heading("By faction"), Elo.stats(seats, _.faction), _ => None) ++
                seatRows(heading("By turn order"), Elo.stats(seats, e => e.seat + " of " + e.players).sortBy(_.key), k => k.split(' ').last.toIntOption./(1.0 / _)) ++
                p.history.reverse./{ c =>
                    ZOption(heading("Games"), box(
                        tag(Text(c.won.?("Won").|("Lost")), "rk-result", c.won.?("rk-won").|("rk-lost")) ~
                        c.entry.seat./(e => glyph(e.faction)).|(tag(Empty, "rk-glyph", "rk-glyph-none")) ~
                        tag(
                            tag(Text(c.result.title), "rk-game-title") ~
                            tag(Text(c.result.time.take(10) + c.entry.seat./(e => " · " + e.faction + ", seat " + e.seat + e.score./(x => " · " + (x == "D").?("dominance").|(x + " " + unit)).|("")).|("") + " · against ") ~ Champion.in(c.opponents.join(", ")), "rk-sub"),
                        "rk-who") ~
                        tag(delta(c.after - c.before) ~ tag(num(c.after.round.toString), "rk-after"), "rk-change"),
                    "rk-game"))
                } ++
                $(ZBasic(" ", Div("Back"), () => show(all)))
            )
        }

        // a row of cells to pick from, the picked one lit (the tabs, the modes, the player counts; they were pills until 2026-12-18)
        def cells(group : Elem, l : $[(String, Elem, Boolean, () => Unit)], kind : String) =
            l.any.$(ZOption(group, Div(l./{ case (k, e, on, _) => Parameter(k, OnClick(Div(e, css("rk-cell") ++ on.$(ExternalStyle("rk-cell-on")) ++ $(xlo.pointer)))) : Elem }.merge, css("rk-cells", kind)), {
                case p => l.find(_._1 == p).foreach(_._4())
            }))

        // the players counts the games had, for the stats' filter (None: every game)
        def playerCounts = results./(_.players).distinct.sorted

        def filterOptions(group : Elem, n : |[Int], go : |[Int] => Unit) =
            (playerCounts.num > 1).??(cells(group, $(("all", Text("All games") : Elem, n.none, () => go(None))) ++ playerCounts./(k => ("p" + k, Text(k + " players") : Elem, n.has(k), () => go(|(k)))), "rk-filters"))

        def unit = meta.ranking.has("nort").?("fame").|(meta.ranking.has("pincer").?("Royal Seals").|("VP"))

        // what the numbers count comes after them
        def counted = heading("How this is counted")

        // too few games to say much
        def few(n : Int) = (n < 5).??(" · few games")
        def fewCss(n : Int) = css("rk-pct") ++ (n < 5).$(ExternalStyle("rk-few"))

        def explainStats = "From the finished online games" ~ meta.ranking.has("root").?(" (bots too, before 2026-11-18)").|(" with people on two sides or more") ~ ". Score: " ~ "1".hl ~ " for a win, shared between the winning sides (a coalition, a shared win); relative score: score per game; average score: the " ~ unit ~ " at the end" ~ meta.ranking.has("root").??(" (a dominance not counted)") ~ "."

        def factions(all : $[Elo.Player], n : |[Int]) {
            val seats = Elo.seats(results.%(r => n.forall(_ == r.players) && (modes.not || mode.forall(_ == modeOf(r)))))
            ui.action.asker.zask(
                $(ZOption((meta.label + clans.?(" Clan Stats").|(" Faction Stats")).hl.spn(xstyles.larger110), Empty)) ++
                tabs(clans.?("Clans").|("Factions"), all) ++
                modeChips(heading("Mode"), () => factions(all, n)) ++
                filterOptions(heading("Players"), n, factions(all, _)) ++
                bySection(Elo.stats(seats, _.faction), (st : Elo.Stat) => st.key)./~{ case (h, l) => factionRows(heading(h), l, _ => n./(1.0 / _)) } ++
                seats.none.$(note(heading(clans.?("Clans").|("Factions")), "No games yet.".txt)) ++
                $(ZOption(counted, box(explainStats ~ n./(k => " Expected: what a seat would win in a " + k + " player game (" + percent0(1.0 / k) + ").").|(""), "rk-note"))) ++
                $(ZBasic(" ", Div("Back"), () => show(all)))
            )
        }

        // the draft stats (2026-11-22, asked for): in the games with a draft (Advanced Setup, Northgard's Adset), how often each
        // faction was offered, picked and banned, and how it did when picked
        def drafts(all : $[Elo.Player]) {
            val dd = Elo.drafts(results)
            val banning = dd.exists(_.banned > 0)
            ui.action.asker.zask(
                $(ZOption((meta.label + " Draft Stats").hl.spn(xstyles.larger110), Empty)) ++
                tabs("Draft", all) ++
                bySection(dd, (d : Elo.Draft) => d.key)./~{ case (h, l) =>
                    $(headRow(heading(h + " · pick rate"), "draft" + banning.??("-ban"), $(clans.?("Clan").|("Faction"), "Drawn", "Picked") ++ banning.$("Banned") ++ $("Score", "Pick rate"))) ++
                    l./(d => ZOption(heading(h + " · pick rate"), box(
                        tag(glyph(d.key, "rk-glyph-mini") ~ factionName(d.key), "rk-cname") ~
                        cell(d.offered.toString) ~ cell(d.picked.toString) ~ banning.?(cell(d.banned.toString) : Elem).|(Empty) ~
                        cell(d.relative./(percent).|("–")) ~
                        num(percent(d.pickRate))(fewCss(d.offered)),
                    "rk-trow", "rk-tbl-draft" + banning.??("-ban"))))
                } ++
                dd.none.$(note(heading("Drafts"), "No finished games with a draft yet.".txt)) ++
                $(ZOption(counted, box("From the finished online games with a draft (" ~ results.count(_.drafted).hl ~ "). Pick rate: how often a " ~ clans.?("clan").|("faction") ~ " drawn for the draft was picked" ~ banning.??(" (banned ones count as not picked)") ~ "; score: " ~ "1".hl ~ " for a win, shared between the winning sides, per game it was picked.", "rk-note"))) ++
                $(ZBasic(" ", Div("Back"), () => show(all)))
            )
        }

        // the map, landmark and hireling stats (2026-11-23, asked for): how many games had each, and who won them
        // (Northgard's maps are its central tiles: no landmarks or hirelings)
        def setups(all : $[Elo.Player]) {
            val ss = Elo.setups(results)
            val maps = results.count(_.maps.any)
            val known = results.count(r => r.landmarks.any || r.hirelings.any)
            ui.action.asker.zask(
                $(ZOption((meta.label + meta.ranking.has("root").?(" Map, Landmark and Hireling Stats").|(" Map Stats")).hl.spn(xstyles.larger110), Empty)) ++
                tabs(meta.ranking.has("root").?("Maps & Setup").|("Maps"), all) ++
                ss./(_.kind).distinct./~(k => $(headRow(heading(k + " · games"), "setup", $(k.stripSuffix("s"), "Games", "Won by", "Share"))) ++
                ss.%(_.kind == k)./(x => ZOption(heading(x.kind + " · games"), box(
                    tag(Text(x.key).spn(css("rk-fname")), "rk-cname") ~
                    cell(x.games + " of " + x.setup) ~
                    tag(x.wins.take(3).some./(l => l./{ case (f, n) => tag(glyph(f, "rk-glyph-mini") ~ Text(" " + ((n == n.round).?(n.round.toString).|((math.round(n * 10) / 10.0).toString))), "rk-won-by") }.merge).|(Text("–")), "rk-c", "rk-wins") ~
                    num(percent(x.share))(fewCss(x.setup)),
                "rk-trow", "rk-tbl-setup")))) ++
                ss.none.$(note(heading("Maps"), "No finished games with a known map yet.".txt)) ++
                $(ZOption(counted, box(
                    clans.?("From the finished online games whose central tile is known (" ~ maps.hl ~ "). Share: the part of those games each was in. Won by: the clans that won them who won them (" ~ "1".hl ~ " for a win, shared between the winning sides).").|(meta.ranking.has("root").not.?("From the finished online games whose map is known (" ~ maps.hl ~ "). Share: the part of those games each was in. Won by: the factions that won them who won them (" ~ "1".hl ~ " for a win, shared between the winning sides).").|(
                    "Maps from the finished online games whose map is known (" ~ maps.hl ~ "), landmarks and hirelings from those that had one (" ~ known.hl ~ "). Share: the part of those games each was in. Won by: the factions that won them who won them (" ~ "1".hl ~ " for a win, shared between the winning sides).")), "rk-note"))) ++
                $(ZBasic(" ", Div("Back"), () => show(all)))
            )
        }

        def turns(all : $[Elo.Player]) {
            val seats = Elo.seats(results)
            ui.action.asker.zask(
                $(ZOption((meta.label + " Turn Order Stats").hl.spn(xstyles.larger110), Empty)) ++
                tabs("Turn Order", all) ++
                seats./(_._3.players).distinct.sorted./~{ k =>
                    seatRows(heading(k + " players"), Elo.stats(seats.%(_._3.players == k), _.seat.toString).sortBy(_.key.toInt), _ => |(1.0 / k))
                } ++
                seats.none.$(note(heading("Seats"), "No games yet.".txt)) ++
                $(ZOption(counted, box(explainStats ~ " Seat " ~ "1".hl ~ " is the first player; Expected: what a seat would win by chance.", "rk-note"))) ++
                $(ZBasic(" ", Div("Back"), () => show(all)))
            )
        }

        // (the text in one span: the info box lays out its children apart, so each highlighted word was on a line of its own)
        def says(e : Elem, again : |[() => Unit] = None) = ui.action.asker.zask($(ZOption(title, Div(e.spn, ZBasic.info))) ++ again./(f => ZBasic(" ", Div("Try again"), f)) ++ $(ZBasic(" ", Div("Back"), () => load())))
        def unreachable() = says("The server can't be reached.".txt)

        // the player code from another device, or a name and its own code (Ranking.signIn; 2026-11-19)
        def useCode() {
            // (a code the player picked, typed here, was taken for a name and refused: it now asks which name the code is for (2026-11-20))
            // (the prompt's two choices on lines of their own, the choice itself bright: "or your name" was missed in one line (2026-11-20))
            val b = "<span style='color:#f2f2f2;font-weight:bold'>"
            val d = "<span style='font-size:85%;opacity:0.8'>"
            ui.action.asker.iask(SecretInput(b + "Enter either code" + "</span>\n\n" +
                b + "Your player code</span>\n" + d + "the 24 letters under Show my player code on your other device</span>\n\n" +
                b + "or a code you picked yourself</span>\n" + d + "your name comes next</span>\n", "", Nil, v => {
                val code = v.trim
                postF(server + "/player-code", code) { r =>
                    val names = r.split('\n').$.%(_.nonEmpty)
                    if (names.any && code.length >= 16) {
                        PlayerKey.set(code)
                        mine = names
                        load()
                    }
                    else
                        postF(server + "/has-code", code) { r =>
                            if (r.trim == "yes")
                                signIn(code)
                            else
                                codeFor(code)
                        } { unreachable() }
                } { unreachable() }
            }) :: BasicOption(" ", "Cancel", Nil, () => load()))
        }

        // a code the player picked: which name it was picked for
        def codeFor(code : String) {
            ui.action.asker.iask(InputOption("<span style='color:#f2f2f2;font-weight:bold'>Which name did you pick this code for?</span>\n", "", Nil, n => {
                val name = n.trim
                if (name.isEmpty) useCode()
                else
                postF(server + "/sign-in", name + "\n" + code + "\n" + PlayerKey.get) { r =>
                    r.split('\n').$ match {
                        case "ok" :: n :: _ => mine = (mine :+ n).distinct ; load()
                        case "locked" :: _ => says("Too many wrong codes for " ~ name.hlb ~ ". Try again in an hour, or ask for a reset with " ~ "Lost my code".hl ~ ".")
                        case "wrong" :: _ => says("That isn't the code for " ~ name.hlb ~ ". Check the name and the code: the code is case-sensitive.", |(() => useCode()))
                        case _ => says(name.hlb ~ " has no code of its own yet, and " ~ code.hlb ~ " isn't a player code. On the device that holds " ~ name.hlb ~ ", tap " ~ "Set or change my own code".hl ~ " first.", |(() => useCode()))
                    }
                } { unreachable() }
            }) :: BasicOption(" ", "Cancel", Nil, () => load()))
        }

        def signIn(name : String) {
            ui.action.asker.iask(SecretInput("Enter the code you picked for " + name, "", Nil, v => {
                postF(server + "/sign-in", name + "\n" + v.trim + "\n" + PlayerKey.get) { r =>
                    r.split('\n').$ match {
                        case "ok" :: n :: _ => mine = (mine :+ n).distinct ; load()
                        case "locked" :: _ => says("Too many wrong codes for " ~ name.hlb ~ ". Try again in an hour, or ask for a reset with " ~ "Lost my code".hl ~ ".")
                        case _ => says("That isn't the code for " ~ name.hlb ~ ".", |(() => signIn(name)))
                    }
                } { unreachable() }
            }) :: BasicOption(" ", "Cancel", Nil, () => load()))
        }

        // a code of the player's own for the names this browser holds (Ranking.setCode)
        // the player code, in the menu itself: the overlay it was shown in left the menu hidden once closed (2026-11-19)
        // a code of the player's own is kept only scrambled (Ranking.setCode), so it can't be shown: the screen says which names
        // have one, as players who set one took the device's code shown here for their old one (2026-11-20)
        // Discord turn pings (TurnPings in good-game; 2026-11-20): for each name this device holds, its Discord user ID and
        // whether it is mentioned in the game's Discord post when it becomes its turn
        def discordPings() {
            def setId(name : String, value : String) {
                postF(server + "/tournament/discord", PlayerKey.get + "\n" + name + "\n" + value.trim) { r =>
                    r.trim match {
                        case "ok" if value.trim.nonEmpty => setPings(name, true)
                        case "ok" => discordPings()
                        case "invalid" => says("That isn't a Discord username or user ID.".txt, |(() => askId(name)))
                        case "notfound" => says(discordNotFound.txt, |(() => askId(name)))
                        case "nobot" => says(discordNoBot.txt, |(() => askId(name)))
                        case _ => says("Only the device that holds the name can set its Discord.".txt)
                    }
                } { unreachable() }
            }

            def setPings(name : String, on : Boolean) {
                postF(server + "/discord/pings", PlayerKey.get + "\n" + name + "\n" + on.?("on").|("off")) { _ => discordPings() } { unreachable() }
            }

            def askId(name : String) {
                val head = "Discord username for " + name
                ui.action.asker.iask(
                    BasicOption(head, "Your Discord username (or your user ID). You need to be a member of the Discord server. Leave it empty to forget it.", Nil, null) ::
                    InputOption(head, "", Nil, v => setId(name, v), _ => true) ::
                    BasicOption(" ", "Cancel", Nil, () => discordPings()))
            }

            postF(server + "/discord/mine", PlayerKey.get) { text =>
                val rows = text.split('\n').$.%(_.nonEmpty)./(_.split('\t').$ ++ $("", "", ""))
                val group = heading("Discord turn pings")
                ui.action.asker.zask(
                    $(note(group, "Each online Root game gets its own post in the Discord server's games forum. When it becomes your turn, you are mentioned (pinged) there. It needs your Discord username, and you need to be a member of the Discord server. Tournament games ping you in your table's thread whenever you gave it, unless you turn pings off here.".txt)) ++
                    rows.none.$(note(group, "This device holds no name yet. Join an online game, or use your code from another device.".txt)) ++
                    rows./~{ r =>
                        // the fourth field: "ping" when the server has a user ID to ping (given, or a username the Discord bot found)
                        val (n, id, on) = (r(0), r(1), r(2) == "on")
                        val digits = id.any && (id.forall(_.isDigit) || r(3) == "ping")
                        $(ZBasic(heading(n), "Discord: " ~ id.any.?(id.hh).|("not set".txt), () => askId(n))) ++
                        digits.$(ZBasic(heading(n), "Turn pings: " ~ on.?("On".hlb).|("Off".hh) ~ " (tap to turn " ~ on.?("off").|("on") ~ ")", () => setPings(n, on.not))) ++
                        (id.any && digits.not).$(note(heading(n), id.hlb ~ " wasn't found on the Discord server yet, so it can't be pinged: tap it to give it again."))
                    } ++
                    $(ZBasic(" ", Div("Back"), () => load()))
                )
            } { unreachable() }
        }

        def showCode() {
            def shown(own : $[String]) = ui.action.asker.zask(
                $(ZOption(heading("This device's player code"), Div("Enter it under Rankings on another device to play there under your names. Keep it to yourself: anyone with it can.".txt ~ Break ~ PlayerKey.get.hlb.spn(xstyles.larger110), ZBasic.info))) ++
                own.any.$(ZOption(heading("Your own code"), Div(("You set a code of your own for " ~ own./(_.hlb).join(", ") ~ ". It isn't shown here: the site keeps it only scrambled, so no one can read it, the site included. It still works, and the code above does too. On another device, tap " ~ "Use a code from another device".hl ~ ", enter your name, then your own code. Forgot it? Pick a new one with " ~ "Set or change my own code".hl ~ ".").spn, ZBasic.info))) ++
                $(ZBasic(" ", Div("Back"), () => load())))

            def check(rest : $[String], own : $[String]) : Unit = rest match {
                case n :: more => postF(server + "/has-code", n) { r => check(more, (r.trim == "yes").?(own :+ n).|(own)) } { check(more, own) }
                case Nil => shown(own)
            }

            check(mine, $)
        }

        // a code is set, or changed (the last one set wins), for the names this device holds; with none, say how to get one
        def setCode() {
            if (mine.none)
                says("This device holds no name yet. Type a name when you join an online game: it is claimed for this device, and then you can set a code for it here.".txt)
            else
            ui.action.asker.iask(SecretInput("Pick a code of your own for " + mine.join(", ") + " (8 to 64 characters). If you set one before, this one replaces it.", "", Nil, v => {
                val code = v.trim
                if (code.length < 8 || code.length > 64)
                    says("A code needs 8 to 64 characters.".txt, |(() => setCode()))
                else
                    postF(server + "/set-code", PlayerKey.get + "\n" + code) { r =>
                        r.split('\n').$ match {
                            case "ok" :: names => says("Your code is set for " ~ names./(_.hlb).join(", ") ~ ". On another device, open Rankings, tap " ~ "Use a code from another device".hl ~ ", enter your name, then this code. Keep it to yourself: anyone with your name and code can play as you. " ~ "Show my player code".hl ~ " still shows this device's code, which works too: your own code is kept scrambled and never shown.")
                            case _ => says("The code wasn't set: this device holds no name.".txt)
                        }
                    } { unreachable() }
            }) :: BasicOption(" ", "Cancel", Nil, () => load()))
        }

        // a lost code: ask the site's owner to release the name (Ranking.request)
        def lostCode() {
            ui.action.asker.iask(InputOption("Your name", "", Nil, n => {
                val name = n.trim
                if (name.isEmpty) load()
                else
                ui.action.asker.iask(InputOption("Anything that shows " + name + " is yours, such as the games you played or who you played against (optional)", "", Nil, m => {
                    postF(server + "/name-reset", name + "\n" + m.trim) { _ =>
                        says("Your request was sent. Once the site's owner releases " ~ name.hlb ~ ", type it again when you join a game, or open one of your games, to claim it on this device. Your past games stay under it.")
                    } { unreachable() }
                }, _ => true) :: BasicOption(" ", "Cancel", Nil, () => load()))
            }) :: BasicOption(" ", "Cancel", Nil, () => load()))
        }

        def explainRatings : Elem = "Elo ratings from finished online games with people on two sides or more (teams count as one side; bots and local games don't count). Everyone starts at " ~ start.round.toString.hl ~ meta.ranking.has("root").??(" (1000 before 2026-11-27, when every rating was raised 100)") ~ "; a " ~ "?".hl ~ " marks fewer than " ~ Elo.provisional.hl ~ " games." ~ meta.ranking.has("root").??(" Root ratings count the games played from 2026-11-18.") ~ (meta.ranking.has("root") || meta.ranking.has("nort")).?(" Games with content not approved for ranked play (" ~ meta.ranking.has("root").?("fan, playtest or mirror factions, and fan maps, decks, hirelings or scenarios but Tidal Flats, Tundra, Gloom and Dawn and Dusk").|("the fan clans") ~ ") and games picked as Unranked don't count in the ratings; the stats count them.").|(" Games picked as Unranked don't count in the ratings; the stats count them.")

        // Root's page, after rootelo: Leaderboard, Top Tables, Player's Journey, the stats and the Codex, as tabs
        def tabs(current : String, all : $[Elo.Player]) =
            tiers.any.??(clans.?($[(String, () => Unit)](
                "Leaderboard" -> (() => show(all)),
                "Clans" -> (() => factions(all, None)),
                "Turn Order" -> (() => turns(all)),
                "Draft" -> (() => drafts(all)),
                "Maps" -> (() => setups(all)),
                "Leagues" -> (() => codex(all))
            )).|($[(String, () => Unit)](
                "Leaderboard" -> (() => show(all)),
                "Top Tables" -> (() => topTables(all)),
                "Player's Journey" -> (() => journeys(all)),
                "Factions" -> (() => factions(all, None)),
                "Turn Order" -> (() => turns(all))) ++
                // (no draft in Company of Heroes)
                meta.ranking.has("root").$("Draft" -> (() => drafts(all))) ++
                $(meta.ranking.has("root").?("Maps & Setup").|("Maps") -> (() => setups(all)),
                "Codex" -> (() => codex(all))
            )).use(l => cells(Empty, l./{ case (k, f) => (k, Text(k) : Elem, k == current, f) }, "rk-tabs")))

        def tierIcon(t : RankingTier) : Elem =
            t.icon.filter(i => glyphSources.contains(i.toLowerCase)).map(i => Image(i, css("rk-tier-icon"), |(t.name)) : Elem).getOrElse(tag(Text(t.name.take(1)), "rk-tier-icon", "rk-tier-letter"))

        def tierPill(t : RankingTier) : Elem = tag(tierIcon(t) ~ tag(Text(t.name), "rk-tier-name"), "rk-tier", "rk-tier-" + t.style.|(t.name.toLowerCase))

        // the leaderboard's key: each tier, or each league for tiers sharing a style (Company of Heroes' Gold 1 to 3 as one Gold, its lowest
        // rating, the Codex listing them all)
        def leagueGroups : $[$[RankingTier]] = tiers.foldLeft($[$[RankingTier]]()) { (l, t) =>
            if (t.style.any && l.lastOption.exists(_.head.style == t.style)) l.dropRight(1) :+ (l.last :+ t) else l :+ $(t)
        }

        def leagues : $[(RankingTier, String)] = leagueGroups./{
            case t :: Nil => (t, tierRange(t))
            case g => (g.last.copy(name = g.last.name.split(' ').dropRight(1).mkString(" ")), g.last.min./(m => m.round + "+" + g./~(_.top).maxOption./(n => " · top " + n).|("")).|(tierRange(g.last)))
        }

        // a league's header row on the leaderboard (2026-12-18, asked for: the table grouped by tier): its icon, name, ratings and
        // how many players are in it, or no one yet
        def tierHead(group : Elem, t : RankingTier, range : String, n : Int) =
            ZOption(group, box(tierIcon(t) ~ tag(Text(t.name), "rk-tier-name") ~ tag(Text(range), "rk-tier-min") ~ tag(Text((n == 0).?("no one yet").|(plural(n, "player"))), "rk-tier-count"),
                $("rk-tierhead", "rk-tier-" + t.style.|(t.name.toLowerCase)) ++ (n == 0).$("rk-tierhead-empty") : _*))

        def provisionalHead(group : Elem, n : Int) =
            ZOption(group, box(tag(Text("?"), "rk-tier-icon", "rk-tier-letter") ~ tag(Text("Provisional"), "rk-tier-name") ~ tag(Text("fewer than " + Elo.provisional + " games"), "rk-tier-min") ~ tag(Text(plural(n, "player")), "rk-tier-count"), "rk-tierhead", "rk-tier-provisional"))

        // a leaderboard row: rank, player, the factions played most, rating, games, wins, win rate, peak, last change (phones: rank,
        // player, rating, games, last); the player's tier is the header row above (sub: the tier's name too, a league of several)
        def lbRow(p : Elo.Player, i : Int, all : $[Elo.Player], group : Elem, sub : Boolean = false) = {
            val place = p.provisional.?(tag(Text("–"), "rk-place", "rk-place-dash")).|(Span(num((i + 1).toString), css((i < 3).?($("rk-place", "rk-medal", "rk-medal-" + (i + 1))).|($("rk-place", "rk-place-plain")) : _*)))
            val yours = mine.exists(_.toLowerCase == p.name.toLowerCase)

            ZBasic(group,
                place ~
                tag(
                    rkName(p.name) ~ yours.?(tag(Text("you"), "rk-you")).|(Empty) ~ tierOf(p, all).filter(_ => sub)./(t => tag(Text(t.name), "rk-subtier")).|(Empty) ~ titleOf(p)./(t => titleShort(t)).|(Empty),
                "rk-who") ~
                tag(favourites(p)./(f => glyph(f, "rk-glyph-mini")).merge, "rk-favs") ~
                tag(num(rating(p)), "rk-rating", p.provisional.?("rk-rating-prov").|("rk-rating-firm")) ~
                cell(p.games.toString) ~ cell(p.wins.toString) ~ cell(percent0(p.wins.toDouble / p.games)) ~ cell(p.peak.round.toString) ~
                tag(delta(p.lastChange), "rk-last"),
            () => player(p, all), css("rk-trow", "rk-tbl-lb") ++ (i < 3 && p.provisional.not).$(ExternalStyle("rk-row-top")) ++ yours.$(ExternalStyle("rk-row-yours")) ++ $(xlo.pointer))
        }

        def lbHead(group : Elem) = headRow(group, "lb", $("#", "Player", clans.?("Clans").|("Factions"), "Rating", "Games", "Wins", "Win %", "Peak", "Last"))

        // the ranked players under their tiers' header rows, then the provisional ones, hidden until asked
        def ladder(group : Elem, all : $[Elo.Player], again : () => Unit) = {
            val ranked = all.%(_.provisional.not)
            val provisional = all.%(_.provisional)
            val showing = showProvisional || ranked.none
            val placed = ranked.zipWithIndex
            all.any.$(lbHead(group)) ++
            (tiers.any && ranked.any).??(leagueGroups.zip(leagues)./~{ case (g, (lt, range)) =>
                val in = placed.%{ case (p, _) => tierOf(p, all).exists(g.contains) }
                $(tierHead(group, lt, range, in.num)) ++ in./{ case (p, i) => lbRow(p, i, all, group, g.num > 1) }
            }) ++
            (tiers.none).??(placed./{ case (p, i) => lbRow(p, i, all, group) }) ++
            (ranked.none && provisional.any).$(note(group, "No one is ranked yet: " ~ tiers.any.?("a " ~ tierWord.toLowerCase ~ " comes").|("ranks come" : Elem) ~ " after " ~ Elo.provisional.hl ~ " rated games.")) ++
            provisional.any.$(provisionalHead(group, provisional.num)) ++
            (provisional.any && ranked.any).$(ZBasic(group, Text(showing.?("Hide").|("Show") + " the " + plural(provisional.num, "provisional player")), () => { showProvisional = showing.not ; again() }, css("rk-showrow") ++ $(xlo.pointer))) ++
            showing.??(provisional.zipWithIndex./{ case (p, i) => lbRow(p, ranked.num + i, all, group) })
        }

        def counts(all : $[Elo.Player]) = ZOption(title, box(
            tag(num(all.num.toString) ~ " rated player" ~ (all.num != 1).??("s"), "rk-count") ~
            tag(num(results.num.toString) ~ " game" ~ (results.num != 1).??("s") ~ " recorded", "rk-count") ~
            tag(num(results.%(_.rated).num.toString) ~ " rated", "rk-count"),
        "rk-counts"))

        // the mode chips (Northgard): every mode, then each mode its games have
        def modeChips(group : Elem, again : () => Unit) = modes.??({
            val counts = results.groupBy(modeOf)./{ case (k, l) => k -> l.num }.toMap
            cells(group,
                apart.not.$(("all", Text("All modes") : Elem, mode.none, () => { mode = None ; again() })) ++
                modeNames.%(counts.contains)./(k => (k, Text(k) ~ tag(Text(counts(k).toString), "rk-num", "rk-chip-n"), mode.has(k), () => { mode = |(k) ; again() })),
            "rk-modes")
        })

        def showTiered(everyone : $[Elo.Player]) {
            val all = mode.filter(_ => modes)./(m => Elo.compute(results.%(r => modeOf(r) == m), start)).|(everyone)
            val you = mine.any.?("Your name" ~ (mine.num > 1).??("s") ~ " on this device: " ~ mine./(_.hlb).join(", ")).|("Names you type when joining an online game are claimed for this device. Play on another device with your player code.".txt)
            val group = heading("Leaderboard · only players with a " + tierWord.toLowerCase + " are ranked")

            ui.action.asker.zask(
                $(counts(everyone)) ++
                tabs("Leaderboard", everyone) ++
                modeChips(heading("Mode"), () => show(everyone)) ++
                mode.filter(_ => modes)./(m => note(group, apart.?("Ratings from " ~ m.hl ~ " games only: each mode is a ladder of its own" ~ (m != "1v1" && m != "FFA").??(", a team rated by its players' average") ~ ".").|("Ratings from " ~ m.hl ~ " games only."))).$ ++
                ladder(group, all, () => show(everyone)) ++
                all.none.$(note(group, tag(Text("No rated games yet."), "rk-empty-title") ~ Break ~ "The ladder starts with the first finished online game with people on two sides or more. Bots, local games and games with fan content don't count.".txt)) ++
                $(ZOption(heading("Your player code"), box(you, "rk-note"))) ++
                $(ZBasic(heading("Your player code"), Div("Show my player code"), () => showCode())) ++
                $(ZBasic(heading("Your player code"), Div("Use a code from another device"), () => useCode())) ++
                $(ZBasic(heading("Your player code"), Div("Set or change my own code"), () => setCode())) ++
                $(ZBasic(heading("Your player code"), Div("Lost my code"), () => lostCode())) ++
                Site.discord.$(ZBasic(heading("Your player code"), Div("Discord turn pings"), () => discordPings())) ++
                $(back)
            )
        }

        // each rated game's changes, by game
        def changesByGame(all : $[Elo.Player]) = all./~(_.history).groupBy(_.result.game)

        // Top Tables: the rated games by the sum of their players' ratings at the table
        def topTables(all : $[Elo.Player]) {
            val games = changesByGame(all).values.$./(cs => (cs.head.result, cs.sortBy(c => (c.won.not, -(c.after - c.before))), cs./(_.before).sum)).sortBy(x => (-x._3, x._1.time))
            val group = heading("Top Tables · rated games by total rating")

            ui.action.asker.zask(
                $(counts(all)) ++
                tabs("Top Tables", all) ++
                $(note(group, "The sum of the players' ratings when the game started; the strongest tables first, each player's change after it.".txt)) ++
                games.take(50).zipWithIndex./{ case ((r, cs, sum), i) =>
                    ZOption(group, box(
                        num((i + 1).toString)(css("rk-tt-rank")) ~
                        tag(num(sum.round.toString)(css("rk-tt-sum")) ~ tag(Text("total"), "rk-tt-l"), "rk-tt-sumbox") ~
                        tag(
                            tag(Text(r.title), "rk-game-title") ~
                            tag(Text(r.time.take(10) + " · " + plural(r.players, "player")), "rk-sub") ~
                            tag(cs./(c => tag(c.entry.seat./(e => glyph(e.faction, "rk-glyph-mini")).|(Empty) ~ tag(Text(c.entry.name), "rk-lu-name") ~ delta(c.after - c.before), "rk-lu", c.won.?("rk-lu-won").|("rk-lu-lost"))).merge, "rk-lineup"),
                        "rk-who"),
                    "rk-tt"))
                } ++
                games.none.$(note(group, "No rated games yet.".txt)) ++
                $(back)
            )
        }

        // Player's Journey: pick a player
        def journeys(all : $[Elo.Player]) {
            val group = heading("Player's Journey")
            ui.action.asker.zask(
                $(counts(all)) ++
                tabs("Player's Journey", all) ++
                $(note(group, "Pick a player to see their rating game by game, their best win and their toughest loss.".txt)) ++
                all.any.$(headRow(group, "pick", $(tierWord, "Player", "Rating", "Games"))) ++
                all./(p => ZBasic(group, tag(tierOf(p, all)./(t => tierIcon(t) ~ tag(Text(t.name), "rk-tier-name")).|(Text("–")), "rk-c", "rk-pick-tier") ~ tag(rkName(p.name), "rk-cname") ~ cell(rating(p)) ~ cell(p.games.toString), () => player(p, all), css("rk-trow", "rk-tbl-pick") ++ $(xlo.pointer))) ++
                all.none.$(note(group, "No rated games yet.".txt)) ++
                $(back)
            )
        }

        // a player's journey: the rating after each game, the strongest opponent beaten and the weakest lost to (their rating then)
        def journey(p : Elo.Player, all : $[Elo.Player]) = {
            val byGame = changesByGame(all)
            def opponents(c : Elo.Change, won : Boolean) = byGame.get(c.result.game).|($).%(o => o.side != c.side && (won || o.won))
            val best = p.history.%(_.won)./~(c => opponents(c, true)).sortBy(o => -o.before).headOption
            val worst = p.history.%(_.won.not)./~(c => opponents(c, false)).sortBy(o => o.before).headOption

            val points = p.history./(_.after)
            val lo = (points :+ start).min
            val hi = (points :+ start).max
            def height(v : Double) = (hi - lo < 1).?(50).|(math.round(10 + 90 * (v - lo) / (hi - lo)).toInt)
            val chart = box(
                box(tag(num(hi.round.toString), "rk-chart-max") ~ tag(num(lo.round.toString), "rk-chart-min"), "rk-chart-axis") ~
                box(p.history./(c => tag(Empty, "rk-bar", "rk-ht" + height(c.after), c.won.?("rk-bar-won").|("rk-bar-lost"))).merge, "rk-chart-bars") ~
                box(tag(Text(p.history.head.result.time.take(10)), "rk-sub") ~ tag(Text(p.history.last.result.time.take(10)), "rk-sub"), "rk-chart-dates"),
            "rk-chart")

            def highlight(label : String, o : |[Elo.Change], none : String) = o./(o => ZBasic(heading("Highlights"),
                tag(tag(Text(label), "rk-hl-l") ~ rkName(o.entry.name) ~ tag(Text("rated " + o.before.round + " then · " + o.result.time.take(10) + " · see their journey"), "rk-sub"), "rk-who"),
                () => all.find(_.name.toLowerCase == o.entry.name.toLowerCase).foreach(q => player(q, all)), css("rk-row", "rk-hl") ++ $(xlo.pointer))).|(note(heading("Highlights"), (label + ": " + none).txt))

            $(ZOption(heading("Rating game by game"), chart)) ++
            $(highlight("Best win · the highest-rated opponent beaten", best, "no win yet")) ++
            $(highlight("Toughest loss · the lowest-rated opponent lost to", worst, "no loss yet"))
        }

        // Codex: the tiers and how the ratings work
        def codex(all : $[Elo.Player]) {
            ui.action.asker.zask(
                $(counts(all)) ++
                tabs("Codex", all) ++
                tiers./(t => ZOption(heading(tierWord + "s"), box(tierPill(t) ~ tag(num(tierRange(t)), "rk-tier-min") ~ tag(Text(t.note), "rk-sub"), "rk-tier-row"))) ++
                $(note(heading(tierWord + "s"), codexNote./(_.txt : Elem).|(clans.?("A league comes after " ~ Elo.provisional.hl ~ " rated games; until then a rating is provisional and shows a " ~ "?".hl ~ ". The leagues are the game's ranked leagues; here they follow the rating, not Glory Points, 100 apart, with everyone starting in Stone at " ~ start.round.toString.hl ~ ", as the game starts everyone in Stone.").|("A tier comes after " ~ Elo.provisional.hl ~ " rated games; until then a rating is provisional and shows a " ~ "?".hl ~ ". The tiers follow the rootelo ladder's, each 200 lower (rootelo starts at 1200); ratings here start at " ~ start.round.toString.hl ~ ".")))) ++
                titles./{ case (t, w) => ZOption(heading("Ranks · by wins"), box(titleElem(t, "rk-title-big") ~ tag(num((w == 0).?("start").|(w + "+")), "rk-tier-min") ~ tag(Text((w == 0).?("Where everyone starts").|(plural(w, "win") + " in any mode, with any clan")), "rk-sub"), "rk-tier-row")) } ++
                modes.$(note(heading("Modes"), "1v1".hl ~ ": two players. " ~ "2v2".hl ~ ": two teams of two. " ~ modeNames.has("3v3").?("3v3".hl ~ ": two teams of three. " : Elem).|(Empty) ~ modeNames.has("4v4").?("4v4".hl ~ ": two teams of four. " : Elem).|(Empty) ~ "FFA".hl ~ ": three players or more, each on their own. " ~ "Teams".hl ~ ": any other teams. " ~ apart.?("Each mode is a ladder of its own, with its own ratings; pick one to see it.").|("The ladder counts every mode together; pick a mode to see a ladder of its games only."))) ++
                $(note(heading("How the rankings work"), explainRatings)) ++
                $(note(heading("Not tracked here"), notTracked./(_.txt : Elem).|(clans.?("Glory Points and seasons: one rating ladder counts every rated game.").|("Seasons and leagues: every rated game since 2026-11-18 counts in one ladder. Live or async play: games don't record it.").txt))) ++
                $(back)
            )
        }


        def show(all : $[Elo.Player]) = if (tiers.any) showTiered(all) else showPlain(all)

        def showPlain(all : $[Elo.Player]) {
            val explain = explainRatings
            val you = mine.any.?("Your name" ~ (mine.num > 1).??("s") ~ " on this device: " ~ mine./(_.hlb).join(", ")).|("Names you type when joining an online game are claimed for this device. Play on another device with your player code.".txt)

            val seats = Elo.seats(results)
            val factionStats = Elo.stats(seats, _.faction)
            val top = 6

            ui.action.asker.zask(
                $(ZOption(title, box(
                    tag(num(all.num.toString) ~ " rated player" ~ (all.num != 1).??("s"), "rk-count") ~
                    tag(num(results.num.toString) ~ " game" ~ (results.num != 1).??("s") ~ " recorded", "rk-count") ~
                    tag(num(results.%(_.rated).num.toString) ~ " rated", "rk-count"),
                "rk-counts"))) ++
                ladder(heading("Ladder"), all, () => show(all)) ++
                all.none.$(note(heading("Ladder"), tag(Text("No rated games yet."), "rk-empty-title") ~ Break ~ "The ladder starts with the first finished online game with people on two sides or more. Bots, local games and games with fan content don't count.".txt)) ++
                factionRows(heading("Factions · relative score, every game"), factionStats.take(top), _ => None) ++
                seats.any.$(ZBasic(" ", Div((factionStats.num > top).?("All " + factionStats.num + " factions, by player count").|("Faction stats by player count")), () => factions(all, None))) ++
                seats.any.$(ZBasic(" ", Div("Turn order stats"), () => turns(all))) ++
                results.exists(_.drafted).$(ZBasic(" ", Div("Draft stats"), () => drafts(all))) ++
                results.exists(r => r.maps.any || r.landmarks.any || r.hirelings.any).$(ZBasic(" ", Div(meta.ranking.has("root").?("Map, landmark and hireling stats").|("Map stats")), () => setups(all))) ++
                $(ZOption(heading("Your player code"), box(you, "rk-note"))) ++
                $(ZBasic(heading("Your player code"), Div("Show my player code"), () => showCode())) ++
                $(ZBasic(heading("Your player code"), Div("Use a code from another device"), () => useCode())) ++
                $(ZBasic(heading("Your player code"), Div("Set or change my own code"), () => setCode())) ++
                $(ZBasic(heading("Your player code"), Div("Lost my code"), () => lostCode())) ++
                Site.discord.$(ZBasic(heading("Your player code"), Div("Discord turn pings"), () => discordPings())) ++
                $(note(heading("How the rankings work"), explain)) ++
                $(back)
            )
        }

        def load() {
            ui.action.asker.zask($(ZOption(title, box(tag(Empty, "rk-skeleton") ~ tag(Empty, "rk-skeleton") ~ tag(Empty, "rk-skeleton"), "rk-loading")), back))

            def rankings() =
                getF(server + "/rankings/" + metas) { text =>
                    results = Elo.parse(text)
                    // every mode its own ladder: the first mode with games is shown first
                    if (apart && mode.none)
                        mode = modeNames.find(k => results.exists(r => modeOf(r) == k))
                    show(Elo.compute(results, start))
                } {
                    ui.action.asker.zask($(ZOption(title, Div("The server can't be reached.", ZBasic.info)), back))
                }

            def code() = postF(server + "/player-code", PlayerKey.get) { r => mine = r.split('\n').$.%(_.nonEmpty) ; rankings() } { rankings() }

            if (HRF.metas.exists(m => meta.ranking.any && m.ranking == meta.ranking && m.tournament.any))
                getF(server + "/tournament") { text =>
                    golden = text.split('\n').$./(_.split('\t').$).%(_.headOption.has("golden")).headOption./~(_.lift(1))
                    code()
                } { code() }
            else
                code()
        }

        load()
    }

    // THE TOURNAMENT (good-game/Tournament.scala; Root's, asked for on 2026-11-20): sign-ups with a ranking name, the tables with
    // their winners and spectator links, the player's own games and the champion, whose name is golden until the next one's
    def tournamentMenu() {
        val server = HRF.server.get
        val tmeta = HRF.metas.%(m => meta.tournament.has(m.name)).single.|(meta)
        val title = (meta.label.split(':').head + " Tournament").hl.spn(xstyles.larger110)

        def back = ZBasic(" ", Div("Back"), () => metaMenu())
        // (the text in one span: the info box lays out its children apart, so each highlighted word was on a line of its own)
        def note(group : Elem, e : Elem) = ZOption(group, Div(e.spn, ZBasic.info))
        def golden(n : String) : Elem = Span(Text("🏆 " + n), $(ExternalStyle("hrf-golden")))
        def url(secret : String) = server + "/play/" + tmeta.name + "/" + secret
        def linked(u : String, e : Elem) = (Link(u, e, $(xstyles.link, xlo.fullwidth, xlo.fullheight)) ~ Image("external-link")(xstyles.explain)(xstyles.clickThrough)).div(ZBasic.choice)

        def says(e : Elem) = ui.action.asker.zask($(note(title, e), ZBasic(" ", Div("Back"), () => load())))
        def unreachable() = says("The server can't be reached.".txt)

        def signUp(name : String) {
            val n = name.split(' ').filter(_ != "").join(" ").sanitize(32)
            val options = tmeta.tournamentOptions./(o => tmeta.writeOption(o)).join(" ")
            postF(server + "/tournament/sign-up", PlayerKey.get + "\n" + n + "\n" + HRF.version + "\n" + options) { r =>
                r.trim match {
                    case "ok" => load()
                    case "taken" => says(n.hlb ~ " is another player's name. Pick another, or use your code from another device under " ~ "Rankings".hl ~ ".")
                    case "already" => says(n.hlb ~ " has already signed up.")
                    case "one" => says("This device has already signed up a name for this tournament.".txt)
                    case "playing" => says(n.hlb ~ " is still playing at a table of the tournament.")
                    case "closed" => says("Sign-ups are closed until the final of the tournament being played starts.".txt)
                    case _ => says("That name can't be used.".txt)
                }
            } { unreachable() }
        }

        def withdraw(name : String) {
            postF(server + "/tournament/withdraw", PlayerKey.get + "\n" + name) { _ => load() } { unreachable() }
        }

        // a round robin finalist's seat for the final (Tournament.pickSeat in good-game; 2026-12-13)
        def pickSeat(name : String, seat : Int) {
            postF(server + "/tournament/seat", PlayerKey.get + "\n" + name + "\n" + seat) { r =>
                r.trim match {
                    case "ok" => load()
                    case "turn" => says("It isn't ".txt ~ name.hlb ~ "'s turn to pick a seat.")
                    case "taken" => says("That seat is taken.".txt)
                    case _ => says("Only the device that holds the name can pick its seat.".txt)
                }
            } { unreachable() }
        }

        def askName() {
            ui.action.asker.iask(InputOption("Your account name on this site (the name you play under)", "", Nil, v => signUp(v)) :: BasicOption(" ", "Cancel", Nil, () => load()))
        }

        def show(text : String, owned : $[String], mine : $[$[String]], discord : $[$[String]] = $) {
            val rows = text.split('\n').$.%(_.nonEmpty)./(_.split('\t').$)
            def lines(k : String) = rows.%(r => r.headOption.has(k))
            val size = lines("size").headOption./~(_.lift(1))./~(_.toIntOption).|(16)
            val champion = lines("golden").headOption./~(_.lift(1))
            val open = lines("open").headOption
            val signups = lines("signup")./~(_.lift(2))
            val tables = lines("table").%(_.num >= 6)
            val champions = lines("champion").%(_.num >= 3)
            val cancelled = lines("cancelled")./~(_.lift(1))
            // the round robin (Tournament 2 on): each tournament's format, its standings and its finalists' seat picks
            val formats = lines("format").%(_.num >= 4)./(r => r(1) -> r(2)).toMap
            val standings = lines("standing").%(_.num >= 7)
            val finalists = lines("finalist").%(_.num >= 4)
            val openRobin = open./~(o => formats.get(o(1))).has("robin")
            def roundOf(id : String) = (id.length == 2 && id(0).isDigit).?(id(0).asDigit)
            // the final's games: "F", then "F2", "F3"... in a round robin's final series to two wins
            def finalNum(id : String) : Option[Int] = if (id == "F") Some(1) else if (id.startsWith("F")) id.drop(1).toIntOption else None
            def tableLabel(id : String) = (id == "F").?("Final").|(finalNum(id)./(k => "Final · game " + k).|(roundOf(id)./(r => "Round " + r + " · Table " + id.drop(1)).|("Table " + id)))
            def isGolden(n : String) = champion.exists(_.toLowerCase == n.toLowerCase)
            def name(n : String) : Elem = isGolden(n).?(golden(n)).|(n.hh)
            def names(l : $[String]) : Elem = l./(name).join(", ")

            // the tournament being played (its tables made, no champion yet), the names at its tables, and a name this device holds that is like one of them
            val running = tables./(_(1)).distinct.%(n => champions.exists(_(1) == n).not && cancelled.has(n).not).sortBy(-_.toIntOption.|(0)).headOption
            val seated = running./~(n => tables.%(_(1) == n)./~(_.drop(5))).distinct
            def plain(x : String) = x.toLowerCase.filter(_.isLetter)
            val near = owned./~(o => seated.find(s => plain(s).nonEmpty && plain(o) == plain(s))./(o -> _)).headOption

            val signGroup : Elem = open./(o => ("Tournament " + o(1) + " · sign-ups " + o(2) + " of " + size).hl).|("Sign-ups".hl)
            val signed = owned.%(n => signups.exists(_.toLowerCase == n.toLowerCase))

            ui.action.asker.zask(
                $(ZOption(title, Empty)) ++
                champion./(c => note("Champion".hl, golden(c) ~ " won the last tournament.")).$ ++
                mine./(r => ZOption((mine.num > 1).?("Your Tournament Games").|("Your Tournament Game").hl, linked(url(r(3)), r(2).hh ~ Break ~ ("as " + r(4) + " against " + r(5)).spn(xstyles.smaller75)))) ++
                // a player at a table whose game this device doesn't hold (signed up on another device or browser; Killerstorm, 2026-12-17)
                (open.none && running.any && mine.none).$(note("Playing in it?".hl,
                    near./(x => x._2.hlb ~ " is at a table, but this device holds " ~ x._1.hlb ~ ". ").|(Empty) ~
                    (owned.any.?("This device holds no name that is at a table of the tournament, ").|("This device holds no name yet, ").txt ~ "so your games aren't shown here. Open this page on the device and browser you signed up with, or there copy your player code under " ~ "Rankings".hl ~ " and enter it here under " ~ "Rankings".hl ~ ", " ~ "Use a code from another device".hh ~ ". With your Discord linked to your name, " ~ "/mylinks".hh ~ " in Discord sends you your links. The tables are listed below."))) ++
                finalists.groupBy(_(1)).toList.sortBy(-_._1.toIntOption.|(0)).take(1)./~{ case (n, l) =>
                    val group = ("Tournament " + n + " · final seats").hl
                    val taken = l./~(_.lift(4)./~(_.toIntOption))
                    val picker = l.find(_.lift(5).has("picking"))
                    $(note(group, l.sortBy(_(2).toIntOption.|(9))./(f => ("" + f(2) + ". ").txt ~ name(f(3)) ~ ": " ~ f.lift(4).%(_.nonEmpty)./(x => ("seat " + x).txt).|(f.lift(5).has("picking").?("picking now".txt).|("waiting".txt))).join(Break) ~
                        Break ~ ("Before each game of the final, first place picks a seat first, then second, then third; fourth gets the seat left.").spn(xstyles.smaller75))) ++
                    picker.%(p => owned.exists(_.toLowerCase == p(3).toLowerCase)).$./~(p => $(1, 2, 3, 4).diff(taken)./(seat => ZBasic(group, "Take seat " ~ seat.hh ~ " as " ~ p(3).hh, () => pickSeat(p(3), seat))))
                } ++
                standings.groupBy(_(1)).toList.sortBy(-_._1.toIntOption.|(0)).take(1)./{ case (n, l) =>
                    note(("Tournament " + n + " · standings").hl, l.sortBy(_(2).toIntOption.|(99))./(r => (r(2) + ". ").txt ~ name(r(3)) ~ (": " + r(4) + " points of " + r(5) + " games · " + r(6) + " VP" + r.lift(8).%(_.nonEmpty)./(h => " (" + h + ")").|("") + r.lift(7).exists(_.nonEmpty).??(" · tied")).txt).join(Break))
                } ++
                open./(_ => note(signGroup, signups.any.?(names(signups)).|("No one has signed up yet.".txt))).$ ++
                open.any.??(owned.diff(signed)./(n => ZBasic(signGroup, "Sign up as " ~ n.hh, () => signUp(n)))) ++
                open.any.$(ZBasic(signGroup, owned.any.?("Sign up with another name").|("Sign up"), () => askName())) ++
                open.any.??(signed./(n => ZBasic(signGroup, "Withdraw " ~ n.hh, () => withdraw(n)))) ++
                open.none.$(note("Sign-ups".hl, running./(n => ("Tournament " + n + " is being played. ").txt).|(Empty) ~ "Sign-ups for the next tournament open when the final of this one starts.".txt)) ++
                tables.groupBy(_(1)).toList.sortBy(-_._1.toIntOption.|(0))./~{ case (n, l) =>
                    def group(t : $[String]) : Elem = ("Tournament " + n + roundOf(t(2))./(r => " · round " + r).|("") + champions.find(_(1) == n)./(c => " · champion " + c(2)).|("") + cancelled.has(n).??(" · cancelled")).hl
                    // the final series' wins so far, once it has more than one game
                    val games = l.%(t => finalNum(t(2)).any)
                    val wins = games./~(_.lift(4)).%(_.nonEmpty).groupBy(x => x).map(x => x._1 -> x._2.num)
                    (games.num > 1 || (games.any && formats.get(n).has("robin"))).$(note(("Tournament " + n + " · final").hl, ("First to win two games is the champion. Wins so far: " +
                        games.headOption./~(_.drop(5))./(x => x + " " + wins.getOrElse(x, 0)).mkString(", ")).txt)) ++
                    l.sortBy(t => finalNum(t(2))./(k => "0" + k).|(t(2)))./{ t =>
                        val label = tableLabel(t(2))
                        val winner = t(4)
                        ZOption(group(t), linked(url(t(3)), label.hh ~ ": " ~ names(t.drop(5)) ~ Break ~ (winner.nonEmpty.?("Won by " ~ name(winner) ~ " · ").|(Empty) ~ "Spectate").spn(xstyles.smaller75)))
                    }
                } ++
                $(note("How it works".hl, openRobin.?("Sign up with your ranking name. The tournament starts by itself when " ~ size.hl ~ " players have signed up. First a round robin: everyone plays " ~ 6.hl ~ " " ~ "Advanced Setup".hh ~ " games at once, one at a table of five and five at tables of four, and meets each other player exactly once (the tables are a fixed pattern the players are shuffled into, and the seats at each table are random). The four with the best win rates go to the final, a win at a table of five worth " ~ "1.25".hl ~ " points and at a table of four " ~ "1".hl ~ "; ties go to whoever finished ahead where the tied players met (the winner, else more VP; with three or more tied, how many of the others each finished ahead of), then to the most VP over the six games, a dominance counting 30. Before the final's flop is seen, first place picks a seat, then second, then third; fourth gets the seat left. The four then keep playing until one of them has won two games (two to five games), and that player is crowned the new champion. Before each game they pick their seats again, in the same order." ~ Break ~ "The draft: the flop of five factions, then the first seat picks the deck (" ~ "Capitalists and Anarchists".hh ~ ", " ~ "Exiles and Partisans".hh ~ ", " ~ "Squires and Disciples".hh ~ ", " ~ "Dawn and Dusk".hh ~ " or " ~ "Might and Right".hh ~ ") and the second the map.").|("Sign up with your ranking name. The tournament starts by itself when " ~ size.hl ~ " players have signed up: four tables of four, each an " ~ "Advanced Setup".hh ~ " game. Each table's winner goes to the final, and the final's winner is the champion, whose name is golden until the next champion." ~ Break ~ "The draft: the flop of five factions, then the first seat picks the deck (" ~ "Capitalists and Anarchists".hh ~ ", " ~ "Exiles and Partisans".hh ~ " or " ~ "Squires and Disciples".hh ~ ") and the second the map.") ~ " On the " ~ "Mountain".hh ~ ", the third seat picks the one landmark for " ~ "Pass".hh ~ ", where the " ~ "Tower".hh ~ " usually stands: the " ~ "Tower".hh ~ ", or instead " ~ "Lost City".hh ~ ", " ~ "Mousehold".hh ~ ", " ~ "Foxburrow".hh ~ ", " ~ "Rabbittown".hh ~ " or the " ~ "Birdsong Tower".hh ~ " (rule its clearing at the start of your Birdsong to score 1). Then the factions are picked, last seat first. Official factions, decks and maps, no " ~ "Vagabond".hh ~ ".")) ++
                $(note("Your player code".hl, owned.any.?("Your names on this device: " ~ owned./(_.hlb).join(", ") ~ ". On another device, use your player code under " ~ "Rankings".hl ~ " to play there under the same names.").|(Empty ~ "No name is claimed on this device yet. Signing up claims one; if you have one on another device, use its player code under " ~ "Rankings".hl ~ " first."))) ++
                $(back)
            )
        }

        def load() {
            ui.action.asker.zask($(note(title, "Loading...".txt), back))

            getF(server + "/tournament") { text =>
                postF(server + "/player-code", PlayerKey.get) { owned =>
                    val names = owned.split('\n').$.%(_.nonEmpty)
                    postF(server + "/tournament/mine", PlayerKey.get) { mine =>
                        val rr = mine.split('\n').$.%(_.nonEmpty)./(_.split('\t').$)
                        show(text, names, rr.%(_.num >= 6), rr.%(_.headOption.has("discord")))
                    } { show(text, names, $) }
                } { show(text, $, $) }
            } { unreachable() }
        }

        load()
    }

    def aboutMenu() {
        ui.action.asker.zask(
            Credits.options ++
            $(ZOption("HRF", Link("https://boardgamegeek.com/user/hauntrollfail", "Contact JT".spn.div, ZBasic.choice ++ $(xstyles.link)))) ++
            meta.about.any.$(ZOption("HRF", OnClick(Div("History", ZBasic.choice ++ $(xstyles.link))), _ => showOverlayRaw(meta.label.styled(xstyles.bright)(xstyles.larger125), meta.about)).copy(clear = false)) ++
            $(ZBasic(" ", "Done".hh, () => {
                metaMenu()
            }, ZBasic.choice ++ $(xlo.fullwidth)))
        )
    }

    def quickGame() {
        HRF.segments = $

        val (f, l, d, o) = meta.randomQuickGame()

        val bots = d.view.mapValues(s => Bot(s)).toMap + (f -> Human)

        val title = meta.randomGameName()

        startGame(l, bots, o, $, newLocalGame("quick", l, bots, o, title), title, () => Map(), NoSwitches)
    }

    def quickGameOld() {
        HRF.segments = $

        ui.action.asker.zask(meta.factions./(faction => ZBasic(meta.factionGroup(faction).|("Play as".txt), meta.factionElem(faction).spn(xstyles.bold) ~ meta.factionNote(faction), () => {
            ui.action.scroll.scrollTop = 0

            val ff = meta.factions.but(faction).%(f => meta.getBots(f).has(meta.defaultBot(f)))
            def randomOpponents = meta.quickFactions.but(faction).shuffle.take(meta.quickMin.to(meta.quickMax).$.shuffle.head - 1)

            var factions = (faction +: randomOpponents).shuffle

            while (meta.validateFactionCombination(factions).ok.not && random() > 0.0001) {
                factions = (faction +: randomOpponents).shuffle

                while (meta.validateFactionCombination(factions).ok.not && random() > 0.0001) {
                    factions = factions.shuffle
                }
            }

            def askAdd() {
                val options = OptionsState(meta.optionsFor(factions.num, factions), meta.mandatoryFor(factions.num, factions), $, meta.defaultsFor(factions.num, factions)).checkDimmed().selected

                while (meta.validateFactionCombination(factions).ok.not && random() > 0.0001) {
                    factions = factions.shuffle
                }

                val v = meta.validateFactionSeatingOptions(factions, options)

                ui.action.asker.zask(
                    $(ZBasic("Play as", meta.factionElem(faction) ~ meta.factionNote(faction))) ++
                    factions.but(faction)./(o => ZBasic("Against", meta.factionElem(o).spn(xstyles.bold) ~ meta.factionNote(o), () => {
                        factions :-= o
                        askAdd()
                    }, ZBasic.infoch)) ++
                    ZBasic("", v.ok.?("Start Game".hl ~ v.message.any.??(" | ")).|(Empty) ~ v.message.styled(v.style), v.ok.??(() => {
                        val seating = factions

                        val difficulties = seating./(f => f -> Bot(meta.defaultBot(f))).toMap ++ meta.botOnly(faction).not.$(faction -> Human)

                        val journal = new MemoryJournal[meta.gaming.ExternalAction](meta)

                        startGame(seating, difficulties, meta.startOptions(options, seating.num), $, journal, meta.randomGameName(), () => Map(), NoSwitches)
                    })).? ++
                    ff.diff(factions)./(f => ZOption(Div(meta.factionGroup(f).|("Factions".txt)), OnClick(Div(Text(meta.factionName(f)), ZBasic.infoch)), _ => {
                        factions :+= f
                        askAdd()
                    })) ++
                    ZBasic(" ", "Cancel", () => {
                        // metaMenu()
                        history.popState()
                    }).?
                )
            }

            askAdd()
        })) :+ ZBasic(" ", "Cancel", () => {
            // metaMenu()
            history.popState()
        }))
    }

    // Accounts on Play Online (asked for on 2026-11-20): a player signed in on one device couldn't sign in on another, as typing
    // their name there said it was taken. A name is held by the devices whose keys claimed it (PlayerKey, good-game/Ranking.scala);
    // another device signs in with the name's own code (Ranking.signIn) or a held device's player code, which it then uses as its key.
    def accountSays(e : Elem, back : () => Unit, again : |[() => Unit] = None) =
        ui.action.asker.zask($(ZOption("Account".hl, Div(e.spn, ZBasic.info))) ++ again./(f => ZBasic(" ", Div("Try again"), f)) ++ $(ZBasic(" ", Div("Back"), back)))

    val accountBright = "<span style='color:#f2f2f2;font-weight:bold'>"
    val accountDim = "<span style='font-size:85%;opacity:0.8'>"

    // sign in as a name (asked for when none is given); done gets the name as the server spells it
    def signInAs(name0 : |[String], done : String => Unit, back : () => Unit) {
        val server = HRF.server.get
        val b = accountBright
        val d = accountDim
        def unreachable() = accountSays("The server can't be reached.".txt, back)

        def askCode(name : String) {
            ui.action.asker.iask(SecretInput(b + "Sign in as " + name + "</span>\n\n" +
                b + "Your code</span>\n" + d + "the code you picked for " + name + ",\nor the 24-letter player code\nfrom a device signed in as " + name + "</span>\n", "", Nil, v => {
                val code = v.trim

                def own() = postF(server + "/sign-in", name + "\n" + code + "\n" + PlayerKey.get) { r =>
                    r.split('\n').$ match {
                        case "ok" :: n :: _ => done(n)
                        case "locked" :: _ => accountSays("Too many wrong codes for " ~ name.hlb ~ ". Try again in an hour.", back)
                        case "wrong" :: _ => accountSays("That isn't the code for " ~ name.hlb ~ ". Check the name and the code: the code is case-sensitive.", back, |(() => askCode(name)))
                        case _ => accountSays(name.hlb ~ " has no code of its own yet, and that isn't a player code for " ~ name.hlb ~ ". On a device signed in as " ~ name.hlb ~ ", open " ~ "Play Online".hl ~ " and tap " ~ "Sign in on another device".hl ~ ": it shows the code to enter here.", back, |(() => askCode(name)))
                    }
                } { unreachable() }

                if (code.isEmpty)
                    askCode(name)
                else
                // a player code is 24 small letters: its names, if this is one (a code picked may look the same, so then it's tried as one)
                if (code.length >= 16 && code.forall(c => c >= 'a' && c <= 'z'))
                    postF(server + "/player-code", code) { r =>
                        r.split('\n').$.%(_.nonEmpty).find(_.toLowerCase == name.toLowerCase) match {
                            case Some(n) => PlayerKey.set(code) ; done(n)
                            case None => own()
                        }
                    } { unreachable() }
                else
                    own()
            }) :: BasicOption(" ", "Cancel", Nil, back))
        }

        name0 match {
            case Some(n) => askCode(n)
            case None =>
                ui.action.asker.iask(InputOption(b + "Sign in</span>\n" + d + "the name you play under\non your other device</span>\n", "", Nil, v => {
                    val n = v.trim
                    if (n.isEmpty) back() else askCode(n)
                }) :: BasicOption(" ", "Cancel", Nil, back))
        }
    }

    // the names this device holds, then whether each has a code of its own
    def heldNames(then : $[String] => Unit) = postF(HRF.server.get + "/player-code", PlayerKey.get) { r => then(r.split('\n').$.%(_.nonEmpty)) } { then($) }

    def ownCodes(names : $[String], then : $[String] => Unit) {
        def check(rest : $[String], own : $[String]) : Unit = rest match {
            case n :: more => postF(HRF.server.get + "/has-code", n) { r => check(more, (r.trim == "yes").?(own :+ n).|(own)) } { check(more, own) }
            case Nil => then(own)
        }
        check(names, $)
    }

    // a code of the player's own for the names this device holds (Ranking.setCode)
    def setOwnCode(names : $[String], done : () => Unit, back : () => Unit) {
        ui.action.asker.iask(SecretInput(accountBright + "Pick a code of your own for " + names.join(", ") + "</span>\n" + accountDim + "8 to 64 characters;\nit replaces one set before</span>\n", "", Nil, v => {
            val code = v.trim
            if (code.length < 8 || code.length > 64)
                accountSays("A code needs 8 to 64 characters.".txt, back, |(() => setOwnCode(names, done, back)))
            else
                postF(HRF.server.get + "/set-code", PlayerKey.get + "\n" + code) { r =>
                    if (r.startsWith("ok")) done() else accountSays("The code wasn't set: this device holds no name.".txt, back)
                } { accountSays("The server can't be reached.".txt, back) }
        }) :: BasicOption(" ", "Cancel", Nil, back))
    }

    // on the device signed in: what to enter on the other one
    def otherDevice(names : $[String], back : () => Unit) {
        val again = () => otherDevice(names, back)
        ownCodes(names, own => ui.action.asker.zask(
            $(ZOption("Sign in on another device".hl, Div(("On the other device, open " ~ "Play Online".hl ~ ", tap " ~ "Sign in".hl ~ ", type " ~ names./(_.hlb).join(" or ") ~ ", then one of these codes. Keep them to yourself: anyone with them can play as you.").spn, ZBasic.info))) ++
            $(ZOption("This device's player code".hl, Div(PlayerKey.get.hlb.spn(xstyles.larger110), ZBasic.info))) ++
            $(ZOption("Your own code".hl, Div((own.any.?("You set a code of your own for " ~ own./(_.hlb).join(", ") ~ ". It's kept scrambled, so it can't be shown, but it works. Forgot it? Pick a new one below.").|("Easier to type than the player code: pick one below.".txt)).spn, ZBasic.info))) ++
            $(ZBasic(" ", Div(own.any.?("Change my own code").|("Pick my own code")), () => setOwnCode(names, () => accountSays("Your code is set for " ~ names./(_.hlb).join(", ") ~ ". On the other device, sign in with your name and this code.", again), again))) ++
            $(ZBasic(" ", Div("Back"), back))))
    }

    // sign out (a new key), then, for Switch account, sign in as another name; a name with no code of its own is warned of first,
    // as this device couldn't sign back in to it without one
    def signOut(names : $[String], switch : Boolean, back : () => Unit, done : () => Unit = () => onlineGame()) {
        def go() {
            PlayerKey.fresh()
            if (switch) signInAs(None, _ => done(), () => done()) else done()
        }

        ownCodes(names, own => {
            val none = names.%(n => own.contains(n).not)
            if (none.none)
                go()
            else
                ui.action.asker.zask(
                    $(ZOption("Account".hl, Div((none./(_.hlb).join(", ") ~ " has no code of its own. Once you sign out, this device can't sign back in as " ~ none./(_.hlb).join(" or ") ~ " without one, and if no other device is signed in, the name is lost. Pick a code first.").spn, ZBasic.info))) ++
                    $(ZBasic(" ", Div("Pick a code, then sign out"), () => setOwnCode(names, () => go(), back))) ++
                    $(ZBasic(" ", Div("Sign out anyway"), () => go())) ++
                    $(ZBasic(" ", Div("Cancel"), back)))
        })
    }


    // My Account (/play/account, the main menu's; 2026-11-22, asked for): the names this device holds, their ratings on every
    // ladder, their Discord and turn pings, other devices and codes, switch account and sign out, gathered from Play Online's
    // Account and the Rankings' player code section, which stay where they are
    def myAccount() {
        val server = HRF.server.get
        val title = "My Account".hl.spn(xstyles.larger110)
        val again = () => myAccount()
        val home = () => dom.document.location.assign("/play")
        def says(e : Elem, retry : |[() => Unit] = None) = ui.action.asker.zask($(ZOption(title, Div(e.spn, ZBasic.info))) ++ retry./(f => ZBasic(" ", Div("Try again"), f)) ++ $(ZBasic(" ", Div("Back"), again)))
        def unreachable() = says("The server can't be reached.".txt)

        // each ladder (MetaGame.ranking): its metas, and the one whose menu has its Rankings page
        val ladders = HRF.metas.%(_.ranking.any).%(m => SingleGame.shows(m.ranking.get)).groupBy(_.ranking.get).toList./{ case (k, l) => (k, l.sortBy(m => (m.name != k, HRF.menuMetas.contains(m).not))) }.sortBy(x => HRF.menuMetas.indexWhere(m => x._2.contains(m)) match { case -1 => 99 ; case i => i })

        ui.action.asker.zask($(ZOption(title, Div("Loading...".txt, ZBasic.info)), ZBasic(" ", Div("Back"), home)))

        def setId(name : String, value : String) {
            postF(server + "/tournament/discord", PlayerKey.get + "\n" + name + "\n" + value.trim) { r =>
                r.trim match {
                    case "ok" if value.trim.nonEmpty => setPings(name, true)
                    case "ok" => myAccount()
                    case "invalid" => says("That isn't a Discord username or user ID.".txt, |(() => askId(name)))
                    case "notfound" => says(discordNotFound.txt, |(() => askId(name)))
                    case "nobot" => says(discordNoBot.txt, |(() => askId(name)))
                    case _ => says("Only the device that holds the name can set its Discord.".txt)
                }
            } { unreachable() }
        }

        def setPings(name : String, on : Boolean) {
            postF(server + "/discord/pings", PlayerKey.get + "\n" + name + "\n" + on.?("on").|("off")) { _ =>
                HRF.discordMissing = None
                myAccount()
            } { unreachable() }
        }

        def askId(name : String) {
            val head = "Discord username for " + name
            ui.action.asker.iask(
                BasicOption(head, "Your Discord username (or your user ID). You need to be a member of the Discord server. Leave it empty to forget it.", Nil, null) ::
                InputOption(head, "", Nil, v => setId(name, v), _ => true) ::
                BasicOption(" ", "Cancel", Nil, again))
        }

        // a lost code: ask the site's owner to release the name (Ranking.request), as on the Rankings page
        def lostCode() {
            ui.action.asker.iask(InputOption("Your name", "", Nil, n => {
                val name = n.trim
                if (name.isEmpty) myAccount()
                else
                ui.action.asker.iask(InputOption("Anything that shows " + name + " is yours, such as the games you played or who you played against (optional)", "", Nil, m => {
                    postF(server + "/name-reset", name + "\n" + m.trim) { _ =>
                        says("Your request was sent. Once the site's owner releases " ~ name.hlb ~ ", type it again when you join a game, or open one of your games, to claim it on this device. Your past games stay under it.")
                    } { unreachable() }
                }, _ => true) :: BasicOption(" ", "Cancel", Nil, again))
            }) :: BasicOption(" ", "Cancel", Nil, again))
        }

        // a Discord role given or taken (SelfRoles.siteSet on the server)
        def setRole(name : String, id : String, role : String, on : Boolean) {
            postF(server + "/discord/role", PlayerKey.get + "\n" + name + "\n" + id + "\n" + on.?("on").|("off")) { r =>
                r.trim match {
                    case "ok" => myAccount()
                    case "notmember" => says("Join the Discord server first: the role can only be given to a member.".txt)
                    case "notoffered" => says(("@" + role + " can't be picked any more.").txt)
                    case "nodiscord" => says("Add your Discord username first.".txt)
                    case "no" => says("Only the device that holds the name can change its roles.".txt)
                    case _ => says("The role couldn't be changed right now.".txt, |(() => setRole(name, id, role, on)))
                }
            } { unreachable() }
        }

        // the heckler's jabs on a separate site (Heckler.setSite on the server; 2026-12-16, asked for)
        def setRoast(name : String, on : Boolean) {
            postF(server + "/roast", PlayerKey.get + "\n" + name + "\n" + on.?("on").|("off")) { r =>
                if (r.trim == "ok") myAccount() else says("Only the device that holds the name can change it.".txt)
            } { unreachable() }
        }

        def show(names : $[String], own : $[String], discord : $[$[String]], ratings : $[(String, $[MetaGame], |[$[Elo.Player]])], roles : Map[String, String] = Map(), roasts : $[$[String]] = $) {
            def is(a : String, b : String) = a.toLowerCase == b.toLowerCase
            val signed = names.any

            // (the text in one span: the info box lays out its children apart)
            val head = ZOption(title, Div(signed.?(("Signed in on this device as " ~ names./(_.hlb).join(", ") ~ ".").spn).|(("This device isn't signed in. The name you type when you join an online game is claimed for this device, and no other device can play under it unless you sign in there. Played on another device? " ~ "Sign in".hl ~ " below with your name and code.").spn), ZBasic.info))

            val ratingRows : $[ZOption] = signed.??(ratings./~{ case (_, ms, players) =>
                val m = ms.head
                val group = "Your Ratings".hl
                // (the short name: Northgard's full one took two lines on a phone)
                val label = HRF.menuMetas.find(ms.contains)./(_.label.takeWhile(_ != ':')).|(m.label)
                val tiers = ms./(_.rankingTiers).find(_.any).|($)
                val ladder = players.|($).%(_.provisional.not)
                names./{ n =>
                    val line : Elem = players match {
                        case None => "can't be reached".txt
                        case Some(all) => all.find(p => is(p.name, n)) match {
                            case Some(p) =>
                                val tier = (p.provisional.not).??(RankingTier.of(tiers, p.rating, ladder.indexWhere(q => is(q.name, n)))./(" · " + _.name).|(""))
                                val place = ladder.indexWhere(q => is(q.name, n)) @@ { case -1 => "provisional (" + p.games + " of " + Elo.provisional + " games)" ; case i => "#" + (i + 1) + " of " + ladder.num }
                                val change = p.lastChange
                                (p.rating.round.toString + p.provisional.??("?")).hlb ~ (tier + " · " + place + " · " + p.games + " game" + (p.games != 1).??("s") + ", " + p.wins + " won · last " + (change >= 0).?("+").|("") + (math.round(change * 10) / 10.0)).txt
                            case None => "no rated games yet".txt
                        }
                    }
                    ZBasic(group, (label + (names.num > 1).??(" · " + n)).hh ~ Break ~ line.spn(xstyles.smaller75), () => dom.document.location.assign("/play/" + m.name + "/rankings"))
                }
            })

            val discordRows : $[ZOption] = (signed && Site.discord).??(
                $(ZOption("Discord".hl, Div("When it's your turn in an online game, you are mentioned (pinged) in the game's post in the Discord server. It needs your Discord username, and you need to be a member of the server.".txt, ZBasic.info))) ++
                names./~{ n =>
                    val r = discord.find(r => is(r(0), n)).|($(n, "", "on", ""))
                    val (id, on) = (r(1), r(2) == "on")
                    val digits = id.any && (id.forall(_.isDigit) || r(3) == "ping")
                    val sub = (names.num > 1).??(n + " · ")
                    $(ZBasic("Discord".hl, (sub + "Discord: ").txt ~ id.any.?(id.hh).|("not set (tap to add)".txt), () => askId(n))) ++
                    digits.$(ZBasic("Discord".hl, (sub + "Turn pings: ").txt ~ on.?("On".hlb).|("Off".hh) ~ " (tap to turn " ~ on.?("off").|("on") ~ ")", () => setPings(n, on.not))) ++
                    (id.any && digits.not).$(ZOption("Discord".hl, Div((id.hlb ~ " wasn't found on the Discord server yet, so it can't be pinged: tap it above to give it again.").spn, ZBasic.info)))
                })

            // the roles a member picks for themselves, as /roles does on Discord (2026-11-26)
            val roleRows : $[ZOption] = (signed && Site.discord).??(names./~{ n =>
                val group = "Discord Roles".hl
                val sub = (names.num > 1).??(n + " · ")
                roles.get(n.toLowerCase).toList.flatMap { text =>
                    val lines = text.split('\n').$.%(_.contains('\t'))./(_.split('\t').$ ++ $("", "", "", ""))
                        // (only Company of Heroes' roles in its own mode, SingleGame)
                        .%(l => SingleGame.only.has("tactics").not || l(1).toLowerCase.contains("coh") || l(1).toLowerCase.contains("company"))
                    if (lines.any)
                        $[ZOption](ZOption(group, Div((sub + "Tap a role to take it or leave it. The same roles are in /roles on the Discord server.").txt, ZBasic.info))) ++
                        lines./{ l =>
                            val (id, role, on, about) = (l(0), l(1), l(2) == "on", l(3))
                            val state : Elem = (sub + "@" + role + ": ").txt ~ on.?("On".hlb).|("Off".hh)
                            ZBasic(group, if (about.nonEmpty) state ~ Break ~ about.spn(xstyles.smaller75) else state, () => setRole(n, id, role, on.not))
                        }
                    else text.trim match {
                        case "notmember" => $(ZOption(group, Div((sub + "Join the Discord server to pick your roles here.").txt, ZBasic.info)))
                        case "unavailable" => $(ZOption(group, Div((sub + "Your Discord roles can't be shown right now.").txt, ZBasic.info)))
                        case _ => $[ZOption]()
                    }
                }
            })

            // ROAST ME on a separate site (no Discord roles there, Site.discord): the game's heckler mocks the player's play in the game's
            // Discord thread, for each name turned on (2026-12-16, asked for)
            val roastRows : $[ZOption] = (signed && Site.discord.not && roasts.any).??({
                val group = "Roast Me".hl
                val heckler = if (SingleGame.only.has("tactics")) "the Assault Specialist" else if (SingleGame.only.has("nort")) "Ratatoskr" else "the game's heckler"
                $[ZOption](ZOption(group, Div(("Turn it on and " + heckler + " makes fun of your play in your games' Discord threads: on your turn pings, and when things go wrong for you. It mocks the play, never the person. It reaches you only in games you joined from Discord, where the bot knows who you are.").txt, ZBasic.info))) ++
                names./~{ n =>
                    val r = roasts.find(r => is(r(0), n)).|($(n, "off", ""))
                    val on = r(1) == "on"
                    val sub = (names.num > 1).??(n + " · ")
                    $(ZBasic(group, (sub + "Roast Me: ").txt ~ on.?("On".hlb).|("Off".hh) ~ " (tap to turn " ~ on.?("off").|("on") ~ ")", () => setRoast(n, on.not))) ++
                    (on && r(2) != "discord").$(ZOption(group, Div((n.hlb ~ " has no Discord yet: join a game from Discord with /coh and the jabs will find you.").spn, ZBasic.info)))
                }
            })

            val group = "Devices and Codes".hl
            val codeRows : $[ZOption] =
                signed.$(ZBasic(group, ("Sign in on another device".hh ~ Break ~ "Shows the codes to enter there".spn(xstyles.smaller75)).div($(xlo.fullwidth, xlo.fullheight)), () => otherDevice(names, again))) ++
                signed.$(ZBasic(group, (own.any.?("Change my own code").|("Pick my own code")).hh ~ Break ~ (own.any.?("Set for " + own.join(", ")).|("Easier to type than the player code")).spn(xstyles.smaller75), () => setOwnCode(names, () => says("Your code is set for " ~ names./(_.hlb).join(", ") ~ ". On another device, sign in with your name and this code."), again))) ++
                $(ZBasic(group, (signed.?("Use a code from another device").|("Sign in").hh ~ Break ~ "Your name, then your own code or a player code".spn(xstyles.smaller75)).div($(xlo.fullwidth, xlo.fullheight)), () => signInAs(None, _ => myAccount(), again))) ++
                $(ZBasic(group, "Lost my code".hh, () => lostCode()))

            val leave : $[ZOption] = signed.??($(
                ZBasic("Account".hl, "Switch account".hh, () => signOut(names, true, again, again)),
                ZBasic("Account".hl, "Sign out".hh, () => signOut(names, false, again, again))
            ))

            ui.action.asker.zask(
                $(head) ++
                ratingRows ++
                discordRows ++
                roleRows ++
                roastRows ++
                codeRows ++
                leave ++
                $(ZBasic(" ", "My Online Games".hh, () => dom.document.location.assign("/play/my-games"))) ++
                $(ZBasic(" ", Div("Back"), home))
            )
        }

        heldNames { names =>
            if (names.none)
                show($, $, $, $)
            else
            ownCodes(names, own => {
                // (no Discord on a separate site's build, Site.discord)
                (if (Site.discord) (f : String => Unit) => postF(server + "/discord/mine", PlayerKey.get)(f) { unreachable() } else (f : String => Unit) => postF(server + "/roast/mine", PlayerKey.get)(f) { f("") }) { text =>
                    val discord = text.split('\n').$.%(_.nonEmpty)./(_.split('\t').$ ++ $("", "", ""))
                    // each name with a Discord user ID: its roles (SelfRoles.site)
                    def roles(rest : $[String], done : Map[String, String], after : Map[String, String] => Unit) : Unit = rest match {
                        case n :: more => postF(server + "/discord/roles", PlayerKey.get + "\n" + n) { t => roles(more, done + (n.toLowerCase -> t), after) } { roles(more, done, after) }
                        case Nil => after(done)
                    }
                    val withId = names.%(n => discord.exists(r => r(0).toLowerCase == n.toLowerCase && r(3) == "ping"))
                    roles(withId, Map(), rr => {
                        def rate(rest : $[(String, $[MetaGame])], done : $[(String, $[MetaGame], |[$[Elo.Player]])]) : Unit = rest match {
                            case (k, ms) :: more =>
                                getF(server + "/rankings/" + ms./(_.name).distinct.join(",")) { t => rate(more, done :+ ((k, ms, |(Elo.compute(Elo.parse(t), ms.headOption./(_.rankingStart).|(Elo.start)))))) } { rate(more, done :+ ((k, ms, None))) }
                            case Nil => if (Site.discord) show(names, own, discord, done, rr) else show(names, own, $, done, rr, discord)
                        }
                        rate(ladders, $)
                    })
                }
            })
        }
    }

    // tour: the player's tournament games (good-game/Tournament.scala), shown at the top once the server has said which
    // mine: the player's own games from the server (good-game "my-games"), shown while their names are claimed on this device;
    // the completed ones in a folder, open when doneOpen (2026-11-20)
    // held: the names this device holds (Account; 2026-11-20); fetch: ask the server for all three (once: the answers re-render);
    // the games with fan content, which count toward no rating, in the Unranked Games folder, open when unrankedOpen, or by
    // default while one of them waits on the player (2026-11-21)
    // the main menu's My Online Games and My Account (/play/my-games, /play/account): every game's, Back to the main menu
    var siteWide = false

    // the game title the player's games are filtered to (My Online Games' buttons at the top, 2026-12-08, asked for): None is All;
    // My Online Games remembers it in the browser, a game's own Play Online starts on that game
    val onlineFilterKey = "hrf.online-filter"
    var onlineFilter : |[|[String]] = None

    // each game title's games together, its modes too (Root's Advanced Setup and Mirror, Northgard's Adset,
    // Cyclades' Legendary Edition), with a short name and one of its home page emblems; Arcs' campaign (arcs-br) is a title of its own,
    // with a Blight piece (2026-12-13, asked for), the longest key matching a meta's name winning
    case class GameTitle(key : String, label : String, emblem : String)
    val gameTitles = $(
        GameTitle("root", "Root", "home-mc"),
        GameTitle("nort", "Northgard", "home-wolf"),
        GameTitle("arcs", "Arcs", "home-arcs-noble"),
        GameTitle("arcs-br", "Arcs: The Blighted Reach", "home-arcs-blight"),
        GameTitle("tactics", "Company of Heroes", "home-us"),
        GameTitle("pincer", "Pincer", "home-musketeer"),
        GameTitle("cyclades", "Cyclades", "home-zeus"),
        GameTitle("oath", "Oath", "home-order"))
    def gameTitleOf(name : String) : GameTitle = gameTitles.%(t => name == t.key || name.startsWith(t.key)).maxByOption(_.key.length).|(GameTitle(name, HRF.metas.find(_.name == name)./(_.label).|(name), ""))

    def onlineGame(tour : |[$[$[String]]] = None, mine : |[$[$[String]]] = None, doneOpen0 : |[Boolean] = None, held : |[$[String]] = None, fetch : Boolean = true, unrankedOpen : |[Boolean] = None) {
        val prefix = meta.settingsKey + ".online.game."
        val l = Local.list(prefix)./(_.drop(prefix.length).split('.'))./(l => l(0) -> l(1).toDouble).sortBy(-_._2)
        val games = l./{ case (lobby, time) => HRF.parseOnlineGame(lobby, time, Local.get(prefix + lobby + "." + time, "")) }

        // (each answer re-renders with the answers so far: one re-render used to drop the other's, and ask again)
        if (fetch && HRF.server.any && HRF.offline.not) {
            val at = dom.document.location.pathname
            var t = tour
            var m = mine
            var h = held
            def again() = if (dom.document.location.pathname == at) onlineGame(t, m, doneOpen0, h, false, unrankedOpen)

            if (meta.tournament.any)
                postF(HRF.server.get + "/tournament/mine", PlayerKey.get) { r =>
                    val l = r.split('\n').$.%(_.nonEmpty)./(_.split('\t').$).%(_.num >= 6)
                    if (l.any) { t = |(l) ; again() }
                } { }

            postF(HRF.server.get + "/my-games", PlayerKey.get) { r =>
                val l = r.split('\n').$.%(_.nonEmpty)./(_.split('\t').$).%(_.num >= 5)
                if (l.any) { m = |(l) ; again() }
            } { }

            heldNames { n => h = |(n) ; again() }

            // the names with no Discord to ping (TurnPings.mine: the fourth field is "ping" when there is a user ID)
            if (HRF.discordMissing.none && Site.discord)
                postF(HRF.server.get + "/discord/mine", PlayerKey.get) { r =>
                    HRF.discordMissing = |(r.split('\n').$.%(_.nonEmpty)./(_.split('\t').$ ++ $("", "", "")).%(_(3) != "ping")./(_(0)))
                    if (HRF.discordMissing.get.any) again()
                } { }

            // Discord LFG games (good-game/Lfg.scala): the options this version of the site gives them, once a page load
            if (HRF.lfgSent.not && Site.discord) {
                HRF.lfgSent = true
                // (and for a game with no options, Pincer, its version: an empty third line; 2026-11-27)
                HRF.metas.%(m => m.lfgOptions.any || m.lfgPlayers.any).foreach { m =>
                    postF(HRF.server.get + "/lfg/template", m.name + "\n" + HRF.version + "\n" + m.lfgOptions./(o => m.writeOption(o)).join(" "))(_ => ())(())
                }
                // and every setup option, for the Discord setup panel, when the server's copy differs from this version's
                HRF.metas.%(_.lfgPlayers.any).foreach { m =>
                    val catalog = m.lfgCatalog.join("\n")
                    val hash = (catalog.hashCode.toLong & 0xffffffffL).toString
                    postF(HRF.server.get + "/lfg/catalog/" + m.name + "/" + hash, "") { r =>
                        if (r.trim == "need")
                            postF(HRF.server.get + "/lfg/catalog/" + m.name + "/" + hash, HRF.version + "\n" + catalog)(_ => ())(())
                    }(())
                }
            }
        }

        // the game waits on the player (the server's sixth field, good-game/Turns.scala; 2026-11-20)
        def myTurn(r : $[String]) = r.lift(5).has("1")

        // what's in each game (2026-11-22, asked for): its map and factions as icons, from the overview a client reported (the server's
        // seventh field, Meta.overview), else worked out from its seats and options (the eighth and ninth, Meta.overviewLobby)
        // (every game's glyphs, Pincer's and Company of Heroes' too, 2026-11-27; the map icons of the games that have them)
        val overviewSources = HRF.metas./~{ m =>
            val names = m.factions./~(f => m.glyph(f))./(_.toLowerCase).toSet
            m.assets./~(_.get).%(a => a.name.endsWith("-glyph") || a.name.startsWith("overview-") || names.contains(a.name.toLowerCase))./(a => a.name.toLowerCase -> ("webp2/" + m.path + "/images/" + a.copy(ext = "webp").src)) ++
            m.overviewIcons./((_, i) => ("lfg:" + i) -> ("webp2/lfg/emoji/" + i + ".png"))
        }.toMap

        implicit val resources : Resources = this.resources.copy(images = this.resources.images.copy(sources = overviewSources ++ this.resources.images.sources))

        def overviewOf(r : $[String]) : Elem = {
            def words(i : Int) = r.lift(i).|("").split(' ').$.but("")
            overviewIcons(words(6).some.|(HRF.metas.find(_.name == r(0))./(m => scala.util.Try(m.overviewLobby(words(7), words(8))).getOrElse(Nil)).getOrElse(Nil)))
        }

        // "off:<glyph>" is a draft's faction no seat took, grayed out after the others (Meta.overview; 2026-11-22, asked for);
        // "ring:<color>:<image>" a round portrait in a ring of that color (.hrf-ring-<color> in index.html; Arcs' leaders and fates, 2026-12-11)
        def overviewIcons(icons : $[String]) : Elem = {
            val shown = icons./{ i =>
                val off = i.startsWith("off:")
                val j = off.?(i.drop(4)).|(i)
                val ring = j.startsWith("ring:").?(j.drop(5).takeWhile(_ != ':'))
                (ring./(r => j.drop(5 + r.length + 1)).|(j), off, ring)
            }.filter { case (i, _, _) => overviewSources.contains(i.toLowerCase) }
            def image(i : String, off : Boolean, ring : |[String]) : Elem = {
                val style = ring./(r => $(ExternalStyle("hrf-overview-ring"), ExternalStyle("hrf-ring-" + r))).|($(ExternalStyle(i.startsWith("lfg:").?("hrf-overview-map").|("hrf-overview-faction"))))
                Image(i, style ++ off.$(ExternalStyle("hrf-overview-off")), None)
            }
            // the maps and expansions in one group, the factions in another: a group that doesn't fit beside the other
            // goes to its own line whole, so the factions are never split off one by one (2026-12-13, asked for)
            val (maps, sides) = shown.partition { case (i, _, ring) => ring.none && i.startsWith("lfg:") }
            val groups = $(maps, sides).%(_.any)./(g => Div(g./{ case (i, off, ring) => image(i, off, ring) }.merge, $(ExternalStyle("hrf-overview-group"))))
            shown.none.?(Break : Elem).|(Div(groups.merge, $(ExternalStyle("hrf-overview"))))
        }

        // the game has a bot or fan content and counts toward no rating (the server's tenth field: its result, or the last turn report)
        def unranked(r : $[String]) = r.lift(9).has("1")

        // a game of the player's own: its title, the game when it isn't this one, the name played under; it opens the seat;
        // highlighted in gold, with "Your turn", while it waits on the player
        def myGame(group : Elem, r : $[String]) = {
            val label = HRF.metas.find(_.name == r(0))./(_.label).|(r(0))
            // the game's short name, as players say it (owner, 2026-11-22)
            val short = r(0) @@ {
                case "nort" => "NGUL"
                case "nort-adset" => "NGUL Adset"
                case "root-adset" => "Root: Advanced Setup"
                case _ => label
            }
            val other = (siteWide || r(0) != meta.name).??(short + " · ")
            // the other players, the server's eleventh field (2026-11-22)
            val against = r.lift(10).|("").trim.some./(" against " + _).|("")
            val turn = myTurn(r)
            // (a finished unranked game in Completed Games says so)
            val sub = turn.?(Span(Text("Your turn"), $(ExternalStyle("hrf-my-turn-tag"))) ~ " · ".txt).|(Empty) ~ Champion.in(other + "as " + r(3) + against)
            // a finished game's winners, the server's twelfth field, and the thirteenth "1" when the player won (2026-11-25, asked for)
            val won = r.lift(12).has("1")
            // (a resigned game, the fourteenth and fifteenth fields: who resigned, and "1" when it was the player; 2026-12-11)
            val resignedBy = r.lift(13).|("").trim.some
            val winners = resignedBy./(w => Div(Text(r.lift(14).has("1").?("🏳️ You resigned").|("🏳️ " + w + " resigned")), $(xstyles.smaller75))) ||
                (r(4) == "1").??(r.lift(11).|("").trim.some./(w => Div(Span(won.?(Text("🏆 You won") : Elem).|(Text("🏆 Won by ") ~ Champion.in(w)), $(ExternalStyle("hrf-winner"))) ~ won.?(Champion.in(" · " + w)).|(Empty), $(xstyles.smaller75))))
            ZOption(group, (Link(HRF.server.get + "/play/" + r(0) + "/" + r(2), (unranked(r).not.??("🏅 ") + r(1).but("").|(label)).hh ~ overviewOf(r) ~ sub.spn(xstyles.smaller75) ~ winners.|(Empty), $(xstyles.link, xlo.fullwidth, xlo.fullheight)) ~ Image("external-link")(xstyles.explain)(xstyles.clickThrough)).div(ZBasic.choice ++ turn.$(ExternalStyle("hrf-my-turn"))))
        }

        val tourSecrets = tour.|($)./(_(3)).toSet
        val myGames = mine.|($).%(r => tourSecrets.contains(r(2)).not).%(r => SingleGame.shows(r(0)))
        // every finished game, ranked or not (2026-11-21, asked for)
        val done = myGames.%(_(4) == "1")
        val names = myGames./(_(3)).distinct

        def folder(open : Boolean, label : String, turns : Int, toggle : () => Unit) =
            ZBasic(" ", ((open.?("▾ ").|("▸ ") + label).hh ~ (turns > 0).?(" · ".txt ~ Span(Text("Your turn" + (turns > 1).??(" (" + turns + ")")), $(ExternalStyle("hrf-my-turn-tag")))).|(Empty)).div($(xlo.fullwidth, xlo.fullheight)), toggle)

        // the buttons at the top, one a game title the player has games going in (2026-12-08, asked for:
        // they replaced the Your Active Games and Unranked Games folders): a title with a game waiting on the player is highlighted
        // as that game is; the list, Completed Games and Start a New Online Game show the title picked, or every one with All
        val going = myGames.%(_(4) != "1")
        // every game title the player has played, finished games too, each counting all its games (2026-12-09, asked for: a title
        // with only finished games had no button, so its finished games were hard to find)
        // (the tournament games still going count as Root's, 2026-12-18, Garrett: his Root and All counts were 6 short)
        val tourNum = tour.|($).num
        val rootTitle = gameTitleOf("root")
        val goingTitles = gameTitles.%(t => myGames.exists(r => gameTitleOf(r(0)) == t) || (t == rootTitle && tourNum > 0)) ++ myGames./(r => gameTitleOf(r(0))).distinct.%(t => gameTitles.has(t).not)
        if (onlineFilter.none)
            onlineFilter = |(siteWide.?(try { Local.get(onlineFilterKey, "").some } catch { case _ : Throwable => None }).|(|(gameTitleOf(meta.name).key)))
        val filter = onlineFilter.get.%(k => goingTitles.exists(_.key == k))
        def shown(name : String) = filter.forall(_ == gameTitleOf(name).key)
        def pick(k : |[String]) {
            onlineFilter = |(k)
            if (siteWide) try { Local.set(onlineFilterKey, k.|("")) } catch { case _ : Throwable => }
            onlineGame(tour, mine, None, held, false, unrankedOpen)
        }
        // Completed Games starts open when a game title is picked, folded under All (2026-12-09)
        val doneOpen = doneOpen0.|(filter.any)

        // shown to every player with a game, one game title too (2026-12-18, Garrett: the counts showed only with two titles or more)
        val filterRow : $[ZOption] = goingTitles.any.??({
            def chip(key : String, icon : String, label : String, n : Int, turns : Int, on : Boolean) : Elem =
                Parameter(key, OnClick(Div(
                    icon.any.?(Image(icon, $(ExternalStyle("hrf-filter-emblem"), ExternalStyle("hrf-filter-emblem-" + key)), |("")) : Elem).|(Empty) ~
                    icon.isEmpty.?(Span(Text(label), $(ExternalStyle("hrf-filter-label"))) : Elem).|(Empty) ~
                    Span(Text(" " + n), $(ExternalStyle("hrf-filter-n"))),
                    $(ExternalStyle("hrf-filter")) ++ on.$(ExternalStyle("hrf-filter-on")) ++ (turns > 0).$(ExternalStyle("hrf-my-turn")) ++ $(xlo.pointer))))
            val chips = chip("", "", "All", myGames.num + tourNum, 0, filter.none) +: goingTitles./{ t =>
                val g = myGames.%(r => gameTitleOf(r(0)) == t)
                // (a tournament game waiting on the player lights up its game's button too, as it is listed under it)
                val tourTurns = (t == rootTitle).??(tour.|($).%(_.lift(6).has("1")).num)
                chip(t.key, t.emblem, t.label, g.num + (if (t == rootTitle) tourNum else 0), g.%(_(4) != "1").%(myTurn).num + tourTurns, filter.has(t.key))
            }
            $(ZOption(Empty, Div(chips.merge, $(ExternalStyle("hrf-filters"))), {
                case "" => pick(None)
                case k : String => pick(|(k))
            }))
        })

        // the games still going, ranked and unranked together, those waiting on the player first; a ranked one has a trophy before
        // its name (2026-12-08, asked for, in place of the Unranked Games folder)
        val list = going.%(r => shown(r(0))).sortBy(r => myTurn(r).?(0).|(1))
        val doneShown = done.%(r => shown(r(0)))
        val listHead = ("Your Active Games" + (names.num == 1).??(" · " + names.head) + filter./(k => " · " + goingTitles.find(_.key == k)./(_.label).|(k)).|("") + " (" + list.num + ")").hl

        // highlighted like the active games while it waits on the player (the server's seventh field; 2026-11-21); listed under the
        // game buttons, shown with All and with Root, above the active games (2026-12-17, asked for: they sat above the buttons)
        val tourShown = tour.|($).%(_ => shown("root"))
        val tournamentGames = tourShown./{ r =>
            val turn = r.lift(6).has("1")
            val sub = turn.?(Span(Text("Your turn"), $(ExternalStyle("hrf-my-turn-tag"))) ~ " · ".txt).|(Empty) ~ Champion.in("as " + r(4) + " against " + r(5))
            // (the map and factions, the server's eighth field, once a player's client has reported them: the draft picks the map)
            ZOption(((tourShown.num > 1).?("Your Tournament Games").|("Your Tournament Game") + " (" + tourShown.num + ")").hl, (Link(HRF.server.get + "/play/" + meta.tournament.get + "/" + r(3), r(2).hh ~ overviewIcons(r.lift(7).|("").split(' ').$.but("")) ~ sub.spn(xstyles.smaller75), $(xstyles.link, xlo.fullwidth, xlo.fullheight)) ~ Image("external-link")(xstyles.explain)(xstyles.clickThrough)).div(ZBasic.choice ++ turn.$(ExternalStyle("hrf-my-turn"))))
        }

        val myGameRows =
            filterRow ++
            tournamentGames ++
            list./(r => myGame(listHead, r)) ++
            (myGames.any && list.none).$(ZOption(listHead, Div("None right now.".txt, ZBasic.info))) ++
            list.exists(unranked).$(ZOption(" ".spn, Div("🏅 marks a ranked game. Games with bots, content not approved for ranked play, or picked as Unranked count toward no rating.".txt, ZBasic.info))) ++
            doneShown.any.$(folder(doneOpen, "Completed Games (" + doneShown.num + ")", 0, () => onlineGame(tour, mine, |(doneOpen.not), held, false, unrankedOpen))) ++
            doneOpen.??(doneShown./(r => myGame(" ".spn, r)))

        // a one-time ask to add a Discord to the names that have none (2026-11-22, asked for): shown until it is added or
        // "Not now" is tapped (remembered in the browser for each name); the same as Rankings' "Discord turn pings"
        def discordAsked(n : String) = try { Local.get("hrf.discord-asked." + n.toLowerCase, "") == "1" } catch { case _ : Throwable => true }
        def notNow(nn : $[String]) { nn.foreach(n => try { Local.set("hrf.discord-asked." + n.toLowerCase, "1") } catch { case _ : Throwable => }) ; onlineGame() }
        val discordAsk = HRF.discordMissing.|($).%(n => discordAsked(n).not)

        def addDiscord(n : String) {
            def says(e : Elem, again : |[() => Unit]) = ui.action.asker.zask($(ZOption("Discord".hl, Div(e.spn, ZBasic.info))) ++ again./(f => ZBasic(" ", Div("Try again"), f)) ++ $(ZBasic(" ", Div("Back"), () => onlineGame())))
            val head = "Discord username for " + n
            def set(value : String) =
                postF(HRF.server.get + "/tournament/discord", PlayerKey.get + "\n" + n + "\n" + value.trim) { r =>
                    r.trim match {
                        case "ok" =>
                            postF(HRF.server.get + "/discord/pings", PlayerKey.get + "\n" + n + "\non") { _ =>
                                HRF.discordMissing = HRF.discordMissing./(_.but(n))
                                says(("Done: you'll be pinged on Discord when it's your turn as " + n + ". You can change it under Rankings, Discord turn pings.").txt, None)
                            } { onlineGame() }
                        case "invalid" => says("That isn't a Discord username or user ID.".txt, |(() => addDiscord(n)))
                        case "notfound" => says(discordNotFound.txt, |(() => addDiscord(n)))
                        case "nobot" => says(discordNoBot.txt, |(() => addDiscord(n)))
                        case _ => says("Only the device that holds the name can set its Discord.".txt, None)
                    }
                } { onlineGame() }
            ui.action.asker.iask(
                BasicOption(head, "Your Discord username (or your user ID). You need to be a member of the Discord server.", Nil, null) ::
                InputOption(head, "", Nil, v => if (v.trim.any) set(v) else addDiscord(n), _ => true) ::
                BasicOption(" ", "Cancel", Nil, () => onlineGame()))
        }

        val discordRows : $[ZOption] = discordAsk.any.??(
            $(ZOption("Discord".hl, Div(("Add your Discord to be pinged in the Discord server when it's your turn" + (discordAsk.num > 1).??(" (" + discordAsk.join(", ") + ")") + ". You can change it any time under Rankings.").txt, ZBasic.info))) ++
            discordAsk./(n => ZBasic(" ", Div(("Add my Discord" + (discordAsk.num > 1).??(" for " + n)).hh), () => addDiscord(n))) ++
            $(ZBasic(" ", Div("Not now"), () => notNow(discordAsk))))

        def accountMenu(n : $[String]) {
            val back = () => onlineGame()
            ui.action.asker.zask(
                $(ZOption("Account".hl, Div(("Signed in as " ~ n./(_.hlb).join(", ")).spn, ZBasic.info))) ++
                $(ZBasic(" ", Div("Sign in on another device"), () => otherDevice(n, () => accountMenu(n)))) ++
                $(ZBasic(" ", Div("Switch account"), () => signOut(n, true, () => accountMenu(n)))) ++
                $(ZBasic(" ", Div("Sign out"), () => signOut(n, false, () => accountMenu(n)))) ++
                $(ZBasic(" ", Div("Back"), back)))
        }

        // signed out: Sign in; signed in: the names, opening the Account screen
        val accountRows : $[ZOption] = held match {
            case Some(Nil) => $(ZBasic("Account".hl, ("Sign in".hh ~ Break ~ "Played on another device? Sign in to play as the same name here.".spn(xstyles.smaller75)).div($(xlo.fullwidth, xlo.fullheight)), () => signInAs(None, _ => onlineGame(), () => onlineGame())))
            case Some(n) if siteWide => $(ZBasic("Account".hl, (("Signed in as " + n.join(", ")).hh ~ Break ~ "My Account: ratings, Discord, devices and codes".spn(xstyles.smaller75)).div($(xlo.fullwidth, xlo.fullheight)), () => dom.document.location.assign("/play/account")))
            case Some(n) => $(ZBasic("Account".hl, (("Signed in as " + n.join(", ")).hh ~ Break ~ "Sign in on another device, switch account or sign out".spn(xstyles.smaller75)).div($(xlo.fullwidth, xlo.fullheight)), () => accountMenu(n)))
            case None => $
        }

        def goOnlineNew() {
            history.pushState("/play/" + meta.name + "/online/new", () => onlineGame())
            customGame(true)
        }

        def goOnlineArchive() {
            history.pushState("/play/" + meta.name + "/online/archive", () => onlineGame())
            onlineGameArchive()
        }

        def goOnlineLobby(lobby : String) {
            history.pushState("/play/" + meta.name + "/online/lobby/" + lobby, () => onlineGame())
            val g = games.%(_.lobby == lobby)
            if (g.any)
                showLinksMenu(g.shuffle(0))
            else {
                HRF.segments = $

                ui.logger.alog("Lobby info not found locally".spn.div(xstyles.error))
            }
        }

        // My Online Games: a new game is started on its game's own Play Online; a device holding no name has no games to list
        val siteRows : $[ZOption] = siteWide.??(
            (held.exists(_.none) && mine.forall(_.none)).$(ZOption("My Online Games".hl, Div(("This device isn't signed in, so it has no games to list. The name you type when you join an online game is claimed for this device; played on another device? " ~ "Sign in".hl ~ " above.").spn, ZBasic.info))) ++
            (held.exists(_.any) && mine.forall(_.%(r => SingleGame.shows(r(0))).none) && tour.none).$(ZOption("Your Active Games".hl, Div("No online games yet.".txt, ZBasic.info))))
            // (the "Start a New Online Game" button, opening /play/new-game, was taken off this page on 2026-12-08, asked for)

        ui.action.asker.zask(
            // a plain heading at the top of My Online Games (2026-12-08, asked for), like the new game page's
            siteWide.??($(ZOption("My Online Games".hh(xstyles.larger110)(ExternalStyle("consolas")), Empty))) ++
            siteWide.not.??(meta.recommendedVersion.but("")./(v => ZBasic("This version is currently under development or testing.".styled(xstyles.error) ~ Break ~ "If you are not feeling adventurous, please use the following version instead:".styled(xstyles.warning), v.styled(xstyles.link).styled(xstyles.larger125), () => {
                val l = dom.document.location
                val search = ("version=" + v) +: l.search.drop(1).split('&').$.%(_.startsWith("version").not).but("")
                val url = l.origin + l.pathname + "?" + search.join("&") + l.hash
                ui.logger.alog(" Reload " + url)
                dom.document.location.assign(url)
            })).$) ++
            siteWide.not.??(ZBasic(meta.label.hl, "New Online Game".hl.styled(xstyles.larger110), () => {
                goOnlineNew()
            }).?.$) ++
            // the account row at the bottom of My Online Games, above Back (2026-12-08, asked for); on a game's own Play Online at the top
            siteWide.not.??(accountRows) ++
            discordRows ++
            myGameRows ++
            // (the Recent Games list, every online game this browser opened, was removed on 2026-11-20, asked for: the player's own
            // games are under Your Active Games; a game's links menu is still at /play/<meta>/online/lobby/<lobby>)
            siteRows ++
            ZBasic("  ", "Archived Games".hh, () => {
                goOnlineArchive()
            }).?.$.%(_ => siteWide.not && games.exists(_.status.has("archived"))) ++
            ZBasic(" ", "Back", () => {
                // metaMenu()
                if (siteWide) dom.document.location.assign("/play") else history.popState()
            }).? ++
            // My Online Games: the account row last, under Back (2026-12-08, asked for)
            siteWide.??(accountRows)
        )

        if (HRF.segments.startsWith($("online", "new")))
            goOnlineNew()
        else
        if (HRF.segments.startsWith($("online", "archive")))
            goOnlineArchive()
        else
        if (HRF.segments.startsWith($("online", "lobby")) && HRF.segments.num >= 3)
            goOnlineLobby(HRF.segments(2))
        else
        if (HRF.segments.startsWith($("online", "table")) && HRF.segments.num >= 3) {
            val id = HRF.segments(2)
            history.pushState("/play/" + meta.name + "/online/table/" + id, () => onlineGame())
            tableMenu(id)
        }
        else
            HRF.segments = $

        HRF.segments = $
    }

    def onlineGameArchive() {
        val prefix = meta.settingsKey + ".online.game."
        val l = Local.list(prefix)./(_.drop(prefix.length).split('.'))./(l => l(0) -> l(1).toDouble).sortBy(-_._2)
        val games = l./{ case (lobby, time) => HRF.parseOnlineGame(lobby, time, Local.get(prefix + lobby + "." + time, "")) }

        ui.action.asker.zask(
            games.%(_.status.has("archived"))./(g => ZBasic("Archived Games", (new scalajs.js.Date(g.time).asInstanceOf[Dynamic].toLocaleString("sv-SE").toString.spn(xstyles.smaller75) ~ Break ~ g.title.hh).div($(xlo.fullwidth, xlo.fullheight)), () => {
                showLinksMenu(g)
            })) ++
            ZBasic(" ", "Back", () => {
                // onlineGame()
                history.popState()
            }).?
        )
    }

    // Local games (solo, quick and hotseat) are saved in the browser: the newest ones of each kind are kept,
    // the rest deleted when a new one starts
    val localGamesKept = 12

    def localGameKey(kind : String, time : Double) = meta.settingsKey + "." + kind + ".game." + time.toLong
    def localMovesKey(kind : String, time : Double) = meta.settingsKey + "." + kind + ".moves." + time.toLong

    def localGames(kind : String) : $[LocalGame] = {
        val prefix = meta.settingsKey + "." + kind + ".game."
        Local.list(prefix)./~(k => k.drop(prefix.length).toLongOption./(t => HRF.parseLocalGame(kind, t.toDouble, Local.get(k, "")))).sortBy(-_.time)
    }

    def deleteLocalGame(lg : LocalGame) {
        Local.remove(localGameKey(lg.kind, lg.time))
        Local.remove(localMovesKey(lg.kind, lg.time))
        Local.remove(meta.settingsKey + "." + lg.kind + ".notes." + lg.time.toLong)
    }

    def localGameMoves(lg : LocalGame) : Int = Local.get(localMovesKey(lg.kind, lg.time), "").split('\n').$.but("").num

    def localJournal(kind : String, time : Double) = new LocalStorageJournal[meta.gaming.ExternalAction](meta, localMovesKey(kind, time), s => meta.parseActionExternal(s), a => meta.writeActionExternal(a), kind)

    // Saves a new local game's setup and returns the journal its moves go to;
    // when the browser's storage is full, the oldest saved games of any kind make room
    def newLocalGame(kind : String, seating : $[meta.F], difficulties : Map[meta.F, Difficulty], options : $[meta.O], title : String) : Journal[meta.gaming.ExternalAction] = {
        localGames(kind).drop(localGamesKept - 1).foreach(deleteLocalGame)

        val time = HRF.now().getTime()
        val bots = seating./~(f => difficulties(f) match {
            case Bot(name) => |(BotAssigned(meta.writeFaction(f), name))
            case _ => None
        })
        val lg = LocalGame(kind, time, HRF.version, title, seating./(meta.writeFaction), bots, options./(meta.writeOption))

        def save(tries : Int) {
            try {
                Local.set(localGameKey(kind, time), HRF.writeLocalGame(lg))
                Local.set(localMovesKey(kind, time), "")
            }
            catch {
                case e : Throwable =>
                    val oldest = $("solo", "quick", "hotseat", "tutorial")./~(localGames).%(_.time != time).sortBy(_.time)
                    if (tries > 0 && oldest.any) {
                        deleteLocalGame(oldest.head)
                        save(tries - 1)
                    }
                    else
                        println("local game not saved: " + e)
            }
        }

        save(6)

        localJournal(kind, time)
    }

    def continueLocalGame(lg : LocalGame) {
        HRF.segments = $

        val seating = lg.seating./~(meta.parseFaction)

        if (seating.num != lg.seating.num || seating.none) {
            ui.logger.alog("Saved game not readable".spn.div(xstyles.error))
        }
        else {
            val difficulties = seating./(f => f -> lg.bots.%(_.faction == meta.writeFaction(f)).single./(b => Bot(b.bot) : Difficulty).|(Human)).toMap
            val options = lg.options./~(meta.parseOption)

            startGame(seating, difficulties, options, $, localJournal(lg.kind, lg.time), lg.title, () => Map(), NoSwitches)
        }
    }

    // The menu of a kind of local game, like the online one: start a new game or continue a saved one
    def savedGamesMenu(kind : String, newLabel : String, startNew : () => Unit) {
        val games = localGames(kind)

        def goNew() {
            history.pushState("/play/" + meta.name + "/" + kind + "/new", () => savedGamesMenu(kind, newLabel, startNew))
            startNew()
        }

        var deleting : |[Double] = None

        def ask() {
            ui.action.asker.zask(
                ZBasic(meta.label.hl, newLabel.hl.styled(xstyles.larger110), () => {
                    goNew()
                }).?.$ ++
                localGames(kind)./(g => ZOption("Continue", OnClick(Div(
                    (new scalajs.js.Date(g.time).asInstanceOf[Dynamic].toLocaleString("sv-SE").toString.spn(xstyles.smaller75) ~ Break ~
                    g.title.hh ~ Break ~
                    g.seating./~(meta.parseFaction)./(f => meta.factionElem(f)).reduceLeftOption((a, b) => a ~ " vs " ~ b).|(Empty) ~ " " ~ ("(" + localGameMoves(g) + " moves)").spn(xstyles.smaller75) ~ " " ~
                    Parameter("delete", OnClick(Span(deleting.has(g.time).?("Confirm Delete".styled(xstyles.error)).|("Delete".txt), xstyles.outlined)))).div($(xlo.fullwidth, xlo.fullheight)), ZBasic.choice)), {
                        case "delete" =>
                            if (deleting.has(g.time)) {
                                deleteLocalGame(g)
                                deleting = None
                            }
                            else
                                deleting = |(g.time)
                            setTimeout(0) { ask() }
                        case _ =>
                            continueLocalGame(g)
                    })) ++
                ZBasic(" ", "Back", () => {
                    history.popState()
                }).?
            )
        }

        if (HRF.segments.startsWith($(kind, "new")) || games.none)
            if (games.none) {
                HRF.segments = $
                startNew()
            }
            else
                goNew()
        else {
            HRF.segments = $
            ask()
        }
    }

    // A faction in the picker: a tile in a grid when the game has them (Meta.factionTile), else a row with its note;
    // either way with the factionInfo button
    def factionPick(f : meta.F, clash : |[String] = None) : Elem = pickElem(meta.factionTile(f), meta.factionElem(f), meta.factionNote(f), meta.factionInfo(f), clash)

    // A faction's variant in the picker (Meta.factionVariants), shown like the factions
    def variantPick(v : meta.FactionVariant) : Elem = pickElem(meta.factions.exists(meta.factionTile(_).any).?(v.tile), v.tile, Empty, v.info)

    def pickElem(tile : |[Elem], elem : Elem, note : Elem, about : |[(Elem, Elem, $[Elem])], clash : |[String] = None) : Elem = {
        def info(styles : Style*) = about./{ case (label, _, _) => Parameter("faction-info", OnClick(Span(label, (xstyles.outlined +: styles).toList))) }
        val why = clash./(m => Div(m.spn(xstyles.smaller85), $(ExternalStyle("picker-clash-why")))).|(Empty)
        val dim = clash.any.$(ExternalStyle("picker-clash"))

        tile match {
            case Some(tile) => Div(Div(tile) ~ info(xstyles.tileButton)./(i => Div(i)).|(Empty) ~ why, ZBasic.tile ++ dim)
            case None => Div(elem ~ info(xstyles.infoButton)./(" " ~ _).|(Empty) ~ note ~ why, ZBasic.choice ++ dim)
        }
    }

    // The picker's entries in their groups (Meta.factionGroup, FactionVariant.group): those without one first, as a group of
    // entries is headed only where it starts. A group in Meta.foldedFactionGroups folds under its heading (Folds): folded, it is
    // one line saying how many it holds; tapping the heading or that line opens it, and again (the heading) closes it
    def grouped(l : $[(|[Elem], Elem => ZOption)], reask : () => Unit) : $[ZOption] = {
        // each group kept together, in the order the groups first come (Company of Heroes' Allies, Axis and Doubled Factions)
        val ordered = l.filter(_._1.none) ++ l.filter(_._1.any).map(e => e._1.get.text).distinct.flatMap(t => l.filter(e => e._1.exists(_.text == t)))
        def key(g : Elem) = "picker." + meta.name + "." + g.text
        def foldable(g : |[Elem]) = g.exists(g => meta.foldedFactionGroups.has(g.text))
        def toggle(g : Elem) = (_ : Any) => { Folds.toggle(key(g)) ; reask() }

        ordered.zipWithIndex./~ { case ((g, z), i) =>
            if (foldable(g)) {
                val h = g.get
                val open = Folds.isOpen(key(h))
                val first = ordered.indexWhere(_._1 == g) == i
                val heading = Folds.heading(h, open)
                if (open)
                    $(z(heading).copy(groupClick = toggle(h)))
                else if (first)
                    $(ZOption(heading, OnClick(Div(ordered.count(_._1 == g).hl ~ " " ~ h, ZBasic.choice)), toggle(h), groupClick = toggle(h)))
                else
                    $
            }
            else
                $(z(g.|("Play as".txt)))
        }
    }

    // The reworked setup screens (Meta.setupDesign): index.html styles the pages with this mark, and only them
    def setupMark : $[ZOption] = meta.setupDesign.$(ZOption(Empty, Span(Empty, ExternalStyle("setup-page"))))

    // their buttons, kept in view at the bottom of the page
    def setupBar(message : Elem, back : Elem, goBack : () => Unit, next : Elem, go : |[() => Unit]) : ZOption =
        ZOption(Empty, Div(
            (message == Empty).?(Empty : Elem).|(Div(message, ExternalStyle("setup-message"))) ~
            Parameter("back", OnClick(Div(back, ZBasic.choice :+ xstyles.halfbutton))) ~
            go.any.?(Parameter("go", OnClick(Div(next, ZBasic.choice :+ xstyles.halfbutton :+ ExternalStyle("setup-go")))) : Elem).|(Div(next, ZBasic.info :+ xstyles.halfbutton)),
            xlo.fullwidth, ExternalStyle("setup-bar")), {
                case "back" => goBack()
                case "go" => go.foreach(g => g())
                case _ =>
            })

    def randomPick(label : Elem) : Elem = Div(label, meta.factions.exists(meta.factionTile(_).any).?(ZBasic.tile).|(ZBasic.choice))

    // A local game against the solo opponent: pick a faction, then the usual setup screen
    def soloGame() {
        HRF.segments = $

        val solo = meta.soloFaction.get
        val t = "Play " ~ meta.label.hl ~ " " ~ "Solo".hl

        // Each faction with its info button (Northgard's Info), as in the custom game's picker
        def ask() {
            ui.action.asker.zask(
                setupMark ++
                $(ZOption(t, Div("Against the " ~ meta.factionName(solo).hl, ZBasic.info))) ++
                meta.randomFactions.map { case (label, pool) => ZOption(Div("Play as".txt), OnClick(randomPick(label)), _ => {
                    val f = pool.but(solo).shuffle.head
                    history.pushState(null, () => ask())
                    startSetup($(f, solo), false, |("solo"), hidden = $(f), picked = true)
                }) } ++
                grouped(meta.factions.but(solo)./(f => meta.factionGroup(f) -> ((g : Elem) => ZOption(Div(g), OnClick(factionPick(f)), {
                    case "faction-info" =>
                        meta.factionInfo(f).foreach { case (_, title, l) => showOverlayRaw(title, l) }
                        setTimeout(0) { ask() }
                    case _ =>
                        history.pushState(null, () => ask())
                        startSetup($(f, solo), false, |("solo"), picked = true)
                }))) ++
                meta.factionVariants.%(_.faction != solo)./(v => v.group -> ((g : Elem) => ZOption(Div(g), OnClick(variantPick(v)), {
                    case "faction-info" =>
                        v.info.foreach { case (_, title, l) => showOverlayRaw(title, l) }
                        setTimeout(0) { ask() }
                    case _ =>
                        history.pushState(null, () => ask())
                        startSetup($(v.faction, solo), false, |("solo"), extra = v.options, picked = true, names = Map(v.faction -> v.name))
                }))), () => ask()) ++
                ZBasic(" ", "Cancel", () => {
                    history.popState()
                }).?
            )
        }

        ask()
    }

    def customGame(online : Boolean) {
        HRF.segments = $

        val ff = meta.factions

        if (meta.gradualFactions) {
            var count = min(4, ff.num)

            def startCount(n : Int) {
                val fff =
                    if (meta.indistinguishableFactions)
                        ff.take(n).shuffle
                    else
                        ff.combinations(n)
                            .flatMap(_.permutations)
                            .filter(c => meta.validateFactionCombination(c).is[ErrorResult].not)
                            .$.shuffle
                            .sortBy(c => meta.validateFactionCombination(c).is[WarningResult])
                            .first

                history.pushState(null, () => askCount())
                startSetup(fff, online, online.not.?("hotseat"), picked = true)
            }

            def askCount() : Unit = if (meta.setupDesign) ui.action.asker.zask(
                setupMark ++
                $(ZOption(meta.label.hl, Empty)) ++
                ff.drop(meta.minPlayers - 1)./(f => ff.indexOf(f) + 1)./(n => ZOption("Players".styled(xstyles.larger125), OnClick(Div(n.hlb(xstyles.larger125), ZBasic.choice ++ (n == count).$(xstyles.optionOn) ++ $(ExternalStyle("setup-count")))), _ => {
                    count = n
                    askCount()
                })) :+
                setupBar(Empty, "Cancel".txt, () => history.popState(), "Continue with ".hl ~ count.hlb ~ " players".hl, |(() => startCount(count)))
            )
            else ui.action.asker.zask(
                ff.drop(meta.minPlayers - 1)./(f => ZOption(meta.label.hl, OnClick(Div((ff.indexOf(f) + 1).hlb(xstyles.larger125) ~ " Players", ZBasic.choice)), _ => {
                    startCount(ff.indexOf(f) + 1)
                })) ++
                ZBasic(" " ~ HorizontalBreak, "                                              Cancel                                              ", () => {
                    // metaMenu()
                    history.popState()
                }).?
            )

            askCount()
        }
        else {
            var opponents = $[meta.F]()
            // Random picks: the faction drawn, kept hidden until the game starts, and the pool it was drawn from
            var hidden = Map[meta.F, $[meta.F]]()

            // Factions picked as one of their variants (Meta.factionVariants)
            var variants = Map[meta.F, meta.FactionVariant]()

            def chosenElem(f : meta.F) = hidden.get(f)./(pool => meta.randomNameIn(f, pool).hlb).|(variants.get(f)./(_.chosen).|(meta.factionChosenElem(f)))

            // A random pick that drew this faction draws again, so picks never give away what was drawn;
            // with nothing left to draw, the random pick becomes this pick
            def pick(f : meta.F) {
                variants -= f
                hidden.get(f) match {
                    case Some(pool) =>
                        hidden -= f
                        meta.randomDraw(pool, opponents).foreach { g =>
                            opponents = opponents./(o => (o == f).?(g).|(o))
                            hidden += g -> pool
                        }
                        if (opponents.has(f).not)
                            opponents :+= f
                    case None =>
                        opponents :+= f
                }
            }

            // The choice above the picker (Meta.pickerModes, Northgard's free-for-all or teams), remembered for the next game
            val modeKey = meta.name + ".picker-mode"
            var mode = meta.pickerModes.indices.find(_.toString == hrf.web.Local.get(modeKey, "")).|(0)

            def modeOptions = meta.pickerModes.lift(mode)./(_._2).|($)

            // Open tables (Meta.openTables, good-game/Tables.scala; 2026-12-16, a player on Discord): online, the host picks only their
            // own side and the number of players, and each player picks theirs on joining the table's link; "I pick every side" is the
            // old way, every side picked here and a link made for each. Both remembered for the next game
            val openKey = meta.name + ".open-table"
            val countKey = meta.name + ".open-table-players"
            var openTable = online && meta.openTables && hrf.web.Local.get(openKey, "1") == "1"
            var count = hrf.web.Local.get(countKey, "").toIntOption.filter(n => n >= meta.minPlayers && n <= meta.maxPlayers).|(meta.minPlayers)

            // in an open table the host has one side: a new pick replaces it
            def single() = if (openTable) {
                opponents = $
                hidden = Map()
                variants = Map()
            }

            def askAdd() {
                val t = "Play " ~ meta.label.hl ~ " " ~ (online).?("Online").|("Hotseat")
                val v =
                    if (openTable.not)
                        meta.validateFactionCombination(opponents)
                    else
                    if (opponents.num != 1)
                        ErrorResult("Pick your side")
                    else
                    if (tableSeating(opponents.head, count, None).none)
                        ErrorResult("No sides can play with yours for " + count + " players")
                    else
                        InfoResult(meta.label)

                // the random picks' names, as the setup screen shows them until the game starts
                def randomNames = hidden.map { case (f, pool) => f -> meta.randomNameIn(f, pool) }

                def goOn() {
                    // The setup screen's Back comes back here with the picks kept
                    history.pushState(null, () => askAdd())
                    if (openTable) {
                        // the setup screen's options are worked out for a seating of that many with the host's side, the others open
                        val f = opponents.head
                        val value = hidden.get(f)./(meta.tableRandom).|(meta.writeFaction(f))
                        startSetup(tableSeating(f, count, None).get, online, None, hidden = hidden.keys.$, extra = modeOptions, picked = true, names = randomNames, table = |(value -> count))
                    }
                    else
                    startSetup(opponents, online, online.not.?("hotseat"), hidden = hidden.keys.$, extra = modeOptions ++ opponents./~(variants.get(_)./~(_.options)), picked = true, names = variants.view.mapValues(_.name).toMap ++ randomNames)
                }

                // a random pick with a group of its own (Company of Heroes' Random Allies and Random Axis, Meta.randomGroup)
                // heads that group's section; the others are in the "Play as" row
                val randoms = meta.randomFactions.filter { case (_, pool) => openTable || pool.diff(opponents).any }./ { case (label, pool) => (meta.randomGroup(pool), (g : Elem) => ZOption(Div(g), OnClick(randomPick(label)), (_ : Any) => {
                    single()
                    val f = meta.randomDraw(pool, opponents).get
                    opponents :+= f
                    hidden += f -> pool
                    askAdd()
                })) }

                ui.action.asker.zask(
                    setupMark ++
                    $(ZOption(t, Empty)) ++
                    // players took this page for a lobby to join and pick their own side, as on Discord (2026-12-10, coh-games)
                    (online && meta.openTables).$(
                        ZOption("Sides".styled(xstyles.larger125), OnClick(Div("Each player picks theirs", ZBasic.choice ++ openTable.$(xstyles.optionOn, xstyles.bold) ++ $(xstyles.optionE, xstyles.halfbutton))), _ => {
                            if (openTable.not) {
                                openTable = true
                                hrf.web.Local.set(openKey, "1")
                                opponents = opponents.take(1)
                                hidden = hidden.view.filterKeys(opponents.has).toMap
                                variants = variants.view.filterKeys(opponents.has).toMap
                            }
                            askAdd()
                        }),
                        ZOption("Sides".styled(xstyles.larger125), OnClick(Div("I pick every side", ZBasic.choice ++ openTable.not.$(xstyles.optionOn, xstyles.bold) ++ $(xstyles.optionE, xstyles.halfbutton))), _ => {
                            openTable = false
                            hrf.web.Local.set(openKey, "0")
                            askAdd()
                        })) ++
                    (online && openTable).$(ZOption(t, Div("Pick your own side and the number of players. The next screens give a table link: send it to the other players, and each picks their side on joining. The game starts when every seat is taken.".spn(xstyles.smaller85), ZBasic.info))) ++
                    (online && openTable).??((meta.minPlayers to meta.maxPlayers).$./(n => ZOption("Players".styled(xstyles.larger125), OnClick(Div(n.toString.txt, ZBasic.choice ++ (n == count).$(xstyles.optionOn, xstyles.bold) ++ $(ExternalStyle("setup-count")))), _ => {
                        count = n
                        hrf.web.Local.set(countKey, n.toString)
                        askAdd()
                    }))) ++
                    (online && openTable.not).$(ZOption(t, Div("Pick a side for every player, yours too. The next screens give a link for each side: open yours and send each other player theirs.".spn(xstyles.smaller85), ZBasic.info))) ++
                    opponents./(f => ZBasic(t, chosenElem(f), () => {
                        opponents :-= f
                        hidden -= f
                        variants -= f
                        askAdd()
                    }, ZBasic.infoch ++ $(xstyles.optionOn))) ++
                    meta.setupDesign.not.??(ZBasic(t, v.ok.?("Start Setup".hl ~ v.message.any.??(" | ")).|(Empty) ~ v.message.styled(v.style), (v.ok).??(() => goOn())).?) ++
                    meta.pickerModes.zipWithIndex./{ case ((label, _), i) =>
                        ZOption("Game type".styled(xstyles.larger125), OnClick(Div(label, ZBasic.choice ++ (i == mode).$(xstyles.optionOn, xstyles.bold) ++ $(xstyles.optionE, xstyles.halfbutton))), _ => {
                            mode = i
                            hrf.web.Local.set(modeKey, i.toString)
                            askAdd()
                        })
                    } ++
                    randoms.filter(_._1.none).map(_._2("Play as".txt)) ++
                    grouped(randoms.filter(_._1.any) ++ ff.diff(opponents.diff(hidden.keys.$))./(f => meta.factionGroup(f) -> ((g : Elem) => ZOption(Div(g), OnClick(factionPick(f, openTable.not.??(meta.factionClash(opponents.diff(hidden.keys.$), f)))), {
                        case "faction-info" =>
                            meta.factionInfo(f).foreach { case (_, title, l) => showOverlayRaw(title, l) }
                            setTimeout(0) { askAdd() }
                        case _ if openTable.not && meta.factionClash(opponents.diff(hidden.keys.$), f).any =>
                            askAdd()
                        case _ =>
                            single()
                            pick(f)
                            askAdd()
                    }))) ++
                    // A variant is offered while its faction isn't picked (or only drawn at random)
                    meta.factionVariants.%(v => opponents.diff(hidden.keys.$).has(v.faction).not)./(v => v.group -> ((g : Elem) => ZOption(Div(g), OnClick(variantPick(v)), {
                        case "faction-info" =>
                            v.info.foreach { case (_, title, l) => showOverlayRaw(title, l) }
                            setTimeout(0) { askAdd() }
                        case _ =>
                            single()
                            pick(v.faction)
                            variants += v.faction -> v
                            askAdd()
                    }))), () => askAdd()) ++
                    meta.setupDesign.$(setupBar(
                        // nothing picked yet is no mistake
                        (v.message.any && v.message != meta.label).?(v.message.styled((opponents.num < meta.minPlayers).?(xstyles.halfhigh).|(v.style)) : Elem).|(Empty),
                        "Cancel".txt, () => history.popState(),
                        v.ok.?(openTable.?("Continue with ".hl ~ count.hlb ~ " players".hl).|("Continue with ".hl ~ opponents.num.hlb ~ (" " + meta.factionsWord).hl)).|("Continue".txt), v.ok.?(() => goOn()))) ++
                    meta.setupDesign.not.??(ZBasic(" ", "Cancel", () => {
                        // metaMenu()
                        history.popState()
                    }).?)
                )
            }

            askAdd()
        }
    }

    // mode: a mode from the main menu (Meta.modes), whose options are always on; its choices are saved apart from the usual ones
    // keep: the kind of local game to save it as (savedGamesMenu), if it is saved
    // extra: options picked before the setup screen (Meta.pickerModes), always on like the mode's
    // picked: the factions were picked on the screen before, which the first page's Back returns to (the caller pushed it)
    // The art every game needs starts loading while the game is set up
    lazy val prefetch : Unit = if (HRF.embedded.not)
        meta.assets.%(meta.deferrable(_).not)./~(_.get).%(_.lzy == Laziness.Immediate).foreach(a => HRF.imageCache.queue("webp2/" + meta.path + "/images/" + a.copy(ext = "webp").src))

    // A seating of n factions with this one, that can play together (with these options), for an open table's setup screen
    // (Meta.openTables): its options and checks are worked out for it, the other seats being open
    def tableSeating(host : meta.F, n : Int, options : |[$[meta.O]]) : |[$[meta.F]] =
        meta.factions.but(host).combinations(n - 1).map(host +: _).find(l => meta.validateFactionCombination(l).ok && options.forall(o => meta.validateFactionSeatingOptions(l, o).ok))

    // table: an open table (Meta.openTables): the host's side (as the server names it, Lfg's picks) and the number of players; the
    // first of the factions is the host's, the others only stand in for the open seats
    def startSetup(factions : $[meta.F], online : Boolean, keep : |[String] = None, mode : |[String] = None, hidden : $[meta.F] = $, extra : $[meta.O] = $, picked : Boolean = false, names : Map[meta.F, String] = Map(), table : |[(String, Int)] = None) {
        prefetch

        val optionsSaveKey = meta.name + mode./("." + _).|("") + "." + online.?("online").|("offline") + ".options." + factions.num + "p"
        val mandatory = meta.mandatoryFor(factions.num, factions) ++ mode./~(meta.modeOptions) ++ extra
        val saved = hrf.web.Local.get(optionsSaveKey, "").split(' ').$./~(_.some)
        val provided = HRF.paramList("options")
        val preset = provided.some.|(saved)./~(meta.parseOption(_)).intersect(meta.options)
        // Ranked or unranked (RankingChoice) only online: a local game is never ranked
        def offered(l : $[meta.O]) = l.%(o => online || o.is[RankingChoice].not)
        val matching = offered(meta.optionsFor(factions.num, factions))
        val unneeded = preset.diff(matching)
        val needed = preset.intersect(matching)

        val defaults = offered(meta.defaultsFor(factions.num, factions))
        var options = OptionsState(matching, mandatory, $, needed.some./(o => meta.completeSaved(factions.num, factions, o ++ defaults.%(_.toggle.not))).|(defaults)).checkDimmed()

        val pages = {
            val pages = meta.optionPages(factions.num, factions)./(_.intersect(options.all))

            pages.take(1) ++ pages.drop(1).%(_.any)
        }

        val presets = meta.presetsFor(factions.num, factions)./{ case (title, included, excluded) =>
            val options =
                if (meta.setupDesign)
                    // on top of the defaults, as if picked: with both at once neither of two choices of a section
                    // was the preset's (Official Rules kept the default deck)
                    included.foldLeft(OptionsState(matching, mandatory, defaults.diff(excluded), $).checkDimmed())((s, o) => (matching.has(o) && s.selected.has(o).not && s.enabled(o)).?(s.click(o)).|(s))
                else
                    OptionsState(matching, mandatory, included ++ defaults.diff(excluded), $).checkDimmed()
            (title, included, excluded, options)
        }

        var seating = factions
        var difficulties : Map[meta.F, Difficulty] = factions.map(f => f -> meta.botOnly(f).?(Bot(meta.defaultBot(f)) : Difficulty).|(Human)).toMap

        var notes = Map[meta.F, String]()

        // an open table's seats past the host's: a player joins it (None), or a bot of that level plays it
        var tableBots = Map[Int, String]()
        def tableHost = factions.head

        // A game with a bot is never ranked (owner, 2026-12-06: a Northgard game against a bot made as Ranked had Limited undo and
        // refused fan options, though bots never count): the game is made Unranked, so none of the ranked restrictions apply
        def botsSeated = table.any.?(tableBots.any).|(seating.exists(f => difficulties(f) != Human))
        def botsUnranked(l : $[meta.O]) : $[meta.O] =
            if (botsSeated && l.of[RankingChoice].exists(_.ranked))
                meta.options.of[RankingChoice].%(_.ranked.not).single./(u => l.%(_.is[RankingChoice].not) :+ (u : meta.O)).|(l)
            else
                l

        def setupQuestions(page : Int) {
            val v = table./(t => tableSeating(tableHost, t._2, |(botsUnranked(options.actual))).any.?(InfoResult("Each other player picks their side on joining") : ValidationResult).|(meta.validateFactionSeatingOptions(seating, botsUnranked(options.actual)))).|(meta.validateFactionSeatingOptions(seating, botsUnranked(options.actual))) &&
                (options.actual.of[RankingChoice].exists(_.ranked) && botsSeated).?(WarningResult("A game with a bot is played Unranked") : ValidationResult)
            // Factions drawn at random are shown only as random until the game starts
            def shownName(f : meta.F) = hidden.has(f).?(names.get(f).|(meta.randomNameOf(f))).|(names.get(f).|(meta.factionName(f)))
            val maxname = factions./(shownName(_).length).max

            def padding(f : meta.F) = "".padTo(maxname - shownName(f).length, ' ').pre.spn(xstyles.compressed)

            // a note naming the factions ("Team game: US + BR against OKW + WM") would show what the random picks drew
            val vmessage = (v.is[InfoResult] && hidden.any).?(meta.label).|(v.message)
            val vm = vmessage.styled(v.style)

            def foldOpen(s : String) = Folds.isOpen(s) || meta.optionFoldOpen(s, seating, options.actual)

            def goStart() {
                history.destroy(pages.length - 1 + picked.??(1))

                val started = meta.startOptions(botsUnranked(options.actual), seating.num)

                if (table.any)
                    openTable(table.get._1, table.get._2, notes.get(tableHost).|(""), 1.until(table.get._2).$./~(tableBots.get), started)
                else
                if (online)
                    arrangeOnlineGame(seating, difficulties, started, Map(), notes, false, meta.randomGameName(), HRF.now(), $(meta.start), None, g => {})
                else {
                    val title = meta.randomGameName()
                    val journal = keep./(newLocalGame(_, seating, difficulties, started, title)).|(new MemoryJournal[meta.gaming.ExternalAction](meta))

                    startGame(seating, difficulties, started, $, journal, title, () => Map(), NoSwitches)
                }
            }

            def goNext() {
                ui.action.scroll.scrollTop = 0
                history.pushState(null, () => setupQuestions(page))
                setupQuestions(page + 1)
            }

            def goBack() {
                ui.action.scroll.scrollTop = 0
                history.popState()
            }

            // Back (or Cancel) and Start (or Next), at the top of the page and again at the bottom
            def buttons =
                (page == 0).$(
                    ZOption(vm, picked.?("Back").|("Cancel").txt.div(ZBasic.choice)(xstyles.halfbutton).onClick, _ => {
                        ui.action.scroll.scrollTop = 0
                        // metaMenu()
                        history.popState()
                    })
                ) ++
                (page > 0).$(
                    ZOption(vm, "Back".txt.div(ZBasic.choice)(xstyles.halfbutton).onClick, _ => {
                        ui.action.scroll.scrollTop = 0
                        // setupQuestions(page - 1)
                        history.popState()
                    })
                ) ++
                v.ok.??(
                    (page == pages.length - 1).$(
                        ZOption(vm, "Start".hlb.div(ZBasic.choice)(xstyles.halfbutton).onClick, _ => goStart())
                ) ++
                (page < pages.length - 1).$(
                    ZOption(vm, "Next".hh.div(ZBasic.choice)(xstyles.halfbutton).onClick, _ => {
                        ui.action.scroll.scrollTop = 0
                        history.pushState(null, () => setupQuestions(page))
                        setupQuestions(page + 1)
                    })
                )
            ) ++
            v.ok.not.??(
                (page == pages.length - 1).$(
                    ZOption(vm, "Start".hlb.div(ZBasic.info)(xstyles.halfbutton))
                ) ++
                (page < pages.length - 1).$(
                    ZOption(vm, "Next".hh.div(ZBasic.info)(xstyles.halfbutton))
                )
            )

            def bar = {
                val last = page == pages.length - 1
                setupBar((vmessage.any && vmessage != meta.label).?(vm : Elem).|(Empty), (page == 0 && picked.not).?("Cancel").|("Back").txt, () => goBack(), last.?("Start").|("Next").hlb, v.ok.?(() => last.?(goStart()).|(goNext())))
            }

            // the faction's name on its row, with its icon on the reworked screens
            def rowName(f : meta.F) : Elem =
                if (meta.setupDesign)
                    (hidden.has(f).?(names.get(f).|(meta.randomNameOf(f)).hl : Elem).|(meta.factionRowIcon(f) ~ names.get(f).|(meta.factionName(f)).hl)).div(ExternalStyle("setup-name"))
                else
                    (padding(f) ~ hidden.has(f).?(names.get(f).|(meta.randomNameOf(f)).txt).|(names.get(f)./(_.txt).|(meta.factionElem(f))) ~ padding(f)).div(xstyles.width18ch)

            ui.action.asker.zask(
                setupMark ++
                meta.setupDesign.not.??(buttons) ++
                (page == 0).?? {
                    table./(t => tableRows(t._2, page)).|($) ++
                    table.none.??(seating)./(f => ZOption(meta.setupDesign.?(meta.setupRowsLabel).|("Setup Factions").styled(xstyles.larger125), Div(Empty ~ online.?(Input(notes.get(f).|(""), "Player #" + (seating.indexOf(f) + 1), s => notes += f -> s.sanitize(32), 9, 16, ZBasic.inputT, ZBasic.inputD)) ~ " " ~ rowName(f) ~ " " ~
                        Parameter("difficulty", OnClick(Span((difficulties(f) match {
                            case Human  => " Human ".pre.hl
                            case Bot(s) => " Bot / ".pre ~ (s + " ").pre.hl
                        }).div(xstyles.width14ex), xstyles.outlined))) ~
                        meta.factionRowOptions(f, seating).some./(l => " " ~ Parameter("row-option", OnClick(Span(l.find(options.selected.has)./(o => o.valueOn).|(meta.factionRowNone).div(xstyles.width14ex), xstyles.outlined)))).|(Empty) ~
                        meta.factionRowMore(f, seating, options.actual).zipWithIndex./{ case (l, i) => " " ~ Parameter("row-more-" + i, OnClick(Span(l.find(options.selected.has)./(o => o.valueOn).|(meta.factionRowNone).div(xstyles.width10ch), xstyles.outlined))) }.merge ~
                        Div(
                            (seating.head == f).?("   ".pre.spn(xstyles.larger125)).|(OnClick("up",   Span(" ▲ ".pre.spn(xstyles.larger125), xstyles.outlined))) ~
                            (seating.last == f).?("   ".pre.spn(xstyles.larger125)).|(OnClick("down", Span(" ▼ ".pre.spn(xstyles.larger125), xstyles.outlined))),
                        xstyles.updown)
                        , ZBasic.choice :+ xstyles.player), {
                        case "difficulty" =>
                            if (meta.botOnly(f).not)
                                difficulties += f -> ($(Human) ++ meta.getBots(f)./(Bot) ++ $(Human)).dropWhile(_ != difficulties(f)).drop(1).head
                            setupQuestions(page)
                        case "row-option" =>
                            meta.factionRowClick(f, seating, options.selected).foreach { o =>
                                if (options.selected.has(o).not)
                                    options = options.click(o)
                            }
                            hrf.web.Local.set(optionsSaveKey, (options.selected ++ options.dimmed ++ unneeded)./(meta.writeOption).join(" "))
                            setupQuestions(page)
                        case s : String if s.startsWith("row-more-") =>
                            meta.factionRowMore(f, seating, options.actual).lift(s.drop("row-more-".length).toInt).foreach { l =>
                                (l ++ l).dropWhile(o => options.selected.has(o).not).drop(1).take(1).some.|(l.take(1)).foreach { o =>
                                    if (options.selected.has(o).not)
                                        options = options.click(o)
                                }
                            }
                            hrf.web.Local.set(optionsSaveKey, (options.selected ++ options.dimmed ++ unneeded)./(meta.writeOption).join(" "))
                            setupQuestions(page)
                        case "up" =>
                            val a = seating.takeWhile(_ != f)
                            val b = seating.dropWhile(_ != f)
                            seating = a.dropRight(1) ++ b.take(1) ++ a.takeRight(1) ++ b.drop(1)
                            setupQuestions(page)
                        case "down" =>
                            val a = seating.takeWhile(_ != f)
                            val b = seating.dropWhile(_ != f)
                            seating = a ++ b.drop(1).take(1) ++ b.take(1) ++ b.drop(2)
                            setupQuestions(page)
                    })) ++
                    (meta.setupDesign && meta.seatingNote(options.selected) != Empty).$(ZOption(Empty, Div(meta.seatingNote(options.selected), ExternalStyle("setup-message")))) ++
                    presets.zipWithIndex./{ case ((title0, included, excluded, neu), i) =>
                        // a preset that sets the same as one before it says so, and only the first shows as picked
                        val same = meta.setupDesign.??(presets.take(i).find(p => meta.options.intersect(p._4.selected) == meta.options.intersect(neu.selected)))
                        val title : Elem = same./(p => title0 ~ " (same as " ~ p._1 ~ ")").|(title0)
                        val matches = same.none && meta.options.intersect(neu.selected) == meta.options.intersect(options.selected)
                        val info = meta.presetsInfo(seating.num, seating).lift(i).|($)
                        ZOption("Presets".styled(xstyles.larger125), OnClick(Div(title ~ info.any.?(Parameter("preset-info", OnClick(Image("question-mark")(xstyles.explain)))), ZBasic.choice ++ matches.$(xstyles.optionOn, xstyles.bold) ++ $(xstyles.optionE))), {
                            case "preset-info" =>
                                showOverlay(info./(ZBasic("Presets".txt ~ " " ~ MDash ~ " " ~ title, _)), xlo.grow4)
                                setTimeout(0) { setupQuestions(page) }
                            case _ =>
                                options = neu
                                setupQuestions(page)
                        })
                    }
                } ++
                // A foldable section shows only what is picked until its heading is tapped (Folds)
                // and a folded section with nothing picked shows its heading over "None", so it can still be opened
                {
                // a folder named by meta.hideUnfit leaves out the options that don't fit the players (a Company of Heroes map for
                // more players) until its "Show all" line is tapped, the one picked always shown (2026-12-18, site review)
                val unfitKey = "unfit." + meta.name
                def unfitHere(o : meta.O) = meta.hideUnfit.exists(d => o.folder.has(d)) && options.selected.has(o).not && meta.optionUnfit(o, seating.num).any
                val shown0 = matching.diff(meta.hiddenOptions).intersect(pages(page)).%(meta.optionShown(_, options.actual))
                val unfitCount = shown0.count(unfitHere)
                val shown = Folds.isOpen(unfitKey).?(shown0).|(shown0.%(o => unfitHere(o).not))
                val empty = shown./~(_.fold).distinct.%(s => foldOpen(s).not && shown.exists(o => o.fold.has(s) && options.selected.has(o)).not)
                // A folder (BaseOption.folder) is one heading over several sections; folded, it shows only a line of what is picked in it
                def folderKey(d : String) = "folder." + d
                def folderOpen(d : String) = Folds.isOpen(folderKey(d))
                def open0(d : String) = folderOpen(d)
                def toggleFolder(d : String) = (_ : Any) => { Folds.toggle(folderKey(d)) ; setupQuestions(page) }
                // a section's heading, smaller inside a folder, so the folder's heading stands over it
                def heading(o : meta.O) = o.folder.any.?(o.group).|(o.group.styled(xstyles.larger125)) ~ meta.groupNote(o)./(n => " ".txt ~ n.spn(xstyles.smaller85)).|(Empty)
                // a folded section with nothing picked: "None", or what is picked in a later section that shares its choice (OneOfGroup.oneOf),
                // as the Map with a pick from the Fan Maps under it
                def noneOf(o : meta.O) : Elem = o match {
                    case g : OneOfGroup => shown.drop(shown.indexOf(o) + 1).%(options.selected.has).%{ case q : OneOfGroup => q.oneOf == g.oneOf ; case _ => false }.headOption./(q => q.valueOn ~ " (" ~ q.group ~ ")").|("None".txt)
                    case _ => "None".txt
                }
                // On the reworked screens every section of two options or more folds, each to one line
                def foldKey(o : meta.O) : |[String] = o.fold || (meta.setupDesign && o.folder.none && meta.optionTile(o).none && shown.count(_.group.text == o.group.text) > 1).?("setup." + meta.name + "." + o.group.text)
                def foldLine(o : meta.O, s : String) : ZOption = {
                    val section = shown.%(foldKey(_).has(s))
                    val on = section.%(options.selected.has)
                    val label : Elem = (section./(_.group.text).distinct.num == 1).?(o.group).|(s.split('.').last.txt)
                    val value : Elem = on.take(3)./(_.valueOn).reduceOption((a, b) => a ~ ", " ~ b)./(e => (on.num > 3).?(e ~ ", +" ~ (on.num - 3).toString).|(e)).|(noneOf(o))
                    ZOption(Empty, OnClick(Div(Span(label, ExternalStyle("setup-fold-label")) ~ Span(value ~ " ▸", ExternalStyle("setup-fold-value")), ZBasic.choice :+ ExternalStyle("setup-fold"))), _ => { Folds.toggle(s) ; setupQuestions(page) })
                }
                val entries : $[Either[ZOption, meta.O]] = shown./~{ o =>
                  o.folder.%(d => shown.find(_.folder.has(d)).has(o))./{ d =>
                    val open = folderOpen(d)
                    val picked = shown.%(_.folder.has(d)).%(options.selected.has)
                    Left(ZOption(Folds.heading(d.txt.styled(xstyles.larger125), open), open.?(Empty).|(OnClick(Div(picked./(_.valueOn).reduceOption((a, b) => a ~ " · " ~ b).|("None".txt), ZBasic.choice ++ $(xstyles.optionE)))),
                        toggleFolder(d), clear = false, groupClick = toggleFolder(d))) : Either[ZOption, meta.O]
                  }.$ ++
                  o.folder.%(d => open0(d) && meta.hideUnfit.has(d) && unfitCount > 0 && shown.find(_.folder.has(d)).has(o))./{ d =>
                    val all = Folds.isOpen(unfitKey)
                    val line : Elem = all.?("Showing every map. ".txt ~ "Show only those for ".txt ~ seating.num.hl ~ " players".txt).|(("Showing the maps for " + seating.num + " players. ").txt ~ ("Show all, " + unfitCount + " more").hl)
                    Left(ZOption(Empty, OnClick(Div(line, ZBasic.choice ++ $(xstyles.optionE))), (_ : Any) => { Folds.toggle(unfitKey) ; setupQuestions(page) })) : Either[ZOption, meta.O]
                  }.$ ++
                  o.folder.forall(folderOpen).??(foldKey(o).%(s => meta.setupDesign && foldOpen(s).not) match {
                      case Some(s) => shown.find(foldKey(_).has(s)).has(o).$(Left(foldLine(o, s)) : Either[ZOption, meta.O])
                      case None => $(Right(o) : Either[ZOption, meta.O])
                  })
                }
                entries.%{
                    case Left(_) => true
                    case Right(o) => o.fold.forall(foldOpen) || options.selected.has(o) || o.fold.exists(s => empty.has(s) && shown.find(_.fold.has(s)).has(o))
                }./({
                  case Left(z) => z
                  case Right(o) =>
                  if (o.fold.exists(empty.has))
                    ZOption(Folds.heading(heading(o), false), Div(noneOf(o), ZBasic.info ++ $(xstyles.optionE)), _ => {},
                        groupClick = o.fold./(s => (_ : Any) => { Folds.toggle(s) ; setupQuestions(page) }).orNull)
                  else {
                    val state = options.selected.has(o)
                    val enabled = options.enabled(o)
                    val active = enabled
                    // A section with groupInfo has a ? on its heading; tapping the ? shows it instead of folding or unfolding the section
                    val groupInfo = meta.groupInfo(o)
                    val click : Any => Unit = {
                            case o : GameOption if o.explain.any =>
                                showOverlay(o.explain./(ZBasic(o.group ~ " " ~ MDash ~ " " ~ o.valueOn, _)), o.grow)
                                setTimeout(0) { setupQuestions(page) }
                            case _ =>
                                if (active || state) {
                                    if (active) {
                                        val next = options.click(o)
                                        options = next
                                        hrf.web.Local.set(optionsSaveKey, (next.selected ++ next.dimmed ++ unneeded)./(meta.writeOption).join(" "))
                                    }
                                }
                                setupQuestions(page)
                        }
                    val title = heading(o) ~ groupInfo.any.?(" ".txt ~ Parameter("group-info", OnClick(Image("question-mark")(xstyles.explain))))
                    ZOption(foldKey(o)./(s => Folds.heading(title, foldOpen(s))).|(groupInfo.any.?(OnClick(title)).|(title)),
                        meta.optionTile(o)./(tile0 => meta.optionUnfit(o, seating.num)./(why => tile0 ~ Div(why.spn(xstyles.smaller85), xstyles.warning)).|(tile0))./(tile => OnClick(Div(Div(tile) ~ o.explain.any.?(Div(Parameter(o, OnClick(Span("?", $(xstyles.outlined, xstyles.tileButton))))) : Elem).|(Empty), meta.optionTileWide(o).?(ZBasic.wideTile).|(ZBasic.tile) ++ state.$(xstyles.optionOn) ++ (state.not || meta.optionUnfit(o, seating.num).any).$(ExternalStyle("setup-off")))) : Elem).|(
                        OnClick(Div(state.?(o.decorate(o.valueOn).styled(xstyles.bold)).|(o.decorate(o.valueOff))
                        // not approved for ranked play (MetaGame.rankingUnapproved), marked in an online game's setup
                        ~ (online && meta.ranking.any && meta.rankingUnapproved(o)).?(" unranked".styled(xstyles.warning))
                        ~ (o.explain.any).?(Parameter(o, OnClick(Image("question-mark")(xstyles.explain)))), (active || state).?(ZBasic.choice).|(ZBasic.info) ++ state.$(xstyles.optionOn) ++ $(xstyles.optionE)))), click,
                        // the heading's own parameter comes first when the ? inside it is tapped
                        groupClick = {
                            case p if p == "group-info" || (p match { case l : Seq[_] => l.contains("group-info") ; case _ => false }) =>
                                showOverlay(groupInfo./(ZBasic(o.group, _)), xlo.grow4)
                                setTimeout(0) { setupQuestions(page) }
                            case _ =>
                                foldKey(o).foreach(s => if (meta.optionFoldOpen(s, seating, options.actual).not) Folds.toggle(s))
                                setupQuestions(page)
                        }
                    )
                  }
                })
                } ++
                meta.setupDesign.?($(bar)).|(buttons) ++
                $

            )
        }

        // an open table's rows: the host's side, with their name, then each other seat: open (a player joins it) or a bot
        def tableRows(n : Int, page : Int) : $[ZOption] = {
            val label = meta.setupDesign.?(meta.setupRowsLabel).|("Setup Factions").styled(xstyles.larger125)
            val host = ZOption(label, Div(Input(notes.get(tableHost).|(""), "Your name", s => notes += tableHost -> s.sanitize(32), 9, 16, ZBasic.inputT, ZBasic.inputD) ~ " " ~
                (hidden.has(tableHost).?(names.get(tableHost).|(meta.randomNameOf(tableHost)).hl : Elem).|(meta.factionRowIcon(tableHost) ~ meta.factionName(tableHost).hl)).div(ExternalStyle("setup-name")) ~ " " ~
                Span(" You ".pre.hl.div(xstyles.width14ex), xstyles.outlined), ZBasic.choice :+ xstyles.player), _ => {})
            val bots = meta.getBots(tableHost)
            $(ZOption(label, Div("You play the side you picked. Each open seat is taken by a player opening the table's link, who picks their side then; tap a seat to give it to a bot instead, which plays any side left.".spn(xstyles.smaller85), ZBasic.info))) ++
            $(host) ++ 1.until(n).$./(i => ZOption(label, Div(("Seat " + (i + 1)).hh.div(ExternalStyle("setup-name")) ~ " " ~
                Parameter("difficulty", OnClick(Span((tableBots.get(i) match {
                    case None => " Open seat ".pre.hl
                    case Some(b) => " Bot / ".pre ~ (b + " ").pre.hl
                }).div(xstyles.width14ex), xstyles.outlined))), ZBasic.choice :+ xstyles.player), _ => {
                    // open, then each bot level, then open again
                    (($(None) ++ bots./(b => |(b)) ++ $(None)).dropWhile(_ != tableBots.get(i)).drop(1).head) match {
                        case Some(b) => tableBots += i -> b
                        case None => tableBots -= i
                    }
                    setupQuestions(page)
                }))
        }

        setupQuestions(0)

        ui.action.scroll.scrollTop = 0
    }

    // One game per page: a second start (say a Start button tapped twice) would build a second game UI over the
    // first, its drag handles and all. Play Again clears the page and resets it
    var gameStarted = false
    // the online game's resignation, once its lobby is read (Callbacks.resign; 2026-12-11)
    var resignGame : |[Any => Unit] = None
    // where this game's notes are kept, for the player's own seat (GameNotes)
    var notesStore : |[GameNotes.Store] = None

    def startGame(seatingX : $[meta.F], difficulties : Map[meta.F, Difficulty], optionsX : $[meta.O], self : $[meta.F], journal : Journal[meta.gaming.ExternalAction], title : String, names : () => Map[meta.F, String], swt : Switches, onOver : (meta.G, $[Any], Elem => Unit) => Unit = (_ : meta.G, _ : $[Any], _ : Elem => Unit) => ()) {
        if (gameStarted) {
            dom.console.warn("game already started, second start ignored")
            return
        }
        gameStarted = true

        // the game has ended (Callbacks.canResign)
        var ended = false

        // the menus can be pinched larger; a game has its own zoom
        dom.document.querySelector("meta[name=viewport]").setAttribute("content", "width=device-width, initial-scale=1.0, maximum-scale=1.0, user-scalable=no")

        // iOS Safari ignores user-scalable=no: a pinch anywhere but the board (which takes its own pinch, PanZoom) would
        // zoom the whole page, so two-finger moves and Safari's gestures are stopped here (2026-12-08)
        scalajs.js.Dynamic.global.document.addEventListener("touchmove", ({ (e : dom.TouchEvent) => if (e.touches.length > 1) e.preventDefault() } : scalajs.js.Function1[dom.TouchEvent, Unit]), scalajs.js.Dynamic.literal(passive = false))
        scalajs.js.Dynamic.global.document.addEventListener("gesturestart", ({ (e : dom.Event) => e.preventDefault() } : scalajs.js.Function1[dom.Event, Unit]), scalajs.js.Dynamic.literal(passive = false))

        history.nuke()

        // Bots that play by other rules (Northgard's Robotos) add their options; every client derives them the same way
        val options = (optionsX ++ meta.botOptions(seatingX, difficulties.toList.collect { case (f, Bot(d)) => f -> d ; case (f, BotDebug(d)) => f -> d }.toMap)).distinct

        val seating = seatingX.%(f => difficulties(f) != Off)

        // the game's own display settings (Meta.gameSettings), kept per online game in this browser
        val gameSettings = meta.gameSettings(options).some./(p => new GameSettings(p, meta.settingsList, HRF.lobby.%(_ => HRF.replay.not)./(meta.settingsKey + ".game-settings." + _)))

        val assets = meta.assets./~(_.get)

        // where two assets share a name (a card's updated art), the one this game's options call for wins
        val sources = (assets ++ meta.assets.%(_.condition(seating, options))./~(_.get))./(a => a.name -> ("webp2/" + meta.path + "/images/" + a.copy(ext = "webp").src)).toMap
        val wanted = meta.assets.%(a => meta.deferrable(a).not || a.condition(seating, options))./~(_.get)./(_.name).toSet
        val immediate = assets.%(_.lzy == Laziness.Immediate)./(a => a.name -> sources(a.name))
        val preload = HRF.embedded.?(assets./(a => a.name -> a.name)).|(immediate.%((name, _) => wanted(name)))
        val deferred = HRF.embedded.?(Map[String, String]()).|(immediate.%!((name, _) => wanted(name))./((name, url) => name.toLowerCase -> url).toMap)
        val loader = HRF.embedded.?(new WrappedEmbeddedImageLoader(s => "asset-" + s)).|(HRF.imageCache)

        // how far, in place of the menu
        val missing = preload.rights.%(loader.has(_).not)
        var i = 0
        var shown = -1

        def progress() {
            val n = i * 100 / max(1, missing.num)

            if (n != shown && n <= 100) {
                shown = n
                ui.action.asker.zask($(
                    ZOption(title.hl.spn(xstyles.larger110), Div(Div(("Loading the game's art: " + n + "%").txt) ~ Span(Span(Empty, ExternalStyle("rk-fill"), ExternalStyle("rk-w" + n)), ExternalStyle("rk-track"), ExternalStyle("menu-progress")), ZBasic.info))
                ))
            }
        }

        if (missing.num > 20)
            progress()

        loader.onLoad = (url, result) => {
            if (missing.has(url)) {
                i += 1

                if (missing.num > 20)
                    progress()
            }
        }

        loader.wait(preload.rights) {
            loader.onLoad = null

            val loaded = preload./((key, url) => key -> loader.get(url)).toMap

            val resources = Resources(ImageResources(loaded, sources, HRF.imageCache, deferred), () => names().toMap)

            import meta.gaming._

            val main = this

            val callbacks = new Callbacks {
                def switches = swt
                override def bot(f : Any) = difficulties.toList.collectFirst { case (k, Bot(d)) if k == f => d ; case (k, BotDebug(d)) if k == f => d }
                def saveReplay(onSave : => Unit) = {
                    val filename = "hrf--" + meta.name + "--" + HRF.version + "--replay--" + HRF.startAt.toISOString().take(16).replace("T", "--")

                    // (a replay file holds every image)
                    loader.wait(deferred.values.$) {
                        val all = resources.copy(images = resources.images.copy(loaded = resources.images.loaded ++ deferred.$./((name, url) => name -> loader.get(url)), deferred = Map()))
                        Quine.save(meta)(title, seating, options, all, journal, filename, true, "", onSave)
                    }
                }
                def saveSmallReplay(onSave : => Unit) = {
                    val filename = "hrf--" + meta.name + "--" + HRF.version + "--small-replay--" + HRF.startAt.toISOString().take(16).replace("T", "--")

                    Quine.saveSmall(meta)(title, seating, options, resources, journal, filename, onSave)
                }
                def saveReplayOnline(replaceBots : Boolean, mergeHumans : Boolean)(onSave : String => Unit) = {
                    journal.read(0) { actions =>
                        val factions = seating.%(f => difficulties(f) != Off)

                        val ss =
                            if (replaceBots)
                                factions./(_ -> Human).toMap
                            else
                                difficulties

                        val humans = factions.%(f => ss(f) == Human)

                        arrangeOnlineGame(factions, ss, options, Map(), humans./(_ -> "Player").toMap, mergeHumans, title, HRF.startAt, actions./(_.unwrap), |("SLG"), g => {
                            val l = dom.document.location
                            val url = "/play/" + meta.name + "/online/lobby/" + g.lobby + l.search + l.hash
                            println("reload " + url)
                            dom.document.location.assign(url)
                        })
                    }
                }
                def canPlayAgain = journal.is[MemoryJournal[_]] || journal.is[LocalStorageJournal[_]]
                def playAgain() = {
                    ui.guir.clear()
                    gameStarted = false
                    val again = journal.as[LocalStorageJournal[_]]./(j => newLocalGame(j.kind, seating, difficulties, options, title)).|(new MemoryJournal[meta.gaming.ExternalAction](meta))
                    startGame(seating, difficulties, options : $[meta.O], self : $[meta.F], again, title : String, names : () => Map[meta.F, String], swt : Switches)
                }
                def editSettings(onEdit : => Unit) = {
                    ui.uir.show()
                    main.editSettings({
                        ui.uir.hide()
                        onEdit
                    }, gameSettings)
                }
                def settings = gameSettings./(_.effective(main.settings)).|(main.settings)
                // "Main Menu" under "Report a Bug": loads the game's main menu afresh, so nothing of this game's UI
                // is left over. Online and saved local games can be picked up again from there; a game kept only
                // in memory (Training Grounds, URL-started games) asks first, as it would be lost
                def canReturnToTitle = HRF.offline.not
                def returnToTitle() = {
                    val unsaved = journal.is[MemoryJournal[_]] && HRF.lobby.none
                    if (unsaved.not || dom.window.confirm("This game isn't saved and will be lost. Leave it for the main menu?"))
                        dom.document.location.assign("/play/" + meta.name)
                }
                override def canResign = resignGame.any && ended.not
                override def resign(game : Any) = resignGame.foreach(_(game))
                // online: the seat's notes in this browser; a saved local game with one person: beside its moves
                lazy val notesHere : |[GameNotes.Store] = notesStore.orElse(
                    journal.as[LocalStorageJournal[_]].%(_ => HRF.replay.not && seating.count(f => difficulties(f) == Human) == 1)./(j => GameNotes.local(j.key.replace(".moves.", ".notes."))))
                override def canNotes = notesHere.any
                override def notes() = notesHere.foreach(s => GameNotes.show(s, () => ()))
                override def canMyGames = HRF.server.any && HRF.offline.not
                override def myGames() = {
                    val unsaved = journal.is[MemoryJournal[_]] && HRF.lobby.none
                    if (unsaved.not || dom.window.confirm("This game isn't saved and will be lost. Leave it for My Online Games?"))
                        dom.document.location.assign("/play/my-games")
                }
                def hotseat = (journal.is[MemoryJournal[_]] || journal.is[LocalStorageJournal[_]]) && seating.count(f => difficulties(f) == Human) > 1
                def canReportBug = HRF.server.any && HRF.offline.not
                def reportBug() = {
                    journal.read(0) { actions =>
                        val details = () =>
                            "### Game\n\n" +
                            "- Game: " + meta.label + " (" + meta.name + "), HRF " + HRF.version + "\n" +
                            "- Title: " + title + "\n" +
                            "- Factions: " + seating./(f => meta.factionName(f) + " (" + (difficulties.get(f) match {
                                case Some(Bot(d)) => "bot " + d
                                case Some(d) => d.toString.toLowerCase
                                case None => "?"
                            }) + ")").join(", ") + "\n" +
                            self.any.??("- Reporter plays: " + self./(meta.factionName).join(", ") + "\n") +
                            "- Options: " + options./(meta.writeOption).join(" ").some.|("none") + "\n" +
                            "- Online game: " + HRF.lobby.|("no (local game)") + "\n" +
                            "- Moves: " + actions.num + "\n\n" +
                            "<details><summary>Moves so far (last 300)</summary>\n\n```\n" + actions.takeRight(300)./(meta.writeActionExternal).join("\n").takeRight(30000) + "\n```\n\n</details>"

                        BugReport.show(HRF.server.get, details, () => {})
                    }
                }
            }

            val gui = HRF.metaUIs.toMap.apply(meta).asInstanceOf[BaseUI { val mmeta : meta.type }]

            val renderer = gui.create(ui.guir, seating.num, options, resources, title, callbacks)

            ui.uir.hide()

            applySettings(settings)

            def ask(game : G, faction : meta.F) : AskResult = {
                if (faction == null)
                    AskHuman
                else
                difficulties(faction) match {
                    case _ if journal.is[ServerPhantomJournal[_]] =>
                        AskHuman
                    case Human if journal.is[ServerJournal[_]].not =>
                        AskHuman
                    case Human if self.contains(faction) =>
                        AskHuman
                    case Human =>
                        WaitRemote
                    case BotDebug(botname) =>
                        val bot = meta.getBot(faction, botname)
                        if (bot.is[EvalBot]) {
                            val ebot = bot.as[EvalBot].get
                            DebugBot((actions : $[UserAction]) => {
                                val aa = game.explode(actions, false, None)
                                ebot.eval(aa)(game).map(_.sortWith(EvalBot.compare))
                            })
                        }
                        else
                            AskBot((actions : $[UserAction]) => meta.getBot(faction, botname).ask(actions, 0)(game))

                    case Bot(botname) =>
                        AskBot((actions : $[UserAction]) => meta.getBot(faction, botname).ask(actions, 0.01)(game))
                }
            }

            import meta.tagF

            Runner.run(meta)(seating, options, resources, renderer, (g, f) => f.as[meta.F]./(f => ask(g, f)).|!("unsuitable ask"), journal, (g, w, note) => { ended = true ; onOver(g, w, note) })
        }

    }

    def arrangeOnlineGame(seating : $[meta.F], difficulties : Map[meta.F, Difficulty], options : $[meta.O], names : Map[meta.F, String], notes : Map[meta.F, String], merge : Boolean, title : String, time : scalajs.js.Date, actions : $[meta.gaming.Action], comment : |[String], onCreate : OnlineGame => Unit) {
        val server = HRF.server.get

        val factions = seating.%(f => difficulties(f) != Off)

        val humans = factions.%(f => difficulties(f) == Human)
        val bots = factions.%(f => difficulties(f) != Human)

        var plays = Map[String, String]()
        var users = Map[meta.F, String]()
        var spectate = ""
        val version = HRF.versionOverride./("?version=" + _).|("")

        // Making the game takes a dozen requests: until the links show, the setup screen gave no sign of it, and a request the
        // server refused was retried with no word, so a player saw nothing happen and left (2026-12-10, Discord coh-games: "starting
        // an online game from the app doesn't seem to work"; a Company of Heroes and a Northgard lobby were left with no players).
        // Now a screen says the game is being made, and after three failed tries that the server isn't answering, still trying.
        var failures = 0
        def waiting() {
            ui.action.asker.zask(
                $(ZOption((meta.label.hl ~ " Online Game").spn(xstyles.larger110), Div(("Creating " ~ title.hl ~ "...").spn, ZBasic.info))) ++
                (failures >= 3).$(ZOption(" ", Div(("The server isn't answering (" + failures + " tries). Still trying: keep this page open, or check your connection.").spn(xstyles.warning), ZBasic.info))))
        }

        def post(url : String, data : String)(then : String => Unit) {
            def attempt() {
                postF(url, data)(then) {
                    failures += 1
                    if (failures == 3 || failures % 5 == 0)
                        waiting()
                    setTimeout((failures min 10) * 1000) {
                        attempt()
                    }
                }
            }
            attempt()
        }

        waiting()

        post(server + "/new-user", title + " HOST") { mm =>
            val master = mm.split('\n').join("/")

            post(server + "/new-journal/" + master, title + " LOBBY") { lobby =>
                post(server + "/new-journal/" + master, title) { game =>
                    def writeLobby() {
                        var intro = $("meta " + meta.name, "version " + HRF.version, "title " + title) ++
                            humans./(f => "user " + meta.writeFaction(f) + " " + users(f)) ++
                            humans./~(f => notes.get(f)./(n => "prename " + users(f) + " " + n)) ++
                            humans./~(f => names.get(f)./(n => "name " + users(f) + " " + n)) ++
                            bots./(f => "bot " + meta.writeFaction(f) + " " + difficulties(f).asInstanceOf[Bot].name) ++
                            comment./(c => "comment " + c).$ ++
                            $(
                                "seating " + factions./(meta.writeFaction).join(" "),
                                "options " + options./(meta.writeOption).join(" "),
                                "server " + game
                            )

                        post(server + "/append/" + master + "/" + lobby + "/0", intro.join("\n")) { _ =>
                            post(server + "/append/" + master + "/" + game + "/0", actions./(meta.writeAction).join(comment.?(" // " + _) + "\n") + comment.?(" // " + _)) { _ =>
                                val og = OnlineGame(time.getTime(), HRF.version, meta.name, lobby, title, options.of[ImportantOption]./(meta.writeOption), humans./(f => PlayerLink(meta.writeFaction(f), plays(users(f)), notes.get(f).|(""))), plays(spectate), $)

                                showLinksMenu(og)

                                Local.set(meta.settingsKey + ".online.game." + og.lobby + "." + og.time, HRF.writeOnlineGame(og))

                                onCreate(og)
                            }
                        }
                    }

                    post(server + "/new-play/" + master + "/" + lobby, "Spectator") { sp =>
                        spectate = sp.split('\n')(0)
                        plays += spectate -> sp.split('\n')(1)
                        post(server + "/grant-read/" + master + "/" + game + "/" + spectate, "") { _ =>
                            // with no human seat (bots only) no player's step would write the lobby, and the game was never made
                            if (humans.none)
                                writeLobby()

                            var n = humans.num
                            humans.take(merge.?(1).|(n)).foreach { f =>
                                post(server + "/new-play/" + master + "/" + lobby, meta.factionName(f)) { sc =>
                                    users += f -> sc.split('\n')(0)
                                    plays += users(f) -> sc.split('\n')(1)
                                    post(server + "/grant-read-append/" + master + "/" + game + "/" + users(f), "") { _ =>
                                        n -= 1
                                        if (merge) {
                                            humans.drop(1).foreach { f =>
                                                users += f -> sc.split('\n')(0)
                                                plays += users(f) -> sc.split('\n')(1)
                                            }
                                            writeLobby()
                                        }
                                        else
                                        if (n == 0)
                                            writeLobby()
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    // OPEN TABLES (Meta.openTables, good-game/Tables.scala; 2026-12-16): the host's setup screen opens a table on the server with
    // their side, the number of players, the options and any bots, and goes to the table's page, whose link the host shares
    def openTable(side : String, players : Int, name : String, bots : $[String], options : $[meta.O]) {
        val body = ($(meta.name, HRF.version, meta.randomGameName(), players.toString, options./(meta.writeOption).join(" "), name, side) ++ bots./("bot " + _)).join("\n")

        ui.action.asker.zask($(ZOption((meta.label.hl ~ " Online Game").spn(xstyles.larger110), Div("Opening the table...".spn, ZBasic.info))))

        postF(HRF.server.get + "/table/new", body) { r =>
            if (r.startsWith("!") || r.split('\n').length < 2) {
                ui.action.asker.zask($(
                    ZOption((meta.label.hl ~ " Online Game").spn(xstyles.larger110), Div(r.drop(1).some.|("The server refused the table.").spn(xstyles.warning), ZBasic.info)),
                    ZBasic(" ", "Back", () => history.popState())))
            }
            else {
                val id = r.split('\n')(0)
                Local.set("hrf.table." + id, r.split('\n')(1))
                Local.set("hrf.table-name", name)
                if (name.trim.any)
                    setCookie("name", name.trim, Some(3650))
                history.pushState("/play/" + meta.name + "/online/table/" + id, () => onlineGame())
                tableMenu(id)
            }
        } {
            ui.action.asker.zask($(
                ZOption((meta.label.hl ~ " Online Game").spn(xstyles.larger110), Div("The server isn't answering: check your connection and try again.".spn(xstyles.warning), ZBasic.info)),
                ZBasic(" ", "Back", () => history.popState())))
        }
    }

    // A table's page (/play/<meta>/online/table/<table>): its link to share, its seats, and for a player not seated yet, a name and
    // the sides still free; it asks the server again every few seconds, and once the game is made, goes to this player's seat
    def tableMenu(id : String) {
        HRF.segments = $

        val at = dom.document.location.pathname
        val link = HRF.server.get + "/play/" + meta.name + "/online/table/" + id
        def key = Local.get("hrf.table." + id, "").some
        var name = Local.get("hrf.table-name", "")
        var last = ""
        var copied : Elem = "Copy the table link".hl
        var problem : |[String] = None
        var busy = false

        // a side as the server names it: a faction (writeFaction), or a random pick (tableRandom)
        def sideElem(v : String) : Elem = meta.parseFaction(v)./(meta.factionElem).|(meta.randomFactions.find(r => meta.tableRandom(r._2) == v)./(r => meta.randomNameIn(r._2.head, r._2).hl : Elem).|("Any side".hh))
        def sidePick(v : String) : (|[Elem], Elem => ZOption) = meta.parseFaction(v) match {
            case Some(f) => (meta.factionGroup(f), (g : Elem) => ZOption(Div(g), OnClick(factionPick(f)), {
                case "faction-info" =>
                    meta.factionInfo(f).foreach { case (_, title, l) => showOverlayRaw(title, l) }
                    setTimeout(0) { show(last) }
                case _ => join(v)
            }))
            case None => meta.randomFactions.find(r => meta.tableRandom(r._2) == v) match {
                case Some((label, pool)) => (meta.randomGroup(pool), (g : Elem) => ZOption(Div(g), OnClick(randomPick(label)), (_ : Any) => join(v)))
                case None => (None, (g : Elem) => ZOption(Div(g), OnClick(randomPick("Any side".hlb)), (_ : Any) => join(v)))
            }
        }

        def join(v : String) {
            if (busy.not) {
                busy = true
                Local.set("hrf.table-name", name)
                if (name.trim.any)
                    setCookie("name", name.trim, Some(3650))
                postF(HRF.server.get + "/table/" + id + "/join", name + "\n" + v) { r =>
                    busy = false
                    if (r.startsWith("!"))
                        problem = |(r.drop(1))
                    else {
                        problem = None
                        Local.set("hrf.table." + id, r)
                    }
                    poll()
                } { busy = false ; problem = |("The server isn't answering: try again.") ; show(last) }
            }
        }

        def leave() {
            key.foreach { k =>
                postF(HRF.server.get + "/table/" + id + "/" + k + "/leave", "") { _ =>
                    Local.remove("hrf.table." + id)
                    poll()
                } { }
            }
        }

        def show(r : String) {
            if (dom.document.location.pathname == at) {
                val lines = r.split('\n').$
                def field(k : String) = lines.find(_.startsWith(k + " "))./(_.drop(k.length + 1)).|("")
                val players = field("players").toIntOption.|(0)
                val state = field("state")
                val seats = lines.%(l => l.startsWith("seat ") || l.startsWith("bot "))./(_.split(' ').$)
                val you = field("you").toIntOption
                val free = field("free").split(' ').$.%(_.nonEmpty)
                val options = field("options").split(' ').$./~(meta.parseOption).diff(meta.hiddenOptions)
                val heading = (meta.label.hl ~ " Online Game").spn(xstyles.larger110)

                ui.action.asker.zask(
                    $(ZOption(heading, Div(field("title").hl ~ options./(o => " · ".txt ~ o.group ~ " " ~ o.valueOn).merge, ZBasic.info))) ++
                    (r == "").$(ZOption(heading, Div("This table isn't there: check the link.".spn(xstyles.warning), ZBasic.info))) ++
                    (state == "open" && you.any).$(ZOption("Table Link".hl, Div(("Send this link to the other players: each picks their side on opening it. The game starts when every seat is taken, and this page then takes you to it." ~ Break ~ link.hh).spn(xstyles.smaller85), ZBasic.info))) ++
                    (state == "open" && you.any).$(ZBasic("Table Link".hl, copied, () => {
                        copied = clipboard(link).?("Copied the table link").|("Error copying to clipboard").hl
                        show(last)
                    })) ++
                    (state == "open" && you.none).$(ZOption("Join".hl, Div("Type your name, then tap the side you want to play. The game starts when every seat is taken, and this page then takes you to it.".spn(xstyles.smaller85), ZBasic.info))) ++
                    seats./(l => ZOption(("Seats (" + seats.num + " of " + players + ")").hl, Div((
                        sideElem(l(2)) ~ ": " ~ (l(0) == "bot").?(("Bot / " + l.drop(3).join(" ")).hh : Elem).|(l.drop(3).join(" ").replace('_', ' ').hl) ~ (you.has(l(1).toIntOption.|(-1))).?(" (you)".txt).|(Empty)
                    ).spn, ZBasic.info))) ++
                    (seats.num < players && state == "open").$(ZOption(("Seats (" + seats.num + " of " + players + ")").hl, Div(((players - seats.num) + " open: waiting for players to join...").hh, ZBasic.info))) ++
                    problem./(p => ZOption(heading, Div(p.spn(xstyles.warning), ZBasic.info))).$ ++
                    (state == "open" && you.none).$(ZOption("Join".hl, Div(Input(name, "Your name", s => name = s.sanitize(32), 9, 16, ZBasic.inputT, ZBasic.inputD), ZBasic.choice :+ xstyles.player), _ => {})) ++
                    (state == "open" && you.none).??(grouped(free./(sidePick), () => show(last))) ++
                    (state == "started" && you.any).$(ZOption(heading, Div("The game has started: going to your seat...".spn, ZBasic.info))) ++
                    (state == "started" && you.none).$(ZOption(heading, Div("This table's game has started, and every seat is taken.".spn, ZBasic.info))) ++
                    (state == "cancelled").$(ZOption(heading, Div("The host cancelled this table.".spn, ZBasic.info))) ++
                    (state == "open" && you.has(0)).$(ZBasic(" ", "Cancel the table", () => leave())) ++
                    (state == "open" && you.exists(_ > 0)).$(ZBasic(" ", "Leave the table", () => leave())) ++
                    $(ZBasic("  ", "Back", () => history.popState()))
                )

                lines.find(_.startsWith("play "))./(_.drop(5)).foreach { secret =>
                    dom.document.location.assign(HRF.offsite./(_ + "?play=" + secret).|(HRF.server.get + "/play/" + meta.name + "/" + secret))
                }
            }
        }

        def poll() {
            if (dom.document.location.pathname == at)
                getF(HRF.server.get + "/table/" + id + key./("/" + _).|("")) { r =>
                    // re-drawn only when something changed, so a name being typed isn't lost
                    if (r != last) {
                        last = r
                        show(r)
                    }
                } {
                    if (last == "")
                        show("")
                }
        }

        def loop() {
            if (dom.document.location.pathname == at) {
                poll()
                setTimeout(3000) { loop() }
            }
        }

        ui.action.asker.zask($(ZOption((meta.label.hl ~ " Online Game").spn(xstyles.larger110), Div("Loading the table...".spn, ZBasic.info))))

        loop()
    }

    def showLinksMenu(og : OnlineGame) {
        HRF.segments = $

        val timestamp = new scalajs.js.Date(og.time).asInstanceOf[Dynamic].toLocaleString("sv-SE").toString

        val meta = HRF.metas.%(_.name == og.meta).single.|(this.meta)

        def url(key : String) = HRF.offsite./(_ + "?play=" + key).|(HRF.server.get + "/play/" + meta.name + "/" + key + (og.version != HRF.version || HRF.versionOverride.any).??("?version=" + og.version))

        var ca : Elem = "Copy all links".hl

        def linkMenu() {
            ui.action.asker.zask(
                $(ZBasic((meta.label.hl ~ " Online Game").spn(xstyles.larger110), Div(timestamp.spn(xstyles.smaller75) ~ Break ~ og.title.hl ~ og.options./~(meta.parseOption)./(o => Break ~ o.group ~ " " ~ o.valueOn).merge, $(xlo.fullwidth, xlo.fullheight)))) ++
                og.links.any.$(ZOption("Player Links", Div("Open your own link to play, and send each other player the link of their side.".spn(xstyles.smaller85), ZBasic.info))) ++
                og.spectate.some./(s => ZOption("Spectator Link", (Link(url(s), "Spectate".txt, $(xstyles.link, xlo.fullwidth, xlo.fullheight)) ~ Image("external-link")(xstyles.explain)(xstyles.clickThrough)).div(ZBasic.choice))) ++
                og.links./(l => ZOption("Player Links", (Link(url(l.key), l.note.some./(_.hl).|("Play".txt) ~ " as ".spn(xstyles.normal) ~ meta.parseFaction(l.faction)./(meta.factionElem).|(l.faction.txt), $(xstyles.link, xlo.fullwidth, xlo.fullheight)) ~ Image("external-link")(xstyles.explain)(xstyles.clickThrough)).div(ZBasic.choice))) ++
                $(ZBasic("", ca, () => {
                    ca = clipboard(
                        ($(meta.label) ++
                            $(og.title) ++
                            og.options ++
                            og.spectate.some./(s => "Spectate " + url(s)) ++
                            og.links./(l => l.note.some./(_ + " ").|("") + l.faction + " " + url(l.key))
                        ).join("\n")
                    ).?("Copied links to clipboard").|("Error copying to clipboard").hl

                    linkMenu()
                })).%(_ => og.links.num > 1) ++
                og.status.has("archived").$(ZBasic("   ", "Move to " ~ "Recent".hh, () => {
                    Local.set(meta.settingsKey + ".online.game." + og.lobby + "." + og.time, HRF.writeOnlineGame(og.copy(status = og.status.but("archived"))))
                    // onlineGame()
                    history.popState()
                })) ++
                og.status.has("archived").not.$(ZBasic("  ", "Move to " ~ "Archive".hh, () => {
                    Local.set(meta.settingsKey + ".online.game." + og.lobby + "." + og.time, HRF.writeOnlineGame(og.copy(status = og.status :+ "archived")))
                    // onlineGame()
                    history.popState()
                })) ++
                $(ZBasic(" ", "Back", () => {
                    // if (og.status.has("archived").not)
                    //     onlineGame()
                    // else
                    //     onlineGameArchive()
                    history.popState()
                }))
            )
        }

        linkMenu()
    }

    def showOverlay(l : $[ZOption], grow : Style) {
        ui.overlay.pane.vis()

        val ok = $(ZBasic(Empty, "Ok", () => {
            ui.overlay.pane.invis()
        }))

        // a picture missing from the loaded assets throws; the Ok must still come, or the player is stuck behind the overlay
        try {
            ui.overlay.asker.zask(l ++ $(ZOption(Div(Empty, grow), Empty)) ++ ok)
        }
        catch {
            case e : Throwable =>
                println("overlay failed: " + e)
                ui.overlay.asker.zask(ok)
        }
    }

    def showOverlayRaw(title : Elem, l : $[Elem]) {
        ui.overlay.pane.vis()

        ui.overlay.asker.zask(
            $(ZBasic(title, l./(e => Div(e)).merge.div(xlo.flexvcenter))) ++
            $(ZBasic(Empty, "Ok", () => {
                ui.overlay.pane.invis()
            }))
        )
    }

}
