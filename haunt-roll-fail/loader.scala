package hrf.loader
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

import scalajs.js
import scalajs.js.typedarray._
import scalajs.js.timers.setTimeout
import scalajs.js.|

import org.scalajs.dom
import org.scalajs.dom.html

package njs {
    @js.native
    @js.annotation.JSGlobal
    class Image extends dom.html.Image {
        var crossOrigin : String = js.native
        var onerror : js.Function1[dom.ErrorEvent, _] = js.native
    }
}

sealed trait LoadResult[+T]
case object Loading extends LoadResult[Nothing]
case object Error extends LoadResult[Nothing]
case class Done[T](result : T) extends LoadResult[T]

abstract class Loader[T] {
    private var results = Map[String, LoadResult[T]]()

    private var waitlist = $[(() => Unit, $[String])]()

    def load(url : String)(then : T => Unit) {
        wait(List(url)) {
            if (!error(url))
                then(get(url))
        }
    }

    def wait(urls : $[String])(then : => Unit) {
        urls.foreach(queue)

        val left = urls.filter(u => results(u) == Loading)

        lazy val t = then
        val tt = () => t

        if (left.isEmpty)
            tt()
        else
            waitlist +:= tt -> left
    }

    def check() {
        var (left, done) = waitlist.partition(_._2.exists(u => results(u) == Loading))
        waitlist = left
        done.foreach(_._1())
    }

    def fail(url : String) {
        warn("load error " + url)
        results += url -> Error
        check()
    }

    var onLoad : (String, T) => Unit = null

    def put(url : String, result : T) {
        // +++("loaded", url)

        results += url -> Done(result)

        if (onLoad != null)
            onLoad(url, result)

        check()
    }

    def start(url : String) {
        results += url -> Loading
    }

    def registered(url : String) = results.contains(url)

    def ready(url : String) = results.get(url) match {
        case None => false
        case Some(Loading) => false
        case _ => true
    }

    def error(url : String) = results.get(url) == Some(Error)

    def get(url : String) = results.get(url) match {
        case Some(Done(v)) => v
        case _ => throw new Exception("url not loaded " + url)
    }

    def has(url : String) = results.get(url) match {
        case Some(Done(_)) => true
        case _ => false
    }

    def queue(url : String) {
        if (!registered(url)) {
            start(url)
            process(url)
        }
    }

    def queue(urls : List[String]) {
        urls.foreach(queue)
    }

    def process(url : String)
}

trait ImageWrapper {
    def load(onLoad : html.Image => Unit, onFail : String => Unit)
    def get : html.Image
    // an image elsewhere showing this one (a deferred asset's), given the new picture when a failed load is retried and succeeds
    def follow(other : html.Image) {}
}

class RawImageWrapper(img : html.Image) extends ImageWrapper {
    if (img == null)
        throw new Error("null raw image wrapper")

    def load(onLoad : html.Image => Unit, onFail : String => Unit) {
        onLoad(img)
    }

    def get : html.Image = img
}

class BlobImageWrapper(url : String, private var blob : dom.Blob) extends ImageWrapper {
    private var img : html.Image = null
    private var loaded = false
    private var followers = $[html.Image]()

    def load(onLoad : html.Image => Unit, onFail : String => Unit) {
        if (loaded)
            return onLoad(img)

        if (img == null) {
            img = new njs.Image()
            img.setAttribute("data-url", url)
        }

        img.addEventListener("onerror", (e : dom.ErrorEvent) => {
            +++("blob to image failed " + url)

            onFail(url)
        })

        img.addEventListener("onload", (e : dom.Event) => {
            loaded = true

            onLoad(img)
        })

        if (blob != null) {
            img.src = dom.URL.createObjectURL(blob)
            blob = null
        }
    }

    def get : html.Image = {
        if (img == null)
            load(_ => {}, _ => {})

        img
    }

    override def follow(other : html.Image) { followers :+= other }

    // the picture a retry brought, in place of the empty one a failed load gave (BlobRetry): the same image element takes
    // it, so canvases drawing it and the next render of the panes show it; returns the old address, which panes may still show
    def replace(fresh : dom.Blob) : Option[String] = {
        if (img == null) {
            blob = fresh
            None
        }
        else {
            val old = img.src
            loaded = false
            img.src = dom.URL.createObjectURL(fresh)
            followers.foreach(_.src = img.src)
            Some(old)
        }
    }
}

// A picture that failed to load (2026-12-16: the server restarts for a few minutes at each deploy, and a game opened then showed
// broken cards and black map tiles until reloaded): the game goes on with an empty image, and the load is tried again in the
// background, longer and longer apart, for about seven minutes; once it comes, the image takes it and the game is redrawn
object BlobRetry {
    val delays = $(2000, 4000, 8000, 15000, 30000, 60000, 60000, 60000, 60000, 60000, 60000)

    private var redrawSoon = false

    def redraw(old : $[String], fresh : String) {
        // the panes' <img> elements copied the old address
        old.foreach { o =>
            val l = dom.document.querySelectorAll("img")
            (0 until l.length).foreach { i =>
                val e = l(i).asInstanceOf[html.Image]
                if (e.src == o)
                    e.src = fresh
            }
        }

        // the maps and other canvases are drawn again on a resize
        if (!redrawSoon) {
            redrawSoon = true
            setTimeout(1500) {
                redrawSoon = false
                dom.window.dispatchEvent(new dom.Event("resize"))
            }
        }
    }

    // the picture, or None for a failed request or an error answer (a 404, or a page from a proxy while the server is down)
    def fetch(url : String)(then : Option[dom.Blob] => Unit) {
        try {
            dom.fetch(url).`then`[Null]({ response : dom.Response =>
                if (response.ok)
                    response.blob().`then`[Null]({ blob : dom.Blob =>
                        then(Some(blob))
                        null
                    }, CacheGuard.reject(then(None)))
                else
                    then(None)
                null
            }, CacheGuard.reject(then(None)))
        }
        catch {
            case e : Throwable => then(None)
        }
    }

    def again(url : String, wrapper : BlobImageWrapper, left : $[Int]) {
        left match {
            case delay :: rest =>
                setTimeout(delay) {
                    fetch(url) {
                        case Some(blob) =>
                            warn("loaded on retry " + url)
                            val old = wrapper.replace(blob)
                            redraw(old.toList, wrapper.get.src)
                        case None =>
                            again(url, wrapper, rest)
                    }
                }
            case Nil =>
                warn("gave up loading " + url)
        }
    }
}

class EmbeddedImageSourceLoader(url2id : String => String) extends Loader[String] {
    def process(url : String) {
        put(url, dom.document.getElementById(url2id(url)).asInstanceOf[html.Image].src)
    }
}

class WrappedEmbeddedImageLoader(url2id : String => String) extends Loader[ImageWrapper] {
    def process(url : String) {
        val img = dom.document.getElementById(url2id(url)).asInstanceOf[html.Image]

        if (img == null)
            throw new Error("embedded asset not found found for " + url + " id " + url2id(url))

        put(url, new RawImageWrapper(img))
    }
}

// Cache Storage that never answers, or refuses (Discord's in-app browser on an iPad, 2026-11-26: the page stayed on its
// first log lines, as every image, even the menus', waited for a cache.open or match that never settled): a load the
// cache hasn't answered in `waitAnswer` ms, or that it rejects, gives up the cache for the rest of the page's life, and every
// load waiting on it then, and after, goes straight to the network
object CacheGuard {
    var broken = false

    // the cache's own answers (open, match) are quick; adding a file downloads it, so it gets longer
    val waitAnswer = 6000
    val waitAdd = 20000

    private var waiting = $[() => Unit]()

    def give(why : String) {
        if (!broken) {
            broken = true
            warn("cache storage unusable (" + why + "), loading directly")
        }

        val l = waiting
        waiting = $
        l.foreach(_())
    }

    def await(f : () => Unit) { waiting +:= f }
    def done(f : () => Unit) { waiting = waiting.filterNot(_ eq f) }

    def open(id : String) : Option[js.Promise[dom.Cache]] =
        scala.util.Try(dom.window.caches.toOption.map(_.open(id))).toOption.flatten

    def full(e : Any) : Boolean = scala.util.Try(e.asInstanceOf[js.Dynamic].name.asInstanceOf[String] == "QuotaExceededError").getOrElse(false)

    def reject(f : => Unit) : js.UndefOr[js.Function1[Any, Null | js.Thenable[Null]]] = js.defined({ e : Any => f ; null } : js.Function1[Any, Null | js.Thenable[Null]])
}

// Loads through Cache Storage (only there in secure contexts: https or localhost), else straight from the network
abstract class CacheFirstLoader[T](id : String) extends Loader[T] {
    lazy val open = CacheGuard.open(id)

    // load without the cache
    def direct(url : String) : Unit

    // load from what the cache holds
    def cached(url : String, response : dom.Response) : Unit

    def process(url : String) {
        if (open.isEmpty || CacheGuard.broken)
            return direct(url)

        var settled = false

        // the first answer wins: the cache's, or the fallback to the network
        def once(f : => Unit) {
            if (!settled) {
                settled = true
                CacheGuard.done(fallback)
                f
            }
        }

        lazy val fallback : () => Unit = () => once(direct(url))

        def giveUp(why : String) {
            if (!settled)
                CacheGuard.give(why)

            fallback()
        }

        CacheGuard.await(fallback)

        setTimeout(CacheGuard.waitAnswer) { giveUp("no answer") }

        def attempt(tries : Int) {
            if (settled)
                return

            try {
                open.get.`then`[Null]({ cache : dom.Cache =>
                    cache.`match`(url).`then`[Null]({ response : js.UndefOr[dom.Response] =>
                        if (js.isUndefined(response) || response == null) {
                            if (tries == 0) {
                                setTimeout(CacheGuard.waitAdd) { giveUp("add took too long") }

                                // cache.add rejects when the file is missing (404) or the request fails;
                                // without this the url stays Loading forever and "Loading assets" never finishes
                                // "no-cache": the browser's own HTTP cache must check the file with the server first; the
                                // images are served with no Cache-Control, and Safari kept giving an old copy of a changed image
                                // to the new cache after imageDataVersion was bumped (2026-12-15, the Company of Heroes tokens)
                                val request = js.Dynamic.newInstance(js.Dynamic.global.Request)(url, js.Dynamic.literal(cache = "no-cache")).asInstanceOf[dom.Request]
                                // a full cache (QuotaExceededError) refuses every file after downloading it, so each picture would come
                                // twice; it is given up for the page's life instead (a missing file only goes straight to the network)
                                cache.add(request).`then`[Null]({ x : Unit =>
                                    attempt(1)
                                    null
                                }, js.defined({ e : Any =>
                                    if (CacheGuard.full(e))
                                        giveUp("storage full")
                                    else
                                        fallback()
                                    null
                                } : js.Function1[Any, Null | js.Thenable[Null]]))
                            }
                            else
                            if (tries < 6)
                                setTimeout(tries * 400) {
                                    attempt(tries + 1)
                                }
                            else
                                // added, yet never found: the cache keeps nothing
                                giveUp("added files not kept")
                        }
                        else
                            once(cached(url, response.asInstanceOf[dom.Response]))

                        null
                    }, CacheGuard.reject(giveUp("match failed")))

                    null
                }, CacheGuard.reject(giveUp("open failed")))
            }
            catch {
                case e : Throwable => giveUp("error " + e)
            }
        }

        attempt(0)
    }
}

class CachedBlobImageLoader(id : String) extends CacheFirstLoader[ImageWrapper](id) {
    // a network error or an error answer gives an empty image instead of never finishing, and is tried again (BlobRetry)
    def direct(url : String) {
        BlobRetry.fetch(url) {
            case Some(blob) =>
                put(url, new BlobImageWrapper(url, blob))
            case None =>
                val wrapper = new BlobImageWrapper(url, new dom.Blob(js.Array()))
                put(url, wrapper)
                BlobRetry.again(url, wrapper, BlobRetry.delays)
        }
    }

    def cached(url : String, response : dom.Response) {
        response.blob().`then`[Null]({ blob : dom.Blob =>
            put(url, new BlobImageWrapper(url, blob))
            null
        }, CacheGuard.reject(direct(url)))
    }
}

class CachedImageLoader(id : String) extends CacheFirstLoader[html.Image](id) {
    def direct(url : String) {
        ImageLoader.wait($(url)) {
            if (ImageLoader.error(url))
                fail(url)
            else
                put(url, ImageLoader.get(url))
        }
    }

    def cached(url : String, response : dom.Response) {
        response.blob().`then`[Null]({ blob : dom.Blob =>
            var img = new njs.Image()
            img.onerror = (e : dom.ErrorEvent) => fail(url)
            img.onload = (e : dom.Event) => put(url, img.asInstanceOf[html.Image])
            img.src = dom.URL.createObjectURL(blob)
            null
        }, CacheGuard.reject(direct(url)))
    }
}

class CachedStringLoader(id : String) extends CacheFirstLoader[String](id) {
    def direct(url : String) {
        dom.fetch(url).`then`[Null]({ response : dom.Response =>
            response.text().`then`[Null]({ s : String =>
                put(url, s)
                null
            }, CacheGuard.reject(fail(url)))
            null
        }, CacheGuard.reject(fail(url)))
    }

    def cached(url : String, response : dom.Response) {
        response.text().`then`[Null]({ s : String =>
            put(url, s)
            null
        }, CacheGuard.reject(direct(url)))
    }
}

object ImageLoader extends Loader[html.Image] {
    def process(url : String) {
        if (js.typeOf(dom.URL) == "undefined" || js.typeOf(dom.window.asInstanceOf[js.Dynamic].FormData) != "undefined") {
            // Doesn't work in IE 10
            var img = new njs.Image()
            img.crossOrigin = "Anonymous"
            img.onerror = (e : dom.ErrorEvent) => fail(url)
            img.onload = (e : dom.Event) => put(url, img.asInstanceOf[html.Image])
            img.src = url
        }
        else {
            // Workaround for IE 10
            var xhr = new dom.XMLHttpRequest()
            xhr.onerror = (e : dom.ProgressEvent) => fail(url)
            xhr.onload = (e : dom.Event) => {
                var url = dom.URL.createObjectURL(xhr.response.asInstanceOf[dom.Blob])
                var img = new njs.Image()
                img.onload = (e : dom.Event) => {
                    dom.URL.revokeObjectURL(url)
                    put(url, img.asInstanceOf[html.Image])
                }
                img.onerror = (e : dom.ErrorEvent) => fail(url)
                img.src = url
            }
            xhr.open("GET", url, true)
            xhr.responseType = "blob"
            xhr.send(null)
        }
    }
}

class EmbeddedImageLoader(url2id : String => String) extends Loader[html.Image] {
    def process(url : String) {
        put(url, dom.document.getElementById(url2id(url)).asInstanceOf[html.Image])
    }
}

object StringLoader extends Loader[String] {
    def process(url : String) {
        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => fail(url)
        xhr.onload = (e : dom.Event) => put(url, xhr.response.asInstanceOf[String])
        xhr.open("GET", url, true)
        xhr.responseType = "text"
        xhr.send(null)
    }
}

object XmlLoader extends Loader[dom.Node] {
    def process(url : String) {
        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => fail(url)
        xhr.onload = (e : dom.Event) => put(url, (new dom.DOMParser).parseFromString(xhr.response.asInstanceOf[String], dom.MIMEType.`text/xml`))
        xhr.open("GET", url, true)
        xhr.responseType = "text"
        xhr.send(null)
    }
}

object JsonLoader extends Loader[js.Dynamic] {
    def process(url : String) {
        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => fail(url)
        xhr.onload = (e : dom.Event) => put(url, js.JSON.parse(xhr.response.asInstanceOf[String]).asInstanceOf[js.Dynamic])
        xhr.open("GET", url, true)
        xhr.responseType = "text"
        xhr.send(null)
    }
}

object BinaryLoader extends Loader[ArrayBuffer] {
    def process(url : String) {
        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => fail(url)
        xhr.onload = (e : dom.Event) => put(url, xhr.response.asInstanceOf[ArrayBuffer])
        xhr.open("GET", url, true)
        xhr.responseType = "arraybuffer"
        xhr.send(null)
    }
}

object DataUrlLoader extends Loader[String] {
    // The offline download fetches every image of a game at once (about 1,300 for Root),
    // so a single dropped request is likely; retry it a few times before giving up
    val retries = 5

    def process(url : String) {
        process(url, 0)
    }

    def process(url : String, tries : Int) {
        def retry() {
            if (tries < retries)
                setTimeout(500 * (tries + 1)) {
                    process(url, tries + 1)
                }
            else
                fail(url)
        }

        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => retry()
        xhr.onload = (e : dom.Event) => {
            if (xhr.status >= 500)
                retry()
            else {
                val r = new dom.FileReader()
                r.onload = (e : dom.Event) => put(url, r.result.asInstanceOf[String])
                r.readAsDataURL(xhr.response.asInstanceOf[dom.Blob])
            }
        }
        xhr.open("GET", url, true)
        xhr.setRequestHeader("Access-Control-Allow-Origin", "*")
        xhr.responseType = "blob"
        xhr.send(null)
    }
}

object Float32ArrayLoader extends Loader[Float32Array] {
    def process(url : String) {
        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => fail(url)
        xhr.onload = (e : dom.Event) => put(url, new Float32Array(xhr.response.asInstanceOf[ArrayBuffer]))
        xhr.open("GET", url, true)
        xhr.responseType = "arraybuffer"
        xhr.send(null)
    }
}

object Uint16ArrayLoader extends Loader[Uint16Array] {
    def process(url : String) {
        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => fail(url)
        xhr.onload = (e : dom.Event) => put(url, new Uint16Array(xhr.response.asInstanceOf[ArrayBuffer]))
        xhr.open("GET", url, true)
        xhr.responseType = "arraybuffer"
        xhr.send(null)
    }
}
