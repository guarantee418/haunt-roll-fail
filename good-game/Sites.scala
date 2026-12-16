package hrf.gg

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths, StandardOpenOption}

// Separate sites (2026-12-15, owner: a site of its own for Company of Heroes, and for Northgard): an address that shows one game,
// served by this same server from the same games, players and rankings. Each is a line "<address> <meta>" of the file "sites" in the
// server's working directory (kept out of the repository, which is public), e.g. "coh.example.com tactics", read again when it
// changes. A site's pages load that game's own build of the client (sites/<meta>/ in haunt-roll-fail, built with HRF_SITE=<meta>),
// and under /hrf it serves only that build, the fonts, the page's own few pictures, its game's webp2 folder and its game's
// emojis of webp2/lfg/emoji: nothing of any other game. Its other pages and Discord's endpoints aren't answered there.
// No Discord on the separate sites (owner, 2026-12-15): a game made on one (its lobby written through it) is kept in
// "site-games.tsv", and gets no post, turn pings, heckler or final scores in Discord (TurnPings, Heckler).
object Sites {
    case class Site(host : String, meta : String) {
        // the game's metas: its own and its modes (Northgard's Adset, nort-adset)
        def shows(m : String) = m == meta || m.startsWith(meta + "-")
        // its client, under haunt-roll-fail (common.sbt)
        def build = "target/site-" + meta + "/scala-2.13/hrf-" + meta + "-opt"
        // its pictures of webp2/lfg/emoji (My Online Games' map icons, Meta.overviewIcons)
        def emoji = meta match {
            case "tactics" => "coh_"
            case "nort" => "ng_"
            case m => m + "_"
        }
        def title = meta match {
            case "tactics" => "Company of Heroes"
            case "nort" => "Northgard: Uncharted Lands"
            case m => m
        }
    }

    val file = Paths.get("sites")

    var seen : (Long, List[Site]) = (-1L, Nil)

    def all : List[Site] = synchronized {
        val t = if (Files.exists(file)) Files.getLastModifiedTime(file).toMillis else 0L
        if (t != seen._1)
            seen = (t, if (t == 0L) Nil else new String(Files.readAllBytes(file), UTF_8).split('\n').toList.map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#")).map(_.split("\\s+").toList).collect {
                case h :: m :: _ => Site(h.toLowerCase, m)
            })
        seen._2
    }

    def of(host : String) : Option[Site] = all.find(_.host == host.toLowerCase)

    // the games made on a separate site
    val games = Paths.get("site-games.tsv")

    var marked : Option[Set[String]] = None

    def local(game : String) : Boolean = synchronized {
        if (marked.isEmpty)
            marked = Some(if (Files.exists(games)) new String(Files.readAllBytes(games), UTF_8).split('\n').toList.map(_.split('\t').head.trim).filter(_.nonEmpty).toSet else Set())
        marked.get.contains(game)
    }

    // the address a game was made on, when it was made on a separate site (its links in Discord point there)
    def hostOf(game : String) : Option[String] = synchronized {
        if (!local(game)) None
        else new String(Files.readAllBytes(games), UTF_8).split('\n').toList.map(_.split('\t').toList).collect { case g :: h :: _ if g.trim == game => h.trim }.lastOption
    }

    // the address of a game's pages, its separate site's or the main site's (seat and spectator links in Discord)
    def siteOf(game : String) : String = hostOf(game).map("https://" + _).getOrElse(Tournament.site)

    // the separate site that shows a game's meta, if any
    def forMeta(meta : String) : Option[Site] = all.find(_.shows(meta))

    def mark(game : String, site : Site) : Unit = synchronized {
        if (!local(game)) {
            Files.write(games, (game + "\t" + site.host + "\t" + System.currentTimeMillis + "\n").getBytes(UTF_8), StandardOpenOption.CREATE, StandardOpenOption.APPEND)
            marked = marked.map(_ + game)
        }
    }

    // a file under /hrf a site serves: its build, the fonts, the page's own pictures, its game's pictures and emojis
    def serves(site : Site, path : String) : Boolean = {
        val p = path.stripPrefix("/")
        !p.contains("..") && (
            p == site.build + ".js" ||
            p.startsWith("fonts/") ||
            (!p.contains("/") && (p.endsWith(".png") || p.endsWith(".webp"))) ||
            p.startsWith("webp2/" + site.meta + "/") ||
            (p.startsWith("webp2/lfg/emoji/" + site.emoji) && !p.drop(16).contains("/"))
        )
    }
}
