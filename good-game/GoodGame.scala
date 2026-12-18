package hrf.gg

import slick.jdbc.HsqldbProfile.api._
import slick.jdbc.HsqldbProfile.api.DBIO.seq

import akka.actor.ActorSystem
import akka.http.scaladsl.Http
import akka.http.scaladsl.model._
import akka.http.scaladsl.model.headers._
import akka.http.scaladsl.server.Directives._
import akka.http.scaladsl.settings.ServerSettings
import akka.stream.ActorMaterializer

import ch.megard.akka.http.cors.scaladsl.CorsDirectives._

object GoodGame {
    case class User(name : String, secret : String, id : String)

    class Users(tag : Tag) extends Table[User](tag, "Users") {
        def name = column[String]("name")
        def secret = column[String]("secret")
        def id = column[String]("id", O.PrimaryKey)
        def * = (name, secret, id).mapTo[User]
    }

    val users = TableQuery[Users]


    case class Journal(name : String, public : Boolean, status : String, message : String, id : String)

    class Journals(tag : Tag) extends Table[Journal](tag, "Journals") {
        def name = column[String]("name")
        def public = column[Boolean]("public")
        def status = column[String]("status")
        def message = column[String]("message")
        def id = column[String]("id", O.PrimaryKey)
        def * = (name, public, status, message, id).mapTo[Journal]
    }

    val journals = TableQuery[Journals]


    case class Entry(journalId : String, index : Int, userId : String, text : String)

    class Entries(tag : Tag) extends Table[Entry](tag, "Entries") {
        def journalId = column[String]("journalId")
        def index = column[Int]("index")
        def userId = column[String]("userId")
        def text = column[String]("text")
        def * = (journalId, index, userId, text).mapTo[Entry]
        def pk = primaryKey("Entries" + "Key", (journalId, index))
        def journal = foreignKey("Entries" + "Journals", journalId, journals)(_.id)
        def user = foreignKey("Entries" + "Users", userId, users)(_.id)
    }

    val entries = TableQuery[Entries]


    case class AccessRight(journalId : String, userId : String, right : String)

    class AccessRights(tag : Tag) extends Table[AccessRight](tag, "AccessRights") {
        def journalId = column[String]("journalId")
        def userId = column[String]("userId")
        def right = column[String]("right")
        def * = (journalId, userId, right).mapTo[AccessRight]
        def pk = primaryKey("AccessRights" + "Key", (journalId, userId, right))
        def journal = foreignKey("AccessRights" + "Journals", journalId, journals)(_.id)
        def user = foreignKey("AccessRights" + "Users", userId, users)(_.id)
    }

    val accessRights = TableQuery[AccessRights]


    case class Play(journalId : String, userId : String, secret : String)

    class Plays(tag : Tag) extends Table[Play](tag, "Plays") {
        def journalId = column[String]("journalId")
        def userId = column[String]("userId")
        def secret = column[String]("secret")
        def * = (journalId, userId, secret).mapTo[Play]
        def journal = foreignKey("Play" + "Journals", journalId, journals)(_.id)
        def user = foreignKey("Play" + "Users", userId, users)(_.id)
    }

    val plays = TableQuery[Plays]


    def main(args : Array[String]) {
        // gg restore <database> <directory>: a new database from a copy made by Backup
        if (args.size == 3 && args(0) == "restore") {
            if (new java.io.File(args(1) + ".script").exists() || new java.io.File(args(1) + ".properties").exists()) {
                println("Database " + args(1) + " already exists.")
                return
            }

            val db = Database.forURL("jdbc:hsqldb:file:" + args(1) + ";hsqldb.cache_rows=10000;hsqldb.nio_data_file=false;shutdown=true", driver="org.hsqldb.jdbcDriver")
            Backup.restore(db, java.nio.file.Paths.get(args(2)))
            db.close()
            return
        }

        if (args.size != 6) {
            println("gg <create|run> <directory> <database> <url> <cdn> <port>")
            return
        }

        val mode = args(0)
        val database = args(1)
        val directory = args(2)
        val url = args(3)
        val cdn = args(4)
        val port = args(5).toInt

        def readFile(path : String) = {
            import java.nio.charset.StandardCharsets._
            import java.nio.file.{Files, Paths}

            new String(Files.readAllBytes(Paths.get(path)), UTF_8)
        }

        implicit class Ascii(val s : String) {
            def ascii = s.filter(c => c >= 32 && c < 128)
            def asciiplus = s.filter(c => (c >= 32 && c < 128) || (c > 158 && c < 256 && c.isLetter))
            def safe = ascii.filter(_ != '<').filter(_ != '>').filter(_ != '"').filter(_ != '\\')
            def safeplus = asciiplus.filter(_ != '<').filter(_ != '>').filter(_ != '"').filter(_ != '\\')
        }

        def newSecret(n : Int) = {
            val random = new scala.util.Random()

            0.until(n).map(_ => "abcdefghijklmnopqrstuvwxyz".charAt(random.nextInt(26))).mkString("")
        }

        val db = Database.forURL("jdbc:hsqldb:file:" + database + ";hsqldb.cache_rows=10000;hsqldb.nio_data_file=false", driver="org.hsqldb.jdbcDriver")

        object execute {
            import scala.concurrent.Await
            import scala.concurrent.duration.Duration

            def apply[E <: Effect](actions : DBIOAction[_, NoStream, E]*) = Await.result(db.run(DBIO.seq(actions : _*).withPinnedSession), Duration.Inf)
            def apply[R](action : DBIOAction[R, NoStream, Effect.Read]) : R = Await.result(db.run(action.withPinnedSession), Duration.Inf)
        }

        // the name typed in its lobby for each of these users (the rankings' names for seats under no claimed name)
        def typedNames(uu : Set[String]) : Map[String, String] = execute(
            entries.filter(_.userId inSet uu).filter(_.text like "name %").map(e => (e.userId, e.text)).result
        ).flatMap { case (u, t) => t.split(' ').toList match {
            case "name" :: id :: n if id == u => Some(u -> n.mkString(" "))
            case _ => None
        } }.toMap

        if (mode == "create") {
            execute(users.schema.create, journals.schema.create, entries.schema.create, accessRights.schema.create, plays.schema.create)
            println("Created database.")
            return
        }

        if (mode != "run") {
            println("Unknown mode.")
            return
        }

        implicit val system = ActorSystem()
        implicit val executionContext = system.dispatcher

        // a reported result's lines after the meta and the title (report-result, resign): the sides ("W:user,user;L:user", each user maybe
        // followed by "/faction/seat/players/score", Elo.token in hrf.scala), the users listed, and the whole result as Ranking keeps it:
        // "X fan": played with fan-made content, left out of the ratings (MetaGame.rankingFan)
        // "U <faction> ..." and "B <faction> ...": the draft's factions no seat took and those banned (MetaGame.rankingDraft;
        // 2026-11-22), for the draft stats, and "K <landmark> ..." and "H <hireling> ...", the game's landmarks and hirelings, and "M <map>"
        // (MetaGame.rankingSetup; 2026-11-23)
        def resultOf(l : List[String]) : (List[String], List[String], String) = {
            val sides = l.drop(2).filter(s => s.startsWith("W ") || s.startsWith("L ")).map(s => s.take(1) + ":" + s.drop(2).split(' ').filter(_.nonEmpty).map(Ranking.cleanToken).mkString(","))
            val listed = sides.flatMap(_.drop(2).split(',').toList).map(_.takeWhile(_ != '/')).filter(_.nonEmpty)
            val draft = l.drop(2).filter(s => Ranking.listKinds.exists(k => s.startsWith(k + " "))).map(s => s.take(1) + ":" + s.drop(2).split(' ').filter(_.nonEmpty).map(Ranking.cleanToken).map(_.replace("/", "")).filter(_.nonEmpty).take(24).mkString(",")).filter(_.length > 2).distinctBy(_.take(1))
            val all = (sides ++ (if (l.drop(2).contains("X fan")) List("X:fan") else Nil) ++ draft).mkString(";")
            (sides, listed, all)
        }

        def hasRight[R, E <: Effect with Effect.Read](userId : String, userSecret : String, journalId : String, right : String)(then : => DBIOAction[R, NoStream, E]) : DBIOAction[R, NoStream, E] = {
            users.filter(_.id === userId).filter(_.secret === userSecret).result.head.flatMap { _ =>
                accessRights.filter(_.journalId === journalId).filter(_.userId === userId).filter(_.right === right).result.head.flatMap { _ =>
                    then
                }
            }
        }

        def index = readFile(directory + "/index.html")

        // Game links (player and spectator) have no page title or og:title, so
        // chat apps like Discord show no "Chronicles" preview card under each
        // shared link. The client sets the real title once it loads.
        def gameIndex = index
            .replace(">Kings and Chronicles</title>", "></title>")
            .replace("<meta property=\"og:title\" content=\"Kings and Chronicles\" />", "")

        // the client build's fingerprint (2026-11-22): open game pages ask for it and reload when it changes, so a page loaded before a
        // deploy doesn't keep running old code (it sent turn reports without the attacker after the turn pings were changed);
        // a hash of hrf-opt.js, worked out again only when the file's time or size changes
        // (each build's: a separate site's is its own, Sites.scala)
        val clientSeen = scala.collection.mutable.Map[String, (Long, Long, String)]()
        def clientVersion : String = clientVersionOf("target/scala-2.13/hrf-opt")
        def clientVersionOf(build : String) : String = synchronized {
            val f = new java.io.File(directory + "/" + build + ".js")
            if (!f.exists) "" else {
                val (t, n) = (f.lastModified, f.length)
                val seen = clientSeen.getOrElse(build, (0L, 0L, ""))
                if (seen._1 != t || seen._2 != n) {
                    val d = java.security.MessageDigest.getInstance("SHA-256").digest(java.nio.file.Files.readAllBytes(f.toPath))
                    clientSeen(build) = (t, n, d.take(8).map("%02x".format(_)).mkString)
                }
                clientSeen(build)._3
            }
        }

        // the pages are about 90 KB of HTML, about 20 KB gzipped (2026-12-04)
        def html(s : String) = encodeResponse { complete(HttpEntity(ContentTypes.`text/html(UTF-8)`, s)) }
        def plain(s : String) = complete(HttpEntity(ContentTypes.`text/plain(UTF-8)`, s))

        // everyone's game counts (the game-counts path below), made again at most once a minute
        var countsAt = 0L
        var countsText = ""
        def gameCounts() : String = synchronized {
            if (System.currentTimeMillis - countsAt > 60000) {
                val seatNames = Ranking.seatNames()
                val dd = Ranking.displays()
                val running = Tournament.cups().filter(c => c.started && !c.done).flatMap(_.tables.filter(_.winner.isEmpty))
                val tourSecrets = running.flatMap(_.secrets).toSet
                val tour = running.flatMap(_.names).groupBy(identity).map(x => x._1 -> x._2.size)
                val ps = execute(plays.filter(_.userId inSet seatNames.keySet).result).filterNot(p => tourSecrets.contains(p.secret))
                val info = execute(entries.filter(_.journalId inSet ps.map(_.journalId).distinct)
                    .filter(e => (e.text like "meta %") || (e.text like "server %")).map(e => (e.journalId, e.text)).result)
                    .groupBy(_._1).view.mapValues(_.map(_._2.split(" ", 2).toList).collect { case k :: v :: Nil => k -> v.trim }.toMap).toMap
                val games = ps.flatMap(p => info.get(p.journalId).filter(_.contains("server")).flatMap(_.get("meta")).map(m => seatNames(p.userId) -> m))
                val byName = games.groupBy(_._1).map(x => x._1 -> x._2.map(_._2).groupBy(identity).map(y => y._1 -> y._2.size))
                val names = (byName.keySet ++ tour.keySet).toList
                countsText = names.map { k =>
                    val mm = byName.getOrElse(k, Map())
                    (mm.values.sum + tour.getOrElse(k, 0), Backup.row(dd.getOrElse(k, k).replace("\t", " ").replace("\n", " "), tour.getOrElse(k, 0).toString, mm.toList.sortBy(-_._2).map(x => x._1 + ":" + x._2).mkString(",")))
                }.sortBy(-_._1).map(_._2).mkString("\n")
                countsAt = System.currentTimeMillis
            }
            countsText
        }

        def redir(s : String) = redirect(s, StatusCodes.SeeOther)

        // Bug reports from the in-game "Report a Bug" button become GitHub issues.
        // The token (fine-grained, Issues: read and write on the repository) is read
        // from HRF_GITHUB_TOKEN or the file github-token in the working directory.
        // Without one, reports are only saved in bug-reports/.
        object bugs {
            import java.nio.charset.StandardCharsets.UTF_8
            import java.nio.file.{Files, Paths}

            def setting(env : String, file : String) : Option[String] =
                sys.env.get(env).map(_.trim).filter(_.nonEmpty).orElse {
                    val f = Paths.get(file)
                    if (Files.exists(f)) Some(new String(Files.readAllBytes(f), UTF_8).trim).filter(_.nonEmpty) else None
                }

            def token = setting("HRF_GITHUB_TOKEN", "github-token")
            def repo = setting("HRF_GITHUB_REPO", "github-repo").getOrElse("guarantee418/haunt-roll-fail")

            val recent = scala.collection.mutable.Map[String, List[Long]]()

            // at most 10 reports per address per hour
            def allow(address : String) : Boolean = synchronized {
                val now = System.currentTimeMillis()
                val times = recent.getOrElse(address, Nil).filter(_ > now - 3600 * 1000)
                recent(address) = now :: times
                times.size < 10
            }

            def json(s : String) = "\"" + s.flatMap {
                case '"' => "\\\""
                case '\\' => "\\\\"
                case '\n' => "\\n"
                case '\r' => ""
                case '\t' => "\\t"
                case c if c < ' ' => ""
                case c => c.toString
            } + "\""

            def save(title : String, body : String) {
                val dir = Paths.get("bug-reports")
                Files.createDirectories(dir)
                val name = java.time.LocalDateTime.now().toString.replace(":", "-").take(19) + "-" + newSecret(4) + ".md"
                Files.write(dir.resolve(name), ("# " + title + "\n\n" + body).getBytes(UTF_8))
            }

            val client = java.net.http.HttpClient.newHttpClient()

            def send(token : String, title : String, body : String, labels : Boolean, label : String = "bug report") = {
                val request = java.net.http.HttpRequest.newBuilder(java.net.URI.create("https://api.github.com/repos/" + repo + "/issues"))
                    .header("Accept", "application/vnd.github+json")
                    .header("Authorization", "Bearer " + token)
                    .header("X-GitHub-Api-Version", "2022-11-28")
                    .header("Content-Type", "application/json")
                    .POST(java.net.http.HttpRequest.BodyPublishers.ofString("{\"title\":" + json(title) + ",\"body\":" + json(body) + (if (labels) ",\"labels\":[" + json(label) + "]" else "") + "}", UTF_8))
                    .build()

                import scala.jdk.FutureConverters._

                client.sendAsync(request, java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8)).asScala
            }

            // the issue URL, or "" if no token is set up
            def post(title : String, body : String, label : String = "bug report") : scala.concurrent.Future[String] = token match {
                case None => scala.concurrent.Future.successful("")
                case Some(token) =>
                    send(token, title, body, true, label).flatMap { response =>
                        // a token that can't create the label: post without it
                        if (response.statusCode() == 422) send(token, title, body, false) else scala.concurrent.Future.successful(response)
                    }.map { response =>
                        if (response.statusCode() != 201)
                            throw new Exception("GitHub answered " + response.statusCode() + ": " + response.body().take(500))

                        "\"html_url\"\\s*:\\s*\"([^\"]+/issues/[0-9]+)\"".r.findFirstMatchIn(response.body()).map(_.group(1)).getOrElse("")
                    }
            }
        }

        // A separate site's own pages and files (Sites.scala): what it doesn't answer itself goes on to the main routes (the API), except
        // the main site's other pages and Discord's endpoints, which it refuses
        def siteRoute(site : Sites.Site) : akka.http.scaladsl.server.Route = extractUri { uri =>
            val origin = Uri(url).scheme + "://" + uri.authority.toString
            def page(source : String, meta : String) = source
                .replace("<base href=\"\" />", "<base href=\"" + origin + "/hrf/\"/>")
                .replace("data-server=\"" + "\"", "data-server=\"" + origin + "\"")
                .replace("data-meta=\"" + "\"", "data-meta=\"" + meta + "\"")
                .replace("\"./target/scala-2.13/hrf-opt\"", "\"./" + site.build + "\"")
                .replace(">Kings and Chronicles</title>", ">" + site.title + "</title>")
                .replace("content=\"Kings and Chronicles\"", "content=\"" + site.title + "\"")
            val home = "/play/" + site.meta

            (pathPrefix("hrf") & extractUnmatchedPath) { p =>
                optionalHeaderValueByName("Referer") { referer =>
                    if (referer.exists(_.startsWith(origin + "/")) && Sites.serves(site, p.toString))
                        encodeResponse {
                            if (p.toString.startsWith("/target/"))
                                respondWithHeader(`Cache-Control`(CacheDirectives.`no-cache`)) {
                                    getFromDirectory(directory)
                                }
                            else
                            if (p.toString.startsWith("/fonts/"))
                                respondWithHeader(`Cache-Control`(CacheDirectives.`max-age`(7 * 86400))) {
                                    getFromDirectory(directory)
                                }
                            else
                                getFromDirectory(directory)
                        }
                    else
                        complete(StatusCodes.NotFound, "")
                }
            } ~
            (get & (path("") | path("play") | path("play" / "") | path("coh") | path("coh" / ""))) {
                redir(home)
            } ~
            (get & path("client-version")) {
                respondWithHeader(`Cache-Control`(CacheDirectives.`no-cache`)) {
                    plain(clientVersionOf(site.build))
                }
            } ~
            (get & path("play" / Segment / "")) { meta =>
                redir("/play/" + meta)
            } ~
            (get & path("play" / Segment)) { meta =>
                if (site.shows(meta) || meta == "my-games" || meta == "account")
                    html(page(index, meta))
                else
                if (meta == "new-game")
                    redir(home + "/online/new")
                else
                    redir(home)
            } ~
            (get & path("play" / Segment / Segments)) { (meta, secret) =>
                if (!site.shows(meta))
                    complete(StatusCodes.NotFound, "This game isn't on this site.")
                else
                if (secret.length == 1 && secret(0).length == 16) {
                    val (user, play) = execute(plays.filter(_.secret === secret(0)).flatMap { play =>
                        users.filter(_.id === play.userId).map((_, play))
                    }.result.head)

                    html(page(gameIndex, meta)
                        .replace("data-user=\"" + "\"", "data-user=\"" + user.id + "\"")
                        .replace("data-secret=\"" + "\"", "data-secret=\"" + user.secret + "\"")
                        .replace("data-lobby=\"" + "\"", "data-lobby=\"" + play.journalId + "\"")
                    )
                }
                else
                    html(page(gameIndex, meta))
            } ~
            // Discord is the main site's alone (owner, 2026-12-15), and so are the tournament and the bot's pictures
            (pathPrefix("discord") | pathPrefix("lfg") | pathPrefix("tournament") | pathPrefix("art")) {
                complete(StatusCodes.NotFound, "")
            }
        }

        val route = cors() {
            (pathPrefix("hrf")) {
                optionalHeaderValueByName("Referer") { referer =>
                    if (referer.exists(_.startsWith(url)))
                        encodeResponse {
                            extractUnmatchedPath { p =>
                                // The client (target/scala-2.13/hrf-opt.js) keeps its name from build to build, so browsers
                                // must check for a new one on every load; unchanged, it costs a 304 thanks to the ETag
                                if (p.toString.startsWith("/target/"))
                                    respondWithHeader(`Cache-Control`(CacheDirectives.`no-cache`)) {
                                        getFromDirectory(directory)
                                    }
                                else
                                // the fonts never change under the same name: a week in the browser's cache
                                if (p.toString.startsWith("/fonts/"))
                                    respondWithHeader(`Cache-Control`(CacheDirectives.`max-age`(7 * 86400))) {
                                        getFromDirectory(directory)
                                    }
                                else
                                    getFromDirectory(directory)
                            }
                        }
                    else
                        complete(StatusCodes.NotFound, "")
                }
            } ~
            (get & path("")) {
                redir("/play")
            } ~
            // The site is unlisted (owner, 2026-12-04): every page says noindex (siteHeaders below and the meta robots in
            // index.html), so crawlers may read pages but not list them; AI crawlers are asked to stay out altogether.
            (get & path("robots.txt")) {
                plain(Seq(
                    "# Kings and Chronicles is not listed in search: every page answers noindex.",
                    "User-agent: *",
                    "Allow: /",
                    "",
                    Seq("GPTBot", "ChatGPT-User", "OAI-SearchBot", "ClaudeBot", "Claude-User", "Claude-SearchBot", "anthropic-ai", "CCBot",
                        "Google-Extended", "Applebot-Extended", "PerplexityBot", "Perplexity-User", "Bytespider", "Meta-ExternalAgent",
                        "Amazonbot", "cohere-ai").map("User-agent: " + _).mkString("\n"),
                    "Disallow: /",
                    ""
                ).mkString("\n"))
            } ~
            // browsers and bookmark tools ask for /favicon.ico whatever the page's own icon says
            (get & path("favicon.ico")) {
                respondWithHeader(`Cache-Control`(CacheDirectives.`max-age`(86400))) {
                    getFromFile(new java.io.File(directory + "/drop.png"), ContentType(MediaTypes.`image/png`))
                }
            } ~
            (get & path("play" / "")) {
                redir("/play")
            } ~
            (get & path("client-version")) {
                respondWithHeader(`Cache-Control`(CacheDirectives.`no-cache`)) {
                    plain(clientVersion)
                }
            } ~
            (get & path("play")) {
                html(index
                    .replace("<base href=\"\" />", "<base href=\"" + cdn + "\"/>")
                    .replace("data-server=\"" + "\"", "data-server=\"" + url + "\"")
                    .replace("data-meta=\"" + "\"", "data-meta=\"" + "" + "\"")
                )
            } ~
            // /coh, the address Company of Heroes was first shared from (2026-12-15): it now goes to Company of Heroes' own site
            // (good-game/sites), else to its menu here; the browser mode it turned on is gone (asked for the same day)
            (get & (path("coh") | path("coh" / ""))) {
                Sites.all.find(_.meta == "tactics") match {
                    case Some(s) => redirect("https://" + s.host + "/", StatusCodes.MovedPermanently)
                    case None => redir("/play/tactics")
                }
            } ~
            (get & path("play" / Segment / "")) { meta =>
                redir("/play/" + meta)
            } ~
            (get & path("play" / Segment)) { meta =>
                html(index
                    .replace("<base href=\"\" />", "<base href=\"" + cdn + "\"/>")
                    .replace("data-server=\"" + "\"", "data-server=\"" + url + "\"")
                    .replace("data-meta=\"" + "\"", "data-meta=\"" + meta + "\"")
                )
            } ~
            (get & path("play" / Segment / Segments)) { (meta, secret) =>
                if (secret.length == 1 && secret(0).length == 16) {
                    val (user, play) = execute(plays.filter(_.secret === secret(0)).flatMap { play =>
                        users.filter(_.id === play.userId).map((_, play))
                    }.result.head)

                    html(gameIndex
                        .replace("<base href=\"\" />", "<base href=\"" + cdn + "\"/>")
                        .replace("data-server=\"" + "\"", "data-server=\"" + url + "\"")
                        .replace("data-meta=\"" + "\"", "data-meta=\"" + meta + "\"")
                        .replace("data-user=\"" + "\"", "data-user=\"" + user.id + "\"")
                        .replace("data-secret=\"" + "\"", "data-secret=\"" + user.secret + "\"")
                        .replace("data-lobby=\"" + "\"", "data-lobby=\"" + play.journalId + "\"")
                    )
                }
                else
                    html(gameIndex
                        .replace("<base href=\"\" />", "<base href=\"" + cdn + "\"/>")
                        .replace("data-server=\"" + "\"", "data-server=\"" + url + "\"")
                        .replace("data-meta=\"" + "\"", "data-meta=\"" + meta + "\"")
                    )
            } ~
            (post & path("report-bug")) {
                (optionalHeaderValueByName("Referer") & extractClientIP) { (referer, ip) =>
                    // the main site's pages, or a separate site's (Sites.scala; 2026-12-17: Report a Bug on the Company of Heroes
                    // site answered 403, as only the main site was let through)
                    if (!referer.exists(r => r.startsWith(url) || Sites.all.exists(s => r.startsWith(Uri(url).scheme + "://" + s.host + "/"))))
                        complete(StatusCodes.Forbidden, "")
                    else
                    if (!bugs.allow(ip.toOption.map(_.getHostAddress).getOrElse("unknown")))
                        complete(StatusCodes.TooManyRequests, "Too many reports, try again later.")
                    else
                        decodeRequest {
                            entity(as[String]) { text =>
                                val title = text.takeWhile(_ != '\n').take(120).trim.filter(_ >= ' ') match {
                                    case "" => "Bug report"
                                    case t => t
                                }
                                val body = text.dropWhile(_ != '\n').drop(1).take(60000) + "\n\n---\n_Sent with the in-game Report a Bug button._\n"

                                bugs.save(title, body)

                                onComplete(bugs.post(title, body)) {
                                    case scala.util.Success(issue) => plain(issue)
                                    case scala.util.Failure(e) =>
                                        println("Bug report not posted: " + e.getMessage)
                                        complete(StatusCodes.BadGateway, "Saved on the server, but posting to GitHub failed.")
                                }
                            }
                        }
                }
            } ~
            // Rankings (Ranking.scala): claim a name for a seat with the browser's key, list the names a key holds,
            // report a finished game, and list the results
            (post & path("claim-name" / Segment / Segment)) { (userId, userSecret) =>
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        val ok = execute(users.filter(_.id === userId).filter(_.secret === userSecret).exists.result)
                        if (!ok || l.size < 2)
                            complete(StatusCodes.Forbidden, "")
                        else {
                            val r = Ranking.claim(userId, l(0).trim.safeplus, l(1).trim.ascii)
                            // an LFG seat's claim gives the name the player's Discord (Lfg.learnDiscord)
                            if (r.startsWith("ok"))
                                Lfg.learnDiscord(userId)
                            plain(r)
                        }
                    }
                }
            } ~
            (post & path("player-code")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        plain(Ranking.owned(body.trim.ascii).mkString("\n"))
                    }
                }
            } ~
            // a name's own code (Ranking.setCode, signIn): set it for the names a key holds, ask whether a name has one, sign in with it
            (post & path("set-code")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        if (l.size < 2) complete(StatusCodes.Forbidden, "")
                        else plain(Ranking.setCode(l(0).trim.ascii, l.drop(1).mkString("\n").trim))
                    }
                }
            } ~
            (post & path("has-code")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        plain(if (Ranking.hasCode(body.trim.safeplus)) "yes" else "no")
                    }
                }
            } ~
            (post & path("sign-in")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        if (l.size < 3) complete(StatusCodes.Forbidden, "")
                        else plain(Ranking.signIn(l(0).trim.safeplus, l(1).trim, l(2).trim.ascii))
                    }
                }
            } ~
            // a request to release a name whose code was lost: kept on the server (and in the private games backup), and announced
            // by an issue that leaves the name out, as the issues are public
            (post & path("name-reset")) {
                extractClientIP { ip =>
                    if (!bugs.allow(ip.toOption.map(_.getHostAddress).getOrElse("unknown")))
                        complete(StatusCodes.TooManyRequests, "Too many requests, try again later.")
                    else
                        decodeRequest {
                            entity(as[String]) { body =>
                                val l = body.split('\n').toList
                                val id = Ranking.request(l.headOption.getOrElse("").trim.safeplus.take(32), l.drop(1).mkString("\n").trim.safeplus)
                                if (id == "invalid")
                                    complete(StatusCodes.Forbidden, "")
                                else
                                    onComplete(bugs.post("Ranking name reset request " + id, "A player lost their player code and asks for their ranking name to be released.\n\nThe name and what they wrote are request `" + id + "` in `ranking/requests.tsv` of the private games backup, with when the name was claimed and the games played under it. To release it, commit `ranking-changes/<file>.txt` there with `release <name>`.\n\n---\n_Sent with the Rankings' \"Lost my code\" button._\n", "name reset")) {
                                        case _ => plain(id)
                                    }
                            }
                        }
                }
            } ~
            // Open tables (Tables.scala; 2026-12-16): a host picks only their own side and shares the table's link; each player
            // joining picks theirs, and the server makes the game when the last seat is taken
            (post & path("table" / "new")) {
                extractHost { host =>
                    entity(as[String]) { body =>
                        plain(Tables.open(body, Sites.of(host)))
                    }
                }
            } ~
            (post & path("table" / Segment / "join")) { id =>
                entity(as[String]) { body =>
                    plain(Tables.join(id, body))
                }
            } ~
            (post & path("table" / Segment / Segment / "leave")) { (id, key) =>
                plain(Tables.leave(id, key))
            } ~
            (get & path("table" / Segment)) { id =>
                respondWithHeader(`Cache-Control`(CacheDirectives.`no-cache`)) {
                    Tables.get(id) match {
                        case Some(t) => plain(Tables.show(t, None))
                        case None => complete(StatusCodes.NotFound, "")
                    }
                }
            } ~
            (get & path("table" / Segment / Segment)) { (id, key) =>
                respondWithHeader(`Cache-Control`(CacheDirectives.`no-cache`)) {
                    Tables.get(id) match {
                        case Some(t) => plain(Tables.show(t, Some(key)))
                        case None => complete(StatusCodes.NotFound, "")
                    }
                }
            } ~
            // A player resigns (Resign.scala; 2026-12-11): the seat's user names the game's lobby, and the body is the game's meta and
            // title, then the result as report-result takes it (the resigner's side lost, every other won), or nothing when the game
            // counts toward no rating, and "R <faction>", the resigner's faction by name. Answers "ok", "already" (resigned before) or "over" (the game had ended)
            (post & path("resign" / Segment / Segment / Segment)) { (userId, userSecret, lobbyId) =>
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList.map(_.trim)
                        val lines = scala.util.Try(execute(hasRight(userId, userSecret, lobbyId, "read") {
                            entries.filter(_.journalId === lobbyId).sortBy(_.index).map(_.text).result
                        }.asInstanceOf[DBIOAction[Seq[String], NoStream, Effect.Read]])).toOption.map(_.toList).getOrElse(Nil)
                        val game = lines.find(_.startsWith("server ")).map(_.drop(7).trim).filter(_.nonEmpty)
                        val seat = lines.map(_.split(' ').toList).collect { case "user" :: f :: u :: Nil if u == userId => f }.headOption
                        (game, seat) match {
                            case (Some(g), Some(f)) =>
                                if (Resign.resigned(g))
                                    plain("already")
                                else
                                if (TurnPings.over(g))
                                    plain("over")
                                else {
                                    val next = execute(entries.filter(_.journalId === lobbyId).map(_.index).max.result).map(_ + 1).getOrElse(0)
                                    execute(entries += Entry(lobbyId, next, userId, "resigned " + f + " " + userId))
                                    Resign.add(Resign.Resigned(g, lobbyId, f, userId, System.currentTimeMillis))
                                    // the result: people on two sides or more, every one of them playing the game, the resigner on a losing side alone
                                    val (sides, listed, all) = resultOf(l)
                                    val players = execute(accessRights.filter(_.journalId === g).filter(_.right === "append").map(_.userId).result).toSet
                                    def on(side : String) = sides.filter(_.startsWith(side + ":")).flatMap(_.drop(2).split(',').toList).map(_.takeWhile(_ != '/'))
                                    val valid = l.size >= 3 && listed.nonEmpty && listed.distinct.size == listed.size && listed.forall(players.contains) &&
                                        on("L").contains(userId) && !on("W").contains(userId) && on("W").nonEmpty
                                    if (valid && Ranking.report(g, l(0).safe.take(32), l(1).safeplus.take(128), all))
                                        try Tournament.reported(g, all)
                                        catch { case e : Exception => println("Tournament result not taken: " + e) }
                                    // ("R <faction>": the resigner's faction as the game names it, for the thread)
                                    val shown = l.find(_.startsWith("R ")).map(_.drop(2).filter(c => c.isLetterOrDigit || c == ' ' || c == '-' || c == '\'' || c == '(' || c == ')').take(48).trim).getOrElse("")
                                    TurnPings.resigned(g, userId, shown)
                                    plain("ok")
                                }
                            case _ =>
                                complete(StatusCodes.Forbidden, "")
                        }
                    }
                }
            } ~
            // the seat that resigned a game, "" for none (a client whose move was refused asks, Resign.scala)
            (get & path("resigned" / Segment)) { game =>
                plain(Resign.of(game).map(_.faction).getOrElse(""))
            } ~
            (post & path("report-result" / Segment / Segment / Segment)) { (userId, userSecret, journalId) =>
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList.map(_.trim)
                        val (sides, listed, all) = resultOf(l)
                        // the reporter can read the game, and every user listed plays in it
                        val ok = l.size >= 3 && execute(hasRight(userId, userSecret, journalId, "read") {
                            accessRights.filter(_.journalId === journalId).filter(_.right === "append").map(_.userId).result
                        }.asInstanceOf[DBIOAction[Seq[String], NoStream, Effect.Read]]).toSet.intersect(listed.toSet).size == listed.distinct.size
                        // (a resigned game's result is the one its resignation gave, Resign.scala)
                        if (!ok || listed.distinct.size != listed.size || Resign.resigned(journalId))
                            complete(StatusCodes.Forbidden, "")
                        else
                        {
                            val first = Ranking.report(journalId, l(0).safe.take(32), l(1).safeplus.take(128), all)
                            // a tournament table's result moves the tournament on (Tournament.scala)
                            if (first)
                                try Tournament.reported(journalId, all)
                                catch { case e : Exception => println("Tournament result not taken: " + e) }
                            // the final scores and a congratulation, in the game's thread, after its last bulletins (TurnPings.finishedLater; 2026-11-25)
                            if (first)
                                TurnPings.finishedLater(journalId, all)
                            // a troll member who lost a Root game on 29 VP (Heckler.gameOver; 2026-11-25)
                            if (first)
                                Heckler.gameOver(journalId, l(0).safe.take(32), all)
                            plain(first.toString)
                        }
                    }
                }
            } ~
            (get & path("rankings" / Segment)) { metas =>
                plain(Ranking.list(metas.split(',').toSet, typedNames))
            } ~
            // The Root tournament (Tournament.scala): its state, a sign-up or withdrawal with a ranking name and the player code,
            // and the games of a player code's names
            (get & path("tournament")) {
                plain(Tournament.state())
            } ~
            // the last tournament's champion, whose name every page draws golden with a trophy (Champion in hrf.scala); empty for none
            (get & path("champion")) {
                plain(Tournament.champion(Tournament.cups()).getOrElse(""))
            } ~
            // Everyone's game counts (2026-12-18, asked for: "show my tournament games and my root count and my overall count, not
            // just mine but for everybody"): every claimed ranking name with games, "<name>\t<tournament>\t<meta>:<n>,...", counted as
            // My Online Games counts a player's own: the tournament games still going at the running tournament's tables, then the
            // seats each meta's games give the name (finished ones too), the tournament ones left out; a minute's cache
            (get & path("game-counts")) {
                plain(gameCounts())
            } ~
            (post & path("tournament" / "sign-up")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        if (l.size < 4) complete(StatusCodes.Forbidden, "")
                        else plain(try Tournament.signUp(l(0).trim.ascii, l(1).trim.safeplus, l(2).trim.safe, l(3).trim.safe) catch { case e : Exception => println("Tournament sign-up failed: " + e); "error" })
                    }
                }
            } ~
            (post & path("tournament" / "discord")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        if (l.size < 2) complete(StatusCodes.Forbidden, "")
                        else plain(Tournament.setDiscord(l(0).trim.ascii, l(1).trim.safeplus, l.lift(2).getOrElse("").trim.safe.take(40)))
                    }
                }
            } ~
            // the names a player code holds, with their Discord and turn pings; and turning the pings on or off
            (post & path("discord" / "mine")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        plain(TurnPings.mine(body.trim.ascii))
                    }
                }
            } ~
            (post & path("discord" / "pings")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        if (l.size < 3) complete(StatusCodes.Forbidden, "")
                        else plain(TurnPings.setPings(l(0).trim.ascii, l(1).trim.safeplus, l(2).trim == "on"))
                    }
                }
            } ~
            // the heckler's jabs on a separate site, turned on or off for each name a player code holds (Heckler.siteMine; My Account
            // there, 2026-12-16); not under /discord, which a separate site refuses
            (post & path("roast" / "mine")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        plain(Heckler.siteMine(body.trim.ascii))
                    }
                }
            } ~
            (post & path("roast")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        if (l.size < 3) complete(StatusCodes.Forbidden, "")
                        else plain(Heckler.setSite(l(0).trim.ascii, l(1).trim.safeplus, l(2).trim == "on"))
                    }
                }
            } ~
            // the Discord roles a name may pick for itself (SelfRoles; My Account), and giving or taking one
            (post & path("discord" / "roles")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        if (l.size < 2) complete(StatusCodes.Forbidden, "")
                        else plain(SelfRoles.site(l(0).trim.ascii, l(1).trim.safeplus))
                    }
                }
            } ~
            (post & path("discord" / "role")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        if (l.size < 4) complete(StatusCodes.Forbidden, "")
                        else plain(SelfRoles.siteSet(l(0).trim.ascii, l(1).trim.safeplus, l(2).trim.filter(_.isDigit), l(3).trim == "on"))
                    }
                }
            } ~
            (post & path("tournament" / "withdraw")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        if (l.size < 2) complete(StatusCodes.Forbidden, "")
                        else plain(Tournament.withdraw(l(0).trim.ascii, l(1).trim.safeplus))
                    }
                }
            } ~
            // a round robin finalist's seat pick for the final (Tournament.pickSeat): player code, name, seat
            (post & path("tournament" / "seat")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        if (l.size < 3) complete(StatusCodes.Forbidden, "")
                        else plain(Tournament.pickSeat(l(0).trim.ascii, l(1).trim.safeplus, l(2).trim.toIntOption.getOrElse(0)))
                    }
                }
            } ~
            (post & path("tournament" / "mine")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        plain(Tournament.mine(body.trim.ascii))
                    }
                }
            } ~
            // Whose turn it is (Turns.scala): a client that can read the game posts the factions asked after the entries it has read,
            // "<entries>\n<faction> <faction>...", and from 2026-11-21 "\n<faction>=<reason> ..." (why each is asked, TurnPings.reasonOf;
            // ':' and '_' kept since 2026-12-08, for an Arcs side's "<color>:<leader or Fate>", spaces as '_': they were stripped, so its ping lost the color too)
            (post & path("turn" / Segment / Segment / Segment)) { (userId, userSecret, journalId) =>
                decodeRequest {
                    entity(as[String]) { body =>
                        val l = body.split('\n').toList
                        val n = l.headOption.map(_.trim).filter(s => s.nonEmpty && s.size < 9 && s.forall(_.isDigit)).map(_.toInt)
                        val ff = l.lift(1).getOrElse("").split(" ").toList.map(_.safe).filter(_.nonEmpty).take(12).map(_.take(40))
                        val why = l.lift(2).getOrElse("").split(" ").toList.map(_.split("=", 2).toList).collect { case s :: r :: Nil if s.nonEmpty && r.nonEmpty => s.safe.take(40) -> r.filter(c => c.isLetterOrDigit || c == '/' || c == ':' || c == '_').take(60) }.take(12).toMap
                        // the fifth line, "fan": the game has fan content (MetaGame.rankingFan)
                        val fan = l.lift(4).exists(_.trim == "fan")
                        val allowed = n.nonEmpty && scala.util.Try(execute(hasRight(userId, userSecret, journalId, "read") { journals.filter(_.id === journalId).result.head })).isSuccess
                        // the game's overview (2026-11-22), "<icon> <icon>...", for the games list (80 characters an icon since 2026-12-11: a
                        // Commander's "ring:coh-dak:overview-dak-armored-warfare" is 41, and cut at 40 it matched no picture, so the seat showed nothing)
                        val icons = l.lift(3).getOrElse("").split(" ").toList.map(_.filter(c => c.isLetterOrDigit || c == '-' || c == '_' || c == ':').take(80)).filter(_.nonEmpty).distinct.take(16)
                        if (allowed)
                            Turns.report(journalId, n.get, ff, execute(entries.filter(_.journalId === journalId).map(_.index).max.result).map(_ + 1).getOrElse(0), why, fan)
                        if (allowed)
                            Turns.setOverview(journalId, icons)
                        // the sixth, the game's progress (2026-11-22): "r<round> <seat>:<faction>:<score> ...", for the tournament's status posts
                        val status = l.lift(5).getOrElse("").split(" ").toList.map(_.filter(c => c.isLetterOrDigit || c == '_' || c == ':' || c == '-' || c == '\'').take(60)).filter(_.nonEmpty).take(16)
                        if (allowed)
                            Turns.setStatus(journalId, status)
                        // the seventh, what happened to whom lately (2026-11-25): "<n>:<tag>/<seat>/<other>/<clearing> ...", for the Roast Me
                        // heckler's jests (Heckler.jests; MetaGame.jests)
                        val jests = l.lift(6).getOrElse("").split(" ").toList.map(_.filter(c => c.isLetterOrDigit || c == ':' || c == '/' || c == '_' || c == '-' || c == '#' || c == '~').take(120)).filter(_.nonEmpty).take(48)
                        if (allowed)
                            Heckler.jests(journalId, jests)
                        // the eighth, "over": the game has ended (Turns.setFinished; 2026-12-09)
                        if (allowed)
                            Turns.setFinished(journalId, n.get, l.lift(7).exists(_.trim == "over"), execute(entries.filter(_.journalId === journalId).map(_.index).max.result).map(_ + 1).getOrElse(0))
                        plain(if (allowed) "ok" else "")
                    }
                }
            } ~
            // A player's own online games (2026-11-20): every seat a name the player code holds was claimed for, newest first, as
            // "meta, title, the seat's secret (its link), name, done, turn, unranked" with done 1 once the game's result is in, turn 1 while
            // the game waits on that seat (Turns.scala; the "user <faction> <user>" lines of the lobby say which seat is whose), and
            // unranked 1 for a game with a bot in it (its lobby's "bot" line), created before rankings (Ranking.beforeRankings), or with fan content, which counts toward no rating: its result says so ("X:fan"), or, before the end,
            // the last turn report (2026-11-21); then the overview, the other players, and for a finished game its winners and "1" when
            // the seat won (2026-11-25)
            (post & path("my-games")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val kk = Tournament.ownedKeys(body.trim.ascii)
                        val seated = Ranking.seatsOf(kk)
                        if (seated.isEmpty)
                            plain("")
                        else {
                            val ps = execute(plays.filter(_.userId inSet seated.map(_._1)).result)
                            val info = execute(entries.filter(_.journalId inSet ps.map(_.journalId).distinct)
                                .filter(e => (e.text like "meta %") || (e.text like "title %") || (e.text like "server %") || (e.text like "user %") || (e.text like "seating %") || (e.text like "options %") || (e.text like "bot %") || (e.text like "name %") || (e.text like "prename %"))
                                .map(e => (e.journalId, e.text)).result)
                                .groupBy(_._1).view.mapValues(_.map(_._2)).toMap
                            val metaOf = info.view.mapValues(_.map(_.split(" ", 2).toList).collect { case k :: v :: Nil if k != "user" => k -> v }.toMap).toMap
                            // the faction each seat (user) plays, from "user <faction> <user>"
                            val factionOf = info.view.mapValues(_.map(_.split(" ").toList).collect { case "user" :: f :: u :: Nil => u -> f }.toMap).toMap
                            val recorded = Ranking.recorded()
                            val done = recorded.flatMap(_.headOption).toSet
                            // each finished game's sides, from its first result (2026-11-25, asked for: the winners in Completed Games)
                            val sidesOf = recorded.reverse.collect { case g :: _ :: _ :: _ :: sides :: _ => g -> sides }.toMap
                            val fanDone = recorded.filter(r => r.lift(4).exists(_.split(';').contains("X:fan"))).flatMap(_.headOption).toSet
                            val dd = Ranking.displays()
                            // a game with a bot in it counts toward no rating either (Ranking.list; owner, 2026-11-22)
                            val botGames = info.filter(_._2.exists(_.startsWith("bot "))).keySet
                            val seatNames = Ranking.seatNames()
                            // the other players of a game, in seating order: a seat's ranking name, else the name typed for it, and the bots
                            // by their level (asked for on 2026-11-22, as the tournament game had them)
                            def namedIn(j : String, u : String) : Option[String] = {
                                val typed = info.getOrElse(j, Nil).reverse.map(_.split(' ').toList).collect { case ("name" | "prename") :: v :: n if n.nonEmpty => v -> n.mkString(" ") }
                                seatNames.get(u).map(k => dd.getOrElse(k, k)).orElse(typed.find(_._1 == u).map(_._2))
                            }
                            // a finished game's winners, "name (faction, score)" joined by " and ", and whether the seat me is one of them
                            def winnersOf(j : String, game : String, meta : String, me : String) : (String, Boolean) = {
                                val unit = if (meta.startsWith("root")) "VP" else if (meta.startsWith("nort")) "fame" else ""
                                val ww = sidesOf.get(game).toList.flatMap(_.split(';').toList).filter(_.startsWith("W:")).flatMap(_.drop(2).split(',').toList).map(_.split("/", -1).toList)
                                val shown = ww.flatMap {
                                    case u :: rest =>
                                        val faction = rest.headOption.map(_.replace('_', ' ')).filter(_.nonEmpty)
                                        val score = rest.lift(3).filter(_.nonEmpty).map(sc => if (sc == "D") "dominance" else (sc + " " + unit).trim)
                                        val name = if (u.isEmpty || u == "*") None else namedIn(j, u)
                                        val extra = (faction.toList ++ score.toList).mkString(", ")
                                        (name, faction) match {
                                            case (Some(n), _) => Some(n + (if (extra.nonEmpty) " (" + extra + ")" else ""))
                                            case (None, Some(f)) => Some(f + score.map(", " + _).getOrElse(""))
                                            case _ => None
                                        }
                                    case _ => None
                                }.distinct
                                (shown.mkString(" and ").replace("\t", " ").replace("\n", " "), ww.exists(_.headOption.contains(me)))
                            }
                            def othersOf(j : String, me : String, seats : List[String]) : String = {
                                val lines = info.getOrElse(j, Nil)
                                def nameOf(u : String) = namedIn(j, u)
                                val people = factionOf.getOrElse(j, Map()).toList.filter(_._1 != me).map { case (u, f) => f -> nameOf(u) }
                                val bots = lines.map(_.split(' ').toList).collect { case "bot" :: f :: d => f -> Some(d.mkString(" ") match { case "Robotos" => "Robotos" ; case l => l + " bot" }) }
                                val all = people ++ bots
                                (seats.flatMap(f => all.filter(_._1 == f)) ++ all.filter(p => !seats.contains(p._1))).distinct.flatMap(_._2).map(_.replace("\t", " ").replace("\n", " ")).distinct.mkString(", ")
                            }
                            plain(seated.flatMap { case (u, k) =>
                                ps.filter(_.userId == u).flatMap { p =>
                                    metaOf.get(p.journalId).filter(m => m.contains("meta") && m.contains("server")).map { m =>
                                        // (a game with no result, one against a bot, is over once a client said it ended, Turns.finished)
                                        // (and a resigned one, Resign.scala)
                                        val resigned = Resign.of(m("server"))
                                        val over = done.contains(m("server")) || Turns.finished(m("server")) || resigned.nonEmpty
                                        val turn = !over && factionOf.get(p.journalId).flatMap(_.get(p.userId)).exists(f => Turns.asked(m("server")).contains(f))
                                        // the overview a client reported (Turns.overview), else the seats in their order and the options,
                                        // for the client to work one out (Meta.overviewLobby; 2026-11-22)
                                        val icons = Turns.overview(m("server"))
                                        val seats = m.get("seating").map(_.split(" ").toList).getOrElse(factionOf.get(p.journalId).map(_.values.toList.distinct).getOrElse(Nil))
                                        Backup.row(m("meta"), m.getOrElse("title", ""), p.secret, dd.getOrElse(k, k), if (over) "1" else "0", if (turn) "1" else "0",
                                            icons.mkString(" "), if (icons.isEmpty) seats.mkString(" ") else "", if (icons.isEmpty) m.getOrElse("options", "") else "",
                                            if (botGames.contains(p.journalId) || Ranking.beforeRankings.contains(m("server")) || (if (done.contains(m("server"))) fanDone.contains(m("server")) else Turns.fan(m("server")))) "1" else "0",
                                            othersOf(p.journalId, p.userId, m.get("seating").map(_.split(" ").toList).getOrElse(Nil)),
                                            if (over) winnersOf(p.journalId, m("server"), m("meta"), p.userId)._1 else "",
                                            if (over && winnersOf(p.journalId, m("server"), m("meta"), p.userId)._2) "1" else "0",
                                            // a resigned game: who resigned, and "1" when it was this seat (2026-12-11)
                                            resigned.map(r => namedIn(p.journalId, r.user).getOrElse("a player").replace("\t", " ").replace("\n", " ")).getOrElse(""),
                                            if (resigned.exists(_.user == p.userId)) "1" else "0")
                                    }
                                }
                            }.distinct.mkString("\n"))
                        }
                    }
                }
            } ~
            // the pictures the Discord bot's /card command posts (Lookup.scala): only the images its card list names, with no Referer
            // needed, as Discord fetches them
            (get & pathPrefix("art") & extractUnmatchedPath) { p =>
                Lookup.artFile(p.toString.stripPrefix("/")) match {
                    case Some(f) => respondWithHeader(`Cache-Control`(CacheDirectives.`max-age`(86400))) { getFromFile(f.toFile) }
                    case None => complete(StatusCodes.NotFound, "")
                }
            } ~
            // Discord LFG games (Lfg.scala): the options the client gives them, "<meta>\n<version>\n<options>"
            (post & path("lfg" / "template")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        plain(Lfg.setTemplate(body.take(25000)))
                    }
                }
            } ~
            // the setup options the client gives Discord's setup panel (LfgSetup.scala): an empty body asks whether the server has
            // this copy ("have" or "need"), "<version>\n<lines>" sends it
            (post & path("lfg" / "catalog" / Segment / Segment)) { (meta, hash) =>
                decodeRequest {
                    entity(as[String]) { body =>
                        plain(if (body.isEmpty) LfgSetup.check(meta, hash) else LfgSetup.setCatalog(meta, hash, body))
                    }
                }
            } ~
            // Discord's interactions (Lfg.scala): the /root command and the LFG posts' buttons, signed with the application's key
            (post & path("discord" / "interactions")) {
                optionalHeaderValueByName("X-Signature-Ed25519") { signature =>
                    optionalHeaderValueByName("X-Signature-Timestamp") { timestamp =>
                        entity(as[Array[Byte]]) { body =>
                            Lfg.interaction(signature, timestamp, body) match {
                                case Some(answer) => complete(HttpEntity(ContentTypes.`application/json`, answer))
                                case None => complete(StatusCodes.Unauthorized, "invalid request signature")
                            }
                        }
                    }
                }
            } ~
            (post & path("new-user")) {
                decodeRequest {
                    entity(as[String]) { body =>
                        val name = body.take(32).trim.safeplus
                        val user = User(name, newSecret(16), newSecret(16))
                        execute(users += user)
                        plain(user.id + "\n" + user.secret)
                    }
                }
            } ~
            (post & path("new-journal" / Segment / Segment)) { case (userId, userSecret) =>
                decodeRequest {
                    entity(as[String]) { body =>
                        val name = body.take(128).trim.safeplus
                        val id = newSecret(16)
                        execute(users.filter(_.id === userId).filter(_.secret === userSecret).map(_.id).result.head.flatMap { userId =>
                            seq(
                                journals += Journal(name, false, "", "", id),
                                accessRights += AccessRight(id, userId, "full"),
                                accessRights += AccessRight(id, userId, "read"),
                                accessRights += AccessRight(id, userId, "append")
                            )
                        })
                        plain(id)
                    }
                }
            } ~
            (post & path("grant-read" / Segment / Segment / Segment / Segment)) { case (userId, userSecret, journalId, anotherUser) =>
                execute(hasRight(userId, userSecret, journalId, "full") {
                    users.filter(_.id === anotherUser).result.head.flatMap { _ =>
                        accessRights += AccessRight(journalId, anotherUser, "read")
                    }
                })
                plain("")
            } ~
            (post & path("grant-read-append" / Segment / Segment / Segment / Segment)) { case (userId, userSecret, journalId, anotherUser) =>
                execute(hasRight(userId, userSecret, journalId, "full") {
                    users.filter(_.id === anotherUser).result.head.flatMap { _ =>
                        accessRights ++= List(AccessRight(journalId, anotherUser, "read"), AccessRight(journalId, anotherUser, "append"))
                    }
                })
                plain("")
            } ~
            (post & path("new-play" / Segment / Segment / Segment)) { case (userId, userSecret, journalId) =>
                decodeRequest {
                    entity(as[String]) { body =>
                        val name = body.take(32).trim.safeplus
                        val secret = newSecret(16)
                        val user = User(name, newSecret(16), newSecret(16))
                        execute(hasRight(userId, userSecret, journalId, "full") {
                            seq(
                                users += user,
                                accessRights += AccessRight(journalId, user.id, "read"),
                                accessRights += AccessRight(journalId, user.id, "append"),
                                plays += Play(journalId, user.id, secret)
                            )
                        })
                        plain(user.id + "\n" + secret)
                    }
                }
            } ~
            (get & path("read" / Segment / Segment / Segment / IntNumber)) { (userId, userSecret, journalId, from) =>
                val log = execute(hasRight(userId, userSecret, journalId, "read") {
                    entries.filter(_.journalId === journalId).filter(_.index >= from).map(_.text).result
                })
                // (a client whose page is hidden or not in front says "away": that read doesn't keep its player's turn pings off)
                parameterMap { ps =>
                    if (!ps.contains("away"))
                        TurnPings.read(userId, journalId)
                    plain(log.mkString("\n"))
                }
            } ~
            (post & path("append" / Segment / Segment / Segment / IntNumber) & extractHost) { (userId, userSecret, journalId, from, host) =>
                decodeRequest {
                    entity(as[String]) { body =>
                        val ss = body.split('\n').toList.map(_.asciiplus)

                        try {
                            // No gaps: a player who has not reloaded since a game fix shortened the log gets a conflict
                            val next = execute(entries.filter(_.journalId === journalId).map(_.index).max.result).map(_ + 1).getOrElse(0)

                            if (from > next)
                                complete(StatusCodes.Conflict)
                            else
                            // a resigned game takes no more moves (Resign.scala)
                            if (Resign.resigned(journalId))
                                complete(StatusCodes.Forbidden)
                            else {
                                execute(hasRight(userId, userSecret, journalId, "append") {
                                    entries ++= 0.until(ss.size).map(n => Entry(journalId, from + n, userId, ss(n)))
                                })
                                // a new game's lobby: its Discord post (TurnPings.scala), unless it was made on a separate site, which has
                                // no Discord (Sites.scala)
                                if (from == 0 && ss.exists(_.startsWith("server ")))
                                    Sites.of(host) match {
                                        case Some(site) => ss.find(_.startsWith("server ")).map(_.drop(7).trim).filter(_.nonEmpty).foreach(g => Sites.mark(g, site))
                                        case None => TurnPings.lobbyWritten(journalId, ss)
                                    }
                                complete(StatusCodes.Accepted)
                            }
                        }
                        catch {
                            case e : java.sql.SQLIntegrityConstraintViolationException => complete(StatusCodes.Conflict)
                        }
                    }
                }
            }
        }
// create a user database and a journal database
        implicit val materializer = ActorMaterializer()
        import akka.stream.scaladsl._  
        import akka.http.scaladsl.util._
        import akka.http.scaladsl.model.StatusCodes
        import akka.http.scaladsl.server.Directives._
        import akka.http.scaladsl.server.Route
        import akka.http.scaladsl.settings.ServerSettings
        import akka.http.scaladsl.Http
        import hrf.gg.Ssl
        import scala.util.Using
        import scala.concurrent.Future
        import akka.http.scaladsl.model.headers.Location
    






        // HEAD answered like GET without the body (link checkers and previews send HEAD; it was a 405, 2026-12-04)
        val settings = ServerSettings("akka.http.server.transparent-head-requests = on").withRemoteAddressAttribute(true)

        // on every answer: not listed in search (the site is unlisted, owner 2026-12-04), no MIME sniffing, and only the
        // origin sent to other sites, so a game link's secret never leaves in a Referer (same-site requests keep the full
        // Referer, which /hrf checks)
        val siteHeaders = respondWithDefaultHeaders(List(
            RawHeader("X-Robots-Tag", "noindex, nofollow"),
            RawHeader("X-Content-Type-Options", "nosniff"),
            RawHeader("Referrer-Policy", "strict-origin-when-cross-origin")
        ) ++ (if (url.startsWith("https://")) List(`Strict-Transport-Security`(31536000L)) else Nil))

        var server = Http().newServerAt("0.0.0.0", port).withSettings(settings)

        val keyFile = new java.io.File("certificate.pkcs12")

        if (keyFile.exists()) {
            val hcc = Ssl.serverHttpsContext(keyFile, "")

            server = server.enableHttps(hcc)
        }

        // a separate site's address gets its own pages first (Sites.scala)
        val hosted : akka.http.scaladsl.server.Route = extractHost { host => Sites.of(host) match {
            case Some(site) => cors() { siteRoute(site) } ~ route
            case None => route
        } }

        val bindingFuture = server.bind(siteHeaders { hosted })

        println("Started server.")

        Backup.start(db)

        Tournament.start(db, url)

        // the Company of Heroes leaderboard in Discord names a seat under no claimed name by the name typed in its lobby
        Leaderboard.typed = typedNames

        Lfg.start(directory)

        // the turn pings' sweep (TurnPings.scala)
        TurnPings.start()

        // Webroot for Let's Encrypt HTTP-01 challenges (certbot --webroot -w good-game/acme)
        val acmeDir = new java.io.File("acme")

        if (port != 80 && (keyFile.exists() || acmeDir.isDirectory())) {
            val base = Uri(url)

            val redirroute = get {
                pathPrefix(".well-known" / "acme-challenge") {
                    getFromDirectory("acme/.well-known/acme-challenge")
                } ~
                // (to https on the same address when it is a separate site's, Sites.scala)
                extractUri { uri =>
                    redirect(uri.withScheme(base.scheme).withAuthority(if (Sites.of(uri.authority.host.address).nonEmpty) base.authority.copy(host = uri.authority.host) else base.authority), StatusCodes.MovedPermanently)
                }
            }

            Http().newServerAt("0.0.0.0", 80).bind(redirroute).onComplete {
                case scala.util.Success(_) => println("Started redirect server.")
                case scala.util.Failure(e) => println("Failed to start redirect server: " + e)
            }
        }

        while (true)
            Thread.sleep(1000)

        bindingFuture.flatMap(_.unbind()).onComplete(_ => system.terminate())
    }
}
