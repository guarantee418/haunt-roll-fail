package hrf.gg

// THE TURN PINGS SENT BEFORE PINGS WERE DELETED (2026-12-18, Garrett: the pings deleted since that day's deploy, TurnPings.tidy, are
// only those it recorded, so every running game's thread kept the pings from before; "run the scan for the one-time cleanup and report
// back before issuing the cleanup"). The change "old-pings" reads each running game's thread and lists, per game, the turn pings in it
// that tidy doesn't know of (a turn ping, a reminder or a first-turn line, from the bot or a webhook), how many would go and how many
// stay: the newest ping of a seat the game still waits on stays, unless a recorded ping of that seat is there. "old-pings delete" deletes
// those. With them go the voices' posts (Garrett, the same day: "Take out the jests and reports too"): the hecklers' jests, the Propaganda
// War's bulletins and remarks, the Herald's war reports, the Major's round reports (their Full action report button) and the bot's
// "A message from ..." teasers, from the bot or a webhook the server holds. The game's post, table talk and final scores stay.
object OldPings {
    import DiscordServer.{call, list, obj, str}

    val ping = "<@!?(\\d+)>, .* in \\*\\*.*\\*\\* \\(.*\\)\\.".r.unanchored
    val first = "takes the first turn in \\*\\*.*\\*\\*(?: \\(<@!?(\\d+)>\\))?".r.unanchored

    case class Old(game : String, thread : String, message : String, user : String, hook : String, bot : Boolean, voice : Boolean = false)

    // the names the voices post under through a webhook (the Assault Specialist was the Sergeant Major until 2026-11-27)
    def voiceNames = Set(Heckler.crow, Heckler.ratatoskr, Heckler.pamphleteer, Heckler.sergeant, Heckler.satyr, Heckler.agitator).map(_.name) ++
        Set(Casualties.name, Herald.name, "Sergeant Major", "The Sergeant Major")

    // a jest, a bulletin or a report: a voice's name, its teaser, or its buttons
    def isVoice(m : Map[String, Any], author : Map[String, Any], hook : String, text : String) : Boolean =
        (hook.nonEmpty && voiceNames(str(author, "username"))) || text.contains("A message from **") ||
            m.get("components").exists(c => c.toString.contains("said:") || c.toString.contains("cohreport:"))

    // a running game's thread: its table's, its old webhook's or its turns channel's
    def threadOf(game : String, l : TurnPings.Lobby) : Option[String] = TurnPings.table(game) match {
        case Some((n, id)) => Tournament.threadOf(Tournament.threadKey(n, id))
        case None =>
            val s = TurnPings.slotOf(l.meta, game)
            Backup.rows(TurnPings.oldThreads(s)).filter(_.headOption.contains(game)).lastOption.flatMap(_.lift(1)).filter(_.nonEmpty)
                .orElse(Tournament.threadOf(game, s.threads))
    }

    // every webhook the server posts through, by its ID
    def hooks : Map[String, String] =
        (TurnPings.slots.flatMap(TurnPings.hookOf) ++ TurnPings.slots.flatMap(s => Backup.rows(TurnPings.oldThreads(s)).flatMap(_.lift(2))) ++ Tournament.webhook ++ Tournament.forumWebhook)
            .filter(_.contains("/webhooks/")).distinct.map(u => u.split("/webhooks/")(1).takeWhile(_ != '/') -> u).toMap

    // a thread's messages, newest first (at most 1000)
    def messages(thread : String) : Either[String, List[Map[String, Any]]] = {
        var out = List[Map[String, Any]]()
        var before = ""
        var more = true
        while (more && out.size < 1000) {
            call("GET", "/channels/" + thread + "/messages?limit=100" + (if (before.nonEmpty) "&before=" + before else "")) match {
                case Left(e) => return Left(e)
                case Right(b) =>
                    val page = list(b)
                    out ++= page
                    more = page.size == 100
                    before = page.lastOption.map(str(_, "id")).getOrElse("")
            }
        }
        Right(out)
    }

    def scan() : (List[String], List[Old]) = {
        val bot = DiscordServer.me.getOrElse("")
        val known = hooks
        // the games waiting on someone, and every game with a thread (one no turn report reached since the last restart)
        val threaded = TurnPings.slots.flatMap(s => Backup.rows(s.threads) ++ Backup.rows(TurnPings.oldThreads(s))).flatMap(_.headOption).filter(g => g.nonEmpty && TurnPings.lobbyOf(g).nonEmpty)
        val games = (TurnPings.latest.keys.toList ++ threaded).distinct.sorted.filterNot(TurnPings.over)
        var lines = List[String]()
        var gone = List[Old]()
        games.foreach { g =>
            if (TurnPings.lobbyOf(g).isEmpty) lines :+= g + ": no lobby found"
            TurnPings.lobbyOf(g).foreach { l =>
                if (threadOf(g, l).isEmpty) lines :+= l.title + " (" + g + "): no thread found"
                threadOf(g, l).foreach { thread =>
                    messages(thread) match {
                        case Left(e) => lines :+= l.title + ": thread not read (" + e + ")"
                        case Right(mm) =>
                            val kept = TurnPings.keptOf(g).map(_._2.message).toSet
                            val keptUsers = TurnPings.keptOf(g).map(_._1).flatMap(u => TurnPings.mentionOf(u, TurnPings.table(g).nonEmpty)).toSet
                            val waited = TurnPings.latest.get(g).map(_.users).getOrElse(Set()).flatMap(u => TurnPings.mentionOf(u, TurnPings.table(g).nonEmpty))
                            val olds = mm.flatMap { m =>
                                val id = str(m, "id")
                                val author = m.get("author").collect { case a : Map[_, _] => a.asInstanceOf[Map[String, Any]] }.getOrElse(Map())
                                val hook = str(m, "webhook_id")
                                val byBot = hook.isEmpty && str(author, "id") == bot && bot.nonEmpty
                                val text = str(m, "content")
                                val user = ping.findFirstMatchIn(text).map(_.group(1)).orElse(first.findFirstMatchIn(text).map(x => Option(x.group(1)).getOrElse("")))
                                if (id == thread || kept(id) || (!byBot && hook.isEmpty) || text.contains("**Final scores**")) None
                                else user.map(u => Old(g, thread, id, u, hook, byBot))
                                    .orElse(Some(Old(g, thread, id, "", hook, byBot, true)).filter(_ => isVoice(m, author, hook, text)))
                            }
                            // newest first: the first of a seat still waited on, with no recorded ping of its own, stays
                            val stay = olds.filter(o => !o.voice && waited(o.user) && !keptUsers(o.user)).groupBy(_.user).values.map(_.head).toSet
                            val go = olds.filterNot(stay)
                            val unable = go.filter(o => !o.bot && !known.contains(o.hook))
                            gone ++= go.filterNot(unable.contains)
                            if (olds.nonEmpty)
                                lines :+= l.title + " (" + g + "): " + go.count(!_.voice) + " old pings and " + go.count(_.voice) + " jests and reports to delete" + (if (unable.nonEmpty) " (" + unable.size + " by a webhook the server doesn't hold, left)" else "") + (if (stay.nonEmpty) ", " + stay.size + " kept (still waited on)" else "")
                    }
                }
            }
        }
        (("running games scanned: " + games.size + "; old pings to delete: " + gone.count(!_.voice) + "; jests and reports to delete: " + gone.count(_.voice)) :: lines, gone)
    }

    def delete(o : Old) : Boolean = {
        val p = TurnPings.Posted(o.thread, o.message, if (o.bot) "" else hooks.getOrElse(o.hook, ""))
        TurnPings.delete(o.game, p)
        true
    }

    def change(rest : String) : String = {
        val (lines, gone) = scan()
        if (rest.trim == "delete") {
            gone.foreach(delete)
            (("deleted " + gone.count(!_.voice) + " old pings and " + gone.count(_.voice) + " jests and reports") :: lines.drop(1)).mkString("\n")
        }
        else lines.mkString("\n")
    }
}
