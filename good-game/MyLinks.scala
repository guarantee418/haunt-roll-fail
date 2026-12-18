package hrf.gg

import slick.jdbc.HsqldbProfile.api._

// /mylinks (asked for on 2026-11-28: a tournament player on a new phone couldn't get back into their game, as Play Online
// knew them only by the player code of their old device, and the thread's link is the spectator's): the bot answers, to the
// one who asked only, with the seat link of every game still going that is theirs by their Discord:
//   - the seats under a ranking name whose Discord (given on the Tournament page or Rankings, set by the "discord" change, or
//     learned from an LFG seat) is this user's ID (Tournament.storedId, Ranking.seatsOf): Play Online games and the tournament's,
//   - the LFG games they joined from Discord (Lfg.Started, by user ID).
// A game is over once its result is in (Ranking.recorded) or TurnPings says so. Nothing is posted in the channel: a seat
// link lets anyone play the seat, so the reply has Discord's "only you can see this" flag (Lfg.privately).
object MyLinks extends BotCommand {
    import GoodGame.{plays, entries}

    val name = "mylinks"

    override def global = true

    def registration = "{\"name\":\"mylinks\",\"type\":1,\"description\":\"Get the links to your seats in your games on the site (only you see them)\",\"options\":[]}"

    def names(uid : String) : Set[String] = Ranking.claims().keySet.filter(k => Tournament.storedId(k).contains(uid))

    // the site's users (seats) that are this Discord user's: under the ranking names linked to it, and the LFG seats it joined
    def usersOf(uid : String) : List[String] = {
        val seated = Ranking.seatsOf(names(uid)).map(_._1)
        val lfg = Lfg.posts().values.flatMap(_.game).flatMap(s => s.ids.zip(s.users).filter(_._1 == uid).map(_._2)).toList
        (seated ++ lfg).distinct
    }

    // the "My link" button under a turn ping (TurnPings.linkButton, custom_id "seatlink:<game>"; 2026-12-16, asked for): whoever taps
    // it gets, privately, their own seat's link in that game, found by their Discord as /mylinks finds them; the ping may be anyone's,
    // so the link is never posted where others see it. Someone with no seat there gets the game's spectator link instead (Garrett,
    // 2026-12-18: tapping it on a game he wasn't in gave nothing to open), with a word on linking their Discord when the site can't
    // tell who they are, in case it is their game after all
    def forGame(uid : String, game : String) : String = try {
        val us = usersOf(uid)
        TurnPings.lobbyOf(game) match {
            case None => Lfg.privately("I can't find that game any more.")
            case Some(l) =>
                val mine = l.lines.map(_.split(" ").toList).collect { case "user" :: f :: u :: Nil if us.contains(u) => (u, f) }
                val secrets = if (mine.isEmpty) Nil else TurnPings.run(plays.filter(_.journalId === l.lobby).filter(_.userId inSet mine.map(_._1)).map(p => (p.userId, p.secret)).result).toList
                val found = mine.flatMap { case (u, f) => secrets.filter(_._1 == u).map(s => (f, Sites.siteOf(game) + "/play/" + l.meta + "/" + s._2)) }.distinct
                val title = "**" + Lfg.clean(if (l.title.nonEmpty) l.title else "this game") + "**"
                if (found.nonEmpty)
                    Lfg.privately("🔗 Your seat" + (if (found.size > 1) "s" else "") + " in " + title + " (only you see this; a seat link lets anyone play your seat, so keep it to yourself):\n" +
                        found.map { case (f, link) => "• " + f + "\n<" + link + ">" }.mkString("\n"))
                else {
                    val watch = TurnPings.watchLink(game, l).map(w => "👁️ Watch " + title + ": <" + w + ">").getOrElse(title + " has no spectator link.")
                    if (names(uid).isEmpty && us.isEmpty)
                        Lfg.privately(watch + "\nIf one of its seats is yours: no ranking name on the site has your Discord yet, so I can't tell which. On the site, open " +
                            "**Rankings** on a device signed in as your name and give your Discord there, or ask the owner to link it.")
                    else
                        Lfg.privately(watch + "\nYou have no seat in it. Use /mylinks for the links to your own games.")
                }
        }
    } catch { case e : Exception => println("seat link failed: " + e) ; Lfg.privately("Something went wrong finding your seat. Try again in a minute.") }

    def run(uid : String, user : String, data : Lfg.J) : String = try {
        val kk = names(uid)
        val us = usersOf(uid)
        val lfg = Lfg.posts().values.flatMap(_.game).flatMap(s => s.ids.zip(s.users).filter(_._1 == uid).map(_._2)).toList

        val found = if (us.isEmpty) Nil else {
            val ps = TurnPings.run(plays.filter(_.userId inSet us).result)
            val info = TurnPings.run(entries.filter(_.journalId inSet ps.map(_.journalId).distinct)
                .filter(e => (e.text like "meta %") || (e.text like "title %") || (e.text like "server %"))
                .map(e => (e.journalId, e.text)).result)
                .groupBy(_._1).view.mapValues(_.map(_._2.split(" ", 2).toList).collect { case k :: v :: Nil => k -> v }.toMap).toMap
            val done = Ranking.recorded().flatMap(_.headOption).toSet
            ps.toList.flatMap { p =>
                info.get(p.journalId).filter(m => m.contains("meta") && m.contains("server"))
                    .filter(m => !done.contains(m("server")) && !TurnPings.over(m("server")))
                    .map { m =>
                        val turn = TurnPings.lobbyOf(m("server")).flatMap(_.lines.map(_.split(" ").toList).collectFirst { case "user" :: f :: u :: Nil if u == p.userId => f })
                            .exists(f => Turns.asked(m("server")).contains(f))
                        (turn, m.getOrElse("title", "Game"), TurnPings.metas.getOrElse(m("meta"), m("meta")), Sites.siteOf(m("server")) + "/play/" + m("meta") + "/" + p.secret)
                    }
            }.distinct.sortBy(g => (!g._1, g._2))
        }

        if (found.nonEmpty)
            Lfg.privately("🔗 **Your games** (only you see this; a seat link lets anyone play your seat, so keep it to yourself):\n" +
                found.take(20).map { case (turn, title, game, link) => (if (turn) "⏰ " else "• ") + "**" + Lfg.clean(title) + "** (" + game + ")" + (if (turn) ", your turn" else "") + "\n<" + link + ">" }.mkString("\n") +
                (if (found.size > 20) "\n…and " + (found.size - 20) + " more on Play Online." else ""))
        else if (kk.isEmpty && lfg.isEmpty)
            Lfg.privately("No ranking name on the site has your Discord yet, so I can't tell which seats are yours. On the site, open " +
                "**Rankings** (or the Tournament page) on a device signed in as your name and give your Discord there, or ask the owner to link it.")
        else
            Lfg.privately("You have no games going on the site" + (if (kk.nonEmpty) " under " + kk.toList.sorted.map(k => "**" + Lfg.clean(Ranking.displays().getOrElse(k, k)) + "**").mkString(", ") else "") + ".")
    } catch { case e : Exception => println("mylinks failed: " + e) ; Lfg.privately("Something went wrong finding your games. Try again in a minute.") }
}
