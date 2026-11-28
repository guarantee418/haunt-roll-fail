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

    def registration = "{\"name\":\"mylinks\",\"type\":1,\"description\":\"Get the links to your seats in your games on the site (only you see them)\",\"options\":[]}"

    def names(uid : String) : Set[String] = Ranking.claims().keySet.filter(k => Tournament.storedId(k).contains(uid))

    def run(uid : String, user : String, data : Lfg.J) : String = try {
        val kk = names(uid)
        val seated = Ranking.seatsOf(kk).map(_._1)
        val lfg = Lfg.posts().values.flatMap(_.game).flatMap(s => s.ids.zip(s.users).filter(_._1 == uid).map(_._2)).toList
        val us = (seated ++ lfg).distinct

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
                        (turn, m.getOrElse("title", "Game"), TurnPings.metas.getOrElse(m("meta"), m("meta")), Tournament.site + "/play/" + m("meta") + "/" + p.secret)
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
