package hrf.gg

import java.nio.file.Files

// LFG IN OTHER DISCORD SERVERS (2026-12-16, asked for: Company of Heroes' /coh in Bad Crow Games' server, once the bot is invited there).
// The LFG commands are registered in the site's own server (DiscordBot.guild); a guest server gets only the commands the owner lists for
// it, registered there too (Lfg.register). A post made in a guest server:
//   - pings the guest server's role (the one named in its row, else the kind's usual role names, looked up in that server; Lfg.role);
//   - shows the site's own server's emojis as the bot's copies of them (Lfg.serverCopies, which LfgSetup.emojiMap gives while `away`;
//     2026-12-16, asked for), with the bot's own and Unicode ones;
//   - makes its game on the separate site that shows the game (Sites.forMeta: coh.clean5110.com for /coh), so its seat links point
//     there, and its post and turn pings go to that site's turns webhook (tactics-site-turns, TurnPings.slotOf), not the site's own
//     server; with no separate site for the game, it is the main site's game, posted as any other.
// The posts remember their server (the event "guild" after "open" in turns/lfg.tsv).
//
// File turns/lfg-guests.tsv: time, server ID, commands (comma-separated, "off" for none), role name, server name; the last row of a
// server counts. Set by the tournament changes
//   lfg-server <server ID or name> -> <command>[, <command>...] [| role <role name>]    e.g. lfg-server Bad Crow Games -> coh | role LFG
//                                     a command may be "<command> as <name>", shown as /<name> there: northgard as ngul (2026-12-19)
//   lfg-server <server ID or name> off
//   lfg-servers                       lists the servers the bot is in and the LFG commands each has
//   bot-profile <server ID or name> | nick <name> [| avatar <file>]
//                                     the bot's own nickname and picture in that server (Discord's per-server profile, Modify
//                                     Current Member); avatar a .png in webp2/lfg/webhooks/; "nick off" and "avatar off" put back
//                                     the bot's own (2026-12-16, asked for: Cobbler as The Major in Bad Crow Games' server)
//   bot-account | name <name> [| avatar <picture>]   (a picture: a .png in webp2/lfg/webhooks/, current, icon <server>, or
//                                     like <webhook>, that webhook's own picture)
//                                     the bot's own name and picture everywhere (Modify Current User): what DMs and every server
//                                     without a nickname for it show (2026-12-16, asked for: "5110 Games" with the site's server's
//                                     drop, so Company of Heroes players aren't sent DMs by "Cobbler", which stays the nickname in the
//                                     site's own server). Discord allows two name changes an hour.
// In both, <server> may be "home" (the site's own server), and <picture> a .png in webp2/lfg/webhooks/, "current" (the bot's picture
// as it is now, to keep it as a server's before changing the bot's own) or "icon <server>" (that server's icon).
object LfgGuests {
    import Backup.{rows, row}

    val file = TurnPings.dir.resolve("lfg-guests.tsv")

    // commands: the site's own names (northgard); shown: the name a command has in that server, where it isn't its own (northgard -> ngul,
    // 2026-12-19, Garrett: in the official Northgard server, mostly the video game's players, /northgard would confuse them)
    case class Guest(guild : String, commands : List[String], role : String, name : String, shown : Map[String, String] = Map()) {
        def kinds = Lfg.kinds.filter(k => commands.contains(k.command))
        def has(command : String) = commands.contains(command)
        def named(command : String) = shown.getOrElse(command, command)
        // the site's own name of a command used in that server, as Discord sends its shown name
        def own(used : String) = shown.find(_._2 == used).map(_._1).getOrElse(used)
    }

    // a command in the file: "northgard", or "northgard=ngul" for one shown under another name
    def entry(c : String) = c.split("=", 2).toList.map(_.trim) match { case a :: b :: Nil if b.nonEmpty => (a, Some(b)) ; case l => (l.head, None) }

    def all() : Map[String, Guest] = rows(file).collect {
        case _ :: g :: cc :: rest =>
            val ee = if (cc == "off") Nil else cc.split(',').toList.map(_.trim).filter(_.nonEmpty).map(entry)
            g -> Guest(g, ee.map(_._1), rest.headOption.getOrElse(""), rest.lift(1).getOrElse(""), ee.collect { case (a, Some(b)) => a -> b }.toMap)
    }.toMap.filter(_._2.commands.nonEmpty)

    def of(guild : String) : Option[Guest] = if (guild.isEmpty || DiscordBot.guild.contains(guild)) None else all().get(guild)

    // the server an interaction came from, while it is answered (Lfg.interaction)
    val current = new scala.util.DynamicVariable[String]("")

    // answering in a guest server: none of the site's own server's emojis
    def away = of(current.value).nonEmpty

    // the separate site a guest server's post makes its game on
    def siteOf(guild : String, meta : String) : Option[Sites.Site] = of(guild).flatMap(_ => Sites.forMeta(meta))

    // the servers the bot is in: (ID, name)
    def servers() : List[(String, String)] = DiscordBot.token.toList.flatMap { t =>
        DiscordBot.get("https://discord.com/api/v10/users/@me/guilds", Some(t)).toList.flatMap(b => Json.parse(b) match {
            case l : List[_] => l.map(Lfg.obj).map(g => (Lfg.str(g.get("id")), Lfg.str(g.get("name")))).filter(_._1.nonEmpty)
            case _ => Nil
        })
    }

    val words = Set("lfg-server", "lfg-servers", "bot-profile", "bot-account")

    // a server the bot is in, by ID, name or "home" (the site's own)
    def find(who : String) : Option[(String, String)] = {
        val ss = servers()
        if (who.equalsIgnoreCase("home")) DiscordBot.guild.map(g => ss.find(_._1 == g).getOrElse((g, "the site's own server")))
        else ss.find(_._1 == who).orElse(ss.find(_._2.equalsIgnoreCase(who)))
    }

    def png(url : String, what : String) : Either[String, String] = try {
        val r = DiscordBot.client.send(java.net.http.HttpRequest.newBuilder(java.net.URI.create(url)).timeout(java.time.Duration.ofSeconds(15)).GET().build(),
            java.net.http.HttpResponse.BodyHandlers.ofByteArray())
        if (r.statusCode / 100 == 2) Right("data:image/png;base64," + java.util.Base64.getEncoder.encodeToString(r.body))
        else Left("Discord answered " + r.statusCode + " for " + what)
    } catch { case e : Exception => Left("couldn't fetch " + what + ": " + e.getMessage) }

    // a picture for the bot: a file in webp2/lfg/webhooks/, "current", "icon <server>" or "like <webhook>", a webhook's own picture in
    // the server given (bot-profile's, else the site's own), several of that name taking the first with a picture (2026-12-18, Garrett:
    // the bot, nicknamed Command Warren at home, kept its own picture, not the Command Warren webhook's)
    def picture(a : String, guild : Option[String] = None) : Either[String, String] =
        if (a.startsWith("like "))
            guild.orElse(DiscordBot.guild).toRight("no server to look in").flatMap(g => DiscordServer.webhooks(g)).flatMap { ww =>
                val v = a.drop(5).trim
                ww.find(_.id == v).orElse(ww.filter(w => DiscordServer.norm(w.name) == DiscordServer.norm(v)).sortBy(_.avatarHash.isEmpty).headOption)
                    .toRight("no webhook called " + v).flatMap(DiscordServer.avatarOf)
            }
        else if (a == "current")
            DiscordServer.call("GET", "/users/@me").flatMap { b =>
                val me = Lfg.obj(Json.parse(b))
                val (id, hash) = (Lfg.str(me.get("id")), Lfg.str(me.get("avatar")))
                if (hash.isEmpty) Left("the bot has no picture of its own") else png("https://cdn.discordapp.com/avatars/" + id + "/" + hash + ".png?size=512", "the bot's picture")
            }
        else if (a.startsWith("icon "))
            find(a.drop(5).trim) match {
                case None => Left("the bot isn't in a server named " + a.drop(5).trim)
                case Some((id, name)) => DiscordServer.call("GET", "/guilds/" + id).flatMap { b =>
                    val hash = Lfg.str(Lfg.obj(Json.parse(b)).get("icon"))
                    if (hash.isEmpty) Left(name + " has no icon") else png("https://cdn.discordapp.com/icons/" + id + "/" + hash + ".png?size=512", name + "'s icon")
                }
            }
        else DiscordServer.avatar(a)

    def options(rest : String) : (String, Map[String, String]) = {
        val parts = rest.split("\\|").toList.map(_.trim)
        (parts.head, parts.drop(1).map(o => o.split(" ", 2).toList match { case k :: v :: Nil => k -> v.trim ; case k :: Nil => k -> "" ; case _ => "" -> "" }).toMap)
    }

    def change(w : String, rest : String) : String = w match {
        case "lfg-servers" =>
            val g = all()
            val ss = servers()
            if (ss.isEmpty) "the bot is in no server, or there is no bot"
            else ss.map { case (id, n) =>
                n + " (" + id + "): " + (if (DiscordBot.guild.contains(id)) "the site's own server" else g.get(id).map(x => x.commands.map(c => "/" + x.named(c) + (if (x.named(c) != c) " (/" + c + ")" else "")).mkString(", ") + (if (x.role.nonEmpty) ", role " + x.role else "")).getOrElse("no LFG commands"))
            }.mkString("; ")
        case "lfg-server" =>
            val (who, what) = rest.split(" -> ", 2).toList match {
                case a :: b :: Nil => (a.trim, b.trim)
                case a :: Nil if a.trim.endsWith(" off") => (a.trim.stripSuffix(" off").trim, "off")
                case _ => ("", "")
            }
            if (who.isEmpty || what.isEmpty)
                return "not done: lfg-server <server ID or name> -> <command>[, ...] [| role <role name>], or lfg-server <server> off"
            val ss = servers()
            val found = ss.find(_._1 == who).orElse(ss.find(_._2.equalsIgnoreCase(who))).orElse(if (Tournament.isDiscordId(who)) Some((who, "")) else None)
            found match {
                case None => "not done: the bot isn't in a server named " + who + " (lfg-servers lists them); invite it there first"
                case Some((id, _)) if DiscordBot.guild.contains(id) => "not done: that is the site's own server, which has every LFG command"
                case Some((id, name)) =>
                    val parts = what.split("\\|").toList.map(_.trim)
                    // "northgard as ngul": the command shown as /ngul in that server
                    val ee = if (parts.head == "off") List("off" -> None) else parts.head.split(',').toList.map(_.trim).filter(_.nonEmpty).map(_.split(" as ", 2).toList.map(_.trim.stripPrefix("/")) match {
                        case a :: b :: Nil if b.nonEmpty => a -> Some(b.toLowerCase)
                        case l => l.head -> None
                    })
                    val cc = ee.map(_._1)
                    val unknown = cc.filter(c => c != "off" && !Lfg.kinds.exists(_.command == c))
                    val bad = ee.flatMap(_._2).filter(n => !n.matches("[a-z0-9_-]{1,32}") || BotCommands.all.exists(_.name == n) || Lfg.kinds.exists(k => k.command == n && !cc.contains(n)))
                    val role = parts.drop(1).collectFirst { case r if r.startsWith("role ") => r.drop(5).trim.stripPrefix("@") }.getOrElse("")
                    if (unknown.nonEmpty)
                        "not done: no LFG command " + unknown.mkString(", ") + " (" + Lfg.kinds.map("/" + _.command).distinct.mkString(", ") + ")"
                    else if (bad.nonEmpty)
                        "not done: " + bad.mkString(", ") + " can't be a command's name there (lower case letters, digits, - and _, and not another command's)"
                    else {
                        Files.createDirectories(TurnPings.dir)
                        Ranking.append(file, row(Ranking.now(), id, ee.map { case (c, n) => c + n.map("=" + _).getOrElse("") }.mkString(","), role, name))
                        val sites = cc.filter(_ != "off").flatMap(c => Lfg.kinds.filter(_.command == c)).map(_.meta).distinct.map(m => m + " games on " + Sites.forMeta(m).map(_.host).getOrElse("the main site (no separate site shows them)"))
                        (if (cc == List("off")) "removed" else "set: " + ee.map { case (c, n) => "/" + n.getOrElse(c) + n.map(_ => " (/" + c + ")").getOrElse("") }.mkString(", ") + (if (sites.nonEmpty) "; " + sites.mkString(", ") else "")) + "; " + Lfg.register()
                    }
            }
        case "bot-profile" =>
            val (who, opts) = options(rest)
            if (who.isEmpty || (opts.get("nick").isEmpty && opts.get("avatar").isEmpty))
                return "not done: bot-profile <server ID or name, or home> | nick <name> [| avatar <file>.png, current, icon <server> or like <webhook>]"
            find(who) match {
                case None => "not done: the bot isn't in a server named " + who + " (lfg-servers lists them)"
                case Some((id, name)) =>
                    val nick = opts.get("nick").map(n => if (n == "off" || n.isEmpty) Right("null") else if (n.length > 32) Left("a nickname is at most 32 characters") else Right(Tournament.json(n)))
                    val pic = opts.get("avatar").map(a => if (a == "off" || a.isEmpty) Right("null") else picture(a, Some(id)).map(Tournament.json))
                    (nick.toList ++ pic.toList).collectFirst { case Left(e) => e } match {
                        case Some(e) => "not done: " + e
                        case None =>
                            val body = (nick.map("\"nick\":" + _.toOption.get).toList ++ pic.map("\"avatar\":" + _.toOption.get).toList).mkString("{", ",", "}")
                            DiscordServer.call("PATCH", "/guilds/" + id + "/members/@me", body) match {
                                case Right(_) => "set in " + name + ": " + opts.filter(o => o._1 == "nick" || o._1 == "avatar").map { case (k, v) => k + " " + v }.mkString(", ")
                                case Left(e) => "not done: " + e
                            }
                    }
            }
        case "bot-account" =>
            val (_, opts) = options("| " + rest.stripPrefix("|"))
            if (opts.get("name").isEmpty && opts.get("avatar").isEmpty)
                return "not done: bot-account | name <name> [| avatar <file>.png, current or icon <server>]"
            val name = opts.get("name").map(n => if (n.length < 2 || n.length > 32) Left("a name is 2 to 32 characters") else if (n.toLowerCase.contains("discord") || n.toLowerCase.contains("clyde")) Left("a name can't hold \"discord\" or \"clyde\"") else Right(Tournament.json(n)))
            val pic = opts.get("avatar").map(a => if (a == "off" || a.isEmpty) Right("null") else picture(a).map(Tournament.json))
            (name.toList ++ pic.toList).collectFirst { case Left(e) => e } match {
                case Some(e) => "not done: " + e
                case None =>
                    val body = (name.map("\"username\":" + _.toOption.get).toList ++ pic.map("\"avatar\":" + _.toOption.get).toList).mkString("{", ",", "}")
                    DiscordServer.call("PATCH", "/users/@me", body) match {
                        case Right(_) => "set: " + opts.filter(o => o._1 == "name" || o._1 == "avatar").map { case (k, v) => k + " " + v }.mkString(", ")
                        case Left(e) => "not done: " + e
                    }
            }
        case _ => "not done"
    }
}
