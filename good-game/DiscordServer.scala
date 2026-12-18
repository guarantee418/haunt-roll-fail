package hrf.gg

import java.nio.charset.StandardCharsets.UTF_8

// DISCORD SERVER ROLES AND CHANNELS (asked for on 2026-11-24): the owner manages the Discord server's roles and channels through the
// bot, by committing tournament changes (tournament-changes/<name>.txt in hrf-games, Tournament.change, applied by Backup.scala), so a
// Claude session, which can't reach Discord, can do it for them. The bot needs Manage Roles and Manage Channels; a role it creates or
// gives must sit below the bot's own role. On purpose there is no delete, no kick or ban, and a role is never given any server
// permission (created with none): only names, colors, who sees a channel and who may write in it. Every request carries an audit log
// reason, so the server's audit log shows them. A name is matched without regard to case (a text channel's also with its spaces as
// dashes, as Discord writes them); a user or channel ID, or a <@...>, <#...> or <@&...> mention, works in place of any name.
//
//   roles                                     lists the roles, highest first: name, ID, color, members shown apart, mentionable
//   role <name> [| color #rrggbb] [| hoist] [| mentionable] [| plain] [| top]
//                                             creates the role, or changes one of that name (hoist: its members are shown apart;
//                                             plain: neither hoisted nor mentionable; top: moved right under the bot's own highest
//                                             role, so its color shows over the member's other roles: the Tournament Champion's gold,
//                                             2026-12-16)
//   rename-role <name> -> <new name>
//   give-role <user> -> <role>                a user ID, a mention, a username or display name the bot finds, or a ranking name
//   take-role <user> -> <role>                with a Discord (Tournament.discordId)
//   merge-role <role> -> <role>               gives everyone holding the first role the second and takes the first off them; the first
//                                             role stays, to be deleted in Discord (2026-11-25)
//   channels                                  lists the categories and their channels: type, name, ID, who may see or write
//   category <name> [| private] [| see <role>, ...] [| read-only <role>, ...]
//   channel <name> [| in <category>] [| text | voice | forum | announcement | stage] [| topic <text>] [| private]
//           [| see <role>, ...] [| read-only <role>, ...] [| synced]
//                                             creates the channel (text by default), or changes the one of that name (in that category,
//                                             if given): private hides it from @everyone, see lets those roles see it (and write),
//                                             read-only lets them see it but not write; a new channel with none of those takes its
//                                             category's permissions, as does one changed with "synced". The bot always keeps seeing
//                                             and writing in a channel it makes private. Given any of private, see or read-only, the
//                                             channel's permissions become exactly those (and the bot's), else they are left as they are
//   rename-channel <name> -> <new name>       a category too
//   move-channel <name> -> <category>         "-> none" takes it out of its category
//   order <category> -> <channel>, <channel>, ...
//                                             puts the category's channels in that order, top first; those left out follow, as they were;
//                                             "order none -> ..." orders the channels in no category
//   channels, rename-channel, move-channel and order take "| server <name or ID>" to act in another server the bot is in
//   move-category <category> -> above|below <category>
//                                             moves a category among the others (2026-12-05: Arcs above Company of Heroes)
//
// WEBHOOKS (2026-11-24, asked for as "thematic webhooks for Pincer and CoH that the Cobbler bot can manage", like Northgard's Huginn
// and Muninn): the bot makes a channel's webhook with a name and avatar of its own, and can hand its URL straight to a turns channel
// (TurnPings.slots), so nobody copies a webhook URL by hand. Needs Manage Webhooks. A webhook's URL holds its token: no result shows it.
//   webhooks                                  lists the server's webhooks: name, channel, ID, whether the bot made it, the turns
//                                             channel it is set as
//   make-webhook <name> | in <channel> [| avatar <file> | like <webhook>] [| for <turns channel> [| new games]]
//                                             (with like, in may be left out: the new one goes in that webhook's channel)
//                                             makes the channel's webhook, or renames and gives the avatar to the one of that name
//                                             the bot made there (one made by hand is left alone and a new one made beside it, so it
//                                             can carry buttons; 2026-12-16); like copies another webhook's picture; new games (with a
//                                             turns channel) keeps the running games on the webhook before (TurnPings.setHook); for
//                                             royal-claim sets it as the tournament's announcements webhook (Tournament.webhook); for
//                                             forum as the tables' threads webhook (Tournament.forumWebhook), keeping their threads, and
//                                             with no in and no like it goes in the channel of the forum webhook set now (2026-12-17: the
//                                             tables' turn pings had no link button, as that webhook was made by hand); avatar is a picture in webp2/lfg/webhooks/ (made by tools/webhook-avatars.py:
//                                             drummer-boy.png, field-wireless.png, the-major.png, herald-of-olympus.png); for sets it as turns, nort-turns,
//                                             pincer-turns, tactics-turns, cyclades-turns or arcs-turns, as that change would (only a webhook Discord gives the bot the token of), or
//                                             general, the General Announcements webhook, or nort-announcements, pincer-announcements,
//                                             coh-announcements, cyclades-announcements, arcs-announcements, a game's update webhook (Announce.scala)
//   ... | server <name or ID>               webhooks, make-webhook, rename-webhook and test-ping in another server the bot is in
//                                             (2026-12-16: make-webhook The Major | server Bad Crow Games | in <forum> | like <webhook> |
//                                             for tactics-site-turns | new games); needs Manage Webhooks there
//   rename-webhook <name> -> <new name> [| avatar <file>]
//                                             (in any channel; its ID works in place of its name)
//   test-ping <turns channel> [| role <role>] [| text <text>]
//                                             posts a new thread, "Test ping", through that turns channel's webhook, mentioning the
//                                             role (2026-11-24, asked for to try the new webhooks); a forum's thread, else the channel
//
// ONBOARDING (2026-11-27, asked for: "add all of the games ... so new members are asked about every game ... not 5 yes/nos ... pick
// what games/roles they would like ... spectator ... required to select at least one thing"): Discord's own Onboarding questions, which a
// new member answers on joining (Server Settings, Onboarding). Needs Manage Server and Manage Roles.
//   onboarding                                lists the questions: title, whether one pick or several, required, and each answer's
//                                             roles and channels; then the default channels, and whether onboarding is on
//   onboarding-question <title> | <answer> = <role>[, <role>] [= <emoji> [= <description>]] | ... [| single] [| optional]
//                                             puts that question first among the onboarding questions (several picks and required,
//                                             unless single or optional), its answers giving those roles; the emoji a Unicode one, the
//                                             name of one of the server's, clan:<clan> (the clan's emoji, as the LFG posts find it) or
//                                             faction:<short name> (a Root faction's, as the turn pings find it: faction:MC the cat); it takes the place of a question of that title, and of every
//                                             question whose answers give only roles among its own or roles since deleted (the yes/no
//                                             question for each game)
//   onboarding-remove <title>                 takes that question out of onboarding
//   onboarding-channels <answer> -> <channel or category>, ...
//                                             the channels (a category: all of it) that answer adds to the member's channel list, in
//                                             place of those it added (none: "-> none"); every answer of that title in any question.
//                                             With onboarding on, a channel neither default nor added by an answer is listed only
//                                             under Suggested, even to members who can see it (2026-12-16: the Company of Heroes and
//                                             Arcs categories, private to their roles, which can't be default channels)
//
// THE BOT'S COMMANDS IN A CHANNEL (2026-12-16, asked for: Bad Crow Games' players couldn't use the bot in its game threads). A member
// uses a bot's slash commands in a channel, and its threads, only with Use Application Commands there, and only where the server's
// Integrations page (Server Settings, Integrations, the bot) lets them; a bot can read that page's settings but never change them.
//   commands-access <channel> [| server <name or ID>]
//                                             says, for that channel (a forum's threads follow the forum), whether @everyone and each
//                                             role with an overwrite there may use application commands and send in threads, and what
//                                             the Integrations page allows: the bot's commands in all channels or only some, for
//                                             @everyone or only some roles, and any command set apart
//   allow-commands <channel or category> [| role <role>] [| server <name or ID>]
//                                             lets @everyone (or that role) use application commands there, a category's channels
//                                             too: one overwrite each, the others left as they are (Use Application Commands added to
//                                             its allows and taken from its denies); roles that still deny it are listed. Needs Manage
//                                             Roles in the channel. It can't change the Integrations page, which it reports.
object DiscordServer {
    def api = sys.props.getOrElse("hrf.discord.api", "https://discord.com/api/v10")

    // permission bits
    val View = 1L << 10
    val Send = 1L << 11
    val Connect = 1L << 20
    val Speak = 1L << 21
    val PublicThreads = 1L << 35
    val PrivateThreads = 1L << 36
    val SendInThreads = 1L << 38
    val UseCommands = 1L << 31
    val Write = Send | Speak | PublicThreads | PrivateThreads | SendInThreads
    val ReadOnlyDeny = Write
    val SeeAllow = View | Connect | Write

    val types = Map("text" -> 0, "voice" -> 2, "category" -> 4, "announcement" -> 5, "stage" -> 13, "forum" -> 15)
    def typeName(t : Int) = types.find(_._2 == t).map(_._1).getOrElse("type " + t)

    // a request with the bot's token and an audit log reason: Right(body), or Left(what Discord said)
    def call(method : String, path : String, body : String = "") : Either[String, String] = DiscordBot.token match {
        case None => Left("no Discord bot (the bot change)")
        case Some(t) =>
            val b = java.net.http.HttpRequest.newBuilder(java.net.URI.create(api + path)).timeout(java.time.Duration.ofSeconds(15))
                .header("Authorization", "Bot " + t)
                .header("X-Audit-Log-Reason", "HRF server change")
            if (body.nonEmpty)
                b.header("Content-Type", "application/json").method(method, java.net.http.HttpRequest.BodyPublishers.ofString(body, UTF_8))
            else
                b.method(method, java.net.http.HttpRequest.BodyPublishers.noBody())
            val request = b.build()
            try {
                var r = DiscordBot.client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
                var tries = 0
                while (r.statusCode == 429 && tries < 3) {
                    val wait = "\"retry_after\"\\s*:\\s*([0-9.]+)".r.findFirstMatchIn(r.body).flatMap(_.group(1).toDoubleOption).getOrElse(2.0)
                    Thread.sleep((wait.min(10.0) * 1000).toLong + 250)
                    r = DiscordBot.client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
                    tries += 1
                }
                if (r.statusCode / 100 == 2)
                    Right(r.body)
                else {
                    val message = obj(r.body).get("message").collect { case s : String => s }.getOrElse(r.body.take(200))
                    val hint = r.statusCode match {
                        case 403 => " (the bot lacks a permission, Manage Webhooks for a webhook, or the role is above the bot's own role)"
                        case _ => ""
                    }
                    Left("Discord answered " + r.statusCode + ": " + message + hint)
                }
            }
            catch {
                case e : Exception => Left("Discord couldn't be asked: " + e.getMessage)
            }
    }

    def obj(body : String) : Map[String, Any] = try Json.parse(body) match {
        case m : Map[_, _] => m.asInstanceOf[Map[String, Any]]
        case _ => Map()
    } catch { case _ : Exception => Map() }

    def list(body : String) : List[Map[String, Any]] = try Json.parse(body) match {
        case l : List[_] => l.collect { case m : Map[_, _] => m.asInstanceOf[Map[String, Any]] }
        case _ => Nil
    } catch { case _ : Exception => Nil }

    def str(m : Map[String, Any], k : String) = m.get(k).collect { case s : String => s }.getOrElse("")
    def num(m : Map[String, Any], k : String) = m.get(k).collect { case s : String => s.toLongOption.getOrElse(0L) }.getOrElse(0L)
    def bool(m : Map[String, Any], k : String) = m.get(k).contains(true)

    case class Role(id : String, name : String, color : Long, position : Long, hoist : Boolean, mentionable : Boolean, managed : Boolean, permissions : Long)
    case class Overwrite(id : String, kind : Int, allow : Long, deny : Long)
    case class Channel(id : String, name : String, kind : Int, parent : String, position : Long, overwrites : List[Overwrite])

    def roles(g : String) : Either[String, List[Role]] = call("GET", "/guilds/" + g + "/roles").map(b => list(b).map(m =>
        Role(str(m, "id"), str(m, "name"), num(m, "color"), num(m, "position"), bool(m, "hoist"), bool(m, "mentionable"), bool(m, "managed"), num(m, "permissions"))))

    def channels(g : String) : Either[String, List[Channel]] = call("GET", "/guilds/" + g + "/channels").map(b => list(b).map { m =>
        val ow = m.get("permission_overwrites").collect { case l : List[_] => l.collect { case o : Map[_, _] =>
            val oo = o.asInstanceOf[Map[String, Any]]
            Overwrite(str(oo, "id"), num(oo, "type").toInt, num(oo, "allow"), num(oo, "deny"))
        } }.getOrElse(Nil)
        Channel(str(m, "id"), str(m, "name"), num(m, "type").toInt, str(m, "parent_id"), num(m, "position"), ow)
    })

    def me : Either[String, String] = call("GET", "/users/@me").map(b => str(obj(b), "id"))

    def idIn(v : String) : Option[String] = {
        val s = v.trim.stripPrefix("<").stripSuffix(">").stripPrefix("@&").stripPrefix("@!").stripPrefix("@").stripPrefix("#")
        Some(s).filter(Tournament.isDiscordId)
    }

    def norm(s : String) = s.trim.toLowerCase
    def dashed(s : String) = norm(s).replaceAll("\\s+", "-")

    def findRole(rr : List[Role], v : String) : Either[String, Role] =
        idIn(v).flatMap(id => rr.find(_.id == id)).map(Right(_)).getOrElse {
            val n = norm(v.stripPrefix("@"))
            rr.filter(r => norm(r.name) == n || (n == "everyone" && r.name == "@everyone")) match {
                case r :: Nil => Right(r)
                case Nil => Left("no role called " + v)
                case l => Left(l.size + " roles are called " + v + "; give its ID (roles lists them)")
            }
        }

    def findChannel(cc : List[Channel], v : String, kinds : Int => Boolean = _ => true) : Either[String, Channel] =
        idIn(v).flatMap(id => cc.find(_.id == id)).map(Right(_)).getOrElse {
            val n = norm(v.stripPrefix("#"))
            cc.filter(c => kinds(c.kind) && (norm(c.name) == n || norm(c.name) == dashed(n))) match {
                case c :: Nil => Right(c)
                case Nil => Left("no channel called " + v)
                case l => Left(l.size + " channels are called " + v + "; give its ID (channels lists them)")
            }
        }

    def color(c : Long) = if (c == 0) "no color" else "#%06x".format(c)

    // a change's options, after its name: "name | key value | flag"
    def split(rest : String) : (String, List[(String, String)]) = rest.split("\\|").toList.map(_.trim) match {
        case name :: opts => (name, opts.filter(_.nonEmpty).map(o => (o.takeWhile(_ != ' ').toLowerCase, o.dropWhile(_ != ' ').trim)))
        case Nil => ("", Nil)
    }

    def names(v : String) = v.split(",").toList.map(_.trim).filter(_.nonEmpty)

    // "| server <name or ID>" on webhooks, make-webhook, rename-webhook and test-ping: another server the bot is in (LfgGuests.servers;
    // 2026-12-16, asked for: a bot-made webhook in Bad Crow Games' forum, so its turn pings carry the seat link button), and on
    // channels, rename-channel, move-channel and order (the same day: renaming and reordering Bad Crow's LFG channel and forum, the
    // bot a moderator there); the other changes act on the site's own server only
    // (and roles and role: making a role in another server, 2026-12-16, Bad Crow Games' self-assigned ping role for /coh, SelfRoles.scala)
    val elsewhere = Set("webhooks", "make-webhook", "rename-webhook", "test-ping", "channels", "rename-channel", "move-channel", "order", "commands-access", "allow-commands", "roles", "role")

    def serverOf(rest : String) : Either[String, (Option[String], String)] = {
        val parts = rest.split("\\|").toList
        parts.zipWithIndex.drop(1).find(_._1.trim.toLowerCase.startsWith("server ")) match {
            case None => Right((None, rest))
            case Some((p, i)) =>
                val who = p.trim.drop("server ".length).trim
                val ss = LfgGuests.servers()
                ss.find(_._1 == who).orElse(ss.find(_._2.equalsIgnoreCase(who))) match {
                    case None => Left("the bot isn't in a server named " + who + " (lfg-servers lists them)")
                    case Some((id, _)) => Right((Some(id), parts.patch(i, Nil, 1).mkString("|")))
                }
        }
    }

    def change(word : String, rest0 : String) : String = (if (elsewhere.contains(word)) serverOf(rest0) else Right((None, rest0))) match {
        case Left(e) => "not done: " + e
        case Right((other, rest)) => change(word, rest, other)
    }

    def change(word : String, rest : String, other : Option[String]) : String = other.orElse(DiscordBot.guild) match {
        case None => "not done: no Discord server known (a webhook, or the guild change)"
        case Some(g) => (word match {
            case "roles" => listRoles(g)
            case "role" => role(g, rest)
            case "rename-role" => arrow(rest).flatMap { case (a, b) => roles(g).flatMap(findRole(_, a)).flatMap(r =>
                call("PATCH", "/guilds/" + g + "/roles/" + r.id, "{\"name\":" + Tournament.json(b) + "}").map(_ => "renamed")) }
            case "give-role" => member(g, rest, "PUT").map(_ => "given")
            case "take-role" => member(g, rest, "DELETE").map(_ => "taken")
            case "merge-role" => mergeRole(g, rest)
            case "channels" => listChannels(g)
            case "category" => channel(g, rest, true)
            case "channel" => channel(g, rest, false)
            case "rename-channel" => arrow(rest).flatMap { case (a, b) => channels(g).flatMap(findChannel(_, a)).flatMap(c =>
                call("PATCH", "/channels/" + c.id, "{\"name\":" + Tournament.json(b) + "}").map(_ => "renamed")) }
            case "order" => order(g, rest)
            case "move-category" => moveCategory(g, rest)
            case "onboarding" => listOnboarding(g)
            case "onboarding-question" => onboardingQuestion(g, rest)
            case "onboarding-remove" => onboarding(g).flatMap { o =>
                o.questions.filter(q => norm(q.title) == norm(rest)) match {
                    case Nil => Left("no onboarding question called " + rest)
                    case l => call("PUT", "/guilds/" + g + "/onboarding", writeOnboarding(o.copy(questions = o.questions.filterNot(l.contains)))).map(_ => "removed")
                }
            }
            case "onboarding-channels" => onboardingChannels(g, rest)
            case "commands-access" => commandsAccess(g, rest)
            case "allow-commands" => allowCommands(g, rest)
            case "webhooks" => listWebhooks(g)
            case "make-webhook" => makeWebhook(g, rest)
            case "test-ping" => testPing(g, rest)
            // (| avatar <file> gives it a picture too; 2026-11-27, Field Wireless made The Major)
            case "rename-webhook" => { val (r, opts) = split(rest) ; arrow(r).flatMap { case (a, b) => for {
                picture <- opts.find(_._1 == "avatar") match { case None => Right(None) ; case Some((_, f)) => avatar(f).map(Some(_)) }
                w <- webhooks(g).flatMap(findWebhook(_, a))
                _ <- call("PATCH", "/webhooks/" + w.id, ("\"name\":" + Tournament.json(b) :: picture.map(p => "\"avatar\":" + Tournament.json(p)).toList).mkString("{", ",", "}"))
            } yield "renamed" + (if (picture.nonEmpty) ", with its avatar" else "") } }
            case "move-channel" => arrow(rest).flatMap { case (a, b) => channels(g).flatMap { cc =>
                findChannel(cc, a, _ != 4).flatMap { c =>
                    (if (norm(b) == "none") Right(None) else findChannel(cc, b, _ == 4).map(Some(_))).flatMap { p =>
                        call("PATCH", "/channels/" + c.id, "{\"parent_id\":" + p.map(x => Tournament.json(x.id)).getOrElse("null") + "}")
                            .map(_ => p.map("moved to " + _.name).getOrElse("taken out of its category"))
                    }
                }
            } }
        }).fold("not done: " + _, x => x)
    }

    // Discord sorts a category's channels by position (voice channels after the others), so the ones named get 0, 1, 2, ... and the
    // others the positions after them, all sent at once (Modify Guild Channel Positions)
    def order(g : String, rest : String) : Either[String, String] = arrow(rest).flatMap { case (k, l) =>
        channels(g).flatMap { cc =>
            (if (norm(k) == "none") Right(("", "no category")) else findChannel(cc, k, _ == 4).map(c => (c.id, c.name))).flatMap { case (cat, catName) =>
                val in = cc.filter(c => c.kind != 4 && c.parent == cat)
                names(l).map(n => findChannel(in, n)).collectFirst { case Left(e) => Left(e + " in " + catName) }.getOrElse {
                    val named = names(l).map(n => findChannel(in, n).toOption.get).distinctBy(_.id)
                    val all = named ++ in.filterNot(c => named.exists(_.id == c.id)).sortBy(_.position)
                    call("PATCH", "/guilds/" + g + "/channels", all.zipWithIndex.map { case (c, i) => "{\"id\":" + Tournament.json(c.id) + ",\"position\":" + i + "}" }.mkString("[", ",", "]"))
                        .map(_ => "ordered: " + all.map(_.name).mkString(", "))
                }
            }
        }
    }

    // the categories, by position, with the one moved taken out and put back just above or below the other, numbered 0, 1, 2, ...
    def moveCategory(g : String, rest : String) : Either[String, String] = arrow(rest).flatMap { case (a, b) =>
        val (where, other) = b.split(" ", 2).toList match {
            case w :: o :: Nil if Set("above", "below").contains(w.toLowerCase) => (w.toLowerCase, o.trim)
            case _ => ("", "")
        }
        if (where == "") Left("<category> -> above|below <category>") else channels(g).flatMap { cc =>
            findChannel(cc, a, _ == 4).flatMap { c => findChannel(cc, other, _ == 4).flatMap { o =>
                if (c.id == o.id) Left("the same category") else {
                    val others = cc.filter(_.kind == 4).sortBy(_.position).filterNot(_.id == c.id)
                    val i = others.indexWhere(_.id == o.id) + (if (where == "below") 1 else 0)
                    val all = others.take(i) ++ List(c) ++ others.drop(i)
                    call("PATCH", "/guilds/" + g + "/channels", all.zipWithIndex.map { case (k, n) => "{\"id\":" + Tournament.json(k.id) + ",\"position\":" + n + "}" }.mkString("[", ",", "]"))
                        .map(_ => "categories: " + all.map(_.name).mkString(", "))
                }
            } }
        }
    }

    def arrow(rest : String) : Either[String, (String, String)] = rest.split(" -> ").toList.map(_.trim) match {
        case a :: b :: Nil if a.nonEmpty && b.nonEmpty => Right((a, b))
        case _ => Left("<name> -> <name>")
    }

    def listRoles(g : String) : Either[String, String] = roles(g).map(_.sortBy(-_.position).map { r =>
        r.name + " (" + r.id + "): " + color(r.color) + (if (r.hoist) ", shown apart" else "") + (if (r.mentionable) ", mentionable" else "") + (if (r.managed) ", a bot's or integration's" else "")
    }.mkString("\n", "\n", ""))

    def role(g : String, rest : String) : Either[String, String] = {
        val (name, opts) = split(rest)
        if (name.isEmpty) return Left("role <name> [| color #rrggbb] [| hoist] [| mentionable] [| plain] [| top]")
        val bad = opts.map(_._1).filterNot(Set("color", "colour", "hoist", "mentionable", "plain", "top"))
        if (bad.nonEmpty) return Left("not an option: " + bad.mkString(", "))
        val c = opts.find(o => o._1 == "color" || o._1 == "colour").map(_._2.stripPrefix("#"))
        if (c.exists(x => x.length != 6 || !x.forall(ch => "0123456789abcdefABCDEF".contains(ch)))) return Left("a color is #rrggbb")
        val fields =
            c.map(x => "\"color\":" + java.lang.Long.parseLong(x, 16)).toList ++
            (if (opts.exists(_._1 == "plain")) List("\"hoist\":false", "\"mentionable\":false") else Nil) ++
            (if (opts.exists(_._1 == "hoist")) List("\"hoist\":true") else Nil) ++
            (if (opts.exists(_._1 == "mentionable")) List("\"mentionable\":true") else Nil)
        val made = roles(g).flatMap { rr =>
            rr.filter(r => norm(r.name) == norm(name)) match {
                case Nil =>
                    call("POST", "/guilds/" + g + "/roles", ("\"name\":" + Tournament.json(name) :: "\"permissions\":\"0\"" :: fields).mkString("{", ",", "}"))
                        .map(b => (str(obj(b), "id"), "created (" + str(obj(b), "id") + ")"))
                case r :: Nil if r.managed => Left("that role belongs to a bot or integration")
                case r :: Nil if fields.isEmpty => Right((r.id, "already there (" + r.id + ")"))
                case r :: Nil => call("PATCH", "/guilds/" + g + "/roles/" + r.id, fields.mkString("{", ",", "}")).map(_ => (r.id, "updated (" + r.id + ")"))
                case l => Left(l.size + " roles are called " + name)
            }
        }
        if (opts.exists(_._1 == "top"))
            made.flatMap { case (id, said) => toTop(g, id).map(p => said + ", moved to position " + p) }
        else
            made.map(_._2)
    }

    // the role moved right under the bot's own highest role (Modify Guild Role Positions), the highest a bot may place a role
    def toTop(g : String, id : String) : Either[String, Long] = for {
        bot <- me
        mine <- call("GET", "/guilds/" + g + "/members/" + bot).map(b => obj(b).get("roles").collect { case l : List[_] => l.collect { case s : String => s } }.getOrElse(Nil))
        rr <- roles(g)
        highest = rr.filter(r => mine.contains(r.id)).map(_.position).foldLeft(0L)(_ max _)
        _ <- if (highest < 2) Left("the bot has no role of its own high enough to place a role under it") else Right(())
        _ <- call("PATCH", "/guilds/" + g + "/roles", "[{\"id\":" + Tournament.json(id) + ",\"position\":" + (highest - 1) + "}]")
    } yield highest - 1

    def user(v : String) : Either[String, String] = idIn(v).map(Right(_)).getOrElse {
        Tournament.discordId(Ranking.clean(v).toLowerCase).map(Right(_)).getOrElse {
            DiscordBot.lookup(v) match {
                case DiscordBot.Found(id) => Right(id)
                case DiscordBot.NotFound => Left("no member of the server is called " + v)
                case DiscordBot.Unavailable => Left("Discord couldn't be asked about " + v)
            }
        }
    }

    // MERGE-ROLE (2026-11-25, asked for: "merge the ng spectator and the root spectator into a single spectator role"): every member
    // holding the first role is given the second and the first is taken off them; the first role itself stays (the bot deletes
    // nothing), for the owner to delete in Discord
    def mergeRole(g : String, rest : String) : Either[String, String] = arrow(rest).flatMap { case (a, b) =>
        roles(g).flatMap { rr =>
            findRole(rr, a).flatMap(from => findRole(rr, b).flatMap { into =>
                if (Seq(from, into).exists(r => r.managed || r.name == "@everyone")) Left("those roles can't be given or taken")
                else if (from.id == into.id) Left("that's the same role")
                else holders(g, from.id).map { ids =>
                    val failed = ids.filter(id => call("PUT", "/guilds/" + g + "/members/" + id + "/roles/" + into.id).flatMap(_ =>
                        call("DELETE", "/guilds/" + g + "/members/" + id + "/roles/" + from.id)).isLeft)
                    "moved " + (ids.size - failed.size) + " of " + ids.size + " members from " + from.name + " to " + into.name +
                        (if (failed.nonEmpty) " (not moved: " + failed.mkString(", ") + ")" else "") + "; delete " + from.name + " in Discord's server settings"
                }
            })
        }
    }

    // the user IDs of the members holding a role (the server's members, 1000 a page; needs the Server Members Intent)
    def holders(g : String, role : String) : Either[String, List[String]] = {
        def page(after : String, acc : List[String]) : Either[String, List[String]] =
            call("GET", "/guilds/" + g + "/members?limit=1000&after=" + after).flatMap { body =>
                Json.parse(body) match {
                    case l : List[_] =>
                        val mm = l.collect { case m : Map[_, _] => m.asInstanceOf[Map[String, Any]] }
                        val ids = mm.flatMap { m =>
                            val id = m.get("user").collect { case u : Map[_, _] => u.asInstanceOf[Map[String, Any]].get("id") }.flatten.collect { case v : String => v }
                            val has = m.get("roles").collect { case r : List[_] => r.contains(role) }.getOrElse(false)
                            id.map(_ -> has)
                        }
                        val now = acc ++ ids.filter(_._2).map(_._1)
                        if (mm.size == 1000 && ids.nonEmpty) page(ids.last._1, now) else Right(now)
                    case _ => Left("Discord didn't list the members")
                }
            }
        page("0", Nil)
    }

    // THE TOURNAMENT CHAMPION'S ROLE (2026-12-16, asked for: pivert's name gold in Discord): when a tournament crowns its champion, the
    // server's "Tournament Champion" role, if it has one (made with "role Tournament Champion | color #f5c542 | top"), goes to the new
    // champion's Discord and comes off the one before, as the name is golden on the site only until the next champion
    val championRole = "Tournament Champion"

    def crown(winner : String, before : Option[String]) : Unit = DiscordBot.guild.foreach { g =>
        new Thread(() => {
            before.filterNot(_.equalsIgnoreCase(winner)).foreach(b => member(g, b + " -> " + championRole, "DELETE"))
            val r = member(g, winner + " -> " + championRole, "PUT")
            println("tournament champion role for " + winner + ": " + r.fold("not given: " + _, _ => "given"))
        }).start()
    }

    def member(g : String, rest : String, method : String) : Either[String, String] = arrow(rest).flatMap { case (u, r) =>
        user(u).flatMap(id => roles(g).flatMap(findRole(_, r)).flatMap { role =>
            if (role.managed || role.name == "@everyone") Left("that role can't be given or taken")
            else call(method, "/guilds/" + g + "/members/" + id + "/roles/" + role.id)
        })
    }

    def listChannels(g : String) : Either[String, String] = for (rr <- roles(g) ; cc <- channels(g)) yield {
        def roleName(id : String) = rr.find(_.id == id).map(_.name).getOrElse(id)
        def access(c : Channel) = {
            val everyone = c.overwrites.find(o => o.id == g)
            val hidden = everyone.exists(o => (o.deny & View) != 0)
            val see = c.overwrites.filter(o => o.kind == 0 && o.id != g && (o.allow & View) != 0 && (o.deny & Send) == 0)
            val ro = c.overwrites.filter(o => o.kind == 0 && (o.deny & Send) != 0)
            (if (hidden) List("private") else Nil) ++
            (if (see.nonEmpty) List("seen by " + see.map(o => roleName(o.id)).mkString(", ")) else Nil) ++
            (if (ro.nonEmpty) List("read-only for " + ro.map(o => roleName(o.id)).mkString(", ")) else Nil)
        }
        def line(c : Channel, indent : String) = indent + typeName(c.kind) + " " + c.name + " (" + c.id + ")" + (access(c) match { case Nil => "" ; case l => ": " + l.mkString("; ") })
        val cats = cc.filter(_.kind == 4).sortBy(_.position)
        val loose = cc.filter(c => c.kind != 4 && c.parent.isEmpty).sortBy(c => (c.kind == 2, c.position))
        (loose.map(line(_, "")) ++ cats.flatMap(k => line(k, "") :: cc.filter(_.parent == k.id).sortBy(c => (c.kind == 2, c.position)).map(line(_, "  ")))).mkString("\n", "\n", "")
    }

    def channel(g : String, rest : String, category : Boolean) : Either[String, String] = {
        val (name, opts) = split(rest)
        if (name.isEmpty) return Left(if (category) "category <name> [| private] [| see <role>, ...] [| read-only <role>, ...]" else "channel <name> [| in <category>] [| text] [| topic <text>] [| private] [| see <role>, ...] [| read-only <role>, ...]")
        val allowed = Set("private", "see", "read-only") ++ (if (category) Nil else Set("in", "topic", "synced") ++ types.keySet - "category")
        val bad = opts.map(_._1).filterNot(allowed)
        if (bad.nonEmpty) return Left("not an option: " + bad.mkString(", "))
        val kinds = opts.map(_._1).filter(types.contains)
        if (kinds.size > 1) return Left("one type at most")
        val kind = if (category) 4 else kinds.headOption.map(types).getOrElse(0)
        val private_ = opts.exists(_._1 == "private")
        val see = opts.filter(_._1 == "see").flatMap(o => names(o._2))
        val ro = opts.filter(_._1 == "read-only").flatMap(o => names(o._2))
        val perms = private_ || see.nonEmpty || ro.nonEmpty
        val synced = opts.exists(_._1 == "synced")
        if (synced && perms) return Left("synced takes the category's permissions; give no private, see or read-only with it")
        val topic = opts.find(_._1 == "topic").map(_._2)

        for {
            rr <- roles(g)
            cc <- channels(g)
            parent <- opts.find(_._1 == "in").map(o => findChannel(cc, o._2, _ == 4).map(Some(_))).getOrElse(Right(None))
            seeRoles <- (see.map(findRole(rr, _)) ++ ro.map(findRole(rr, _))).collectFirst { case Left(e) => Left(e) }.getOrElse(Right(see.map(findRole(rr, _).toOption.get)))
            roRoles = ro.map(findRole(rr, _).toOption.get)
            _ <- if (private_ && (seeRoles ++ roRoles).exists(_.id == g)) Left("private hides it from @everyone; leave @everyone out of see and read-only") else Right(())
            bot <- if (perms) me.map(Some(_)) else Right(None)
            result <- {
                // read-only wins over see for a role given both
                val overwrites =
                    (if (private_) List(Overwrite(g, 0, 0, View)) else Nil) ++
                    seeRoles.filterNot(r => roRoles.exists(_.id == r.id)).distinctBy(_.id).map(r => Overwrite(r.id, 0, SeeAllow, 0)) ++
                    roRoles.distinctBy(_.id).map(r => Overwrite(r.id, 0, View | Connect, ReadOnlyDeny)) ++
                    bot.filter(_ => private_).map(b => Overwrite(b, 1, View | Connect | Send | SendInThreads, 0)).toList
                def owJson(l : List[Overwrite]) = l.map(o => "{\"id\":" + Tournament.json(o.id) + ",\"type\":" + o.kind + ",\"allow\":\"" + o.allow + "\",\"deny\":\"" + o.deny + "\"}").mkString("[", ",", "]")

                val existing = cc.filter(c => (if (category) c.kind == 4 else c.kind != 4) && (norm(c.name) == norm(name) || norm(c.name) == dashed(name)) && (category || parent.forall(_.id == c.parent)))
                existing match {
                    case Nil =>
                        val ow = if (perms) Some(overwrites) else parent.map(_.overwrites)
                        val fields = List("\"name\":" + Tournament.json(name), "\"type\":" + kind) ++
                            parent.map(p => "\"parent_id\":" + Tournament.json(p.id)) ++
                            topic.map(t => "\"topic\":" + Tournament.json(t)) ++
                            ow.map(l => "\"permission_overwrites\":" + owJson(l))
                        call("POST", "/guilds/" + g + "/channels", fields.mkString("{", ",", "}")).map(b => "created " + typeName(kind) + " " + str(obj(b), "name") + " (" + str(obj(b), "id") + ")" + parent.map(" in " + _.name).getOrElse(""))
                    case c :: Nil =>
                        if (kinds.nonEmpty && kind != c.kind) Left("it is a " + typeName(c.kind) + " channel; Discord changes a type only between text and announcement in the app")
                        else {
                            val fields =
                                topic.map(t => "\"topic\":" + Tournament.json(t)).toList ++
                                (if (perms) List("\"permission_overwrites\":" + owJson(overwrites)) else Nil) ++
                                (if (synced) cc.find(_.id == c.parent).map(p => "\"permission_overwrites\":" + owJson(p.overwrites)).toList else Nil)
                            if (synced && c.parent.isEmpty) Left("it is in no category to take permissions from")
                            else if (fields.isEmpty) Right("already there (" + c.id + ")")
                            else call("PATCH", "/channels/" + c.id, fields.mkString("{", ",", "}")).map(_ => "updated " + c.name + " (" + c.id + ")")
                        }
                    case l => Left(l.size + " channels are called " + name + "; add | in <category>, or use its ID with rename-channel and move-channel")
                }
            }
        } yield result
    }

    def application : Either[String, String] = call("GET", "/oauth2/applications/@me").map(b => str(obj(b), "id")).filterOrElse(_.nonEmpty, "no application")

    def yesNo(b : Boolean) = if (b) "yes" else "no"

    // what an overwrite says about a permission: allowed, denied or left to the roles
    def says(o : Overwrite, bit : Long) = if ((o.deny & bit) != 0) "denied" else if ((o.allow & bit) != 0) "allowed" else "not set"

    def commandsAccess(g : String, rest : String) : Either[String, String] = for {
        rr <- roles(g)
        cc <- channels(g)
        c <- findChannel(cc, split(rest)._1)
        app <- application
        cmds <- call("GET", "/applications/" + app + "/commands").map(b => list(b).map(m => str(m, "id") -> str(m, "name")))
        local <- call("GET", "/applications/" + app + "/guilds/" + g + "/commands").map(b => list(b).map(m => str(m, "id") -> str(m, "name")))
        // Discord answers 404 when the Integrations page sets nothing apart
        perms <- call("GET", "/applications/" + app + "/guilds/" + g + "/commands/permissions").map(list) match {
            case Left(e) if e.contains(" 404:") => Right(Nil)
            case r => r
        }
    } yield {
        def roleName(id : String) = if (id == g) "@everyone" else rr.find(_.id == id).map(_.name).getOrElse(id)
        def chanName(id : String) = if (id == (g.toLong - 1).toString) "all channels" else cc.find(_.id == id).map("#" + _.name).getOrElse(id)
        val everyone = rr.find(_.id == g)
        val base = List(
            "@everyone in the server: application commands " + yesNo(everyone.exists(r => (r.permissions & UseCommands) != 0)) +
                ", send in threads " + yesNo(everyone.exists(r => (r.permissions & SendInThreads) != 0)))
        val parent = cc.find(_.id == c.parent)
        val synced = parent.exists(p => p.overwrites.toSet == c.overwrites.toSet)
        val here = (typeName(c.kind) + " " + c.name + parent.map(p => " in " + p.name + (if (synced) " (synced with it)" else " (not synced with it)")).getOrElse("") + ":") ::
            (c.overwrites.filter(o => ((o.allow | o.deny) & (UseCommands | SendInThreads | View)) != 0).map { o =>
                "  " + (if (o.kind == 0) roleName(o.id) else "member " + o.id) + ": application commands " + says(o, UseCommands) +
                    ", send in threads " + says(o, SendInThreads) + (if ((o.deny & View) != 0) ", can't see it" else "")
            } match { case Nil => List("  no overwrite touches application commands") ; case l => l })
        def entries(ps : Any) = ps match {
            case l : List[_] => l.collect { case m : Map[_, _] => m.asInstanceOf[Map[String, Any]] }.map { p =>
                val id = str(p, "id")
                val what = num(p, "type") match { case 1 => roleName(id) case 2 => "member " + id case 3 => chanName(id) case k => "type " + k + " " + id }
                what + (if (p.get("permission").contains(true)) " allowed" else " denied")
            }
            case _ => Nil
        }
        val names = (cmds ++ local).toMap
        val integrations = perms match {
            case Nil => List("Integrations page: nothing set apart, so the bot's commands work wherever the channel lets members use them")
            case l => "Integrations page:" :: l.map { e =>
                val id = str(e, "id")
                "  " + (if (id == app) "every command of the bot" else "/" + names.getOrElse(id, id)) + ": " + (entries(e.getOrElse("permissions", Nil)) match { case Nil => "as the bot" ; case x => x.mkString(", ") })
            }
        }
        (base ++ here ++ integrations).mkString("\n", "\n", "")
    }

    def allowCommands(g : String, rest : String) : Either[String, String] = {
        val (name, opts) = split(rest)
        val bad = opts.map(_._1).filterNot(Set("role"))
        if (name.isEmpty || bad.nonEmpty) return Left("allow-commands <channel or category> [| role <role>]")
        for {
            rr <- roles(g)
            cc <- channels(g)
            c <- findChannel(cc, name)
            role <- opts.find(_._1 == "role").map(o => findRole(rr, o._2)).getOrElse(rr.find(_.id == g).toRight("no @everyone role"))
            done <- {
                val targets = c :: (if (c.kind == 4) cc.filter(_.parent == c.id) else Nil)
                val results = targets.map { t =>
                    val o = t.overwrites.find(o => o.kind == 0 && o.id == role.id).getOrElse(Overwrite(role.id, 0, 0, 0))
                    if ((o.allow & UseCommands) != 0 && (o.deny & UseCommands) == 0) Right(t.name + " (already)")
                    else call("PUT", "/channels/" + t.id + "/permissions/" + role.id,
                        "{\"type\":0,\"allow\":\"" + (o.allow | UseCommands) + "\",\"deny\":\"" + (o.deny & ~UseCommands) + "\"}").map(_ => t.name)
                }
                val ok = results.collect { case Right(n) => n }
                results.collectFirst { case Left(e) => e } match {
                    case Some(e) => Left(e + (if (ok.nonEmpty) " (done before it: " + ok.mkString(", ") + ")" else ""))
                    case None =>
                        val still = targets.flatMap(t => t.overwrites.filter(o => o.kind == 0 && o.id != role.id && (o.deny & UseCommands) != 0)
                            .map(o => t.name + ": " + (if (o.id == g) "@everyone" else rr.find(_.id == o.id).map(_.name).getOrElse(o.id))))
                        Right("application commands allowed for " + (if (role.id == g) "@everyone" else role.name) + " in " + ok.mkString(", ") +
                            (if (still.nonEmpty) "; still denied for " + still.mkString(", ") else "") +
                            commandsAccess(g, c.id).fold(_ => "", x => "\n" + x))
                }
            }
        } yield done
    }

    case class Webhook(id : String, name : String, channel : String, token : String, application : String, kind : Int, avatarHash : String = "") {
        def url = "https://discord.com/api/webhooks/" + id + "/" + token
    }

    def webhook(m : Map[String, Any]) = Webhook(str(m, "id"), str(m, "name"), str(m, "channel_id"), str(m, "token"), str(m, "application_id"), num(m, "type").toInt, str(m, "avatar"))

    def webhooks(g : String) : Either[String, List[Webhook]] = call("GET", "/guilds/" + g + "/webhooks").map(b => list(b).map(webhook))

    def findWebhook(ww : List[Webhook], v : String) : Either[String, Webhook] =
        ww.find(_.id == v.trim).map(Right(_)).getOrElse {
            ww.filter(w => norm(w.name) == norm(v)) match {
                case w :: Nil => Right(w)
                case Nil => Left("no webhook called " + v)
                case l => Left(l.size + " webhooks are called " + v + "; give its ID (webhooks lists them)")
            }
        }

    // the turns channel a webhook is set as, by the ID in the URL kept
    def slotUsing(id : String) = TurnPings.slots.filter(s => TurnPings.hookOf(s).exists(_.split('/').contains(id))).map(_.name)

    def listWebhooks(g : String) : Either[String, String] = for {
        ww <- webhooks(g)
        cc <- channels(g)
        bot <- me
    } yield ww.sortBy(w => (cc.find(_.id == w.channel).map(_.name).getOrElse(""), w.name)).map { w =>
        w.name + " (" + w.id + ") in " + cc.find(_.id == w.channel).map(_.name).getOrElse(w.channel) +
            (if (w.application == bot) ", made by the bot" else "") +
            slotUsing(w.id).map(", set as " + _).mkString +
            Announce.using(w.id).map(", set as " + _).mkString
    }.mkString("\n") match { case "" => "no webhooks" ; case t => t }

    // the picture a webhook's avatar is made from, as Discord takes it
    def avatar(file : String) : Either[String, String] =
        if (!file.matches("[a-z0-9-]+\\.png")) Left("an avatar is a .png file name in webp2/lfg/webhooks/")
        else {
            val f = java.nio.file.Paths.get(Lfg.assets, "webp2", "lfg", "webhooks", file)
            if (!java.nio.file.Files.isRegularFile(f)) Left("no " + file + " in webp2/lfg/webhooks/")
            else Right("data:image/png;base64," + java.util.Base64.getEncoder.encodeToString(java.nio.file.Files.readAllBytes(f)))
        }

    def makeWebhook(g : String, rest : String) : Either[String, String] = {
        val (name, opts) = split(rest)
        def opt(k : String) = opts.find(_._1 == k).map(_._2)
        for {
            _ <- if (name.isEmpty || name.length > 80 || norm(name).contains("discord") || norm(name).contains("clyde")) Left("a webhook's name is 1 to 80 characters, without \"discord\" or \"clyde\"") else Right(())
            // (with like and no in, the channel of the webhook it is like: 2026-12-16, Bad Crow's forum, whose name wasn't known here)
            likeHook <- opt("like").filter(_ => opt("in").isEmpty) match {
                case None => Right(None)
                case Some(l) => webhooks(g).flatMap(findWebhook(_, l)).map(Some(_))
            }
            forum = opt("for").exists(f => forumFor(f))
            in <- opt("in").orElse(likeHook.map(_.channel)).orElse(if (forum) Tournament.forumWebhook.flatMap(Tournament.hookChannel) else None).toRight("which channel? make-webhook <name> | in <channel>")
            desk = opt("for").flatMap(Announce.desk)
            target <- opt("for").filter(f => desk.isEmpty && !royalClaim(f) && !forumFor(f)) match {
                case None => Right(None)
                case Some(s) => TurnPings.slot(s.trim).map(Some(_)).toRight("for takes " + (Announce.desks.map(_.name) ++ TurnPings.slots.map(_.name)).mkString(", "))
            }
            royal = opt("for").exists(f => royalClaim(f))
            picture <- (opt("avatar"), opt("like")) match {
                case (Some(f), _) => avatar(f.trim).map(Some(_))
                case (None, Some(l)) => webhooks(g).flatMap(findWebhook(_, l)).flatMap(avatarOf).map(Some(_))
                case _ => Right(None)
            }
            bot <- me
            cc <- channels(g)
            c <- findChannel(cc, in, k => k == 0 || k == 5 || k == 15)
            there <- call("GET", "/channels/" + c.id + "/webhooks").map(b => list(b).map(webhook))
            fields = ("\"name\":" + Tournament.json(name)) :: picture.map(p => "\"avatar\":" + Tournament.json(p)).toList
            // (only a webhook the bot made is renamed: Discord gives no one else's token; one made by hand with that name stays, and a new
            // one is made beside it, so its buttons work, Tournament.botOwned; 2026-12-16)
            made <- there.filter(w => w.kind == 1 && norm(w.name) == norm(name) && w.application == bot) match {
                case Nil => call("POST", "/channels/" + c.id + "/webhooks", fields.mkString("{", ",", "}")).map(b => ("made", webhook(obj(b))))
                case w :: Nil => call("PATCH", "/webhooks/" + w.id, fields.mkString("{", ",", "}")).map(b => ("updated", webhook(obj(b)).copy(token = w.token)))
                case l => Left(l.size + " webhooks in " + c.name + " are called " + name + "; rename one (rename-webhook <its ID> -> ...)")
            }
        } yield {
            val (what, w) = made
            what + " " + w.name + " (" + w.id + ") in " + c.name + (if (picture.nonEmpty) ", with its avatar" else "") + target.map { s =>
                if (w.token.isEmpty) "; not set as " + s.name + ": Discord didn't give the bot its URL (make one with another name)"
                else "; " + s.name + ": " + TurnPings.setHook(s, w.url + (if (opt("new").exists(_.toLowerCase == "games")) " | new games" else ""))
            }.getOrElse("") + desk.map { k => if (w.token.isEmpty) "; not set as " + k.name + ": Discord didn't give the bot its URL" else "; " + Announce.setHook(k, w.url) }.getOrElse("") +
            (if (!royal) "" else if (w.token.isEmpty) "; not set as Royal Claim: Discord didn't give the bot its URL" else "; " + Tournament.setRoyalClaim(w.url)) +
            (if (!forum) "" else if (w.token.isEmpty) "; not set as the tables' forum webhook: Discord didn't give the bot its URL" else "; " + Tournament.setForum(w.url))
        }
    }

    // make-webhook's "for royal-claim" (or root-announcements): the tournament's announcements webhook (Tournament.webhook), which also
    // posts Root's game updates as Informants; remade by the bot (2026-12-16, asked for) so the Sign up buttons can go out through it
    // make-webhook's "for forum": the tournament tables' threads webhook (Tournament.forumWebhook), whose posts carry the turn pings'
    // link button only when the bot made it (2026-12-17)
    def forumFor(f : String) = Set("forum", "tables", "tournament-tables").contains(f.trim.toLowerCase)

    def royalClaim(f : String) = Set("royal-claim", "royalclaim", "root-announcements", "root").contains(f.trim.toLowerCase)

    // a webhook's own picture, for make-webhook's "like": the remade webhook looks the same as the one it stands in for
    def avatarOf(w : Webhook) : Either[String, String] =
        if (w.avatarHash.isEmpty) Left(w.name + " has no picture of its own")
        else try {
            val r = DiscordBot.client.send(java.net.http.HttpRequest.newBuilder(java.net.URI.create("https://cdn.discordapp.com/avatars/" + w.id + "/" + w.avatarHash + ".png?size=512"))
                .timeout(java.time.Duration.ofSeconds(15)).GET().build(), java.net.http.HttpResponse.BodyHandlers.ofByteArray())
            if (r.statusCode / 100 == 2) Right("data:image/png;base64," + java.util.Base64.getEncoder.encodeToString(r.body))
            else Left("Discord answered " + r.statusCode + " for " + w.name + "'s picture")
        } catch { case e : Exception => Left("couldn't fetch " + w.name + "'s picture: " + e.getMessage) }

    def testPing(g : String, rest : String) : Either[String, String] = {
        val (name, opts) = split(rest)
        def opt(k : String) = opts.find(_._1 == k).map(_._2)
        for {
            s <- TurnPings.slot(name).toRight("test-ping takes " + TurnPings.slots.map(_.name).mkString(", "))
            url <- TurnPings.hookOf(s).toRight("no webhook set as " + s.name)
            role <- opt("role") match { case None => Right(None) ; case Some(r) => roles(g).flatMap(findRole(_, r)).map(Some(_)) }
            r <- {
                val text = role.map(r => "<@&" + r.id + "> ").getOrElse("") + opt("text").getOrElse("This is a test ping from the " + s.name + " webhook. Turn pings for these games will be posted in threads like this one.")
                def send(thread : Boolean) = {
                    val body = "{\"content\":" + Tournament.json(text.take(1900)) + ",\"allowed_mentions\":{\"parse\":[],\"roles\":[" + role.map(r => Tournament.json(r.id)).mkString + "]}" +
                        (if (thread) ",\"thread_name\":\"Test ping\"" else "") + "}"
                    val request = java.net.http.HttpRequest.newBuilder(java.net.URI.create(url + "?wait=true")).timeout(java.time.Duration.ofSeconds(15))
                        .header("Content-Type", "application/json").POST(java.net.http.HttpRequest.BodyPublishers.ofString(body, UTF_8)).build()
                    DiscordBot.client.send(request, java.net.http.HttpResponse.BodyHandlers.ofString(UTF_8))
                }
                try {
                    val a = send(true)
                    val b = if (a.statusCode / 100 == 4) send(false) else a
                    if (b.statusCode / 100 == 2) Right("posted" + (if (b eq a) " in a new thread" else " in the channel") + role.map(" mentioning @" + _.name).getOrElse(""))
                    else Left("Discord answered " + b.statusCode + ": " + obj(b.body).get("message").getOrElse(b.body.take(200)))
                }
                catch { case e : Exception => Left("Discord couldn't be asked: " + e.getMessage) }
            }
        } yield r
    }

    val words = Set("roles", "role", "rename-role", "merge-role", "give-role", "take-role", "channels", "category", "channel", "rename-channel", "move-channel", "order", "move-category",
        "webhooks", "make-webhook", "rename-webhook", "test-ping", "onboarding", "onboarding-question", "onboarding-remove", "onboarding-channels",
        "commands-access", "allow-commands")

    // ONBOARDING: Discord's onboarding as read (GET /guilds/<g>/onboarding), written back whole (PUT), as the API takes only the whole
    case class Answer(id : String, title : String, description : String, roleIds : List[String], channelIds : List[String], emojiId : String, emojiName : String, animated : Boolean)
    case class Question(id : String, kind : Int, title : String, single : Boolean, required : Boolean, inOnboarding : Boolean, answers : List[Answer])
    case class Onboarding(questions : List[Question], defaults : List[String], enabled : Boolean, mode : Int)

    def strs(m : Map[String, Any], k : String) = m.get(k).collect { case l : List[_] => l.collect { case s : String => s } }.getOrElse(Nil)
    def maps(m : Map[String, Any], k : String) = m.get(k).collect { case l : List[_] => l.collect { case o : Map[_, _] => o.asInstanceOf[Map[String, Any]] } }.getOrElse(Nil)

    def onboarding(g : String) : Either[String, Onboarding] = call("GET", "/guilds/" + g + "/onboarding").map { b =>
        val m = obj(b)
        Onboarding(maps(m, "prompts").map { q =>
            Question(str(q, "id"), num(q, "type").toInt, str(q, "title"), bool(q, "single_select"), bool(q, "required"), q.get("in_onboarding").forall(_ == true),
                maps(q, "options").map { o =>
                    val e = o.get("emoji").collect { case x : Map[_, _] => x.asInstanceOf[Map[String, Any]] }.getOrElse(Map())
                    Answer(str(o, "id"), str(o, "title"), str(o, "description"), strs(o, "role_ids"), strs(o, "channel_ids"), str(e, "id"), str(e, "name"), bool(e, "animated"))
                })
        }, strs(m, "default_channel_ids"), bool(m, "enabled"), num(m, "mode").toInt)
    }

    def writeOnboarding(o : Onboarding) : String = {
        def ids(l : List[String]) = l.map(Tournament.json).mkString("[", ",", "]")
        def answer(a : Answer) = "{\"id\":" + Tournament.json(a.id) + ",\"title\":" + Tournament.json(a.title) +
            (if (a.description.nonEmpty) ",\"description\":" + Tournament.json(a.description) else "") +
            ",\"role_ids\":" + ids(a.roleIds) + ",\"channel_ids\":" + ids(a.channelIds) +
            (if (a.emojiId.nonEmpty) ",\"emoji_id\":" + Tournament.json(a.emojiId) + ",\"emoji_animated\":" + a.animated else "") +
            (if (a.emojiName.nonEmpty) ",\"emoji_name\":" + Tournament.json(a.emojiName) else "") + "}"
        def question(q : Question) = "{\"id\":" + Tournament.json(q.id) + ",\"type\":" + q.kind + ",\"title\":" + Tournament.json(q.title) +
            ",\"single_select\":" + q.single + ",\"required\":" + q.required + ",\"in_onboarding\":" + q.inOnboarding +
            ",\"options\":" + q.answers.map(answer).mkString("[", ",", "]") + "}"
        "{\"prompts\":" + o.questions.map(question).mkString("[", ",", "]") + ",\"default_channel_ids\":" + ids(o.defaults) +
            ",\"enabled\":" + o.enabled + ",\"mode\":" + o.mode + "}"
    }

    def listOnboarding(g : String) : Either[String, String] = for {
        o <- onboarding(g)
        rr <- roles(g)
        cc <- channels(g)
    } yield {
        def role(id : String) = rr.find(_.id == id).map("@" + _.name).getOrElse(id)
        def chan(id : String) = cc.find(_.id == id).map("#" + _.name).getOrElse(id)
        (o.questions.map { q =>
            q.title + " (" + (if (q.single) "one pick" else "several picks") + (if (q.required) ", required" else ", optional") + (if (q.inOnboarding) "" else ", not in onboarding") + ")" +
                q.answers.map(a => "\n    " + (if (a.emojiName.nonEmpty) a.emojiName + " " else "") + a.title + ": " + (a.roleIds.map(role) ++ a.channelIds.map(chan)).mkString(", ")).mkString
        } ++ List("default channels: " + o.defaults.map(chan).mkString(", "), "onboarding " + (if (o.enabled) "on" else "off"))).mkString("\n", "\n", "")
    }

    // new ids, as Discord's client makes them: snowflakes from the time
    var lastId = 0L
    def snowflake() : String = synchronized {
        lastId = ((System.currentTimeMillis - 1420070400000L) << 22).max(lastId + 1)
        lastId.toString
    }

    def onboardingChannels(g : String, rest : String) : Either[String, String] = arrow(rest).flatMap { case (label, to) =>
        for {
            o <- onboarding(g)
            cc <- channels(g)
            found <- (if (norm(to) == "none") Nil else names(to)).foldLeft[Either[String, List[Channel]]](Right(Nil))((a, n) => a.flatMap(x => findChannel(cc, n).map(x :+ _)))
            _ <- if (o.questions.exists(_.answers.exists(a => norm(a.title) == norm(label)))) Right(()) else Left("no onboarding answer called " + label)
            _ <- call("PUT", "/guilds/" + g + "/onboarding", writeOnboarding(o.copy(questions = o.questions.map(q => q.copy(answers = q.answers.map(a =>
                if (norm(a.title) == norm(label)) a.copy(channelIds = found.map(_.id)) else a))))))
        } yield label + ": " + (if (found.isEmpty) "no channels" else found.map("#" + _.name).mkString(", "))
    }

    def onboardingQuestion(g : String, rest : String) : Either[String, String] = {
        val parts = rest.split("\\|").toList.map(_.trim).filter(_.nonEmpty)
        val title = parts.headOption.getOrElse("")
        val flags = parts.drop(1).filterNot(_.contains("=")).map(norm)
        val lines = parts.drop(1).filter(_.contains("="))
        if (title.isEmpty || lines.isEmpty) Left("onboarding-question <title> | <answer> = <role> [= <emoji> [= <description>]] | ...")
        else flags.find(f => !Set("single", "optional", "multiple", "required").contains(f)).map(f => Left("what is " + f + "?")).getOrElse {
            for {
                rr <- roles(g)
                emojis <- call("GET", "/guilds/" + g + "/emojis").map(list)
                o <- onboarding(g)
                answers <- lines.foldLeft[Either[String, List[Answer]]](Right(Nil)) { (acc, line) => acc.flatMap { l =>
                    line.split("=", 4).toList.map(_.trim) match {
                        case label :: rs :: more =>
                            val emoji = more.headOption.getOrElse("")
                            val described = more.drop(1).headOption.getOrElse("")
                            names(rs).foldLeft[Either[String, List[Role]]](Right(Nil))((a, n) => a.flatMap(x => findRole(rr, n).map(x :+ _))).flatMap { found =>
                                found.find(r => r.permissions != 0 || r.managed || r.name == "@everyone").map(r => Left("@" + r.name + " has server permissions or is a bot's: never handed out")).getOrElse {
                                    // the server's own emoji: clan:<clan> as the LFG posts find it (Lfg.serverEmoji), faction:<short name>
                                    // as the turn pings find a Root faction's (the server's emoji of that name), or a name; else a Unicode one
                                    val named = emoji.stripPrefix(":").stripSuffix(":")
                                    val custom : Option[(String, String, Boolean)] =
                                        if (named.startsWith("clan:")) Lfg.serverEmoji(named.drop(5).trim)
                                        else if (named.startsWith("faction:")) LfgSetup.emojiMap().get(named.drop(8).trim.toLowerCase).map { case (id, a) => (named.drop(8).trim.toLowerCase, id, a) }
                                        else emojis.find(e => norm(str(e, "name")) == norm(named)).map(e => (str(e, "name"), str(e, "id"), bool(e, "animated")))
                                    if (custom.isEmpty && emoji.exists(_.isLetterOrDigit)) Left("the server has no emoji " + emoji)
                                    else {
                                        val old = o.questions.flatMap(_.answers).find(a => norm(a.title) == norm(label))
                                        Right(l :+ Answer(old.map(_.id).getOrElse(snowflake()), label, described, found.map(_.id), old.map(_.channelIds).getOrElse(Nil),
                                            custom.map(_._2).getOrElse(""), custom.map(_._1).getOrElse(emoji), custom.exists(_._3)))
                                    }
                                }
                            }
                        case _ => Left("an answer is <answer> = <role>")
                    }
                } }
                ids = answers.flatMap(_.roleIds).toSet
                // the questions it takes the place of: its own title, and those whose answers give only roles among its own
                // (a role since deleted counts as among them: the Northgard question's "no" gave the merged ng-spectator; 2026-11-27)
                replaced = o.questions.filter(q => norm(q.title) == norm(title) || (q.answers.flatMap(_.roleIds).nonEmpty &&
                    q.answers.flatMap(_.roleIds).forall(id => ids.contains(id) || !rr.exists(_.id == id)) && q.answers.flatMap(_.roleIds).exists(ids.contains) && q.answers.forall(_.channelIds.isEmpty)))
                question = Question(replaced.find(q => norm(q.title) == norm(title)).map(_.id).getOrElse(snowflake()), 0, title, flags.contains("single"), !flags.contains("optional"), true, answers)
                _ <- call("PUT", "/guilds/" + g + "/onboarding", writeOnboarding(o.copy(questions = question :: o.questions.filterNot(replaced.contains))))
            } yield "set: " + title + " (" + answers.map(_.title).mkString(", ") + ")" + (if (replaced.nonEmpty) "; in place of: " + replaced.map(_.title).mkString("; ") else "")
        }
    }
}
