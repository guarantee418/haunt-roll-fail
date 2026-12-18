package hrf.gg

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files

// THE ROAST ME ROLE (2026-11-25, asked for: "a notification role that makes fun of you while you play the game"): a member with the
// role (default "Roast Me"; the owner makes it with the role change and lists it with self-role, so members pick it with /roles) gets,
// under each of their turn pings, a jab from the game's heckler, posted through the same webhook in the same thread under the heckler's
// own name (and picture, where it has one): a webhook can post as any name, per message. Since 2026-11-25 (asked for: no double pings)
// that one message is the ping itself, the jab on its second line, in place of the turns webhook's plain ping; the jab fits why they
// were pinged (Turns.reason's tag, as TurnPings.reasonOf reads it).
//
// The hecklers, one a game, each in its own setting:
//   Root              the Court Crow: a Corvid in a jester's cap (art by haunt-roll-fail/tools/heckler-art.py, served from /art/)
//   Northgard         Ratatoskr (a painting of a glowing-eyed squirrel on a branch, 2026-11-29; the Squirrel Clan's emblem before), the squirrel of Norse myth who runs up and down Yggdrasil carrying insults between the eagle at
//                     the top (Vedrfolnir) and the dragon at the roots (Nidhogg); so his jabs are what "the eagle says"
//   Pincer            the Pamphleteer, an 18th-century broadsheet satirist (pictured as the Musketeer of the Player Reference card, heckler-pincer.png, 2026-12-02)
//   Company of Heroes the Assault Specialist (the Sergeant Major until 2026-11-27), over the field radio
//   Cyclades          the Satyr
//   Arcs              the Agitator, a rabble-rouser of the Reach (a leader's portrait, heckler-arcs.png, 2026-12-05); its jests in arcs/online.scala
// The jabs make fun of the play, never the person, and keep to what a ping already says (nothing only the player may know).
// Root's Court Crow also mocks what happens to a player on anyone's turn (a 3-0 roll against them, a Raze, a Revolt, a Lizard
// conversion ...; jests, below, and root/jests.scala).
//
// The tournament changes:
//   roast-role <role>   the role that gets the jabs, if not "Roast Me" (roast-role off: no jabs at all)
//   roasts              the role, whether the server has it, and how many members have it
// Kept in tournament/roast-role.txt.
object Heckler {
    val file = Tournament.dir.resolve("roast-role.txt")
    val defaultRole = "Roast Me"

    def roleName : Option[String] =
        if (!Files.exists(file)) Some(defaultRole)
        else Some(new String(Files.readAllBytes(file), UTF_8).trim).filter(n => n.nonEmpty && n != "off")

    case class Voice(name : String, avatar : String, lines : Map[String, List[String]])

    // the role's ID on the server, looked up again every 10 minutes (a role renamed or made since)
    @volatile var cached : (Long, Option[String]) = (0L, None)

    def roleId : Option[String] = {
        val now = System.currentTimeMillis
        if (now - cached._1 > 10 * 60 * 1000L)
            cached = (now, for { g <- DiscordBot.guild ; n <- roleName ; rr <- DiscordServer.roles(g).toOption ; r <- DiscordServer.findRole(rr, n).toOption } yield r.id)
        cached._2
    }

    def roasted(uid : String) : Boolean = (for {
        g <- DiscordBot.guild
        role <- roleId
        have <- SelfRoles.memberRoles(g, uid).toOption
    } yield have.contains(role)).getOrElse(false)

    // ROAST ME ON THE SEPARATE SITES (2026-12-16, the owner: "lets do the heckler, people just have to opt in on the site under
    // account"): a separate site's games (Sites.scala, coh.clean5110.com's in Bad Crow Games' server) have no Roast Me role, as the role
    // is the main server's; there a player turns the jabs on for a ranking name under My Account (/roast/mine, /roast), kept in
    // tournament/site-roasts.tsv (name, on or off; the last row counts; off unless turned on), and the heckler mocks the Discord user ID
    // the name has (Tournament.storedId: given, or learned from the LFG seat it joined with, Lfg.learnDiscord)
    val siteRoasts = Tournament.dir.resolve("site-roasts.tsv")

    def siteSetting(k : String) : Boolean = Backup.rows(siteRoasts).filter(_.headOption.contains(k)).lastOption.flatMap(_.lift(1)).contains("on")

    def siteRoasted(uid : String) : Boolean =
        Backup.rows(siteRoasts).groupBy(_.head).collect { case (k, rr) if rr.last.lift(1).contains("on") => k }.exists(k => Tournament.storedId(k).contains(uid))

    // THE ROLE IN OTHER SERVERS (2026-12-17, asked for: Bad Crow Games' members pick it in that server's role picker): a server the
    // LFG bot is a guest in (LfgGuests) may have a role of the same name (made with "role troll | server <s>" and listed with
    // "self-role troll | server <s>"); a member holding it there gets the jabs in the separate site's games, as the opt-in under My
    // Account gives them. Each server's role ID is looked up again every 10 minutes.
    val guestCached = new java.util.concurrent.ConcurrentHashMap[String, (Long, Option[String])]()

    def guestRoleId(g : String) : Option[String] = {
        val now = System.currentTimeMillis
        val c = Option(guestCached.get(g)).filter(now - _._1 <= 10 * 60 * 1000L).getOrElse {
            val v = (now, for { n <- roleName ; rr <- DiscordServer.roles(g).toOption ; r <- DiscordServer.findRole(rr, n).toOption } yield r.id)
            guestCached.put(g, v)
            v
        }
        c._2
    }

    def guestRoasted(uid : String) : Boolean = LfgGuests.all().keys.exists(g => (for {
        role <- guestRoleId(g)
        have <- SelfRoles.memberRoles(g, uid).toOption
    } yield have.contains(role)).getOrElse(false))

    // a player in a game: in a separate site's game the site's opt-in or the role in a guest server, else the home server's role
    def roastedIn(game : String, uid : String) : Boolean = if (Sites.local(game)) siteRoasted(uid) || guestRoasted(uid) else roasted(uid)

    // the names a player code holds: name, on or off, and "discord" when the name has a Discord user ID the jabs can mention
    def siteMine(key : String) : String =
        Tournament.ownedKeys(key).toList.sorted.map(k => Backup.row(Tournament.display(k), if (siteSetting(k)) "on" else "off", if (Tournament.storedId(k).nonEmpty) "discord" else "")).mkString("\n")

    // "ok", or "no" for a name the code doesn't hold
    def setSite(key : String, name : String, on : Boolean) : String = synchronized {
        val k = Ranking.clean(name).toLowerCase
        if (!Tournament.ownedKeys(key).contains(k))
            "no"
        else {
            Files.createDirectories(siteRoasts.getParent)
            Ranking.append(siteRoasts, Backup.row(k, if (on) "on" else "off"))
            "ok"
        }
    }

    // the last jab each player got, so the next is another
    val last = new java.util.concurrent.ConcurrentHashMap[String, String]()

    def pick(uid : String, options : List[String]) : String = {
        val l = options.filterNot(o => Option(last.get(uid)).contains(o)) match { case Nil => options ; case l => l }
        val r = l(scala.util.Random.nextInt(l.size))
        last.put(uid, r)
        r
    }

    def voiceOf(meta : String) : Voice = meta match {
        case "nort" | "nort-adset" => ratatoskr
        case "pincer" => pamphleteer
        case "tactics" => sergeant
        case "cyclades" | "cycladesle" => satyr
        case "arcs" | "arcs-br" => agitator
        case _ => crow
    }

    // a turn ping (called from TurnPings.attempt; its post goes out on the poster's thread, so the role check, which asks Discord, holds
    // nothing up and the posts keep their order): a player with the role gets it from the game's heckler, under its own name and picture,
    // with the jab on the next line, in one message that pings them once; everyone else gets the plain ping from the turns webhook
    // (faction: the seat's faction its reason names, "RF" for the Riverfolk Company: on the otters' own turns, the otters' lines and GIF)
    def ping(meta : String, tag : String, faction : String, uid : String, text : String, reminder : Boolean, post : (String, String, String) => Unit, game : String = "") {
        Tournament.poster.execute { () =>
            val troll = roleName.nonEmpty && DiscordBot.configured && TurnPings.hecklable(game) && (try roastedIn(game, uid) catch { case e : Exception => println("Heckler: " + e) ; false })
            if (troll) {
                val v = voiceOf(meta)
                val otters = v == crow && tag == "turn" && faction == "RF" && !reminder
                // (an Arcs player's own turn is mostly a lead; its side is "<color>:<leader or Fate>", spaces as '_', arcs/online.scala)
                val ownTurn = tag == "turn" || (v == agitator && tag == "lead")
                // (a Company of Heroes seat with a Commander, "US:Airborne_Company": the Commander's lines half the time, the faction's a
                // quarter, the general lines the rest; before its Commander, the faction's half the time, as before; CommanderLines.scala)
                val own = if (!ownTurn || reminder || faction == "RF") None else if (v == sergeant) sergeantOwn(faction) else if (!scala.util.Random.nextBoolean()) None else (if (v == crow) factionTurns.get(faction) else if (v == ratatoskr) clanTurns.get(faction) else if (v == agitator) faction.split(":", 2).lift(1).map(_.replace('_', ' ').trim).flatMap(arcsTurns.get) else None)
                val options = if (reminder) v.lines("reminder") else if (otters) otterLines else own.getOrElse(v.lines.getOrElse(tag, v.lines("turn")))
                val line = pick(uid, options).replace("{name}", "<@" + uid + ">")
                post(text, persona(v) + (if (v == crow || v == ratatoskr) gifFor(if (reminder) "reminder" else if (otters) "otters" else tag, game, v, faction).getOrElse("") else ""), line)
            }
            else
                post(text + friendly(meta, tag, faction, uid, reminder), "", null)
        }
    }

    // the Assault Specialist's own-turn lines: the Commander's half the time, the faction's a quarter (half, with no Commander yet), else
    // None (the general lines)
    def sergeantOwn(side : String) : Option[List[String]] = {
        val factionLines = tacticsTurns.get(side.split(":", 2)(0).stripSuffix("2"))
        val r = scala.util.Random.nextInt(4)
        CommanderLines.roastFor(side) match {
            case Some(l) => if (r < 2) Some(l) else if (r == 2) factionLines else None
            case None => if (r < 2) factionLines else None
        }
    }

    // the plain ping's second line on a Company of Heroes player's own turn: their Commander's friendly line (CommanderLines.scala; the
    // owner's pick, 2026-12-12: every player gets one, the Roast Me members the jabs instead); none before a Commander is drawn
    def friendly(meta : String, tag : String, faction : String, uid : String, reminder : Boolean) : String =
        if (meta == "tactics" && tag == "turn" && !reminder) CommanderLines.friendlyFor(faction, uid).map("\n*" + _ + "*").getOrElse("") else ""

    // THE CROW'S GIFS (2026-11-25, asked for: "sometimes the crow just sends a trolling gif, with some context"): a Court Crow
    // post may carry a GIF under its line, only when the line gives it a reason (gifFor below). They are the crow's own (webp2/lfg/gifs/, by
    // haunt-roll-fail/tools/heckler-art.py, served from /art/): the dice for a 3-0 roll, the crow popping out of its trash can for something
    // trashed, else the crow rocking with laughter; the other half a laugh from Klipy, the GIF library Discord's own picker searches: the
    // first 18 results of its "lol" search, which the owner picked by screen recording ("use any or all of these", 2026-11-25), linked from
    // Klipy's own servers (the smaller copy of each, under 4 MB, so Discord shows them quickly), as the picker's links are:
    //   prince-shirleytemple           Prince Shirleytemple
    //   simpsons-laugh-1               Simpsons Laugh
    //   haha-117                       Haha
    //   lmfao-too-funny                Lmfao Too Funny
    //   big-lol                        Big Lol
    //   baby-laughing-43               Baby Laughing
    //   blchota-hillary                Hilary Duff Texts LOL
    //   lol-cute-6                     Lol Cute
    //   laughing-218                   Spongebob and Patrick Star Laughing
    //   laugh-out-loud-ridiculous      Laugh Out Loud Ridiculous
    //   lol-6531                       Lol
    //   tom-and-jerry-jerry-mouse-1    Tom And Jerry Jerry Mouse
    //   lol-laugh-out-loud-20          Lol Laugh Out Loud
    //   kitty-forman-debra-jo-rupp-1   Kitty Forman (Debra Jo Rupp) Laughing Hysterically
    //   laughing-pikachu               Pikachu Laughing on a Branch
    //   lol-lmao-100                   Lol Lmao
    //   lmao-lmao-meme                 Lmao Lmao Meme
    //   little-pills-39                Little Pills LOL Animation
    val klipyLaughs = List(
        "https://static.klipy.com/ii/c3a19a0b747a76e98651f2b9a3cca5ff/8a/b1/uAaLRrFA.gif",
        "https://static.klipy.com/ii/4e7bea9f7a3371424e6c16ebc93252fe/18/38/UyPdecHVR8SBPz1.gif",
        "https://static.klipy.com/ii/e293a233a303a98e471f78d04e13a1b0/ac/4d/KZ3vBWqp.gif",
        "https://static.klipy.com/ii/935d7ab9d8c6202580a668421940ec81/c2/4a/2uJzYSWJ.gif",
        "https://static.klipy.com/ii/ce286d05b8e1a47cd4f32b0e1b6dec0e/5e/4c/9jR1Jwnr.gif",
        "https://static.klipy.com/ii/f87f46a2c5aeaeed4c68910815f73eaf/ef/d0/lmB9Dbkn.gif",
        "https://static.klipy.com/ii/c3a19a0b747a76e98651f2b9a3cca5ff/e0/31/40SwAR5S.gif",
        "https://static.klipy.com/ii/e293a233a303a98e471f78d04e13a1b0/da/ba/6bDDB3x4.gif",
        "https://static.klipy.com/ii/e293a233a303a98e471f78d04e13a1b0/1c/a3/McmeX2Fb.gif",
        "https://static.klipy.com/ii/935d7ab9d8c6202580a668421940ec81/a6/72/bJ8ezmXB.gif",
        "https://static.klipy.com/ii/35ccce3d852f7995dd2da910f2abd795/7d/2e/fIZpx06J.gif",
        "https://static.klipy.com/ii/d7aec6f6f171607374b2065c836f92f4/6c/f5/Cgrc4DeB.gif",
        "https://static.klipy.com/ii/e1b92bb53e0c9e442408bc677a56c789/81/e6/RPl8NLhOqZHx.gif",
        "https://static.klipy.com/ii/d6b0ce929193df3c242ac34b5654d2ce/79/f2/OfDbEjjb.gif",
        "https://static.klipy.com/ii/f87f46a2c5aeaeed4c68910815f73eaf/40/4b/DxYVYtuU.gif",
        "https://static.klipy.com/ii/4e7bea9f7a3371424e6c16ebc93252fe/ed/03/qbL0FdsbeUhFelt6bnnA.gif",
        "https://static.klipy.com/ii/4e7bea9f7a3371424e6c16ebc93252fe/ad/4c/dUMUAjdqCO3Y.gif",
        "https://static.klipy.com/ii/925f17378dd1893b674a723c07535afe/4c/63/EBINH69p.gif")

    // EMOTIONAL DAMAGE (2026-11-25, the owner's pick: "the emotional damage, just saying, great"): the Klipy video the owner linked
    // (static.klipy.com/.../N9AZXRDopoEX.mp4), made a GIF, as a webhook embed shows no video (webp2/lfg/gifs/emotional-damage.gif, served
    // from /art/). It is half of the GIFs for the harshest things: a 3-0 roll against them, a Raze, a Revolt, Turmoil, a bomb, a Sanctify,
    // and last place
    val harsh = Set("wiped", "rolled30", "raze", "revolt", "turmoil", "bomb", "sanctify", "last", "finishedlast", "lostland", "mutual", "unrest", "chief")

    // TERRIFIED (2026-11-25, the owner's pick for being "scared from a fight"): the Klipy video the owner linked
    // (static.klipy.com/.../2W84h3Sw.mp4), made a GIF (webp2/lfg/gifs/terrified.gif). Retired on 2026-12-09 (the owner: "this gif needs to
    // not be used again for a while"): it came with every attack, so a player under attack now gets a GIF of their own game, Vikings for
    // Northgard, animals for Root (vikingScared, animalScared below). The file stays, to bring it back later.
    val scared = Set("defend", "banished")

    // GIPHY GIFs, each looked at frame by frame when picked (2026-12-09); the ones over about 4 MB use GIPHY's own smaller copy, so Discord
    // shows them quickly
    def giphy(id : String) = "https://media.giphy.com/media/" + id + "/giphy.gif"
    def giphySmall(id : String) = "https://media.giphy.com/media/" + id + "/giphy-downsized.gif"

    // NORTHGARD UNDER ATTACK (2026-12-09, the owner: "for northgard, do vikings running away, fighting, screaming, etc."): Ratatoskr's
    // GIFs when a clan is attacked
    val vikingScared = List(
        giphy("3osxYqwkysR0vfv1qo"),      // Vikings: a warrior on his back in the straw, terrified
        giphy("roOS0LPJTOmtSRN97v"),      // a bearded Viking throwing his hands up, scared
        giphy("ZoONEbWoY5OSbHlujW"),      // a Viking making the sign of the cross in fright
        giphySmall("LOanJeOqJ0dITDYEKb"), // Vikings running off down a village road
        giphySmall("W6LzjWjB6COW6e0Dbu"), // a Viking in furs charging out of the birch wood
        giphy("3qXi5eHbLKXMLQp9rW"),      // Vikings: a shield melee, everyone screaming
        giphy("3o6gaUIP3L0eLVJNPq"),      // Vikings: Ragnar screaming at the sky
        giphy("l2RnI38InrsXbqDe0"),       // Vikings: "CHARGE!", screaming in the front rank
        giphy("trBgRANPXZuDRPQvcM"),      // Vikings: Lagertha shouting "Shield wall!"
        giphy("wH72U36cBf2Q8"),           // Vikings: "Shield wall!", the arrows coming in
        giphy("3osxYdR3eInpj3auu4"),      // Vikings: a shield maiden fighting off the boats
        giphy("l2R0eUNTMYf144fsY"),       // Vikings: a shield maiden in the thick of a battle
        giphy("5xtDarFBpyFp1OIX7Hi"),     // Vikings: the spear lines clashing on the beach
        giphy("QXciLtzGeN6sVOSdMB"),      // two Vikings in a sword and shield fight
        giphy("DpB9NBkfFZP59ZktDEY"),     // Vikings: a raiding party wading ashore
        giphy("DH0BAaVda86wE"))           // Vikings: a bloodied Ragnar, "You want to live?"

    // NORTHGARD'S HARSHEST LOSSES (2026-12-09): with Emotional Damage, a Viking who has had a very bad day
    val vikingHurt = List(
        giphy("l2R07WinjbusbV4qY"),       // Vikings: a jarl's bloody hand on his face
        giphy("3osxYqwkysR0vfv1qo"),      // Vikings: a warrior on his back in the straw, terrified
        giphy("3o6gaUIP3L0eLVJNPq"),      // Vikings: Ragnar screaming at the sky
        giphy("DpB9NBsQYgxUYpOKj8Q"))     // Vikings: Ragnar, dazed and filthy after a battle

    // ROOT UNDER ATTACK (2026-12-09, the owner: "for root, do animals"): the Court Crow's GIFs when a faction is attacked or banished
    val animalScared = List(
        giphy("12qffSWzrRGphu"),          // a rabbit bolting out of the frame
        giphy("2X4aiXW43hyyk"),           // a squirrel running at the camera, then frozen
        giphy("3oKIPlpftSI37ei5QA"),      // Early Man: a claymation rabbit, startled
        giphySmall("B7Nfq6bilB4Uak5igv"), // a badger in the grass, "I'm outta here"
        giphy("KuULZbHhAtBcj2Guhi"),      // a cat leaping away from a cucumber
        giphy("QQLwBB5O7I0YcgK8qw"),      // a wild animal running for it
        giphy("SvkTzTecFJip2"),           // a bearded dragon fleeing on its hind legs
        giphySmall("Us58HMBrnhaT2F7Z7G"), // a cheetah chasing down a calf
        giphySmall("WsdvDfxyBGhAN34e7B"), // an emu running off (a bird, for the Eyrie)
        giphy("eGOorb2NowXny"),           // a squirrel screaming
        giphy("fHnQb79ajQ1FagDMzN"),      // a cartoon rat backing into a hedge
        giphy("fMZKu1QVtVSgvGNz4z"),      // a cat, eyes wide with fear
        giphy("fwEVUFkDc66xA7mXBc"),      // a rabbit jumped by another rabbit
        giphy("y4DR5ZAGG27p6"),           // a seal chasing a penguin
        giphySmall("yBF0Cq2z0l6EdmhvAo"), // a hippo charging a pride of lions
        giphy("19uUmES4K72KI"),           // a squirrel flung off a bird feeder
        giphy("xT9IgLOFX5qD9qqYUg"))      // a squirrel, "come at me bro"

    // NO REPEATS (2026-12-09, the owner: the same GIF "needs to not be used again for a while"): each pool remembers the GIFs it gave
    // last, over every game, and gives none of the last half of the pool again (the newest at the front)
    // Root's frightened animal matching the faction attacked or banished, its own animal (2026-12-09, asked for: "matched the faction cat for
    // marquise, dragon for lizard, etc"); a faction with none here (mirrors, fan factions) gets
    // animalScared
    val factionScared : Map[String, List[String]] = Map(
        // Marquise: a kitten with its paws up, a puffed-up kitten backing off, a kitten cowering by its bowl, a cat leaping away, an arched cat, a cat yowling in a car, a wide-eyed cat
        "MC" -> List(giphy("AMOkqLSd5m9k4"), giphy("DxfWjRj9Y1rvW"), giphy("MpNy5P7x5vWM0"), giphy("Tm5aqVnU16T04"), giphy("o3KnXAHIqsVcQ"), giphy("ZFdwaILKQvfTG"), giphySmall("VhvaBOo2tHvhCrXyJH")),
        // Eyrie: the shocked birds on the wire (For the Birds), a wide-eyed bird looking round
        "ED" -> List(giphy("U1keBkXnIeiY0"), giphy("zBRbyc89NqeQVYtNIC")),
        // Woodland Alliance: a mouse fleeing under a door, Mickey trembling, Jerry jumping out of his skin, a cartoon mouse shaking, Mickey creeping by flashlight
        "WA" -> List(giphy("8FJpDKbZrthdV9k8o2"), giphy("Bc8rfc1cappnQfLwb8"), giphySmall("LcsplxKR1CANOtPb9K"), giphy("TPtT7SXjt1rIGDY7v0"), giphy("dZXFMaFBlReiA")),
        // Vagabond: a raccoon falling off a bin, one bolting back through a cat flap, a wide-eyed raccoon, a nervous one by a burning dumpster
        "VB" -> List(giphy("pi2pWMN3oJLu8"), giphy("6JMWKEZI7m4H6"), giphy("eHp0DNYGNxsZNs4ugk"), giphy("vOykMMD36K1jNp9i1R")),
        // Riverfolk: a trembling cartoon otter, an "eep!" otter, a shocked otter
        "RF" -> List(giphy("mNnaDsAPrYYE2HoRUk"), giphy("tz3RSJ1Rs8kNkqv3cP"), giphySmall("QLBAgFEL3U4OYTKdZv")),
        // Lizard Cult: a bearded dragon fleeing on its hind legs, frill-necked lizards flaring and running
        "LC" -> List(giphy("SvkTzTecFJip2"), giphy("jqyUBODpHt6E5w44v5"), giphy("tnrt8wAm9mde6iekIv"), giphySmall("kVoSlR337MKNZZvdof")),
        // Underground Duchy: a mole digging for cover, one peeking out of its hole
        "UD" -> List(giphy("7SF1r8xOVKu5WdzzXl"), giphy("8DY8oKlTQyYCKanxT8")),
        // Lord of the Hundreds: a cartoon rat backing into the hedge, Remy saying no
        "LH" -> List(giphy("fHnQb79ajQ1FagDMzN"), giphy("vXLLbJs2NIUZuZ9DSS")),
        // Keepers in Iron: a badger bursting out of a box, a honey badger diving into its burrow, a badger popping up startled
        "KI" -> List(giphy("D8OYa595c65SE"), giphy("HJTELRLR1Q4g0"), giphy("Q6soHPyyHFckk69Ixr")),
        // Lilypad Diaspora: a frog screaming NOOO, Kermit biting his nails, a gaping frog
        "LD" -> List(giphy("JCfOHeUAFppbBy5bkl"), giphy("bEVKYB487Lqxy"), giphy("qDEujysM9bSUWOdwXH")),
        // Corvid Conspiracy, creepy rather than scared (2026-12-09, owner: "the corvid conspiracy can be creepy"): a cartoon crow jumping out of
        // its skin at Friday the 13th, a gaunt staring crow, a crow's eye in The Crow (2024), The Crow (1994) on a gravestone, a raven on a wall,
        // a crow with a glowing eye
        "CC" -> List(giphy("2Faz7d4uOmxiWqfks"), giphy("7e7QQ0sVRj3T5T8bX2"), giphy("HN748WR11KKyLpzu4E"), giphy("6Re03lSdBivXq"), giphy("hPDCYl1ThONws"), giphy("pbifGYktPhuv25SYBF")),
        // Twilight Council, bats, creepy or not (2026-12-09, owner: "bats too"): a bat hissing in a glove, children fleeing a swarm of bats,
        // bats across the full moon, a glowing-eyed bat, a cartoon bat swooping over a graveyard, a black and white swarm over the moon, a fruit bat hanging
        "TC" -> List(giphy("jPGns8Bobbr4WNATvz"), giphy("1kY62ZGyndQTm"), giphy("12JhUC7wZgbKjC"), giphy("3ohs846VtfHwQqA2is"), giphy("YNLLu9hPJKJeE"), giphy("b8AIy2HJzPog8"), giphySmall("btVJjbAHGCB4BSFfNq")),
        // Knaves of the Deepwood: a skunk tumbling away, a family of skunks scattering
        "KD" -> List(giphySmall("XffOdaEvrdafRCJYqM"), giphySmall("fRDCXreDpcEW4"))
    )
    val recentGifs = new java.util.concurrent.ConcurrentHashMap[String, List[String]]()

    def fresh(pool : List[String]) : String = {
        val key = pool.head
        recentGifs.synchronized {
            val recent = Option(recentGifs.get(key)).getOrElse(Nil)
            val left = pool.filterNot(recent.contains) match { case Nil => pool ; case l => l }
            val pick = left(scala.util.Random.nextInt(left.size))
            recentGifs.put(key, (pick :: recent).take(pool.size / 2))
            pick
        }
    }

    // VEGETA IN THE RAIN (2026-11-25, the owner's pick: "Vegeta in the rain is like losing at 29"): the Klipy video the owner linked
    // (static.klipy.com/.../2n80SKFK.mp4), made a GIF (webp2/lfg/gifs/vegeta-rain.gif): always with a Root game lost on 29 VP (gameOver
    // below, and a first jab about one)
    // MILHOUSE FLIRTING (2026-11-25, the owner's pick for "otters trying to sell": static.klipy.com/.../bY4YC31kOYNViO9J0qs.mp4, made a GIF,
    // webp2/lfg/gifs/milhouse-flirt.gif): half of the GIFs on the Riverfolk Company's own turns

    def embed(url : String) = ",\"embeds\":[{\"color\":8798896,\"image\":{\"url\":" + Tournament.json(url) + "}}]"

    // A GIF only when it says something about the line, and sparingly (owner, 2026-11-25: "you don't need to send GIFs for no reason";
    // then "GIFs should be used sparingly. They're funny when used sparingly. Too frequently and they become annoying from cluttering
    // the thread"): a game lost on 29 VP always gets Vegeta; anything else that has a GIF of its own gets it one time in four, and never
    // within half an hour of the last GIF in that game's thread (lastGif), except an 0-3 attacking the Woodland Alliance (whiffedwa, root/jests.scala),
    // which always gets the crow's dice or its laugh. A 3-0 or 0-3 roll (only when its 3 hits land, root/jests.scala) gets the crow's dice, a Lizard Cult
    // conversion the unmasking lizard (convert.gif), under attack or banished a frightened animal, the faction's own where factionScared has it (Root) or Vikings fleeing, fighting or
    // screaming (Northgard; a terrified Rick Moranis until 2026-12-09), the otters' own turns Milhouse, an ambush or the Faithful's lucky
    // draw a laugh, the harshest things Emotional Damage or the crow in its can (Northgard: a battered Viking); a plain turn ping,
    // a reminder or anything else none
    val lastGif = new java.util.concurrent.ConcurrentHashMap[String, java.lang.Long]()
    val gifGap = 30 * 60 * 1000L

    // (v: the heckler; Ratatoskr gets the same GIFs as the crow but its own: no crow dice, can or laugh, 2026-11-26)
    def gifFor(tag : String, game : String = "", v : Voice = null, faction : String = "") : Option[String] = {
        val art = Tournament.site + "/art/lfg/gifs/"
        def r = scala.util.Random
        val squirrel = v == ratatoskr
        def laugh = if (squirrel || r.nextBoolean()) fresh(klipyLaughs) else art + "crow-laugh.gif"
        val now = System.currentTimeMillis
        val quiet = game.isEmpty || Option(lastGif.get(game)).forall(t => now - t > gifGap)
        val gif = tag match {
            case _ if Tournament.site.isEmpty => None
            case "lost29" => Some(art + "vegeta-rain.gif")
            // an 0-3 attacking the Woodland Alliance always gets the crow's dice or its laugh, whatever the gap (2026-12-03, owner:
            // "always use the same 3-0 crow gif when attacking wa and rolling an 0-3", "or the hahaha crow gif")
            case "whiffedwa" => Some(art + (if (r.nextBoolean()) "crow-dice.gif" else "crow-laugh.gif"))
            // an attacker's run of 0-0 rolls (root/jests.scala, 2026-12-11): three or more always get a GIF, the crow's dice or its laugh
            // for three, Emotional Damage or the crow in its can for four or more; two only as sparingly as the rest (below)
            case "zero3" | "zero3t" => Some(if (r.nextBoolean()) laugh else art + "crow-dice.gif")
            case "zero4" => Some(if (r.nextBoolean()) art + "emotional-damage.gif" else art + "crow-can.gif")
            case _ if !quiet || r.nextInt(4) != 0 => None
            case "rolled30" | "whiffed" | "zero2" | "zero2t" if !squirrel => Some(art + "crow-dice.gif")
            case "creature" | "prowl" | "lair" => Some(laugh)
            case "convert" => Some(art + "convert.gif")
            case t if scared.contains(t) => Some(fresh(if (squirrel) vikingScared else factionScared.getOrElse(faction, animalScared)))
            case "otters" => Some(art + "milhouse-flirt.gif")
            case "faithful" | "ambushed" => Some(laugh)
            case t if harsh.contains(t) => Some(if (r.nextBoolean()) art + "emotional-damage.gif" else if (squirrel) fresh(vikingHurt) else art + "crow-can.gif")
            case _ => None
        }
        if (gif.nonEmpty && game.nonEmpty)
            lastGif.put(game, now)
        gif.map(embed)
    }

    // the webhook post's own name and picture for a heckler (Tournament.post's persona)
    def persona(v : Voice) : String =
        ",\"username\":" + Tournament.json(v.name) + (if (v.avatar.nonEmpty && Tournament.site.nonEmpty) ",\"avatar_url\":" + Tournament.json(Tournament.site + "/art/" + v.avatar) else "")

    // OFF-TURN JESTS (2026-11-25, asked for: "have the crow do off turn things, like laugh at you being attacked and your opponent
    // rolled 3-0, or laugh that a mob razed your buildings, a revolt wiped you out, or lizards converting"): Root's clients send what
    // happened to whom lately with their turn reports (the seventh line, "<n>:<tag>/<seat>/<other faction>/<clearing>", numbered from
    // the game's first event: root/jests.scala, MetaGame.jests). Each number is taken once (turns/jests.tsv: game, the last number
    // taken); a game's first report only sets where it starts, so a game running before this, or a page reopened, mocks nothing old.
    // An event whose victim has the Roast Me role gets the Court Crow's post in the game's thread, at most 3 a report.
    val taken = TurnPings.dir.resolve("jests.tsv")

    var lastTaken : Map[String, Int] = null

    def takenOf : Map[String, Int] = {
        if (lastTaken == null)
            lastTaken = Backup.rows(taken).collect { case g :: n :: _ if n.toIntOption.nonEmpty => g -> n.toInt }.toMap
        lastTaken
    }

    def jests(game : String, events : List[String]) : Unit = if (TurnPings.discordFor(game)) try {
        val parsed = events.flatMap(e => e.split(":", 2).toList match {
            case n :: rest :: Nil if n.toIntOption.nonEmpty => Some(n.toInt -> rest.split("/").toList)
            case _ => None
        })
        val top = parsed.map(_._1).maxOption.getOrElse(0)
        val fresh = synchronized {
            takenOf.get(game) match {
                case None =>
                    lastTaken = takenOf + (game -> top)
                    java.nio.file.Files.createDirectories(TurnPings.dir)
                    Ranking.append(taken, Backup.row(game, top))
                    Nil
                case Some(was) if top > was =>
                    lastTaken = takenOf + (game -> top)
                    Ranking.append(taken, Backup.row(game, top))
                    parsed.filter(_._1 > was)
                case _ => Nil
            }
        }
        // the Propaganda War's casualty bulletins (Casualties.scala), for every Company of Heroes game, troll role or not
        if (fresh.nonEmpty)
            TurnPings.lobbyOf(game).filter(_.meta == "tactics").foreach(lobby => Casualties.report(game, lobby, fresh.sortBy(_._1).map(_._2)))
        // the Herald's war reports (Herald.scala), for every Arcs game, troll role or not
        val heralded = if (fresh.isEmpty) Set[(String, String, String)]() else
            TurnPings.lobbyOf(game).filter(l => l.meta == "arcs" || l.meta == "arcs-br").map(lobby => Herald.report(game, lobby, fresh.sortBy(_._1).map(_._2))).getOrElse(Set())
        if (fresh.nonEmpty && roleName.nonEmpty && DiscordBot.configured && TurnPings.hecklable(game))
            TurnPings.lobbyOf(game).filter(l => TurnPings.rootMetas.contains(l.meta) || TurnPings.nortMetas.contains(l.meta) || sideJests.contains(l.meta)).foreach { lobby =>
                val nort = TurnPings.nortMetas.contains(lobby.meta)
                // Pincer's and Company of Heroes' (2026-11-27): their players named by their color or faction (Lfg.sideOf)
                val sides = sideJests.contains(lobby.meta)
                val (v, book) = if (nort) (ratatoskr, ratJests) else if (sides) sideJests(lobby.meta) else (crow, crowJests)
                val seats = lobby.lines.map(_.split(' ').toList).collect { case "user" :: f :: u :: _ => f -> u }.toMap
                val table = TurnPings.table(game).nonEmpty
                fresh.sortBy(_._1).filter(_._2.headOption.exists(t => book.contains(t) || agitatorOnHerald.contains(t))).take(3).foreach { case (_, tag :: seat :: rest) =>
                    // (Northgard's creature, "~Brown_Bear", likewise; 2026-12-12)
                    val other = if (nort) rest.headOption.getOrElse("").replace('_', ' ') else rest.headOption.getOrElse("")
                    // Company of Heroes writes a space in a field as "_" (tactics/online.scala, "Rifle_Squad"; 2026-12-07), and Arcs too (a system,
                    // "Arrow_4"; 2026-12-09: the name was cut at its space), and Northgard ("Territory_12"; 2026-12-12: "At Territory," the number cut)
                    val where = if (lobby.meta == "tactics" || lobby.meta.startsWith("arcs") || nort) rest.lift(1).getOrElse("").replace('_', ' ') else rest.lift(1).getOrElse("")
                    // an event the Herald just reported: the Agitator comments on the report, posted after it, instead of reporting it again
                    val onHerald = heralded.contains((tag, seat, Herald.system(where)))
                    for { lines <- (if (onHerald) agitatorOnHerald.get(tag) else book.get(tag)) ; user <- seats.get(seat) ; id <- TurnPings.mentionOf(user, table) }
                        Tournament.poster.execute { () =>
                            try {
                                if (roastedIn(game, id)) {
                                    val otherName = if (nort) clanName(other) else if (sides) Lfg.sideOf(lobby.meta, other).map(x => "**" + x.label + "**").getOrElse("someone") else factionName(other)
                                    val line = pick(id, lines).replace("{name}", "<@" + id + ">").replace("{other}", otherName).replace("{where}", if (where.nonEmpty) where else if (nort) "the North" else if (sides) "the field" else "the woods")
                                    TurnPings.post(game, lobby, line, Nil, persona(v) + gifFor(tag, game, v, seat).getOrElse(""), now = true)
                                }
                            }
                            catch {
                                case e : Exception => println("Heckler: " + e)
                            }
                        }
                case _ =>
                }
            }
    }
    catch {
        case e : Exception => println("Heckler: jests not taken: " + e)
    }

    // a Root faction's name, as the LFG catalog has it (Lfg.root.meta), else its short name; the bot's own emojis are left out, as
    // only the bot can post them and these go out through the webhook
    def factionName(short : String) : String = if (short.isEmpty) "someone" else {
        val key = "IncludeFaction(" + short + ")"
        "**" + LfgSetup.catalog(Lfg.root.meta).map(_.label(key)).filter(_ != key).getOrElse(short) + "**"
    }

    // a Northgard clan's name ("Stag" is the Stag Clan), or a creature ("~Brown Bear") as "the Brown Bear"
    def clanName(short : String) : String =
        if (short.isEmpty) "someone"
        else if (short.startsWith("~")) "the **" + short.drop(1) + "**"
        else if (short == "Lion") "the **Lion Kingdom**"
        else if (short.startsWith("P") && short.drop(1).forall(_.isDigit)) "**" + short + "**"
        else "the **" + short + " Clan**"

    val crowJests = Map(
        "wiped" -> List(
            "{name} has left {where}. Not by choice.",
            "{other} cleared {name} out of {where}. Every last piece. Tidy work.",
            "{where} is now a {name}-free zone. {other} handled the paperwork.",
            "{name}'s pieces at {where} have gone on a long holiday. {other} booked it for them.",
            "{other} cleared {where} of {name}. The crows have already moved in.",
            "There used to be {name} at {where}. Now there's only crumbs. {other} left those."),
        "zerovp" -> List(
            "Round 3, {name}, and still on zero. Bold minimalist strategy.",
            "{name} is on 0 VP in round 3. Somewhere, a score track is weeping.",
            "Zero VP in round 3, {name}. Saving them all for the end? Interesting plan.",
            "Zero VP, round 3, {name}. A clean scorecard. Spotless, really.",
            "{name}, the score track's zero box has asked for a lease. You've been there long enough to pay rent.",
            "Round 3 and {name} hasn't scored. The crows are preparing a lovely eulogy."),
        "closing" -> List(
            "{other} is about to win, {name}. You're about to watch.",
            "{other} just passed 25 VP. {name}, the view from last place must be lovely.",
            "{other} is closing in on 30, {name}, and you're closing in on the bottom of the score track.",
            "{other} is nearly there, {name}. You're nearly... somewhere. Where are you, exactly?",
            "{other} can taste victory, {name}. You can taste... bark, mostly.",
            "{name}, {other} is about to win. Quick, do something heroic. Or at least something."),
        "hostile" -> List(
            "The Vagabond is Hostile to {name} now. Even the guy with no friends has standards.",
            "{name}, the Vagabond has turned on you. Smart Vagabond.",
            "{name} made the Vagabond Hostile. Now there's someone in the woods who hates you on purpose.",
            "{name}, the Vagabond's sharpened its sword. Guess who for?",
            "The Vagabond has put {name} on its list. It's a short list. You're at the top.",
            "{name}, you've made an enemy of a raccoon with a bag full of knives. Bold."),
        "prisoner" -> List(
            "{other} took {name}'s warrior prisoner at {where}. At least someone wanted it.",
            "{name}, your warrior from {where} is now a Knaves house guest. Indefinitely.",
            "{other} took a captive from {name} at {where}. Hope you didn't need that warrior. You did. Oops.",
            "{name}'s warrior from {where} is in {other}'s dungeon. They have a nice view of the next battle.",
            "{other} walked off with {name}'s warrior at {where}. Not even a ransom note."),
        "dominance" -> List(
            "A dominance card, {name}? Bold, desperate, or both?",
            "{name} activated a dominance. Your points are gone. Your hope remains. For now.",
            "{name} has given up on points and gone for a dominance. The crows respect the audacity. Not the odds.",
            "{name} has gone for a dominance. The crows have seen this before. It ended in tears. Yours.",
            "Dominance, {name}! Bold. Everyone now knows exactly which clearings to take from you.",
            "{name} activated a dominance. The table has noted it, circled it and drawn a target round it."),
        "faithful" -> List(
            "Faith: rewarded. {name}: not.",
            "HA! {other}'s Faithful hit {name} in {where} AND drew the matching card. The deck is in on it, {name}.",
            "Caw! The Faithful hit {name} at {where}, flipped the top card, and of course it matched. Of course it did.",
            "{name}, {other} took an extra swing at you in {where} and the deck said \"keep it\". Even the cards are against you.",
            "The top card of the deck had one job, {name}: not to match {where}. It matched. {other} keeps The Faithful.",
            "The Faithful strike {name} at {where}, and the deck agrees. Even the cards are faithful to {other}.",
            "{other}'s Faithful hit {name} at {where} and kept the card. The crows are taking notes.",
            "{name}, the deck had a choice at {where}. It chose {other}. Again."),
        "rolled30" -> List(
            "3-0, {name}. The dice didn't just pick a side at {where}, they built a house there.",
            "{name}'s warriors at {where} died the way they lived: rolling zeros.",
            "A perfect 3-0 at {where}. {other} thanks {name} for the demonstration.",
            "HA! {other} rolled 3-0 against {name} in {where}. The dice have chosen a side, and it isn't yours.",
            "Caw caw caw! A 3-0 roll at {where}. {name}, your warriors didn't even get to swing.",
            "{other} rolled a 3, {name} rolled a 0. I'd call it a battle, but that would be generous.",
            "3-0 at {where}! {name}, have you tried rolling the die the other way up?",
            "3-0 at {where}! {name}, the dice told me it wasn't personal. It was a little personal.",
            "{other} rolled a 3, {name} rolled a 0, and {where} rolled its eyes.",
            "Three hits, zero back. {name}, your warriors at {where} would like a word with your dice."),
        "whiffed" -> List(
            "Zero hits at {where}, {name}. Have you considered diplomacy?",
            "{name}'s warriors charged into {where} and tripped. All of them.",
            "{name} attacked {other} at {where} and rolled a 0. Bold strategy. Terrible dice.",
            "Caw! {name} charged into {where} and rolled 0-3. {other} sends their thanks.",
            "{name}'s attack at {where}: zero hits dealt, three taken. I've seen sparrows do better.",
            "{name} charged {where} and hit nothing. {other} didn't even have to duck.",
            "0-3 at {where}, {name}. The attackers took the hits and the defenders took notes.",
            "{name}, your battle at {where} was a fine demonstration of how not to do it. {other} applauds."),
        // an attacker's run of 0-0 rolls (root/jests.scala; 2026-12-11: "the higher the number, the more severe the jest"), "t" all in one turn
        "zero2" -> List(
            "0-0 at {where}, {name}. Your last battle was 0-0 too. The dice aren't broken. You might be.",
            "Two 0-0 battles in a row, {name}. {other} at {where} would like to know if you're attacking or visiting.",
            "{name} rolled 0-0 again at {where}. Consistency is a virtue, they say. They are wrong.",
            "Another 0-0, {name}. Your warriors at {where} have started bringing picnic blankets.",
            "Caw! {name}'s second 0-0 running, this time at {where}. {other} didn't even put down the tea."),
        "zero2t" -> List(
            "Two battles this turn, {name}, and two 0-0 rolls. {other} at {where} is starting to feel sorry for you.",
            "{name} attacked {where} twice this turn and both times nobody got hurt. Is this a battle or a dance recital?",
            "0-0, then 0-0 again at {where}, same turn. {name}, the dice are begging you to stop.",
            "HA! Back-to-back 0-0 rolls this turn, {name}. You spent two battles to move the needle exactly nowhere.",
            "{name}, two battles this turn, zero hits each way. {other} at {where} thanks you for the light exercise."),
        "zero3" -> List(
            "THREE 0-0 rolls in a row, {name}. The latest at {where}. That's one in four thousand. The crows are framing it.",
            "{name}, your last three battles have killed nobody. {other} at {where} has started calling you the Pacifist.",
            "0-0 at {where}. And before that, 0-0. And before that, 0-0. {name}, have you checked the dice for rabbits inside?",
            "Third straight 0-0, {name}. At this point your warriors are just tourists with swords."),
        "zero3t" -> List(
            "THREE battles this turn, {name}, and three 0-0 rolls. That's one in four thousand, all in one turn. Breathtaking. Truly.",
            "{name} has battled three times this turn and the body count is zero. {other} at {where} has fallen asleep.",
            "0-0, 0-0, 0-0. {name}'s whole turn, summed up at {where}. The dice should be charged with desertion.",
            "Three battles, three 0-0 rolls, one turn. {name}, I would call it bad luck, but luck has left the table."),
        "zero4" -> List(
            "{name} has now rolled 0-0 in FOUR or more battles straight, the latest at {where}. The odds are about one in sixty-five thousand. Please stop. The crows are crying.",
            "Another 0-0 at {where}. {name}, your streak of harmless battles is now long enough to be a peace movement. {other} is drafting the treaty.",
            "{name}, the dice have filed a restraining order. Four or more 0-0 rolls in a row, and {where} is the newest crime scene with no victims.",
            "CAW CAW CAW. {name}'s 0-0 streak goes on at {where}. Historians will study this. Not kindly."),
        "whiffedwa" -> List(
            "0-3 against {other} at {where}, {name}. Attacking the Alliance: the defender takes the high roll. You took the low one, as planned.",
            "{name} attacked {other} at {where} and rolled a 0. The Alliance rolled a 3. The Alliance always rolls the 3.",
            "Caw! {name} picked a fight with {other} at {where}. Guerrilla war: they get the high die, you get the lesson.",
            "{name}, the Alliance at {where} thanks you for the visit. Their sympathy is with you. Literally.",
            "0-3 at {where}. {name}, attacking {other} is how the woods teach humility.",
            "{name} charged {other} at {where} and hit nothing. Somewhere a rabbit is writing this down for the next revolt."),
        "ambushed" -> List(
            "{other} sat in that bush at {where} for three turns, {name}. Did you not hear the giggling?",
            "{name}'s scouting report for {where}: \"probably fine.\"",
            "AMBUSH! {name} walked right into {other}'s trap at {where}. The crows saw it coming. Everyone saw it coming.",
            "{name} marched into {where} without checking the bushes. {other} was in the bushes.",
            "Ambushed at {where}, {name}! Rule one of the Woodland: never trust a quiet clearing.",
            "{name} wandered into {where} and {other} wandered out of a bush. Classic.",
            "An ambush at {where}! {name}, the bushes in this forest are never just bushes.",
            "{other} played an ambush on {name} at {where}. The crows saw the card. We said nothing. We never do."),
        "raze" -> List(
            "{where} has been razed. {name}'s insurance does not cover rats.",
            "Think of it as free demolition, {name}. {where} needed a fresh start anyway.",
            "The Mob just razed {name}'s buildings in {where}. Don't worry, rubble has a rustic charm.",
            "{other}'s rats burned down {where}. {name}, I hope you weren't attached to anything there.",
            "Raze! {name}'s things in {where} are now a nice open field. The crows thank you for the view.",
            "{name}, the Mob came to {where}. The Mob left. Your buildings did not.",
            "{name}'s buildings at {where} have been converted into a scenic bonfire. {other} sends marshmallows.",
            "Razed at {where}, {name}! At least the rubble is yours. For now.",
            "{other} razed {where}. {name}, the insurance claim has been denied. By the crows."),
        "revolt" -> List(
            "{where} revolted, {name}. Turns out the locals had opinions about you.",
            "Revolt at {where}! {name}'s pieces there are now a historical footnote.",
            "REVOLT in {where}! {name} has been wiped out of it by {other}. Viva la Woodland!",
            "The {other} rose up in {where} and {name} went down. Should have listened to the people, {name}.",
            "{name}, {where} has revolted. Everything you had there is now a very sympathetic base.",
            "Caw! A Revolt in {where} cleared out {name}. Sympathy: one. {name}: zero.",
            "{where} has risen against {name}! Turns out the rabbits had been organising for weeks.",
            "{other} sparked a Revolt at {where}. {name}'s pieces caught fire. Figuratively. Mostly.",
            "{name}, the people of {where} have spoken. They said \"get out\"."),
        "convert" -> List(
            "Another of {name}'s warriors traded them in for a robe and a garden at {where}. Can't blame it.",
            "Honestly, joining the Cult at {where} is the best career move that warrior ever made, {name}.",
            "{other} converted one of {name}'s warriors in {where}. It looks happier already.",
            "{name}, your warrior in {where} has found religion. Lizard religion.",
            "Another of {name}'s warriors joins the Cult in {where}. They say the robes are very comfortable.",
            "{other} has turned another of {name}'s warriors at {where}. The Cult hands out lovely pamphlets.",
            "{name}'s warrior at {where} has seen the light. The light is a lizard.",
            "Conversion at {where}! {name}, your warriors keep leaving. Have you considered being more interesting?"),
        "sanctify" -> List(
            "{name}'s building in {where} is a shrine now. Finally, something there worth visiting.",
            "{other} sanctified {name}'s building in {where}. It's a garden now. A lovely garden. Not yours.",
            "{name}, your building in {where} has been redecorated by {other}. Very green. Very lizard.",
            "{other} sanctified {name}'s building at {where}. Very spiritual. Very not yours.",
            "{name}, the Cult blessed your building at {where}. By taking it.",
            "{where} has a new garden, courtesy of {name}'s old building. {other} says thanks."),
        "turmoil" -> List(
            "The Decree was a house of cards, {name}, and you built it in a wind tunnel.",
            "TURMOIL for {name}! The new Eyrie leader is said to be \"slightly less embarrassing.\"",
            "TURMOIL! {name}'s Eyrie tripped over its own Decree. The crows are crying with laughter.",
            "{name}, the Decree collapsed. Your leader has been deposed. Your nobles are embarrassed. I'm delighted.",
            "Caw! The Eyrie's Decree broke and {name} fell into Turmoil. Birds of a feather fall together.",
            "Turmoil, {name}! The Decree collapsed like a nest in a storm.",
            "{name}'s Eyrie has fallen into Turmoil. The nobles are blaming each other. I'm blaming {name}.",
            "The Decree broke, {name}. Somewhere, a new leader is practising their apology speech."),
        "bomb" -> List(
            "{name} stepped on a plot in {where}. It went boom. Shocking, I know.",
            "Kaboom in {where}! The Corvids send their regards, {name}, and a cleaning bill.",
            "BOOM! A Corvid bomb went off on {name}'s warriors in {where}. That was one of ours. You're welcome.",
            "{name}, that plot in {where}? It was a bomb. It's always a bomb.",
            "{name}, the plot at {where} was a bomb. It's always a bomb. I told you. I always tell you.",
            "BOOM at {where}! {other} sends condolences, and a bill for the fireworks.",
            "{name}'s warriors at {where} learned about Corvid plots the hard way."))

    // FACTION TURN LINES (2026-11-25, "add all of them"): on a faction's own turn, half the time the crow uses its lines (the Riverfolk's
    // are the otters', always); the reason's faction is the seat's
    val factionTurns : Map[String, List[String]] = Map(
        "MC" -> List(
            "Another sawmill, {name}? Bold, building in a forest full of people who hate you.",
            "The Keep is lovely, {name}. Pity it's the only thing you're keeping.",
            "Your turn, {name}. Count the wood. Count it again. Still not enough for a win.",
            "{name}, the Keep stands. For now. The whole forest is coming for it.",
            "Build, {name}! The cats need workshops. Everybody else needs targets."),
        "ED" -> List(
            "Read the Decree carefully, {name}. Your ancestors are watching. They're disappointed.",
            "The Decree grows, {name}. So does the list of ways it breaks.",
            "{name}, fly high. The higher you go, the louder the Turmoil.",
            "The Eyrie's turn, {name}. Add a card to the Decree. The Decree is shaking already.",
            "{name}, your nobles are watching. Mostly they're watching the exit."),
        "WA" -> List(
            "Power to the people, {name}! All three of them.",
            "{name}, the revolution will be televised. The ratings are terrible.",
            "{name}, spread the word. Sympathy, not your plan. Nobody wants your plan.",
            "Revolt, {name}! Or at least lay some sympathy. The rabbits are bored.",
            "Your turn, {name}. The Alliance has supporters. Shame it doesn't have a strategy."),
        "VB" -> List(
            "Whose side are you on today, {name}? Asking for everyone you've betrayed.",
            "Roaming the woods with a bag of other people's stuff, {name}. Living the dream.",
            "{name}, one item, two items, broken items. The Vagabond's bag is a museum of bad decisions.",
            "Your turn, {name}. Explore a ruin. Find something better than your current plan. Shouldn't be hard.",
            "{name}, the Vagabond strolls on. Everyone's Hostile. Everyone's right."),
        "LC" -> List(
            "Preach, {name}. The congregation is three outcasts and a garden.",
            "The Lost Souls grow, {name}. So does my concern for your plan.",
            "{name}, the Outcast suit awaits. So does everyone you've outcast.",
            "Your turn, {name}. Convert someone. Ideally someone who knows how to win.",
            "{name}, the gardens grow. Your score doesn't. Funny how that works."),
        "UD" -> List(
            "The Duchy digs, {name}. Down. Like your score.",
            "Your Ministers have sat idle so long they've unionized, {name}.",
            "{name}, dig. Dig deeper. Maybe you'll find the winning move down there.",
            "Your turn, {name}. The Ministers are waiting to be swayed. They're not sure it'll work either.",
            "{name}, the moles are underground and so, sadly, is your score."),
        "CC" -> List(
            "Ah, {name}, a fellow corvid. I'll be watching your plots. Professionally.",
            "Place a plot, {name}. Make it a bomb. It's always a bomb.",
            "{name}, the plots thicken. Your position thins.",
            "Your turn, {name}. Remember: not every plot has to be a bomb. Kidding. Make it a bomb.",
            "{name}, a crow among crows. I'll go easy on you. That's a lie."),
        "LH" -> List(
            "The Warlord demands loot, {name}. Your opponents demand you stop.",
            "Mob time, {name}. Burn something useful to you, for once.",
            "{name}, the Hundreds march. Somewhere, a building quivers.",
            "Your turn, {name}. Raze something. Ideally not your own plans again.",
            "{name}, the Warlord's mood is foul. So are your odds."),
        "KI" -> List(
            "Delve, {name}! Find something shinier than your current position.",
            "The Keepers march on, {name}, carrying relics nobody asked for.",
            "{name}, the relics are waiting. They've been waiting a long time. So have we.",
            "Your turn, {name}. The Keepers are in iron. Your plan is in pieces.",
            "{name}, delve, recover, repeat. And lose. That's the Keepers' loop, right?"),
        "TC" -> List(
            "The Council convenes again, {name}. Democracy is so tiring.",
            "Your Loyalists are hanging there like bats, {name}. Because they are.",
            "{name}, convene the Woodfolk. They'd rather convene somewhere else.",
            "Your turn, {name}. The assemblies are governing. You are... also there.",
            "{name}, the Council's agenda: item one, win. Item two, see item one. Good luck with item one."),
        "KD" -> List(
            "Steal something, {name}. It's what you're good at. It's the only thing you're good at.",
            "The Knaves are up, {name}. Lock up the valuables. And the warriors.",
            "{name}, the Captains are restless. Pick a pocket. Pick a fight. Pick something.",
            "Your turn, {name}. Some say the Knaves are honest thieves. Some say there's no such thing.",
            "{name}, the Knaves ride. Lock up the acclaim. And the silverware."),
        "LDvE" -> List(
            "The frogs are restless, {name}. Provoke someone. You know you want to.",
            "Ribbit, {name}. That's frog for \"please make a good move for once.\"",
            "{name}, the enclaves are peaceful. Your enemies are suspicious. Croak your way out of that.",
            "Your turn, {name}. Leap! Lily pad to lily pad. Mistake to mistake.",
            "{name}, the frogs are plotting. Badly, from what I can see."))

    // the otters' own turns (the Riverfolk Company, "otters trying to sell")
    val otterLines = List(
        "{name}, the otters are open for business. Step right up, nobody's buying.",
        "Your turn, {name}. Quick, put the prices up again, I'm sure that'll work this time.",
        "{name}'s otters are flirting with every faction on the board. The board has left them on read.",
        "Trade posts, river boats, a winning smile. {name}, have you tried just being good at Root?",
        "{name}, the otters have marked everything down. Still no buyers. Have you tried smiling more?",
        "Your turn, {name}. The Riverfolk offer river boats, mercenaries and lifetime regret. Very reasonable rates.",
        "{name}, the otters checked the ledger. The only thing in profit is the crows' amusement.",
        "Fresh fish, fresh cards, fresh disappointment! {name}'s shop is open.")

    // LOSING AT 29 (2026-11-25, asked for: "Vegeta in the rain is like losing at 29"): when a Root game's result is reported (the
    // /report-result its first client to reach the end sends; Ranking.report took it), each troll member who lost on exactly 29 VP gets the
    // Court Crow in the game's thread, with Vegeta in the rain, once
    val lost29 = List(
        "{name} lost {game} on **29 VP** as the {faction}. One point. ONE. {winner} took it with {top}.",
        "29 VP, {name}. Twenty. Nine. The crows will be singing about this one for years. {winner} won with {top}.",
        "So close, {name}. {game}: the {faction} on 29, {winner} on {top}. Somewhere, it's raining.",
        "{name}, 29 VP as the {faction} in {game}. {winner} had {top}. It's raining somewhere. It's raining on you.",
        "Twenty-nine, {name}. The crows have carved it into a tree. {winner} won {game} with {top}.",
        "{name}, so close to 30 in {game} that the score track wept. {winner} took it with {top}.")

    val lostByOne = List(
        "{name} lost {game} by ONE point as the {faction}. {winner} took it with {top}. So close you can taste it. It tastes like defeat.",
        "One VP, {name}. One more craft, one more battle, one less mistake. {winner} won {game} with {top}.",
        "{name} finished {game} on {score}, {winner} on {top}. Second place is just the first loser, but closer.",
        "{name}, one VP short in {game}. The crows have checked the score track. Twice. Still one short.",
        "{winner} won {game} with {top}, {name} had {score}. One point. One craft. One better decision.",
        "{name}, the {faction} lost {game} by a single VP. Somewhere, a forgotten Evening draw is laughing.")

    val wonByOne = List(
        "{name} won {game} as the {faction} with {top}... by one point. I'll allow it. Barely.",
        "Congratulations, {name}. A one-point win in {game}. Even your victories are nail-biters.",
        "{name} took {game} by a single VP. The crows had money on the other side. We're not happy.",
        "{name} won {game} by a whisker. The crows were ready with a speech for the other side.",
        "A one-point win, {name}! Lucky, lucky. Next time the crows want a proper show.",
        "{name} took {game} with {top}, one VP clear. The crows demand a rematch on behalf of everyone else.")

    def gameOver(game : String, meta : String, sides : String) : Unit = if (TurnPings.hecklable(game) && roleName.nonEmpty && DiscordBot.configured && (TurnPings.rootMetas.contains(meta) || TurnPings.nortMetas.contains(meta))) try {
        val nort = TurnPings.nortMetas.contains(meta)
        val all = sides.split(';').toList.flatMap(t => t.split(":", 2).toList match {
            case w :: rest :: Nil if w == "W" || w == "L" => rest.split(',').toList.flatMap(x => x.split('/').toList match {
                case u :: f :: _ :: _ :: sc :: _ => Some((w == "W", u, f.replace('_', ' '), sc))
                case _ => None
            })
            case _ => Nil
        })
        val win = all.filter(_._1).headOption
        TurnPings.lobbyOf(game).foreach { lobby =>
            val table = TurnPings.table(game).nonEmpty
            // CLOSE FINISHES (2026-11-25, "add all of them"): a loss by one VP, and a win by one VP, the crow grudging; 29 VP is Vegeta's
            val top = win.flatMap(_._4.toIntOption)
            val second = all.filter(!_._1).flatMap(_._4.toIntOption).maxOption
            val bottom = all.flatMap(_._4.toIntOption).minOption
            all.flatMap { case x @ (w, u, f, sc) =>
                if (!w && sc == "29" && !nort) Some((x, lost29, "lost29"))
                else if (!w && top.nonEmpty && sc.toIntOption == top.map(_ - 1)) Some((x, if (nort) ratLostByOne else lostByOne, ""))
                else if (w && second.nonEmpty && sc.toIntOption == second.map(_ + 1)) Some((x, if (nort) ratWonByOne else wonByOne, ""))
                else if (nort && !w && all.size > 2 && bottom.nonEmpty && sc.toIntOption == bottom && all.count(_._4.toIntOption == bottom) == 1) Some((x, ratLast, "finishedlast"))
                else None
            }.foreach { case ((_, u, f, sc), lines, gif) =>
                TurnPings.mentionOf(u, table).foreach { id =>
                    Tournament.poster.execute { () =>
                        try {
                            if (roastedIn(game, id)) {
                                val line = pick(id, lines).replace("{name}", "<@" + id + ">").replace("{game}", "**" + lobby.title + "**").replace("{faction}", "**" + f + "**")
                                    .replace("{winner}", win.map(w => "**" + w._3 + "**").getOrElse("the winner")).replace("{top}", win.map(w => if (w._4 == "D") "a dominance" else w._4 + (if (nort) " fame" else " VP")).getOrElse("more")).replace("{score}", sc + (if (nort) " fame" else " VP"))
                                val v = if (nort) ratatoskr else crow
                                TurnPings.post(game, lobby, line, Nil, persona(v) + (if (gif.nonEmpty) gifFor(gif, game, v).getOrElse("") else ""), now = true)
                            }
                        }
                        catch { case e : Exception => println("Heckler: " + e) }
                    }
                }
            }
        }
    }
    catch { case e : Exception => println("Heckler: game over not taken: " + e) }

    // SLOW TURNS (2026-11-25, "add all of them"): a troll member whose wait in a game lasted a day or more gets the game's heckler in the
    // game's thread once they've moved (TurnPings.waiting, when the wait ends); Root and Northgard only until 2026-12-10, when an Arcs
    // player's 26-hour turn in Gate against Keeper got nothing
    def slowOf(v : Voice) : List[String] =
        if (v == ratatoskr) ratSlow else if (v == agitator) agitatorSlow else if (v == satyr) satyrSlow else if (v == pamphleteer) pamphleteerSlow
        else if (v == sergeant) sergeantSlow else slowLines

    val agitatorSlow = List(
        "That turn took {hours} hours, {name}. Empires have collapsed quicker. Several did, waiting for you.",
        "{name} finally moved in {game}, after {hours} hours. The Reach had started drafting your obituary.",
        "{hours} hours, {name}! The court cards yellowed. The agents unionised.",
        "Welcome back, {name}! {hours} hours for one turn in {game}. The ambitions were declared out of sheer boredom.",
        "{name} moved in {game} after {hours} hours. A whole chapter of history, and you spent it thinking.",
        "{hours} hours, {name}. The Blight moves faster than you, and it has no legs.")

    val satyrSlow = List(
        "That turn took {hours} hours, {name}. Odysseus got home faster.",
        "{name} finally moved in {game}, after {hours} hours. The Oracle stopped answering calls.",
        "{hours} hours, {name}! The gods held a whole festival in the meantime. You weren't invited.",
        "Welcome back, {name}! {hours} hours for one turn in {game}. The Kraken took up crochet.",
        "{name} moved in {game} after {hours} hours. Sisyphus sends his regards, and some tips.")

    val pamphleteerSlow = List(
        "That turn took {hours} hours, {name}. The colonies drafted a constitution in less.",
        "{name} finally moved in {game}, after {hours} hours. The Gazette had already printed the retraction.",
        "{hours} hours, {name}! The ships rotted at anchor. The sailors took up farming.",
        "Welcome back, {name}! {hours} hours for one turn in {game}. The peace treaty expired of old age.",
        "{name} moved in {game} after {hours} hours. Read all about it: a general, finally decisive.")

    val sergeantSlow = List(
        "That turn took {hours} hours, {name}. The war ended and started again while you thought.",
        "{name} finally moved in {game}, after {hours} hours. The squad dug in deep enough to strike oil.",
        "{hours} hours, {name}! The tanks rusted. The infantry grew beards.",
        "Welcome back, {name}! {hours} hours for one turn in {game}. HQ declared you missing in action.",
        "{name} moved in {game} after {hours} hours. Command says thanks for joining the war.",
            "{hours} hours, {name}. The field radio was declared a historical artifact.",
            "{name} moved in {game} after {hours} hours. The enemy built a museum about the wait.",
            "After {hours} hours, {name} issues an order in {game}. The men had to be woken up to hear it.")

    val slowLines = List(
        "That turn took {hours} hours, {name}. Was it worth it? (It wasn't.)",
        "{name} finally moved in {game}, after {hours} hours. The crows had started a memorial.",
        "{hours} hours, {name}. Civilizations have risen and fallen faster. The Eyrie certainly has.",
        "Welcome back, {name}! {hours} hours for one turn in {game}. We kept your seat warm. Barely.",
        "{name} moved in {game} after {hours} hours. The Lizards had time to found a new religion.",
        "{hours} hours, {name}! The crows took bets. Nobody had you over twelve.",
        "{name}, your {hours}-hour turn in {game} has been added to the Woodland's history books. Under \"geology\".",
        "After {hours} hours, {name} makes a move in {game}. The forest bursts into polite applause.")

    def slow(game : String, user : String, hours : Long) : Unit = if (roleName.nonEmpty && DiscordBot.configured && TurnPings.hecklable(game)) try {
        TurnPings.lobbyOf(game).foreach { lobby =>
            val v = voiceOf(lobby.meta)
            TurnPings.mentionOf(user, TurnPings.table(game).nonEmpty).foreach { id =>
                Tournament.poster.execute { () =>
                    try {
                        if (roastedIn(game, id)) {
                            val line = pick(id, slowOf(v)).replace("{name}", "<@" + id + ">").replace("{game}", "**" + lobby.title + "**").replace("{hours}", hours.toString)
                            TurnPings.post(game, lobby, line, Nil, persona(v), now = true)
                        }
                    }
                    catch { case e : Exception => println("Heckler: " + e) }
                }
            }
        }
    }
    catch { case e : Exception => println("Heckler: slow turn not taken: " + e) }

    // the tournament changes
    val words = Set("roast-role", "roasts", "troll-intro")

    def change(word : String, rest : String) : String = word match {
        case "roast-role" =>
            if (rest.isEmpty) "not done: roast-role <role> or roast-role off"
            else {
                Files.createDirectories(file.getParent)
                Files.write(file, (rest.trim.stripPrefix("@") + "\n").getBytes(UTF_8))
                cached = (0L, None)
                if (rest.trim == "off") "no jabs" else "set; " + status
            }
        case "roasts" => status
        case "troll-intro" => intro()
    }

    // FIRST TROLL PINGS (2026-11-25, asked for: "look for a reason to give each troll member their first troll ping", then "not the
    // welcome, just look through their games and find something"): the "troll-intro" change gives every member with the role one jab, at
    // once, by their game's heckler, in the thread of the game it is about, for the first of these found in their games:
    //   waiting      a game still going has been waiting on them (TurnPings' wait, and for how long)
    //   last         they're last on VP in a Root game still going (the clients' status reports, Turns.status), to the leader
    //   finishedlast they finished last in a finished game (ranking/results.tsv: its seats, factions and final scores)
    //   pings        a game needed 4 or more turn pings for them (turns/pings.tsv)
    //   behind       8 VP or more behind the leader in a Root game still going
    //   lost         they lost a finished game, to its winner
    // Nothing found, nothing posted: there is no welcome. Each member gets one (turns/troll-intros.tsv, their Discord user ID), and running
    // it again only reaches members who got nothing before. The result says what each got, or why nothing.
    val intros = TurnPings.dir.resolve("troll-intros.tsv")

    // the server's members with the role (Discord gives 1000 a page)
    def roleMembers(g : String, role : String) : List[String] = {
        var out = List[String]()
        var after = "0"
        var more = true
        while (more) {
            val page = DiscordServer.call("GET", "/guilds/" + g + "/members?limit=1000&after=" + after).toOption.map(DiscordServer.list).getOrElse(Nil)
            page.foreach { m =>
                val id = m.get("user").collect { case u : Map[_, _] => u.asInstanceOf[Map[String, Any]] }.map(DiscordServer.str(_, "id")).getOrElse("")
                val roles = m.get("roles").collect { case l : List[_] => l.collect { case s : String => s } }.getOrElse(Nil)
                if (id.nonEmpty && roles.contains(role))
                    out :+= id
                if (id.nonEmpty) after = id
            }
            more = page.size == 1000
        }
        out
    }

    case class Seat(game : String, lobby : TurnPings.Lobby, seat : String, user : String)

    // a finished game's seat, from its reported result: won, faction, score
    case class Finish(seat : Seat, won : Boolean, faction : String, score : Int, winner : String, top : Int, lowest : Boolean, time : String)

    def intro() : String = {
        val g = DiscordBot.guild.getOrElse(return "not done: no Discord server known")
        cached = (0L, None)
        val role = roleId.getOrElse(return "not done: " + status)
        val done = Backup.rows(intros).flatMap(_.headOption).toSet
        val members = roleMembers(g, role)
        if (members.isEmpty)
            return "no member has the role"
        val now = System.currentTimeMillis

        // the Discord user ID each seat's user pings (asked once per user: a username may need the bot to look it up)
        val ids = scala.collection.mutable.Map[(String, Boolean), Option[String]]()
        def idOf(u : String, game : String) = { val t = TurnPings.table(game).nonEmpty ; ids.getOrElseUpdate((u, t), TurnPings.mentionOf(u, t)) }

        // a game the heckler can post in: a tournament table, or a game whose turns webhook is set
        def postable(l : TurnPings.Lobby, game : String) = TurnPings.table(game).nonEmpty || TurnPings.webhookFor(l.meta, game).nonEmpty

        // every seat of every game the site has turn reports for, by the Discord user ID it pings
        val seats : Map[String, List[Seat]] = Turns.all.keys.toList.sorted.flatMap { game =>
            TurnPings.lobbyOf(game).filter(l => TurnPings.metas.contains(l.meta) && postable(l, game)).toList.flatMap { l =>
                l.lines.map(_.split(' ').toList).collect { case "user" :: s :: u :: _ => (s, u) }.flatMap { case (s, u) =>
                    idOf(u, game).map(_ -> Seat(game, l, s, u))
                }
            }
        }.groupBy(_._1).map { case (k, l) => k -> l.map(_._2) }

        // every seat of every finished game, newest first, by the Discord user ID it pings
        val finished : Map[String, List[Finish]] = Backup.rows(Ranking.results).flatMap {
            case game :: meta :: time :: _ :: sides :: _ if TurnPings.metas.contains(meta) =>
                val all = sides.split(';').toList.flatMap(t => t.split(":", 2).toList match {
                    case w :: rest :: Nil if w == "W" || w == "L" => rest.split('/').toList match {
                        case u :: f :: _ :: _ :: sc :: _ => Some((w == "W", u, f.replace('_', ' '), if (sc == "D") 999 else sc.toIntOption.getOrElse(0)))
                        case _ => None
                    }
                    case _ => None
                })
                val win = all.filter(_._1).maxByOption(_._4)
                TurnPings.lobbyOf(game).filter(l => postable(l, game)).toList.flatMap { l =>
                    all.filter(_._2 != "*").flatMap { case (won, u, f, sc) =>
                        idOf(u, game).map(_ -> Finish(Seat(game, l, "", u), won, f, sc, win.map(_._3).getOrElse("the winner"), win.map(_._4).getOrElse(0),
                            all.size > 1 && all.forall(_._4 >= sc) && all.exists(_._4 > sc), time))
                    }
                }
            case _ => Nil
        }.groupBy(_._1).map { case (k, l) => k -> l.map(_._2).sortBy(_.time).reverse }

        def going(s : Seat) = !TurnPings.over(s.game)

        def vp(t : String) = t.split(":").toList match { case _ :: f :: v :: _ => Some((f.replace('_', ' '), if (v == "D") 999 else v.toIntOption.getOrElse(0))) ; case _ => None }

        // a Root game's standings from its last status report: (faction, VP) by seat
        def standings(s : Seat) = Turns.status(s.game).filter(_.contains(":")).flatMap(t => t.split(":").headOption.flatMap(seat => vp(t).map(seat -> _)))

        def score(meta : String, n : Int) = if (n == 999) "a dominance" else n + (if (TurnPings.nortMetas.contains(meta)) " fame" else " VP")

        members.map { id =>
            if (done.contains(id))
                "<@" + id + ">: had their first one already"
            else {
                val mine = seats.getOrElse(id, Nil)
                val live = mine.filter(going)
                val ends = finished.getOrElse(id, Nil)
                val v = (s : Seat) => voiceOf(s.lobby.meta)
                def line(s : Seat, key : String) = v(s).lines.get(key).map(l => pick(id, l).replace("{name}", "<@" + id + ">").replace("{game}", "**" + s.lobby.title + "**"))

                val waiting = live.flatMap { s =>
                    TurnPings.latest.get(s.game).filter(_.users.contains(s.user)).map(_ => s -> TurnPings.since.getOrElse((s.game, s.user), 0L))
                }.sortBy(_._2).headOption.flatMap { case (s, since) =>
                    val hours = if (since > 0) ((now - since) / (60 * 60 * 1000L)).toInt else -1
                    val how = if (hours < 0) "a while" else if (hours < 1) "a few minutes" else if (hours == 1) "an hour" else if (hours < 48) hours + " hours" else (hours / 24) + " days"
                    line(s, "intro-waiting").map(l => (s, "waiting", l.replace("{time}", how)))
                }

                def vpLine(key : String, ok : (Int, Int) => Boolean) = live.filter(s => TurnPings.rootMetas.contains(s.lobby.meta)).flatMap { s =>
                    val all = standings(s)
                    for {
                        (_, (faction, mv)) <- all.find(_._1 == s.seat)
                        (_, (leader, top)) <- all.maxByOption(_._2._2)
                        if all.size > 1 && top > mv && ok(mv, top) && (key != "intro-last" || all.forall(_._2._2 >= mv))
                        l <- line(s, key)
                    } yield (s, key.stripPrefix("intro-"), l.replace("{faction}", "**" + faction + "**").replace("{vp}", mv.toString)
                        .replace("{leader}", "**" + leader + "**").replace("{top}", score(s.lobby.meta, top)).replace("{gap}", (top - mv).toString))
                }.headOption

                def finishLine(key : String, ok : Finish => Boolean) = ends.filter(ok).flatMap { f =>
                    line(f.seat, key).map(l => (f.seat, key.stripPrefix("intro-"), l.replace("{faction}", "**" + f.faction + "**").replace("{score}", score(f.seat.lobby.meta, f.score))
                        .replace("{winner}", "**" + f.winner + "**").replace("{top}", score(f.seat.lobby.meta, f.top))))
                }.headOption

                val pings = mine.map(s => s -> TurnPings.pings.getOrElse((s.game, s.user), Nil).size).filter(_._2 >= 4).sortBy(-_._2).headOption.flatMap { case (s, n) =>
                    line(s, "intro-pings").map(l => (s, "pings", l.replace("{n}", n.toString)))
                }

                val chosen : Option[(Seat, String, String)] = waiting
                    .orElse(vpLine("intro-last", (_, _) => true))
                    .orElse(finishLine("intro-finishedlast", _.lowest))
                    .orElse(pings)
                    .orElse(vpLine("intro-behind", (mv, top) => top - mv >= 8))
                    .orElse(finishLine("intro-lost", f => !f.won))

                chosen match {
                    case None => "<@" + id + ">: nothing found (" + live.size + " games going, " + ends.size + " finished, that the site can post in)"
                    case Some((s, why, text)) =>
                        val voice = v(s)
                        TurnPings.post(s.game, s.lobby, text, Nil, persona(voice) + (if (voice == crow) gifFor(if (text.contains("29 VP")) "lost29" else why match { case "finishedlast" | "last" => "finishedlast" ; case w => w }, s.game).getOrElse("") else ""))
                        Ranking.append(intros, Backup.row(id, s.game, why, Ranking.now()))
                        "<@" + id + "> (" + TurnPings.nameOf(s.lobby, s.user) + "): " + why + " in " + s.lobby.title + " (" + s.game + ")"
                }
            }
        }.mkString("\n  ", "\n  ", "")
    }

    def status : String = roleName match {
        case None => "no roast role (roast-role off)"
        case Some(n) =>
            val g = DiscordBot.guild.getOrElse(return "the role is @" + n + "; no Discord server known")
            cached = (0L, None)
            roleId match {
                case None => "the role is @" + n + ", but the server has no role of that name (make it with: role " + n + " | mentionable, then self-role " + n + ")"
                case Some(id) =>
                    val count = DiscordServer.call("GET", "/guilds/" + g + "/members?limit=1000").toOption.map(b =>
                        ("\"" + id + "\"").r.findAllMatchIn(b).size).map(_ + " members have it").getOrElse("members not counted")
                    "the role is @" + n + " (" + id + "): " + count + (if (SelfRoles.listed.contains(id)) ", and members may pick it" else "; members can't pick it yet (self-role " + n + ")")
            }
    }

    // ROOT: the Court Crow, a Corvid jester
    val crow = Voice("The Court Crow", "lfg/webhooks/heckler-root.png", Map(
        "turn" -> List(
            "{name}, it's your turn. Take your time. The game's only been going since the Marquise was a kitten.",
            "Oh good, it's {name}'s turn. Grab a snack, everyone.",
            "{name}, I've prepared a list of your best moves. It's blank. Good luck.",
            "Your move, {name}. I've seen trees make faster decisions, and they're rooted.",
            "{name}, statistically you're due for a good turn. Statistically.",
            "Your turn, {name}. Remember your last one? Neither does anyone else. It was that forgettable.",
            "{name}, it's your turn. Please don't do what you did last time.",
            "Your strategy is like the forest at night, {name}: nobody can see it, including you.",
            "{name}, I've watched worms with better long-term plans.",
            "The other factions met and voted, {name}. They'd like you to keep playing exactly like this.",
            "Your turn, {name}. If you're going to lose, at least lose quickly.",
            "{name}, every move you make is a gift to someone. Usually not you.",
            "Caw! Your turn, {name}. The whole Woodland is holding its breath. Mostly to stop laughing.",
            "{name}, it's your move. I've already plotted against it. Face down, of course.",
            "Your turn, {name}. Try not to give the Vagabond another item this time.",
            "Ah, {name}. The forest asked me to remind you that crafting is allowed. Encouraged, even.",
            "{name}'s turn! Quick, everyone, act surprised when they forget Evening again.",
            "It's your turn, {name}. The cats have built three sawmills while you were away. Just saying.",
            "{name}, your turn. I'd tell you the winning move, but where's the fun in that?",
            "Wake up, {name}! Even the Lizards' Lost Souls have moved since your last turn.",
            "{name}, your turn. The Woodland has been quiet. Too quiet. Go on, ruin it.",
            "Your move, {name}. I've already told the Vagabond where you keep your things.",
            "{name}, it's your turn. The score track misses you. It hasn't seen your marker move in ages.",
            "Your turn, {name}. Birdsong, Daylight, Evening. In that order. All three. I believe in you. A little.",
            "{name}! Your turn. The other factions are pretending to look at their phones. They're watching you. Closely. Gleefully.",
            "Your move, {name}. Whatever you're planning, the dice have already read it and they're not impressed.",
            "{name}, it's your turn. Rule a clearing. Any clearing. Just to see what it feels like.",
            "Caw! {name}, your turn. I'd give you advice, but crows charge by the card and you don't have enough.",
            "Your turn, {name}. Points are the little numbers along the edge of the board. Try collecting some.",
            "{name}, your turn. The cats, the birds and the rabbits all agree: you're the one nobody's worried about.",
            "Your move, {name}. The forest is full of ambushes. Most of them are your own ideas.",
            "{name}, it's your turn. I've seen better hands at a game of Go Fish. Played by fish.",
            "Your turn, {name}. Do something bold. Or do something. At this point either is fine.",
            "{name}, your turn! The table has a sweepstake on how long this takes. The long odds are looking good.",
            "Your turn, {name}. Somewhere, a Root designer just felt a disturbance in the forest.",
            "{name}, it's your move. I'd say \"go big or go home\", but home is the only clearing you rule."),
        "defend" -> List(
            "{name}, you're under attack. On the bright side, you were losing anyway.",
            "Have you considered surrendering in advance, {name}? It saves time.",
            "Your warriors asked me to tell you they quit, {name}.",
            "Under attack, {name}! Do you have an ambush, or are you bluffing? I know. I always know.",
            "{name}, they're hitting you. Remember: you can't lose warriors you never placed. Think about it.",
            "Someone's battling {name}. I've got a seed on the attacker. Nothing personal.",
            "Defend yourself, {name}! Or don't. The crows will tidy up either way.",
            "{name}, someone's at your clearing with swords. Holding an ambush? Asking for the crows. And the attacker.",
            "Battle incoming, {name}! Your warriors are looking at you. You're looking at your hand. Nobody likes what they see.",
            "{name}, they've come for you. Defend with honour. Or with a mouse ambush. Honour is overrated.",
            "Under attack, {name}! The defender takes the lower roll, they say. Nobody said how much lower.",
            "{name}, your warriors are lined up and ready. Ready to be removed, mostly.",
            "Swords out, {name}! Somebody thinks your clearing is easy pickings. I can't think where they got that idea.",
            "{name}, attacked again? You must be very popular. Or very soft. The crows know which.",
            "Hold the line, {name}! It's a short line. It won't take long."),
        "battle" -> List(
            "Attacking again, {name}? The defenders are starting to feel sorry for you.",
            "Roll, {name}. The dice have been looking forward to this.",
            "{name}, your battle needs you. Roll high. Or roll at all, really.",
            "A battle! {name}, may the dice be kinder to you than your last three moves were.",
            "{name} is attacking. Bold. Ill-advised, but bold.",
            "{name}, roll the dice. Both of them. No, you don't get to pick which one's yours.",
            "Charge, {name}! The crows have pulled up a branch for the show.",
            "{name}, you started this battle. Do try to end it with some warriors left. Any number. One.",
            "Battle, {name}! The attacker takes the high roll. The dice heard you were attacking and rolled their eyes.",
            "{name}, a battle! The defender's already laughing. Prove them wrong. I dare you.",
            "Your battle, {name}. I've brought popcorn. Crows love popcorn. And carnage."),
        "banished" -> List(
            "{name}, the Bats are shooing you out. Mind the door on your way.",
            "Banished, {name}! Don't worry, the next clearing over is lovely this time of year.",
            "{name}, the Council has voted. You're out. It was unanimous. The Bats didn't even need to count.",
            "Shoo, {name}! The Bats are sweeping you out like last night's crumbs.",
            "{name}, you've been banished. Look on the bright side: new clearing, new mistakes."),
        "banish" -> List(
            "{name}, time to banish someone. Shoo them nicely. Or not.",
            "{name}, the Bats are ready to shoo. Pick someone rude. Everyone's rude.",
            "Banishing time, {name}. Democracy in action: you decide, they leave.",
            "{name}, wave the broom. Somebody's been sitting in your assembly without an invitation."),
        "keep" -> List(
            "Pick your cards, {name}. Hint: the birds are the good ones. Probably.",
            "{name}, choose wisely. I'll be watching which ones you throw away.",
            "{name}, a fresh hand! Enjoy it. It's the best it will ever look.",
            "Choose your cards, {name}. Keep the ones that win. Ha. As if you'll know which those are.",
            "{name}, card selection time. The deck tried its best. Now it's your turn to waste it."),
        "handlimit" -> List(
            "Too many cards, {name}! Hoarding is my thing. Discard some.",
            "{name}, your hand limit says no. Drop the ones you were never going to play anyway.",
            "{name}, five cards, not a library. Throw some back.",
            "Hand limit, {name}! I'll take the discards. Crows love shiny things. Even your shiny things.",
            "{name}, you've hoarded more cards than plans. Drop a few. Or a few dozen."),
        "draft" -> List(
            "Your pick, {name}. Take the Corvids. You won't. But you should.",
            "{name}, pick a faction. Any faction. The Woodland can't wait all day. Well, it can. It does.",
            "{name}, the draft awaits. Pick the faction that suits you. I suggest one that loses gracefully.",
            "Draft time, {name}! Whatever you pick, someone else will win with the one you passed.",
            "{name}, choose a faction. The Woodland is betting on which one you'll ruin.",
            "Your pick, {name}. The Vagabond's still there. Everyone's scared of the Vagabond. Don't be everyone. Or do."),
        "pickdeck" -> List("{name} picks the deck. Choose the one where you win, obviously.",
            "{name}, choose a deck. Fifty-four cards and you'll still draw the wrong one.",
            "Deck pick, {name}. Pick the one with the most ambushes. You'll need them."),
        "pickmap" -> List("{name} picks the map. Somewhere with lots of places to hide your mistakes, please.",
            "{name}, choose the map. Pick one with rivers. You'll want somewhere to throw your plans.",
            "Map pick, {name}! Whichever you choose, you'll be lost on it by round three."),
        "picklandmark" -> List("{name}, pick a landmark. Something to look at while you lose.",
            "{name}, a landmark! Choose one you'll walk past on the way to losing.",
            "Landmark pick, {name}. Something nice to look at from last place."),
        "partisans" -> List("{name}, the Partisans want in. They're like me: they only show up when it's messy.",
            "{name}, Partisans! Discard half your hand for one hit. Sounds like your usual trade.",
            "The Partisans call, {name}. They're very passionate. Just like your losing streak."),
        "prisoners" -> List("{name}, prisoners to deal with. I hear the Knaves run a lovely little jail.",
            "{name}, prisoners to sort out. Treat them well. They've seen your strategy up close.",
            "Prisoners, {name}! Interrogate them about how you got here. They'll know better than you."),
        "entreat" -> List("{name}, you've been entreated. Politely! How unusual for this table.",
            "{name}, the Council wants a word. Be nice. They have bats.",
            "Entreated, {name}! Somebody asked you nicely. Savour it. It won't happen again."),
        "hospitals" -> List("{name}, Field Hospitals: is that cat worth a card? Be honest.",
            "{name}, Field Hospitals! A card for a cat. That's the exchange rate. The cats are flattered.",
            "Patch them up, {name}? They'll only get knocked down again. Your call, nurse."),
        "pond" -> List("{name}, the deck or the Pond? Either way, the frogs are judging you.",
            "{name}, the Pond calls. Something in there is croaking your name. It's laughing.",
            "Deck or Pond, {name}? One has cards, the other has frogs and regret."),
        "setup" -> List("Set up, {name}. Every great disaster starts with a single warrior.",
            "{name}, set up your faction. This is the last time your position looks this good.",
            "Place your pieces, {name}. Enjoy the optimism while it lasts.",
            "Set up, {name}. The crows have already reserved seats near your home clearing.",
            "{name}, it's setup. Nothing has gone wrong yet. Savour it."),
        "intro-waiting" -> List(
            "Caw! Welcome to the trolls, {name}. I've been watching {game}. It's been waiting on you for {time}. The whole Woodland has aged.",
            "{name}, you joined the trolls! Lovely. Meanwhile {game} has been waiting on you for {time}. I've started nesting in it."),
        "intro-last" -> List(
            "Welcome to the trolls, {name}! I see your {faction} sits on {vp} VP in {game}, dead last. {leader} has {top}. I'll be here all game.",
            "{name}, a troll at last! Let's look at {game}... {faction}, {vp} VP, last place. {leader} on {top}. Oh, this will be fun."),
        "intro-finishedlast" -> List(
            "Caw! I went through your old games, {name}. {game}: {faction}, {score}, dead last. {winner} won with {top}. The crows still talk about it.",
            "{name}, welcome to the trolls. I found {game} in the archives. Last place, {score}, as the {faction}. I had it framed."),
        "intro-pings" -> List(
            "{name}! I counted. {game} needed {n} turn pings to get you moving. {n}! The crows have shorter attention spans and even we noticed.",
            "Welcome to the trolls, {name}. Fun fact: {game} pinged you {n} times. I'm number {n} plus one."),
        "intro-behind" -> List(
            "{name}, your {faction} in {game}: {vp} VP. {leader}: {top}. That's {gap} VP of daylight. I can see it from my perch.",
            "Welcome to the trolls, {name}! {gap} VP behind {leader} in {game}. Don't worry, I'm sure they'll slow down. They won't."),
        "intro-lost" -> List(
            "Caw! Digging through your games, {name}. {game}: you lost as the {faction} with {score}. {winner} won with {top}. I remember everything.",
            "{name}, welcome. Remember {game}? You don't want to. The {faction}, {score}, and {winner} winning with {top}. I'll be bringing it up."),
        "reminder" -> List(
            "It's been 12 hours, {name}. The Eyrie has had three leaders since your last move.",
            "Moss has started growing on your warriors, {name}.",
            "Reminder, {name}: Root is a game where you take turns. This is one of them.",
            "I've seen glaciers with more momentum, {name}.",
            "Still waiting, {name}. The crows have started a betting pool on when you'll move.",
            "{name}, a reminder: the game hasn't moved. I checked. Twice.",
            "Caw. Caw. CAW. That's crow for \"{name}, it's still your turn\".",
            "{name}, the Woodland has grown a new forest waiting for you. Several, actually.",
            "{name}, the Vagabond has finished three quests while you've been away. Three.",
            "Still your turn, {name}. The Marquise's sawmills have started composing protest songs.",
            "{name}, the Lizards have converted a whole clearing out of boredom. Your turn.",
            "Caw, {name}. The Duchy dug a tunnel to your house to check you're still alive. Are you?",
            "{name}, the Eyrie Decree has been rewritten twice while it was your turn. Rewritten by the crows. Out of boredom.",
            "Your turn is still here, {name}. Like a cat on a keyboard, it isn't going anywhere.",
            "{name}, the forest wonders if you've gone into hibernation. The forest isn't sure Root factions can.",
            "Hello? {name}? The Riverfolk have started charging the table for waiting time."),
        "asked" -> List(
            "{name}, the Woodland needs a word. Make it a quick one.",
            "You're wanted, {name}. Not by anyone in particular. Just the game. Same thing.",
            "{name}, a question for you. No pressure. Everyone is just waiting. Staring. Sharpening things.",
            "Your answer, {name}. The crows are listening. We're always listening.",
            "{name}, the game would like your input. It'll probably regret it.")))

    // NORTHGARD: Ratatoskr, carrying the eagle's insults down Yggdrasil (a library equal to the crow's, 2026-11-26, asked for)
    val ratatoskr = Voice("Ratatoskr", "lfg/webhooks/heckler-ratatoskr.png", Map(
        "turn" -> List(
            "Up the tree and down again, {name}! The eagle says it's your turn, and that you'd better not waste it.",
            "{name}! The eagle at the top of Yggdrasil says it has seen better clans. It names several. Your turn.",
            "Your turn, {name}. Nidhogg says hello. Nidhogg also says your borders look delicious.",
            "Quick, {name}! Play a card. The eagle is timing you and frankly it's embarrassing for both of us.",
            "{name}, the eagle asks if you know that Recruit puts units on the map. Not in your pocket. On the map.",
            "It's your turn, {name}. I ran nine realms to tell you, and you'd better make it worth my legs.",
            "{name}, the gods are watching your turn. Well, one is. He's laughing.",
            "Your turn, {name}. The skalds are standing by. They've already got a rhyme for \"blunder\".",
            "{name}, the eagle says your strategy is like fog on a fjord: thick, cold, and nobody can see through it. Including you.",
            "It's your turn, {name}. Remember last turn? The eagle does. It's been telling everyone.",
            "{name}, statistically you're due for a good turn. The Norns disagree. The Norns are never wrong.",
            "Your move, {name}. I've seen frozen lakes make faster decisions.",
            "{name}, the other clans held a Thing about you. They voted to let you keep playing exactly like this.",
            "It's your turn, {name}. Please, for the sake of Valhalla, do something with your lore.",
            "{name}, every card you play is a gift. Mostly to your neighbours.",
            "Your turn, {name}! The eagle bets you'll pass too early again. The eagle loves easy money.",
            "{name}, it's your turn. Odin gave an eye for wisdom. What are you giving for yours? Apparently nothing.",
            "Wake up, {name}! Even the Draugr have moved since your last turn, and they're dead.",
            "Your turn, {name}. If you're going to lose, lose quickly. Winter is coming and I have nuts to bury.",
            "{name}, the eagle says if you build one more Carved Stone and call it a plan, it's coming down there itself.",
            "{name}! I raced down nine hundred branches to say it's your turn. Make it worth the splinters.",
            "Your turn, {name}. The eagle says you play like a Draugr: slow, cold, and mostly lost.",
            "{name}, it's your turn. The Norns are weaving your fate. They've run short of thread for the good bits.",
            "Your move, {name}. Even the Kobolds have a better economy, and they trade in pebbles.",
            "{name}! The eagle wants to know whether you've ever heard of food. It's the stuff that keeps your clan alive.",
            "Your turn, {name}. The skalds are tuning their harps. They've got a funny one ready.",
            "{name}, it's your turn. Explore a tile. Any tile. The map won't uncover itself.",
            "Your move, {name}. Odin's ravens flew over your territory. They came back laughing.",
            "{name}, the eagle says your lore tree is more of a lore twig. Your turn.",
            "Your turn, {name}! The Fallen Valkyrie is looking for someone weak. She's looking your way.",
            "{name}, it's your turn. If you're waiting for the Norns' advice, they've gone out for mead.",
            "Your move, {name}. The eagle has seen ravens build better nests than you build towns.",
            "{name}, your turn! I'll hold the nuts. You hold your nerve. One of us will manage.",
            "Your turn, {name}. Remember: the fame track goes up. Up. That's the way you're meant to go."),
        "defend" -> List(
            "{name}, you're under attack! The eagle saw it coming. You, apparently, didn't.",
            "Someone's at your gate, {name}. The dragon at the roots says to bring snacks.",
            "{name}, a fight! The eagle says it's betting against you. The eagle is usually right.",
            "Under attack, {name}! Did you build that Defense Tower? No? Bold.",
            "{name}, they're coming for your land. Defend it! Or don't, the eagle needs material.",
            "Shields up, {name}! Oh. You don't have any. Never mind.",
            "{name}, someone wants your territory. Honestly, the eagle can't think why.",
            "{name}, enemies at the border! The eagle's grabbed a front-row seat on the branch.",
            "Raiders, {name}! Hope your units have had their porridge.",
            "{name}, someone's knocking on your longhouse with an axe. Answer it bravely.",
            "Under attack, {name}! The eagle wants you to know it predicted this. It predicts everything bad about you.",
            "{name}, your territory is being visited. Rudely. With weapons.",
            "To arms, {name}! Or to whatever you've got. A spoon? Fine. Spoons."),
        "fight" -> List(
            "{name}, your fight! May your axes be sharper than your strategy.",
            "A fight, {name}! The eagle says roll well. Nidhogg says roll badly. I just carry the messages.",
            "{name} is attacking. Bold. Ill-advised, but bold.",
            "Roll the die, {name}. It has been looking forward to this. It has a skull on it, you know.",
            "{name}, your raiders are ready. The defenders are less scared than you'd hope.",
            "{name}, the die is cast. Literally. Go on, cast it.",
            "Battle, {name}! The skalds are ready to sing. Win, and it's an epic. Lose, and it's a limerick.",
            "{name}, your fight. The eagle has wagered three nuts against you. My nuts. I'm nervous.",
            "Into the fray, {name}! Mind the axes. Especially your own.",
            "{name}, swing hard! The defenders have their shields up and their eyebrows raised.",
            "A fight, {name}! Valhalla has a table free. The eagle hopes it's for the other side. Mostly."),
        "trade" -> List(
            "Harvest trading, {name}! The eagle says no one will give you a fair deal. The eagle is a cynic.",
            "{name}, time to trade. Try not to swap your last food for wood again.",
            "Trading, {name}! Two wood for one food? The Kobolds would be proud.",
            "{name}, the harvest is in. All three of it. Trade wisely.",
            "{name}, the market's open. Trade like a Goat, not like a goat.",
            "Trade time, {name}! Remember: the other clans can count, even if you're hoping otherwise.",
            "{name}, haggle well. The eagle has seen you trade, and it was ugly.",
            "Trading, {name}! Two food for one wood is not a bargain, whatever they tell you.",
            "{name}, the harvest market is open. Buy low, sell high, or just give it all away like usual."),
        "winter" -> List(
            "Winter is here, {name}. The eagle wants to know if you remembered food this year.",
            "{name}, Winter! I've buried my nuts. Did you store anything?",
            "Brr, {name}. Winter. The dragon at the roots says frozen clans taste the same.",
            "{name}, Winter's bill is due. The eagle has a feeling you'll be paying in Unrest.",
            "Winter, {name}. Count your food. Count it again. It didn't grow.",
            "{name}, Winter has come. The snow is deep, your stores are shallow.",
            "Winter, {name}! Pay up in food and wood, or pay up in shame.",
            "{name}, the long night is here. I hope you counted your firewood. Twice. Then a third time.",
            "Winter, {name}. The eagle asks if you have enough wood. The eagle already knows the answer.",
            "{name}, the frost giants want their share. Pay Winter, or meet Unrest."),
        "kobold" -> List(
            "{name}, the Kobolds want to trade. Watch your purse, they're worse than me.",
            "The Kobolds are here, {name}. They've seen your stockpile and they're laughing.",
            "{name}, Kobolds! Count your fingers after shaking hands.",
            "The Kobolds offer a deal, {name}. The Kobolds always win the deal. Always.",
            "{name}, Kobold trading. Keep an eye on your wood. Keep the other eye on your food.",
            "The Kobolds smell desperation, {name}. They've come straight to you."),
        "cards" -> List(
            "Pick a card, {name}. The eagle says pick the good one. Helpful bird.",
            "{name}, a card to pick! The eagle has opinions. They're all rude.",
            "Choose, {name}. The eagle will be watching which one you leave for your neighbour.",
            "{name}, pick a card. Not that one. Or maybe that one. The eagle shrugs.",
            "Card time, {name}! The development row is open. Develop something. Anything.",
            "{name}, choose a card. The eagle has already guessed which and it's laughing.",
            "Choose, {name}! Your neighbour is praying you take the bad one."),
        "draft" -> List(
            "{name}, pick your clan. The eagle says pick the Squirrels. I agree, for no reason at all.",
            "Pick a clan, {name}. Any clan. They all lose the same way under you.",
            "{name}, pick your clan. The eagle has a list of the ones you've lost with. It's long.",
            "Draft time, {name}! Pick a clan, then pick a better strategy than last time.",
            "{name}, choose your clan. Nidhogg has a menu too. Your clan's on it."),
        "setup" -> List(
            "{name}, place your clan. Somewhere with food this time, the eagle suggests.",
            "Set up, {name}. Every great saga starts with three units on a bad tile.",
            "{name}, place your first units. Somewhere warm. Somewhere with food. Somewhere smart. Pick one.",
            "Setup, {name}. The eagle hopes your starting tiles have more resources than your plans.",
            "{name}, plant your banner. Not in the lake this time."),
        "raid" -> List(
            "{name}, your raid! The longships are ready. Are you?",
            "Raid time, {name}. Try to come back with more than seasickness.",
            "{name}, the longships are ready. Bring back plunder, not excuses.",
            "Raid, {name}! The sea is cold, the loot is far, and your crew is nervous.",
            "{name}, set sail! The eagle hopes you can tell port from starboard.",
            "Raid time, {name}. Even Kraken laughs at your seamanship."),
        "event" -> List(
            "{name}, an event! Even the Norns had to look twice at your luck.",
            "An event, {name}. The gods are bored and you're the entertainment.",
            "An event, {name}! The gods rolled the dice. They roll better than you.",
            "{name}, an event. The Norns wrote it just for you. They have a sense of humour.",
            "{name}, something's happening! The eagle hopes it's bad. For you.",
            "An event, {name}. Loki was involved. Loki is always involved."),
        "asked" -> List(
            "{name}, the game needs you. The eagle says it's been a while.",
            "Your answer, {name}. Quickly, before Ragnarok.",
            "{name}, the North asks a question. Answer before Fimbulwinter.",
            "You're needed, {name}. The eagle is tapping its talons.",
            "{name}, the game awaits your word. Choose it wisely. Or at all.",
            "Quick, {name}! Even the Draugr are getting impatient, and they have eternity."),
        "intro-waiting" -> List(
            "Welcome to the trolls, {name}! The eagle says {game} has been waiting on you for {time}. The eagle has a lot to say about that.",
            "{name}! Ratatoskr here, your new heckler. {game} has waited {time} for you. I've run up Yggdrasil and back a dozen times since."),
        "intro-finishedlast" -> List(
            "Welcome to the trolls, {name}! The eagle remembers {game}: the {faction}, {score}, last of all. {winner} took it with {top}. The eagle never forgets.",
            "{name}, a troll at last! I dug up {game}: last place as the {faction}, {score}. {winner} had {top}. The skalds still sing it. Badly."),
        "intro-pings" -> List(
            "{name}! The eagle counted: {game} needed {n} turn pings to wake you. I ran up and down Yggdrasil for every one of them.",
            "Welcome to the trolls, {name}. {game} pinged you {n} times. My legs remember each one."),
        "intro-lost" -> List(
            "Welcome to the trolls, {name}! The eagle sends its regards from {game}, where the {faction} lost with {score} and {winner} won with {top}.",
            "{name}! Remember {game}? The eagle does: the {faction}, {score}, and {winner} winning with {top}. It brings it up at every feast."),
        "reminder" -> List(
            "{name}, I've run up and down the World Tree twice waiting for you. My legs are tired.",
            "Still your turn, {name}! The eagle has started composing a poem about you. It is not flattering.",
            "{name}! Nidhogg has finished gnawing a whole root while you were away. Your turn.",
            "A reminder from the top of Yggdrasil, {name}: the year won't harvest itself.",
            "{name}, moss is growing on your warriors. Moss! In the North!",
            "Still waiting, {name}. The eagle has started a betting pool on when you'll move.",
            "Chitter chitter. That's squirrel for \"{name}, it's STILL your turn\".",
            "{name}, three Winters have passed in the time you took. Figuratively. The eagle wants them to be literal.",
            "{name}, the eagle has fallen asleep waiting. That's never happened before.",
            "Still your turn, {name}. The Draugr are getting restless. So is everyone else.",
            "{name}, the Kobolds have built a small kingdom waiting for you. Your turn.",
            "Reminder, {name}: Yggdrasil has grown a new branch since your last move. I've run up it twice.",
            "{name}, the frost has reached your units' beards. Your turn.",
            "The eagle has written three sagas about your absence, {name}. All tragedies.")))

    // Ratatoskr's own lines for each clan's turn, half the time (as the crow's factionTurns)
    val clanTurns : Map[String, List[String]] = Map(
        "Stag" -> List(
            "Your turn, {name}. Lots of fame, the Stag Clan. Shame about everything else.",
            "{name}, the Stag's antlers are very pretty. Use them for something.",
            "{name}, the Stag Clan is famous. For what, the eagle can't remember.",
            "Your turn, {name}. Proud antlers, humble results."),
        "Wolf" -> List(
            "{name}, your wolves are howling. At you, mostly.",
            "Your turn, {name}. A Wolf Clan that doesn't attack is just a big dog.",
            "{name}, your wolves look hungry. Feed them a fight. Not your own units again.",
            "Your turn, {name}. The pack follows its leader. Into trouble, usually."),
        "Raven" -> List(
            "{name}, your Ravens have explored half the map and own none of it. Your turn.",
            "Your turn, {name}. Fly somewhere useful this time.",
            "{name}, the Ravens fly far. Their plans don't. Your turn.",
            "Your turn, {name}. All that scouting and still no idea where you are going."),
        "Goat" -> List(
            "{name}, the Goats are the Goats. Your turn. Bleat if you need help.",
            "Your turn, {name}. All that food and still no plan.",
            "{name}, the Goats have food for days. Ideas for minutes. Your turn.",
            "Your turn, {name}. Butt heads with someone. It's what Goats are for."),
        "Boar" -> List(
            "{name}, the Boar Clan charges! Into what, nobody knows.",
            "Your turn, {name}. The Boars want a fight. You want a nap. Compromise.",
            "{name}, the Boars snort and stamp. Then they look at you for orders. Awkward.",
            "Your turn, {name}. Tusks out. Brains in, preferably."),
        "Bear" -> List(
            "{name}, Kaija's waiting. She's a bear. She's not patient.",
            "Your turn, {name}. Wake the Bear Clan up, it's not Winter yet.",
            "{name}, the Bear Clan stirs. Kaija yawns. Your opponents relax.",
            "Your turn, {name}. Even Kaija thinks you've been hibernating long enough."),
        "Snake" -> List(
            "{name}, scorch something. Anything. The Snake Clan is getting cold.",
            "Your turn, {name}. Slither faster.",
            "{name}, the Snakes hiss. The other clans hiss back. Nobody's scared.",
            "Your turn, {name}. Shed that old strategy. It was ugly."),
        "Dragon" -> List(
            "{name}, the Pyre's hungry. So is everyone else at the table, for your land.",
            "Your turn, {name}. A Dragon Clan that won't burn anything. How quaint.",
            "{name}, the Pyre waits. Light something. Not your own plans.",
            "Your turn, {name}. Dragons are meant to be terrifying. Work on it."),
        "Horse" -> List(
            "{name}, saddle up. The Horses have been standing in that field for ages.",
            "Your turn, {name}. The Horse Clan: fast on the map, slow at the table.",
            "{name}, the Horses are saddled. Trot somewhere. Gallop, even.",
            "Your turn, {name}. Eitria's waiting. She's tapping her hoof."),
        "Kraken" -> List(
            "{name}, the tide's in. Your ideas, apparently, are out.",
            "Your turn, {name}. Even the Kraken has to come up for air. Make a move.",
            "{name}, the Kraken surfaces. The tide rises. Your score stays put.",
            "Your turn, {name}. Tentacles everywhere and still nothing to grab."),
        "Lynx" -> List(
            "{name}, Brundr and Kaelinn are licking their paws. Give them something to do.",
            "Your turn, {name}. Two cats, zero plan.",
            "{name}, the Lynxes purr. That's not a strategy. That's a nap.",
            "Your turn, {name}. Brundr and Kaelinn have agreed on one thing: you."),
        "Ox" -> List(
            "{name}, the Ox Clan plods on. Plod faster.",
            "Your turn, {name}. All that Ancestral Equipment, and still dressed for losing.",
            "{name}, the Ox Clan carries the ancestors' gear. The ancestors are embarrassed.",
            "Your turn, {name}. Strong as an ox, quick as one too."),
        "Rat" -> List(
            "{name}, more rats! Always more rats. Your turn.",
            "Your turn, {name}. Even I think that's a lot of rats.",
            "{name}, the Rats multiply. Your ideas don't. Your turn.",
            "Your turn, {name}. A plague of rats and not one plan between them."),
        "Squirrel" -> List(
            "{name}! A fellow squirrel! Your turn. Don't embarrass the family.",
            "Your turn, {name}. A squirrel would have buried better plans than that.",
            "{name}, a fellow nut-hoarder! Hoard some fame for once.",
            "Your turn, {name}. Squirrels plan for Winter. Squirrels, {name}. Remember that."),
        "Lion" -> List(
            "{name}, the Lion Kingdom's Lords are waiting. They're not used to waiting.",
            "Your turn, {name}. Pray for Faith. You'll need it.",
            "{name}, the Lords are restless and Hildegard is sharpening her sword. Your turn.",
            "Your turn, {name}. A Lion Kingdom in the North. The eagle still can't believe it."))

    // What happens to a troll member on anyone's turn (nort/jests.scala): Ratatoskr in the game's thread
    val ratJests = Map(
        "lostland" -> List(
            "{other} took {where} off {name}. The eagle says it's an improvement.",
            "{name} lost {where} to {other}. Ah well. It had terrible views anyway.",
            "Bad news from {where}, {name}: it's {other}'s now. The eagle is already redrawing the map.",
            "{other} walked into {where} and {name} walked out. Backwards. Quickly.",
            "{where} has changed hands, {name}. {other}'s hands. Firmer hands.",
            "{other} planted a banner in {where}. {name}'s banner is in the snow.",
            "{name}, {where} has a new Jarl. Spoiler: it's {other}."),
        "repelled" -> List(
            "{name} attacked {other} at {where} and bounced. The eagle laughed so hard it fell off the tree.",
            "{name}'s raid on {where}: brave, loud, and over in one roll. {other} barely noticed.",
            "{other} sent {name} home from {where}. Packed lunch and everything.",
            "{name} stormed {where} and {other} stormed right back. The eagle cheered. For {other}.",
            "{other} shrugged off {name}'s attack on {where}. Barely broke a sweat.",
            "{name}, your attack on {where} has been returned to sender. {other} paid the postage."),
        "wiped" -> List(
            "{name} has left {where}. All of {name}. {other} made sure.",
            "{other} wiped {name} out of {where}. Valhalla's doors are swinging like a tavern's.",
            "Every last one of {name}'s units in {where}: gone. {other} was thorough. The skalds will be brief.",
            "{where} is {name}-free now. {other} did the tidying.",
            "{name}'s whole force at {where}: Valhalla-bound. {other} sent them first class.",
            "{where} is quiet now, {name}. {other} made it quiet.",
            "{other} removed {name} from {where}. Every unit. The skalds have nothing to rhyme with that."),
        "creature" -> List(
            "{other} beat {name} at {where}. A creature. Out-fought by a creature.",
            "{name} lost to {other} at {where}. The eagle has stopped laughing to breathe. Now it's laughing again.",
            "{other} 1, {name} 0, at {where}. The creatures are forming a league.",
            "HA! {other} sent {name} packing at {where}. Nature: undefeated.",
            "{other} 1, {name} 0, at {where}. Nature fights back.",
            "{name}, you were beaten by {other} at {where}. It didn't even have a warchief.",
            "The creatures of {where} have chosen their champion: {other}. Sorry, {name}."),
        "mutual" -> List(
            "{name} and {other} wiped each other out at {where}. Nobody wins. The eagle wins.",
            "Everybody died at {where}. {name}, {other}, the lot. The ravens are delighted.",
            "{name} and {other} cancelled each other out at {where}. The crows of Odin say thanks for the feast.",
            "At {where}, {name} and {other} fought to the last. The last was nobody.",
            "Nobody won at {where}, {name}. Nobody ever does. Well, the eagle did."),
        "unrest" -> List(
            "{name} couldn't pay for Winter. Unrest! The eagle saw this coming in Spring.",
            "Winter came, {name} wasn't ready, and now there's Unrest in the clan. Shocking. Not shocking.",
            "{name}, your people are cold, hungry and cross. That Unrest card is the nicest thing they've said about you.",
            "Unrest for {name}! The eagle asked what you did with the food. Nobody knows.",
            "{name}, Unrest! Your people are muttering. Muttering your name. Not kindly.",
            "{name} skipped Winter's bill. Winter sent a collector. Its name is Unrest.",
            "Unrest, {name}! The clan wants to know where the food went. The eagle wants to know too."),
        "chief" -> List(
            "{name}'s warchief has fallen at {where}. The eagle sends flowers. Dead ones.",
            "{name} lost their warchief at {where}. A hero's death. The eagle insists on \"hero's\" being in quotes.",
            "Rest well, {name}'s warchief. Valhalla has better leadership than you had.",
            "{name}'s warchief fell at {where}. The skalds are writing a song. It's short.",
            "Valhalla welcomes {name}'s warchief, fallen at {where}. The mead is on {other}.",
            "{name}, your warchief at {where} is now advising from the afterlife. The advice is better already."),
        "lair" -> List(
            "A creature just moved in at {where}, {name}. Lovely neighbour. Bites.",
            "{name}, something nasty appeared at {where}. The eagle says it's an upgrade on the previous tenant.",
            "Something with teeth has moved in at {where}, {name}. Bring a gift. Or a lot of units.",
            "{name}, {where} has a new monster. Honestly, it'll probably manage it better."),
        "prowl" -> List(
            "{other} has wandered into {where}, {name}. It looks hungry. You look delicious.",
            "{name}, {other} is in {where}. Don't make eye contact.",
            "{other} chose {where} to visit, {name}. Of all the territories. It must have heard about your defenses.",
            "{other} sniffs around {where}, {name}. It smells fear. And dinner.",
            "{name}, {other} has found {where}. It seems to like it. It seems to like you more. As a snack.",
            "{other} strolls into {where}, {name}. Polite, for a monster. It'll still eat you."))

    val ratLostByOne = List(
        "One fame, {name}. You lost {game} as the {faction} by ONE fame. The eagle has had it engraved.",
        "{name}, {score} as the {faction}. {winner} had {top}. One fame. One Carved Stone. One anything.",
        "So close, {name}! {game}: one fame short of {winner}. The skalds have written the saga of the Almost.",
        "{name}, one fame from glory in {game}. The skalds have written it down. With a sad face.",
        "{winner} won {game} with {top}. {name} had {score}. The eagle calls it a moral victory. For {winner}.")

    val ratWonByOne = List(
        "{name} won {game} as the {faction} with {top}... by one fame. The eagle demands a recount.",
        "Congratulations, {name}. A one-fame win in {game}. The gods were watching. They looked away at the right time.",
        "{name} snatched {game} by one fame. The other clans are checking the rulebook.",
        "A win by a whisker of fame, {name}. The eagle is grumpy. It bet the other way.")

    val ratLast = List(
        "{name} finished {game} last as the {faction}, with {score}. {winner} won with {top}. The eagle has a seat saved for you at the bottom of the tree.",
        "Last place in {game}, {name}. The {faction}, {score}. Nidhogg sends his regards from the roots. Your new neighbourhood.",
        "{game} is over and {name} brought up the rear with {score}. The skalds have been told to keep it short.",
        "{name}, last in {game} with {score}. The eagle has asked Nidhogg to save you a root.",
        "{game} is done. {name}'s {faction} came last with {score}. The Draugr have offered membership.")

    val ratSlow = List(
        "That turn took {hours} hours, {name}. A whole year went by in the North. Twice.",
        "{name} finally moved in {game}, after {hours} hours. The eagle had started a eulogy.",
        "{hours} hours, {name}. Glaciers have opinions about your pace. Flattering ones, for the glaciers.",
        "Welcome back, {name}! {hours} hours for one turn in {game}. I ran up and down Yggdrasil the whole time.",
        "{hours} hours, {name}. Ragnarok was scheduled for later, but you nearly made it.",
        "{name} finally moved in {game}. {hours} hours. The eagle had started moulting.",
        "After {hours} hours, {name} makes a move in {game}. The skalds have added a verse: \"and then, eventually...\"")

    // the jests of the games whose players pick a side (pincer/online.scala, tactics/online.scala; 2026-11-27): the voice and its book
    lazy val sideJests : Map[String, (Voice, Map[String, List[String]])] = Map("pincer" -> (pamphleteer, pamphleteerJests), "tactics" -> (sergeant, sergeantJests), "arcs" -> (agitator, agitatorJests), "arcs-br" -> (agitator, agitatorJests))

    // the Pamphleteer's jests: a unit captured (the what its kind), a Royal Seal lost (the what the seal), war declared, a colony taken
    // in a surrender (the what the hex)
    val pamphleteerJests = Map(
        "captured" -> List(
            "EXTRA! {name}'s {where} taken prisoner by {other}! Sources say it surrendered with indecent haste.",
            "{other} has captured {name}'s {where}. The coffee houses report no surprise whatsoever.",
            "SCANDAL: {name}'s {where} now dines at {other}'s expense. The food is said to be an improvement."),
        "seal" -> List(
            "{other} has relieved {name} of the {where}. A spokesman for {name} declined to comment, or to look up.",
            "The {where} changes hands! {other} rejoices; {name} is reported to be \"reviewing the situation\".",
            "{name} mislays the {where}. {other} found it. Finders keepers, say our legal correspondents."),
        "war" -> List(
            "WAR! {other} declares upon {name}! Gentlemen, place your wagers.",
            "{other} has declared war on {name}. Our correspondent asks: what took them so long?",
            "Hostilities! {other} marches on {name}. Readers are advised to watch from a safe distance, as {name}'s generals do."),
        "colony" -> List(
            "{name} hands the colony at {where} to {other}, with a bow and very little dignity.",
            "{other} takes {where} from {name}. The locals are said to be relieved.",
            "LATE EDITION: {where} is {other}'s now. {name} keeps the map, at least."))

    // the Assault Specialist's jests: a unit destroyed (the what the unit), a Control Point neutralized (the what the hex)
    val sergeantJests = Map(
        "destroyed" -> List(
            "{name}! {other} just turned your {where} into scrap. I want a report on my desk explaining how.",
            "Your {where} is gone, {name}. {other} sends their regards. I'll be writing to its mother.",
            "{other} destroyed {name}'s {where}. That's what happens when you stand in the open, soldier!",
            "Scratch one {where}, {name}. Courtesy of {other}. Learn from it.",
            "{name}'s {where} just went up in smoke. {other} lit the match.",
            "There goes {name}'s {where}. {other} didn't even need to aim.",
            "{other} wrote off {name}'s {where}. The paperwork is on my desk. It's very short.",
            "Your {where} is a smoking crater, {name}. {other} says you're welcome.",
            "{name}, your {where} has been retired. Permanently. By {other}.",
            "Another {where} down, {name}. {other} is keeping score. So am I.",
            "{name}, your {where} just became a landmark. A burnt-out one. Thank {other}.",
            "{other} sent {name}'s {where} home early. In a box.",
            "I told you to keep the {where} out of their arc, {name}. {other} agreed with me.",
            "{name}'s {where}: deployed, admired, destroyed. {other} did the last part.",
            "That {where} cost good Manpower, {name}. {other} got it for free.",
            "{name}, your {where} won't be needing its rations any more. {other} saw to that.",
            "Note for the war diary: {name}'s {where}, lost to {other}. Cause: {name}.",
            "{other} just taught {name}'s {where} the meaning of 'Defense Dice'. They weren't enough."),
        "neutralized" -> List(
            "{other} walked onto your Control Point at {where}, {name}. Walked! Where were you?",
            "{name}, {where} isn't yours any more. {other} took one look and moved in.",
            "Control Point {where}, {name}: lost to {other}. Somebody fell asleep on watch, and I think it was you.",
            "{other} flipped your point at {where}, {name}. Somebody remind me who was supposed to be guarding it.",
            "{where} is neutral now, {name}. So is your position. Neutral, as in going nowhere.",
            "{name}, {other} took the flag off your Control Point at {where}. You'd better want it back.",
            "Lost the point at {where}, {name}! I'll be needing a full explanation. Written. In triplicate.",
            "{other} is standing on your Control Point at {where}, {name}. Standing! Just standing there!",
            "{name}, the flag at {where} came down. {other} brought their own.",
            "{where} slipped through your fingers, {name}. {other} picked it up off the floor.",
            "That VP at {where} was yours, {name}. Was. {other} says thanks.",
            "{other} neutralized {where} while {name} was busy admiring the view.",
            "Control Point {where}: {name} held it, {other} cancelled it. Simple as that."),
        "took" -> List(
            "{name} took the Control Point at {where}. Don't let it go to your head. Or let it go at all.",
            "Well, well, {name}. {where} is yours. Even a stopped clock captures a point twice a day.",
            "{name} raised a flag at {where}! Somebody fetch a camera, this may not happen again.",
            "Control Point {where}, captured by {name}. HQ is checking the report for typos.",
            "{name} holds {where}. Now hold it longer than the last one.",
            "Good work at {where}, {name}. I'm as surprised as you are.",
            "{where} is yours, {name}. The enemy will want it back. Try not to hand it over gift-wrapped.",
            "{name} captured {where}. Mark the date. We'll be making it a holiday."))

    // PINCER: the Pamphleteer, a satirist of the gentleman's war
    val pamphleteer = Voice("The Pamphleteer", "lfg/webhooks/heckler-pincer.png", Map(
        "turn" -> List(
            "EXTRA! EXTRA! {name} is to take a turn! Readers are advised to expect very little.",
            "This morning's broadsheet: \"{name}'s Grand Strategy: A Mystery Even To {name}\". Your turn.",
            "{name}, your move. The gentlemen of the coffee house have wagered against you. Heavily.",
            "Your turn, {name}. The press awaits your next blunder with the keenest interest.",
            "{name}, your colonies are in the papers again. Not the good pages."),
        "defend" -> List(
            "ATTACK! {name}'s men are set upon! Will they retreat, fortify, or simply fall over? Readers await.",
            "{name}, you are being attacked. Our sketch artist is standing by for the outcome.",
            "A skirmish at {name}'s expense! Choose quickly; the presses are already rolling."),
        "counter" -> List(
            "{name} may strike back! The editors doubt it, but print the possibility out of fairness.",
            "A chance for a counter-action, {name}. Do try to make it newsworthy."),
        "peace" -> List(
            "{name} is offered PEACE! The coffee houses hold their breath, and their wagers.",
            "A peace offer for {name}. Accept, and the war correspondents go hungry."),
        "surrender" -> List(
            "{name} surrenders! Pick the colony you keep, and we'll pick the headline.",
            "TERMS OF SURRENDER: {name} keeps one colony. Choose it with what remains of your dignity."),
        "harvest" -> List("{name}, the harvest awaits your choosing. Our agricultural correspondent expects disappointment."),
        "intro-waiting" -> List("EXTRA! {name} joins the trolls, while {game} has waited on them for {time}. Readers are advised to bring a book."),
        "intro-pings" -> List("EXTRA! {name} needed {n} turn pings in {game}! The editors are considering a weekly column."),
        "intro-lost" -> List("FROM OUR ARCHIVES: {name} lost {game} with {score}. {winner} won with {top}. A reader writes: \"Who could forget?\""),
        "reminder" -> List(
            "STILL WAITING: a second edition on {name}'s turn, which has not yet occurred.",
            "{name}, the ink has dried on three pamphlets about your absence. Your move.")))

    // COMPANY OF HEROES: the Assault Specialist (the Sergeant Major until 2026-11-27, asked for), over the field radio (his picture the Urban Assault Company card's rifleman, 2026-11-27)
    val sergeant = Voice("Assault Specialist", "lfg/webhooks/heckler-tactics.png", Map(
        "turn" -> List(
            "On your feet, {name}! It's your turn, and that's an order!",
            "{name}! Your squads are standing around like it's a parade. Move them!",
            "Listen up, {name}: the objective is the Control Points, not the scenic route. Your turn.",
            "{name}, I've seen better tactics from a ration tin. Your turn. Prove me wrong.",
            "Your turn, {name}. And if I see one more unit stood in the open, I'll be writing to your mother.",
            "{name}! Your turn! Those Control Points won't capture themselves, and neither will you at this rate.",
            "Your move, {name}. Cover is the little stone wall on the map. Use it. Please.",
            "{name}, it's your turn. The enemy has advanced three hexes while you were drafting a letter home.",
            "Your turn, {name}. I've seen squads in a minefield with more sense of direction.",
            "{name}! The war's on, soldier. Not at your leisure. NOW.",
            "Your move, {name}. Manpower, Munitions, Fuel. You have all three and a plan for none of them.",
            "{name}, your turn. Flank, don't feed. I'll keep saying it until it sticks.",
            "Your turn, {name}. The enemy's MG has been waiting for you to walk into its arc. Don't oblige.",
            "{name}! Move it! The VP counter isn't going to tick itself up for you.",
            "Your turn, {name}. Remember: the pointy end of the rifle faces the enemy.",
            "{name}, it's your turn. HQ wants results. HQ has stopped expecting them from you.",
            "Your move, {name}. A tank in the open is just a very expensive target. Think about it.",
            "{name}, three Command Points. Three. Don't spend them all walking in circles.",
            "Your turn, {name}. The map has hexes. Your units are allowed to use more than one of them.",
            "{name}! The enemy's Control Points are over there. Over THERE.",
            "Your move, {name}. Suppress, flank, finish. Not panic, dither, lose.",
            "{name}, your turn. The Retreat Point is not a strategy. It's a confession.",
            "Your turn, {name}. If you're not moving, you're a target. If you are moving, you're a target that's trying.",
            "{name}, the squads want to know if there's a plan. I told them not to get their hopes up. Your move.",
            "Your move, {name}. The XP isn't going to earn itself sitting behind that hedge.",
            "{name}! Your turn! Even the Engineers have stopped building and started watching.",
            "Your turn, {name}. Sight lines, soldier. Learn them, love them, live in them."),
        "asked" -> List("{name}, you're needed on the line. Double time!",
            "{name}! A decision from the front! Make it before the shelling starts.",
            "You're wanted on the radio, {name}. Over.",
            "{name}, the line needs an answer. Quick, before the enemy does it for you.",
            "Report in, {name}! The whole company's waiting.",
            "{name}, the front's asking for you. By name. It's never good when they do that.",
            "Radio check, {name}! We need a decision, not static.",
            "{name}, the company is holding its breath. It's turning blue. Answer!"),
        "fire" -> List(
            "Damage Phase, {name}! Pick your targets. The enemy, ideally.",
            "{name}! Assign your fire! And try hitting something this time!",
            "Weapons free, {name}. Make every shot count, or at least one of them.",
            "{name}, fire! At the enemy, not the scenery.",
            "Damage Phase, {name}. Aim small, miss small. Or, in your case, aim at all.",
            "{name}! Pick a target! Any target with the other side's colours on it!",
            "Open fire, {name}! The dice are ready. Your marksmanship is up for review.",
            "{name}, the enemy's in range. That's the part where you shoot.",
            "Targets, {name}! Choose them like you mean it.",
            "{name}, focus fire! One dead enemy beats three annoyed ones.",
            "Damage Phase, {name}. HE on the infantry, AP on the armour. It's not complicated. Mostly.",
            "{name}! Every unit in range wants a target. Give them one each. Or the same one. Just pick!",
            "Fire for effect, {name}! The effect we want is the enemy leaving.",
            "{name}, the dice are hot and the barrels hotter. Assign the fire!"),
        "brace" -> List("{name}, they're shooting at your emplacements. Brace, or start digging your graves. Your call.",
            "{name}, brace! Your emplacement's about to learn what incoming means.",
            "Brace for impact, {name}. Sandbags exist for a reason.",
            "{name}, they're shelling your position. Brace, pray, or both.",
            "Hold that emplacement, {name}! It cost good Manpower.",
            "{name}, incoming! Brace now or pay for a new one later.",
            "Heads down, {name}! Bracing is cheaper than rebuilding.",
            "{name}, the enemy has your position zeroed. Brace, soldier!"),
        "supply" -> List(
            "Supply Phase, {name}. Spend it on soldiers, not souvenirs.",
            "{name}! The quartermaster's waiting. Buy something that shoots.",
            "{name}, the depot is open. Buy what wins, not what looks nice in the brochure.",
            "Supply Phase, {name}! Spend wisely. The last purchase is still burning in a field.",
            "{name}, Manpower to spend. Try squads that survive past the first turn this time.",
            "Requisition time, {name}! Fuel goes in tanks, not in the bin.",
            "{name}, reinforcements! Pick units that point at the enemy.",
            "{name}, the depot has tanks, guns and men. You may buy one plan as well. You're overdue.",
            "Supply Phase, {name}. XP is for upgrades, not for framing.",
            "{name}! Fill the Spawn Area, then fill the gaps you left last round.",
            "Requisitions, {name}. And no, you can't requisition a better general.",
            "{name}, the trucks are unloading. Don't make them drive back full."),
        "ops" -> List("{name}, pick an Operation card. Read it first. I know, revolutionary.",
            "{name}, Operation card! Choose the one that helps you. Not the enemy. Yours.",
            "Ops, {name}! Strategy, they call it. You'd know it if you saw it. Hopefully.",
            "{name}, pick an Operation. The enemy already knows what you'll pick. Surprise them.",
            "Operation time, {name}! Read the card. All of it. Even the small print.",
            "{name}, the Operation decides how long this round runs. Choose like the clock's on your side. It isn't.",
            "Pick the Operation, {name}. Long round or short round, the enemy wants it to hurt you either way."),
        "retreat" -> List("{name}, Final Retreats. Get your boys out before you get them killed. Again.",
            "{name}, Final Retreats! Pull back now, live to lose another day.",
            "Retreat, {name}! Somewhere safe. If you know where that is. You don't, do you?",
            "{name}, fall back! Your boys have seen enough of your leadership for one turn.",
            "Time to withdraw, {name}. Mind the Overwatch on the way out.",
            "{name}, Final Retreats! A tactical withdrawal. Tell the boys it's tactical.",
            "Pull them back, {name}. A live squad today is a Control Point tomorrow.",
            "{name}, retreat! The Retreat Point misses you. It's seen a lot of you lately."),
        "intro-waiting" -> List("Welcome to the trolls, {name}! {game} has been waiting on you for {time}. On your feet, soldier!"),
        "intro-pings" -> List("{name}! It took {n} radio calls to get you moving in {game}! {n}! Next time I'm sending a runner with a bucket of water."),
        "intro-lost" -> List("At ease, {name}. I read the after-action report on {game}: {score}, while {winner} took it with {top}. We'll be drilling that."),
        "reminder" -> List(
            "{name}! Are you still asleep in that foxhole? It's STILL your turn!",
            "This is the Assault Specialist, {name}. The war is waiting. On YOU.",
            "{name}! The enemy has dug in, brewed tea, and written home. It's STILL your turn.",
            "Command to {name}: are you receiving? Your turn. Over. Over. OVER.",
            "{name}, your squads have started a card game in the foxhole. Your move.",
            "Twelve hours, {name}. The tanks have rusted. The VP hasn't moved. Neither have you.",
            "{name}, the field radio's battery is dying waiting for your orders.",
            "Assault Specialist to {name}: the war is not on pause. Repeat, NOT on pause.",
            "{name}, the enemy sent a runner to ask if you surrendered. It's STILL your turn.",
            "Still waiting, {name}. The cook has served three meals and a court-martial.",
            "{name}! Your Command Points are gathering dust. And moss. Move!",
            "The front line is quiet, {name}. Too quiet. Because it's waiting on YOU."),
        "smoke" -> List(
            "{name}, pop smoke! Hide your mistakes behind a nice grey cloud.",
            "Smoke, {name}! Even the enemy can't hit what it can't see. Neither can you, but that's normal.",
            "{name}, smoke screen time. Lay it thick. Your plan needs the cover.",
            "Smoke out, {name}! Make it look intentional.",
            "{name}, smoke it! A grey cloud never lost a tank.",
            "Pop smoke, {name}. Retreat in style."),
        "demolish" -> List(
            "{name}, demolition! Blow something up. Preferably not your own position.",
            "Charges set, {name}? Blow it! And stand well back. Further. FURTHER.",
            "{name}, demolitions! Do try to remember which side of the bridge you're on.",
            "Boom time, {name}. The engineers are watching. They're nervous.",
            "{name}, the fuse is lit. The decision isn't. Demolitions!",
            "Blow it, {name}, or the enemy walks across it whistling."),
        "setup" -> List(
            "{name}, deploy your troops. The war starts now. Your excuses start shortly after.",
            "Setup, {name}! Pick your Spawn Area. Away from the enemy MG would be my advice.",
            "{name}, set up. HQ is hoping this one goes better than the last.",
            "Deploy, {name}! Every bad war starts with a confident setup.",
            "{name}, setup! Put the MG where it can see. Put yourself where you can think.",
            "Deploy your company, {name}. First impressions matter. Especially to the enemy's artillery."),
        "intro-finishedlast" -> List(
            "{name}, welcome to the trolls. I've read the file on {game}: dead last as the {faction}, {score}. {winner} took it with {top}. We'll be drilling that one twice.")))

    // the Assault Specialist's lines for each faction's own turn, half the time (as the crow's factionTurns; 2026-12-02, asked for); a second
    // seat ("WM2") takes its first's
    val tacticsTurns : Map[String, List[String]] = Map(
        "US" -> List(
            "{name}, the US Forces are up. Riflemen, Shermans, and a plan held together by gum. Your turn.",
            "Your turn, {name}. Remember: the Major said flank. He always says flank.",
            "{name}, the jeep's fuelled and the Riflemen are bored. Move out!",
            "Your turn, {name}. All that Manpower, and still somebody's walking into an MG.",
            "{name}, the Shermans are warmed up. Try driving them forward this time.",
            "Your turn, {name}. Rangers lead the way. Preferably not into the river.",
            "{name}, the Americans are up. Bring the bazookas, leave the bravado."),
        "WM" -> List(
            "{name}, the Grenadiers are waiting. They don't wait well.",
            "Your turn, {name}. A machine gun nest is only scary if it's pointed the right way.",
            "{name}, the Wehrmacht's turn. Polish the panzers. Then use them.",
            "Your turn, {name}. Efficient, organised and still losing the Control Points. Impressive.",
            "{name}, the MG42 is set up and bored. Give it something to do.",
            "Your turn, {name}. A Panzer is a fine argument. Use it.",
            "{name}, the Wehrmacht marches. Ideally toward the objective."),
        "BR" -> List(
            "{name}, the British are up. Put the kettle down and pick up the rifle.",
            "Your turn, {name}. Dig in, by all means. But eventually someone has to leave the trench.",
            "{name}, Tommies at the ready! Stiff upper lip, wobbly strategy.",
            "Your turn, {name}. Emplacements are lovely. They also don't capture Control Points.",
            "{name}, the Royal Engineers have built you a fortress. Now go and win something with it.",
            "Your turn, {name}. Keep calm and flank the enemy.",
            "{name}, the Brits are up. Tea's at four. The war is now."),
        "SU" -> List(
            "{name}, the Soviet Forces advance! Not one step back. A few steps forward wouldn't hurt either.",
            "Your turn, {name}. Conscripts are cheap. Your losses are not.",
            "{name}, the T-34s are rolling. Point them somewhere useful.",
            "Your turn, {name}. The motherland is watching. She's not impressed yet.",
            "{name}, the Soviets move! Quantity has a quality all its own. So does wasting it.",
            "Your turn, {name}. The guards are ready. Is the plan?",
            "{name}, ura! Now go and take something worth shouting about."),
        "OKW" -> List(
            "{name}, the OKW's up. Mind the Fuel, it's not growing on trees.",
            "Your turn, {name}. The trucks are parked. The trucks are always parked.",
            "{name}, Oberkommando West calling. They'd like to see some progress. Any progress.",
            "Your turn, {name}. Big tanks, small Fuel tank. Plan accordingly.",
            "{name}, the Volksgrenadiers are restless. Point them at a Control Point.",
            "Your turn, {name}. Unpack the trucks and win something before they leave again.",
            "{name}, the King Tiger costs the earth. Make it earn it."),
        "DAK" -> List(
            "{name}, the Afrikakorps is up. Shake the sand out of your boots and move.",
            "Your turn, {name}. The desert is huge. Your footprint on it is tiny.",
            "{name}, the sun's high and the tanks are hot. Do something before they melt.",
            "Your turn, {name}. Even in the desert, you can find cover. Look for it.",
            "{name}, the Afrikakorps moves fast. Faster than you, apparently. Your turn.",
            "Your turn, {name}. A mirage is not a Control Point. Check twice.",
            "{name}, the halftracks are fuelled. The plan, I'm told, is in the post."))

    // CYCLADES (2026-11-27): the Satyr, who steals Philosophers and dignity alike (his picture the Satyr Creature card's)
    val satyr = Voice("The Satyr", "lfg/webhooks/heckler-cyclades.png", Map(
        "turn" -> List(
            "Your turn, {name}! The gods are watching. Mostly to laugh.",
            "{name}, the Oracle foresaw your next move. She's still giggling.",
            "Your offering, {name}. Even Apollo thinks you could do better, and Apollo takes anything.",
            "{name}! Your Metropolis is a hut with ambitions. Your turn.",
            "Your move, {name}. I'd steal your Philosopher, but I've seen your plan. No need."),
        "asked" -> List("{name}, the gods require your attention. Briefly, they hope."),
        "intro-waiting" -> List("Welcome to the trolls, {name}! {game} has waited on you for {time}. The Kraken got bored and left."),
        "intro-pings" -> List("{name} needed {n} turn pings in {game}. Even Sisyphus moves faster, and his rock rolls back."),
        "intro-lost" -> List("I read the scrolls of {game}, {name}: {score}, while {winner} won with {top}. The Fates were kind. To {winner}."),
        "reminder" -> List(
            "Still waiting, {name}. The Minotaur has finished his maze and started another.",
            "{name}, your fleets have rusted at anchor. It's STILL your turn.")))

    // ARCS (2026-12-05, the owner's pick): the Agitator, a rabble-rouser of the Reach who stirs up the crowds against whoever is
    // losing (heckler-arcs.png, a leader's portrait by webhook-avatars.py); the jabs mock the play, never the person. Built out on
    // 2026-12-09 (asked for: "build out the Arcs troll library and make it more thematic"): the Reach, the Imperial court, ambitions,
    // initiative, cards, ships, agents, Outrage, the Blight; and on a player's own turn (lead or turn), half the time, their leader's or
    // Fate's own lines (arcsTurns, by the name the reason carries, arcs/online.scala)
    val agitator = Voice("The Agitator", "lfg/webhooks/heckler-arcs.png", Map(
        "turn" -> List(
            "The Reach has been holding its breath, {name}. Mostly out of boredom. Your turn.",
            "{name}! The crowds are restless and so am I. Play a card. Any card. Please.",
            "Your turn, {name}. The other empires have drafted a speech for your funeral. Don't make them use it early.",
            "{name}, the initiative is yours. Try not to hand it straight back.",
            "Comrades of the Reach! {name} is about to make a decision. Lower your expectations accordingly.",
            "{name}, your actions await. Build, Move, Tax, Influence... or the old favourite, staring at your hand.",
            "Your turn, {name}. Somewhere a Guild card is quietly hoping you won't notice it.",
            "Citizens! Gather round! {name} has the floor. Bring snacks, this could take a while.",
            "{name}, your agents are idling on the court cards. They've started unionising.",
            "Your move, {name}. The gates are open, the fuel is cheap, and the ambitions are unguarded. Probably.",
            "{name}! The Reach turns its many eyes upon you. Most of them are rolling.",
            "Your turn, {name}. Remember: every empire falls. Yours just likes to get a head start.",
            "{name}, your cities are waiting for orders. Your starports are waiting for a reason. Your rivals are waiting for a mistake.",
            "The Reach is a big place, {name}. Try to do something in it.",
            "{name}, it's your turn. The ambition markers are right there. They don't declare themselves.",
            "Your turn, {name}. Tax something. Tax everything. The people expect to be robbed by someone, it may as well be you.",
            "{name}, the stars are aligned, the cards are dealt, and the crowd is chanting. Unfortunately it's your rival's name.",
            "Your turn, {name}. A flagship is not a strategy. Neither is hope.",
            "{name}! Speeches are cheap, cards are not. Play one.",
            "Your move, {name}. The Archivist is taking notes. Make them interesting."),
        "lead" -> List(
            "Lead a card, {name}. Something above a 1, ideally.",
            "{name}, you have the initiative. The Reach waits to see what you'll squander it on.",
            "Your lead, {name}. The others are already planning how to copy it badly.",
            "{name}, you lead the chapter. Administration, Aggression, Construction, Mobilization: pick a suit and pretend it was the plan.",
            "The initiative is yours, {name}. Lead high and they'll pivot; lead low and they'll laugh. No pressure.",
            "Lead, {name}! Or pass the initiative and become a footnote. Footnotes are a respected career.",
            "{name}, the trick is yours to lead. Trick being the word everyone will use about it later.",
            "Your lead, {name}. Declare an ambition while you're at it. The others certainly will.",
            "{name}, lead something worth surpassing. Or at least worth copying.",
            "The table falls silent, {name}. They're waiting for your lead. Some of them are taking bets.",
            "Lead an Aggression, {name}. I need something to shout about.",
            "{name}, leading a 7 is bold. Leading a 2 is a cry for help. Which will it be?",
            "Your lead, {name}. Whoever holds the initiative writes history. Whoever loses it reads about it."),
        "follow" -> List(
            "Follow, {name}: surpass, copy or pivot. Or do what you always do and pivot into nothing.",
            "{name}, someone led. You get to follow. It's the part you're best at.",
            "Surpass, copy or pivot, {name}. Choose wisely. Or at least choose.",
            "{name}, a card has been led. Surpass it and seize the initiative, or copy it and seize nothing.",
            "Follow, {name}. Pivot face down if you must. We'll all pretend we didn't see you flinch.",
            "{name}, the leader thinks that card was clever. Prove them wrong. Or prove them right, quietly.",
            "Your follow, {name}. Copying is not theft in the Reach. It's just sad.",
            "{name}, surpass it! Seize the initiative! The crowd demands drama, not a face-down 1.",
            "Follow, {name}. The leader's card is on the table, staring at you. Stare back. Then play something.",
            "{name}, a pivot is a revolution that forgot what it was for. Surpass instead.",
            "Follow along, {name}. History is written by those who surpass. Footnotes by those who copy."),
        "defend" -> List(
            "{name}, your fleet is under fire. Assign the hits before they assign themselves.",
            "Battle, {name}! Your ships want to know which of them gets to die for the cause.",
            "{name}, the dice have spoken and they have harsh words. Pick which ships take them.",
            "Incoming fire, {name}! Damaged ships still count as ships. Barely.",
            "Your fleet is being shot at, {name}. The crowd cheers. For the other side, mostly.",
            "{name}, the raiders want your cargo. Your ships want to live. Somebody's going home disappointed.",
            "Battle, {name}! Hits, intercepts and a building on fire. A normal Tuesday in the Reach.",
            "{name}, assign your damage. Choose wisely: your flagship has feelings.",
            "Under attack, {name}! Your ships had plans. Now they have holes.",
            "{name}, someone's rolled the red dice at you. Count the hits. Count your ships. Weep accordingly."),
        "summit" -> List(
            "The Summit, {name}. Smile, shake hands, and count your fingers afterwards.",
            "{name}, diplomacy at the Summit. Try promising less than you can't deliver.",
            "{name}, the Summit is in session. Every handshake here comes with a knife. Bring your own.",
            "Negotiate, {name}! Trade, promise, betray: in that order, if you're feeling traditional.",
            "The Summit awaits, {name}. Nobody trusts you. That's a good start for a negotiation.",
            "{name}, it's time to talk. Remember: a promise in the Reach is worth exactly one resource. Less if it's fuel."),
        "consent" -> List(
            "The Regent wants your consent, {name}. Say no. It's more fun to watch.",
            "{name}, the Empire asks permission. Enjoy it. It won't ask twice.",
            "Consent, {name}? To the Empire? The crowds are watching. They'll remember which way you voted.",
            "{name}, the Regent smiles and asks nicely. That's how you know it's a trap.",
            "Yes or no, {name}. The Imperial bureaucracy has a form for both. They lose both."),
        "council" -> List(
            "The Imperial Council wants your choice, {name}. History will judge it. So will I.",
            "{name}, the Council convenes. Edicts, crises, ruinous decisions: pick your poison.",
            "The Council awaits, {name}. The Empire has many problems. You're about to become one of them.",
            "{name}, choose for the Imperial Council. The Reach has suffered worse decisions. Not many.",
            "Council time, {name}. The robes are itchy, the chairs are uncomfortable, and the decisions are worse."),
        "discard" -> List(
            "Too much stuff, {name}. Discard down. The Reach takes pity on no hoarder.",
            "{name}, your stockpile is overflowing. The Blight thanks you for the leftovers.",
            "Discard, {name}. Somebody in the Reach will pick that up and use it better.",
            "{name}, you can't keep everything. Ask any fallen empire.",
            "Over the limit, {name}. Toss some cargo out the airlock. The pirates will collect it later."),
        "setup" -> List(
            "Set up, {name}. Every empire starts somewhere. Yours starts late.",
            "{name}, pick your leader and lore. Choose carefully; they'll be blamed for everything.",
            "Setup time, {name}. Place your cities, your starports, your hopes. Only one of those survives the chapter.",
            "{name}, a new empire is born in the Reach. The other empires have already started circling.",
            "Choose your Fate, {name}. It's chosen worse players than you. Not many.",
            "{name}, the map is blank, the ships are fresh, and nobody hates you yet. Enjoy it."),
        "asked" -> List(
            "{name}, the Reach needs you. Briefly, it hopes.",
            "{name}, somebody asked you something. The whole Reach is waiting for the answer.",
            "A question for {name}! The crowd leans in. Try to sound decisive.",
            "{name}, your input is required. The Archivist has the quill ready."),
        "intro-waiting" -> List("Welcome to the trolls, {name}! {game} has waited on you for {time}. Whole empires have risen and fallen in less."),
        "intro-pings" -> List("{name} needed {n} turn pings in {game}. The Quartermaster has started charging by the ping."),
        "intro-lost" -> List("I read the Archive's record of {game}, {name}: {score}, while {winner} won with {top}. The Reach remembers, and so do I."),
        "intro-finishedlast" -> List("{name}, welcome to the trolls. In {game} you came dead last as {faction}, {score}, while {winner} took it with {top}. A fine speech could be made about it. I'll make it."),
        "reminder" -> List(
            "Still waiting, {name}. The Blight has spread two systems while you thought it over.",
            "{name}, your fleets have been idling at the gate so long they've opened a café. It's STILL your turn.",
            "The crowds have gone home, {name}. Come back and give them something to shout about.",
            "{name}, the chapter has been on hold so long the Empire held an election. You lost.",
            "Still your turn, {name}. Your agents have taken up knitting on the court cards.",
            "{name}, the ambition markers are gathering dust. So is your flagship.",
            "Hello? {name}? The Reach is still here. Mostly. Some of it fell into the Blight while we waited.",
            "{name}, a whole Guild has formed, prospered and gone bankrupt waiting for your move.",
            "Still waiting, {name}. The Imperial Council has scheduled a crisis just to pass the time.",
            "{name}, your rivals have started drafting your obituary. It's very short. It's mostly about this turn.",
            "Still nothing, {name}? The gates are rusting shut. Somebody tell the Gate Wraith it's not their doing.",
            "{name}, the stars have moved. Literally. It's been that long.")))

    // THE AGITATOR'S LEADER AND FATE LINES (2026-12-09): on the player's own turn (lead or turn), half the time, by the leader (base
    // game) or Fate (campaign) their turn reason names (arcs/online.scala, TurnReasons.nameOf: "Red:Fuel_Drinker")
    val arcsTurns : Map[String, List[String]] = Map(
        // the base game's leaders, and Beyond the Reach's (leaders 17 to 26)
        "Elder" -> List(
            "The Elder speaks, {name}. Beloved, Just, and so very slow.",
            "{name}, the Elder's people love you. Give them something to love besides a nap.",
            "Your turn, Elder {name}. Wisdom comes with age. So does dawdling."),
        "Mystic" -> List(
            "The Mystic gazes into the void, {name}. The void is asking you to hurry up.",
            "{name}, attuned to the psionics of the Reach. Not, apparently, to the clock.",
            "Cryptic as ever, {name}. Even your own fleet doesn't know what you're doing."),
        "Fuel Drinker" -> List(
            "Your turn, Fuel Drinker {name}. Try to leave some fuel for the ships.",
            "{name}, insatiable and lavish. The Reach's fuel reserves tremble.",
            "The Fuel Drinker is thirsty again, {name}. When isn't it?"),
        "Upstart" -> List(
            "Ambitious and Callow, {name}. Mostly callow, from where I'm standing.",
            "The Upstart is up, {name}. Try not to fall down this time.",
            "{name}, every great empire started as an upstart. Most of them stayed one."),
        "Rebel" -> List(
            "The Rebel stirs, {name}. Committed, Disorganized, and gloriously out of formation.",
            "{name}, a rebel without a plan is just a crowd. Lucky for you, I love a crowd.",
            "Your turn, Rebel {name}. Overthrow something. Anything. Start with your hand."),
        "Warrior" -> List(
            "The Warrior's turn, {name}. Tactical, Violent, and the rivals know it.",
            "{name}, a Warrior who doesn't lead Aggression is just a very angry tourist.",
            "Your turn, Warrior {name}. The red dice are getting lonely."),
        "Feastbringer" -> List(
            "The Feastbringer sets the table, {name}. The guests are bringing knives.",
            "{name}, generous to a fault. The fault being that your rivals are winning on your charity.",
            "Your turn, Feastbringer {name}. Feed the Reach. Then eat it."),
        "Demagogue" -> List(
            "A fellow Demagogue! {name}, Bold and Paranoid, my favourite combination.",
            "{name}, the crowds are yours. Don't waste them on a pivot.",
            "Your turn, Demagogue {name}. They're not out to get you. Well. Some of them are."),
        "Archivist" -> List(
            "The Archivist consults the records, {name}. The records say: hurry up.",
            "{name}, two relics and a library card. Terrifying.",
            "Your turn, Archivist {name}. Read less, conquer more."),
        "Overseer" -> List(
            "The Overseer's turn, {name}. Ruthless, Hated, and working hard to stay that way.",
            "{name}, everyone hates you. It's practically a strategy by now.",
            "Your turn, Overseer {name}. Whip the Reach into shape. The Reach will remember the whip."),
        "Corsair" -> List(
            "The Corsair sails, {name}. Tricky, Wary, and eyeing everyone's cargo.",
            "{name}, a corsair without a raid is just a sailor with a bad hat.",
            "Your turn, Corsair {name}. Somewhere, a freighter just felt a chill."),
        "Noble" -> List(
            "The Noble deigns to play, {name}. Connected, Influential, Proud. Mostly Proud.",
            "{name}, two psionics and a family tree. The court is impressed. The Reach is not.",
            "Your turn, Noble {name}. Try not to stain the robes."),
        "Anarchist" -> List(
            "The Anarchist's turn, {name}. No cities, no masters, no plan.",
            "{name}, Decentralized, Inspiring, Principled. Three words nobody uses about your score.",
            "Your turn, Anarchist {name}. Smash the system. Any system. Pick one."),
        "Shaper" -> List(
            "The Shaper moves, {name}. Mythic, Ancient, and in no hurry whatsoever.",
            "{name}, you shape worlds. Shape this turn into something, please.",
            "Your turn, Shaper {name}. The Reach is clay. Your hands are trembling."),
        "Agitator" -> List(
            "Another Agitator! {name}, you're stealing my act. Do it better than I would.",
            "{name}, a Firebrand and Irregular. The crowd loves you. I'm jealous.",
            "Your turn, Agitator {name}. Rile them up. I'll handle the heckling."),
        "Quartermaster" -> List(
            "The Quartermaster's turn, {name}. Resilient, Greedy, and counting every crate.",
            "{name}, you've hoarded enough fuel and weapons. Use them. That's the point.",
            "Your turn, Quartermaster {name}. Inventory is not a victory condition."),
        "Imperator" -> List(
            "The Imperator rises, {name}. Empire Builder, Expansionist, and short on space.",
            "{name}, an empire must expand or die. Yours is looking at its options.",
            "Your turn, Imperator {name}. Build the Empire. Try to keep it this time."),
        "Poet" -> List(
            "The Poet takes the stage, {name}. Creative, Pretentious, and three stanzas too long.",
            "{name}, your fleets are a sonnet. Mostly about losing.",
            "Your turn, Poet {name}. Write something the rivals will have to read at your coronation."),
        "Scavenger" -> List(
            "The Scavenger rummages, {name}. Scrappy, Messy, and covered in other people's debris.",
            "{name}, one empire's wreckage is your treasure. Go find some.",
            "Your turn, Scavenger {name}. The rubble won't sort itself."),
        "Oracle" -> List(
            "The Oracle foresaw this turn, {name}. Pity you didn't foresee a better hand.",
            "{name}, Prescient and Petulant. You saw it coming and sulked anyway.",
            "Your turn, Oracle {name}. Tell us how this ends. Actually, don't. We can guess."),
        "Brainbox" -> List(
            "The Brainbox computes, {name}. Efficient, Rigid, and stuck in a loop.",
            "{name}, you've calculated every outcome. Pick one before the heat death of the Reach.",
            "Your turn, Brainbox {name}. The optimal play is a play. Any play."),
        "Schemer" -> List(
            "The Schemer plots, {name}. Crafty, Pompous, and fooling no one.",
            "{name}, every scheme needs an execution. That's the part where you play a card.",
            "Your turn, Schemer {name}. The rivals already know your plan. You told them. Loudly."),
        "Lightbringer" -> List(
            "The Lightbringer shines, {name}. The Faithful await a miracle. Or a move.",
            "{name}, True Believer. Believe in yourself. Briefly. Then play.",
            "Your turn, Lightbringer {name}. Spread the light. Not too thin."),
        "Firebrand" -> List(
            "The Firebrand's turn, {name}. The Reach Ablaze? It's barely smouldering.",
            "{name}, fostering Outrage is a fine hobby. Turning it into Power is the job.",
            "Your turn, Firebrand {name}. Light something. The crowd brought marshmallows."),
        "Edenlord" -> List(
            "The Edenlord tends the garden, {name}. Ecological Dominance, they call it. I call it weeding.",
            "{name}, Righteous Fury looks great on you. Use it on someone.",
            "Your turn, Edenlord {name}. Paradise won't conquer itself."),
        "Profiteer" -> List(
            "The Profiteer's turn, {name}. There's a Market for War, and you're the vendor.",
            "{name}, Calculating as ever. Calculate a way to actually win.",
            "Your turn, Profiteer {name}. Sell weapons to both sides. Then lose to both sides."),
        // the Blighted Reach campaign's Fates, and the New Campaign kit's
        "Steward" -> List(
            "The Steward's turn, {name}. Consolidate Imperial power. Or at least consolidate your hand.",
            "{name}, guardian of the Empire. The Empire would like a word about your performance.",
            "Your turn, Steward {name}. Keep the Empire standing. It's wobbling."),
        "Founder" -> List(
            "The Founder's turn, {name}. A Commonwealth won't found itself.",
            "{name}, every great nation has a founder. Every failed one too.",
            "Your turn, Founder {name}. Build something worth joining."),
        "Magnate" -> List(
            "The Magnate counts the coins, {name}. Escape the Reach rich, or just escape it.",
            "{name}, wealth beyond measure. Measure it anyway. It's not enough yet.",
            "Your turn, Magnate {name}. Buy the Reach. Then leave it."),
        "Advocate" -> List(
            "The Advocate rises, {name}. The Overseers are watching. Prove yourself.",
            "{name}, Guild Supremacy is a big word for a small stack of cards.",
            "Your turn, Advocate {name}. Make your case. Make it quick."),
        "Caretaker" -> List(
            "The Caretaker's turn, {name}. The golems are hungry. So is the score track.",
            "{name}, collecting the galaxy's knowledge, one relic at a time. Slowly.",
            "Your turn, Caretaker {name}. Feed the golems before they feed on you."),
        "Partisan" -> List(
            "The Partisan's turn, {name}. A dominant power bloc needs members. Find some.",
            "{name}, partisanship is easy. Winning is the hard part.",
            "Your turn, Partisan {name}. Pick a side. Preferably a winning one."),
        "Admiral" -> List(
            "The Admiral's turn, {name}. Keep the monopoly on force. Use it, ideally.",
            "{name}, the Navy's holdings await expansion. The Navy awaits orders.",
            "Your turn, Admiral {name}. A fleet in port is just very expensive furniture."),
        "Believer" -> List(
            "The Believer's turn, {name}. Develop the Ideals of your Faith. The heathens are watching.",
            "{name}, faith moves mountains. Ships would also be nice.",
            "Your turn, Believer {name}. Preach. Then pray. Then play."),
        "Pathfinder" -> List(
            "The Pathfinder's turn, {name}. The Pilgrims are waiting to be delivered. Still.",
            "{name}, you found the path. Now walk it, faster.",
            "Your turn, Pathfinder {name}. The Pilgrims have started asking for directions from someone else."),
        "Hegemon" -> List(
            "The Hegemon's turn, {name}. Dominate the Reach. It's in the job title.",
            "{name}, a Hegemon who shares power is just a very large neighbour.",
            "Your turn, Hegemon {name}. The Reach isn't going to subjugate itself."),
        "Planet Breaker" -> List(
            "The Planet Breaker's turn, {name}. Break the worlds of the Reach. Gently, if you must.",
            "{name}, worlds tremble at your name. Mostly from laughter.",
            "Your turn, Planet Breaker {name}. Something round needs smashing."),
        "Pirate" -> List(
            "The Pirate's turn, {name}. Laugh at your rivals' folly. Try not to provide your own.",
            "{name}, a pirate who doesn't raid is just a sailor with a parrot.",
            "Your turn, Pirate {name}. The freighters are fat and the Empire is asleep."),
        "Blight Speaker" -> List(
            "The Blight Speaker's turn, {name}. The Ancient Intelligence is on line one.",
            "{name}, gorge the Blight with bodies. Preferably not your own.",
            "Your turn, Blight Speaker {name}. The Blight whispers. Mostly about your hand."),
        "Pacifist" -> List(
            "The Pacifist's turn, {name}. Reconcile with the Outraged. They're not in the mood.",
            "{name}, peace is a fine strategy. Until the Warrior arrives.",
            "Your turn, Pacifist {name}. Turn the other cheek. Both are bruised already."),
        "Peacekeeper" -> List(
            "The Peacekeeper's turn, {name}. Restrict the weapon supply. Good luck with the Profiteer.",
            "{name}, keeping the peace in the Reach is like keeping fuel in a sieve.",
            "Your turn, Peacekeeper {name}. Somebody, somewhere, is building a bigger gun."),
        "Warden" -> List(
            "The Warden's turn, {name}. Someone in the Reach belongs behind bars. Several someones.",
            "{name}, the cells are ready. The prisoners are not.",
            "Your turn, Warden {name}. Lock something down. Preferably the lead."),
        "Overlord" -> List(
            "The Overlord's turn, {name}. Overlording is a full-time job. Clock in.",
            "{name}, an Overlord with no one to rule is just a lord who's over it.",
            "Your turn, Overlord {name}. Kneel, Reach! Or at least nod politely."),
        "Survivalist" -> List(
            "The Survivalist's turn, {name}. Still alive? Impressive. Now try thriving.",
            "{name}, surviving the Reach is the easy part. Winning it isn't.",
            "Your turn, Survivalist {name}. Ration your cards. Not that strictly."),
        "Redeemer" -> List(
            "The Redeemer's turn, {name}. The Reach is waiting to be redeemed. So is your score.",
            "{name}, redemption is a long road. Take a step.",
            "Your turn, Redeemer {name}. Save someone. Start with yourself."),
        "Guardian" -> List(
            "The Guardian's turn, {name}. Guard something. Anything. It's in the name.",
            "{name}, a Guardian who guards nothing is just a person standing around.",
            "Your turn, Guardian {name}. The Reach is under threat. Mostly from you dawdling."),
        "Naturalist" -> List(
            "The Naturalist's turn, {name}. Nature finds a way. You haven't yet.",
            "{name}, the flora and fauna of the Reach await your study. So do your rivals.",
            "Your turn, Naturalist {name}. Take a sample. Take a system while you're at it."),
        "Gate Wraith" -> List(
            "The Gate Wraith stirs, {name}. Collapse the Gates of the Reach. Or at least creak one.",
            "{name}, haunting the gates is a lifestyle. Collapsing them is a victory.",
            "Your turn, Gate Wraith {name}. Boo. Now play."),
        "Conspirator" -> List(
            "The Conspirator's turn, {name}. Everybody knows. Nobody says. Play your card.",
            "{name}, a conspiracy of one is just a secret. Recruit someone.",
            "Your turn, Conspirator {name}. Whisper louder. The plot isn't hatching itself."),
        "Judge" -> List(
            "The Judge's turn, {name}. Order in the Reach! Order! Anyone?",
            "{name}, the court is in session and the docket is long. Rule on something.",
            "Your turn, Judge {name}. The verdict is in: it's your turn."),
        "Councilor" -> List(
            "The Councilor's turn, {name}. Pull the strings of Imperial power. They're a bit tangled.",
            "{name}, the Council chamber smells of intrigue and stale coffee. Your move.",
            "Your turn, Councilor {name}. Whisper in the right ears. All of them, ideally."),
        "Radical" -> List(
            "The Radical's turn, {name}. Form the Militant Vanguard. It's currently a militant queue.",
            "{name}, radical ideas need radical plays. That card isn't one.",
            "Your turn, Radical {name}. Burn it all down. Then build a better thing on the ashes."),
        "Boss" -> List(
            "The Boss's turn, {name}. Dominate the Reach through blood and fear. Bring both.",
            "{name}, the Mighty do what they will. The rest of us wait for the Boss to get on with it.",
            "Your turn, Boss {name}. Make them an offer they can't refuse. Or at least one they can't ignore."),
        "Socialite" -> List(
            "The Socialite's turn, {name}. Everyone who's anyone is watching. Dress accordingly.",
            "{name}, the Reach's finest parties need you. So does the score track.",
            "Your turn, Socialite {name}. Smile, wave, and stab someone with a canapé fork."),
        "Spymaster" -> List(
            "The Spymaster's turn, {name}. Jam their communications. Not yours.",
            "{name}, you know everyone's secrets. Use one. Today.",
            "Your turn, Spymaster {name}. The walls have ears. Yours, specifically."),
        "Herald" -> List(
            "The Herald's turn, {name}. Influence every card in the court. Or one. One would be nice.",
            "{name}, heralds announce things. Announce a winning move.",
            "Your turn, Herald {name}. Trumpets at the ready. Do something worth the fanfare."),
        "Machine" -> List(
            "The Machine's turn, {name}. Demonstrate Machine Supremacy. Beep. Boop. Play.",
            "{name}, processing... processing... the Reach has rebooted twice waiting for you.",
            "Your turn, Machine {name}. Execute turn.exe. Error: player still thinking."))

    // the Agitator's jests (arcs/online.scala): {where} a system, a resource
    // the Agitator's comments on the Herald's report of the same event (owner, 2026-12-09: "have the agitator comment on the herald's reports")
    val agitatorOnHerald = Map(
        "fleet" -> List(
            "You heard the Herald, {name}. Your fleet at {where} is front-page news. Shame it's the obituaries.",
            "The Herald is too polite to say it, {name}, so I will: {other} made scrap of you at {where}.",
            "Read that report twice, {name}. It doesn't get better. {other} saw to that.",
            "Trumpets for {other}, a moment of silence for {name}'s fleet at {where}. A short moment.",
            "The Herald calls it a battle, {name}. I call it {other} cleaning up at {where}."),
        "city" -> List(
            "The Herald has it right, {name}: your city at {where} is gone. I've already printed the protest signs. Against you, mostly.",
            "Front-page news, {name}! Rubble at {where}, and {other} grinning in every picture.",
            "The Herald reports, the crowd riots, and {name} rebuilds. Or doesn't. My money's on doesn't.",
            "Did you catch the Herald, {name}? {where} won't be paying you taxes any more. {other} saw to that.",
            "Every channel in the Reach is showing {where}, {name}. Your ratings have never been higher."),
        // the outrage the Herald's report of a destroyed city or Vault provoked ({where} the resource; 2026-12-10)
        "outrage" -> List(
            "You made the news, {name}! The {where} trade is furious, and I've got the megaphone warmed up.",
            "The Herald reported it, {name}, and the {where} guilds read it. Twice. The pitchforks are on order.",
            "Front page, {name}: rubble, and {where} Outrage with your name on it. I couldn't have planned it better.",
            "The Herald says outrage, {name}. I say a new favourite villain for the {where} trade. Congratulations.",
            "Did you catch the Herald, {name}? Nobody in the {where} trade will sell to you now. Or near you."))

    val agitatorJests = Map(
        "fleet" -> List(
            "{name}'s fleet just got wiped out at {where}. {other} sends regards. And debris.",
            "There were {name} ships at {where}. {other} has corrected that.",
            "{other} cleared {where} of {name}'s fleet. The Reach applauds. Politely.",
            "Citizens! {name}'s ships at {where} have joined the asteroid belt. {other} handled the paperwork.",
            "{where} is free of {name}'s fleet! {other} liberated it, one wreck at a time.",
            "{name}'s fleet at {where}: last seen heading towards {other}'s guns. Never seen again.",
            "Debris field at {where}, courtesy of {other}. Formerly known as {name}'s fleet.",
            "{other} sent {name}'s ships at {where} to the scrapyard. The Scavenger is delighted."),
        "city" -> List(
            "{name}'s city at {where} is rubble now. {other} calls it urban renewal.",
            "{other} levelled {name}'s city at {where}. The refugees have opinions. Mostly about {name}.",
            "Breaking news from {where}: {name}'s city has been demolished. {other} denies all planning permission was missing.",
            "{name}'s city at {where} is now a crater with a view. {other} sends a postcard.",
            "The people of {where} have a new landlord: nobody. {other} evicted {name}'s city.",
            "{other} burned {name}'s city at {where}. The crowds are taking notes. And trophies."),
        "outrage" -> List(
            "{name} gained Outrage over {where}. The Reach remembers, and so do I.",
            "Outrage! {name} has upset the {where} trade. The pitchforks are on backorder.",
            "{name} provoked {where} Outrage. A bold way to make enemies. The usual way, for {name}.",
            "The {where} merchants are furious with {name}. I've printed the placards already.",
            "Outrage over {where}, {name}! Now nobody will tax that for you. Or with you.",
            "{name} has outraged the {where} trade. A fine day for a riot. I'll fetch the megaphone.",
            "{where} Outrage for {name}! The crowds have a new favourite villain."),
        "tyrant" -> List(
            "{name} declared Tyrant with no captives. A tyrant of what, exactly? Their own hand?",
            "Tyrant, {name}? Holding nobody? That's not tyranny, that's loneliness.",
            "{name} has declared Tyrant! The empty prison cells applaud.",
            "Tyrant {name}, ruler of an empty dungeon. Terrifying. To the cobwebs.",
            "{name} wants to be Tyrant and hasn't caught anyone. Ambitious. Optimistic. Wrong."),
        "lowlead" -> List(
            "{name} is leading with a 1? Bold. Stupid, but bold.",
            "A 1, {name}? The initiative trembles in fear. Of being wasted.",
            "{name} led a 1. The others are already counting the ways to surpass it.",
            "{name} leads with a 1! The crowd gasps. Then laughs. Then copies it for free.",
            "A 1 from {name}. One action. One opportunity. One very small step for the Reach.",
            "{name} has led the mighty 1. Somebody surpass it quickly, before it gets embarrassing."))
}
