package hrf.gg

// PROPAGANDA WAR (2026-12-07, asked for: "for Company of Heroes, whenever a unit dies, send a WW2 GIF to the game channel
// Discord, like a tank blowing up or men running into or away from battle; something thematic"): each unit destroyed in a Company of
// Heroes online game gets a newsreel bulletin in the game's thread, with a WW2 GIF, posted through the game's own turns webhook (the
// tactics-turns slot, The Major, TurnPings.webhookFor; the owner's choice: no webhook of its own) under its own name and picture,
// "Propaganda War" (the owner's pick: the video game's Wehrmacht Terror Doctrine ability, "superior propaganda efforts demoralise
// enemy troops"; its icon from the Company of Heroes wiki, propaganda-war.png by haunt-roll-fail/tools/webhook-avatars.py), its lines
// in a newsreel's voice. A webhook post's username and avatar_url are its own (Heckler.persona), as the Roast Me hecklers' are. With no tactics-turns webhook set, nothing is posted.
//
// Each Damage Phase is one post (2026-12-07, asked for: exactly one, never split): who fired at whom and the damage each unit took,
// then the units destroyed and Buildings ruined, with one GIF (summary below; condensed to fit Discord's limit). Units destroyed
// outside a Damage Phase (Overwatch, a failed Assault) get a bulletin of their own, one a turn report.
//
// Where it comes from: the clients' jests (tactics/online.scala, Jests: "hit", "destroyed", "ruined" and "phase"), which every
// client numbers alike and sends with its turn reports; Heckler.jests takes each number once (turns/jests.tsv) and hands the new
// ones here. So only the server sends, once for each event, whichever and however many clients report it; a game's first report
// only sets where it starts, so reloading a page, replaying a game or a game running before this posts nothing old; and an undone
// Damage Phase played again with the same numbers isn't posted twice. A Damage Phase's events are all noted in its one
// ApplyDamageAction, so they come in one report.
//
// Each post's GIF fits what happened (category: three or more units lost, a vehicle, plane, emplacement or squad lost, a Building
// destroyed, damage dealt or HE fired, or nothing got through), picked at random from that kind's pool.
// The GIFs are archival footage hosted by GIPHY (most from the U.S. National Archives' channel, the rest public newsreel clips; no
// film or video game clips), each looked at frame by frame and fetched (HTTP 200, image/gif) when added. Discord embeds them by URL.
object Casualties {
    val name = "Propaganda War"
    val avatar = "lfg/webhooks/propaganda-war.png"
    lazy val voice = Heckler.Voice(name, avatar, Map())

    def giphy(id : String) = "https://media.giphy.com/media/" + id + "/giphy.gif"

    // THE GIF POOLS (2026-12-07, owner: every Damage Phase summary gets one GIF, fitting what happened, the most dramatic first; see
    // category below)

    // a vehicle destroyed: armor rolling, burning, toppling, in ruined towns
    val vehicleGifs = List(
        "139p83OevdHISA",       // a Tiger in the field, then smoke rising over the treeline
        "5tvmNFLOGIDcY",        // a tank lurching down a hillside
        "NLXXDb2llw74Y",        // a flame tank throwing fire across a field
        "QR7SyBe7tQfPq",        // a column of tanks on the move
        "15L4GgZxncHh6",        // a tank crossing a timber bridge
        "KulZNyMraUAjx7pHsv",   // a light tank tipping over a wall (U.S. National Archives)
        "B2t72zVVSrqxEs88fZ").map(giphy) // GIs crouched behind a tank (U.S. National Archives)

    // a squad destroyed: men going in, landing, jumping
    val infantryGifs = List(
        "Lr9Mcx54ecAoYp9wIb",   // D-Day: men in a landing craft (U.S. National Archives)
        "Uxr7kuA5ZOrsI",        // troops pouring out of a landing ship's doors
        "cnis5nrTQHb90XgOao",   // troops down a gangplank (U.S. National Archives)
        "LROKbynAWhznI73NFP",   // paratroopers loading up (U.S. National Archives)
        "TgZkKWnOre6iR7ThqP",   // a landing craft packed with men heading in (U.S. National Archives)
        "fu1gIsnnaTUdJn5lRW").map(giphy) // landing craft in heavy seas (U.S. National Archives)

    // several units lost at once: bombs and barrages
    val barrageGifs = List(
        "hSvEFynAnndC5JbH4A",   // bombs bursting in the dark (U.S. National Archives)
        "12XOvkIlB8Bl72",       // Stukas peeling off into their dive
        "10XZkJax67vm6Y",       // a bomber over the target (British Pathé)
        "nrOxkPtjln6ZG").map(giphy) // a bomber dropping its load

    // damage dealt, HE fired, nothing destroyed: guns firing
    val shellingGifs = List(
        "fbtVIbCyr6bcNInMAm",   // a field gun firing (U.S. National Archives)
        "l9zDZzE3cRpSWTdYFf",   // an artillery piece firing (U.S. National Archives)
        "Ri0xSUQTeWE0M",        // a warship's guns firing on the shore
        "dlh6CFa0O5ip1uwB7Q").map(giphy) // a GI watching a tank fire in a ruined town (U.S. National Archives)

    // a Building destroyed: towns under fire
    val buildingGifs = List(
        "X9jbZdWHc3OB8lZ7Np",   // a tank rolling past the houses of a town (U.S. National Archives)
        "dlh6CFa0O5ip1uwB7Q",   // a tank firing among ruins (U.S. National Archives)
        "hSvEFynAnndC5JbH4A").map(giphy) // bombs bursting over a town at night (U.S. National Archives)

    // a plane lost
    val planeGifs = List(
        "l2vN76YOCDcGUKRIPk",   // B-26 Marauders over Normandy (U.S. National Archives)
        "3oz8xRMpqiAsfxsmKQ",   // a B-26 with invasion stripes (U.S. National Archives)
        "l0HlIgxzYTgMbcU9y",    // B-26s on D-Day (U.S. National Archives)
        "5uq131R79Xpx6").map(giphy) // RAF Blenheims in formation

    // nothing got through: decoys, quiet moments, men marching on
    val quietGifs = List(
        "3og0IzLKtQ9qM1Mktq",   // an inflatable Sherman of the Ghost Army, carried off by hand: it was a decoy
        "XgFu12UbjTS8kAeLnO",   // a soldier reading a letter (U.S. National Archives)
        "DhEMKGIDYp6QU",        // the beach obstacles of June 6, 1944, waiting
        "XkfYGHjgho8551LvEI",   // a column marching on (U.S. National Archives)
        "PqkT41QHCve8tQ7fH0").map(giphy) // a column marching through the dust (U.S. National Archives)

    val pools = Map("vehicle" -> vehicleGifs, "infantry" -> infantryGifs, "barrage" -> barrageGifs, "shelling" -> shellingGifs,
        "building" -> buildingGifs, "plane" -> planeGifs, "quiet" -> quietGifs)

    // what a post's GIF shows, the most dramatic thing first: three or more units lost a barrage, then a vehicle, a plane or an
    // emplacement lost, a squad lost, a Building destroyed, damage dealt or HE fired the guns, and nothing at all the quiet ones
    def category(hits : List[Hit], losses : List[Loss], ruins : Int) : String =
        if (losses.size >= 3) "barrage"
        else if (losses.exists(l => l.kind == "Heavy Vehicle" || l.kind == "Light Vehicle")) "vehicle"
        else if (losses.exists(_.kind == "Plane")) "plane"
        else if (losses.exists(_.kind == "Emplacement")) "shelling"
        else if (losses.nonEmpty) "infantry"
        else if (ruins > 0) "building"
        else if (hits.exists(h => h.damage > 0 || h.he)) "shelling"
        else "quiet"

    def gifFor(hits : List[Hit], losses : List[Loss], ruins : Int) : String = Heckler.embed(pick(pools(category(hits, losses, ruins))))

    // the factions as the jests name them (tactics' Faction.short; a second seat is the first's with a 2: "US2")
    val factions = Map("US" -> "US Forces", "WM" -> "Wehrmacht", "BR" -> "British Forces", "SU" -> "Soviet Forces", "OKW" -> "Oberkommando West", "DAK" -> "Afrikakorps")

    def faction(s : String) : String = {
        val n = factions.get(s).orElse(factions.get(s.stripSuffix("2")).map(_ + " II")).getOrElse(if (s.isEmpty) "the enemy" else s)
        "**" + n + "**"
    }

    // the newsreel's lines, {victim}, {killer} and {unit}
    val lines = Map(
        "Infantry" -> List(
            "THIS JUST IN from the front: {killer} have cut down {victim}'s {unit}. Our cameras caught every glorious second.",
            "Bulletin! {victim}'s {unit} will not be coming home. {killer} saw to that.",
            "The Ministry is pleased to report {victim}'s {unit} wiped out by {killer}. Enemy morale: collapsing. Ours: magnificent.",
            "{killer} advance! {victim}'s {unit} falls back for the last time.",
            "EXTRA! {victim}'s {unit} lost to {killer}. Full footage in tonight's newsreel, before the main feature.",
            "Superior propaganda efforts confirm it: {victim}'s {unit} is no more. {killer} send their compliments."),
        "Vehicle" -> List(
            "Steel and fire! {killer} have knocked out {victim}'s {unit}. Another wreck for the newsreels.",
            "{victim}'s {unit} brews up! {killer} claim the kill, and our cameramen claim the footage.",
            "Scratch one {unit}! {killer} have turned {victim}'s armor into scrap for the war effort.",
            "Bulletin from the front: {victim}'s {unit} is burning. {killer} are not taking questions.",
            "Citizens, rejoice! {victim}'s {unit} lies smoking in a field, courtesy of {killer}."),
        "Emplacement" -> List(
            "{killer} have silenced {victim}'s {unit}. The position is quiet now. Very quiet.",
            "Fortifications fall! {victim}'s {unit} is rubble, courtesy of {killer}. The enemy's engineers weep."),
        "Plane" -> List(
            "{victim}'s {unit} goes down in flames! {killer} cheer from the ground.",
            "Out of the sky! {killer} have downed {victim}'s {unit}. Watch the skies, and our newsreels."))

    def linesFor(kind : String) = kind match {
        case "Heavy Vehicle" | "Light Vehicle" => lines("Vehicle")
        case k => lines.getOrElse(k, lines("Infantry"))
    }

    case class Loss(victim : String, killer : String, unit : String, kind : String)
    case class Hit(victim : String, attacker : String, unit : String, damage : Int, shooters : List[String], he : Boolean)

    def pick[T](l : List[T]) : T = l(scala.util.Random.nextInt(l.size))

    def text(s : String) = s.replace('_', ' ').trim

    def line(l : Loss) = pick(linesFor(l.kind)).replace("{victim}", faction(l.victim)).replace("{killer}", faction(l.killer)).replace("{unit}", if (l.unit.nonEmpty) l.unit else "unit")

    // the Damage Phase's opening line, in the newsreel's voice
    val openers = List(
        "📽️ **NEWSREEL: THE DAMAGE PHASE, ROUND {round}.** The guns have spoken. The Ministry reports:",
        "📽️ **FRONT-LINE BULLETIN, ROUND {round}.** Our cameramen were there when the shooting started:",
        "📽️ **PROPAGANDA WAR, ROUND {round}.** Superior firepower, superior reporting. Tonight's footage:",
        "📽️ **THE WEEK IN REVIEW, ROUND {round}.** Smoke over the front, and the Ministry has the figures:")
    val quiet = List("Not a scratch. The enemy calls it luck; we call it censorship.", "Shrugged it off! A triumph of morale.", "Untouched, and the cameras rolled anyway.")

    // ONE MESSAGE A DAMAGE PHASE (2026-12-07, owner: exactly one, never split): who fired at whom and the damage each unit took, then the
    // units destroyed, in one post with at most one GIF; a phase too big for Discord's 2000 characters (Tournament.post keeps 1900) is
    // condensed: the lines past what fits become "...and N more" rather than a second post
    def summary(round : String, hits : List[Hit], losses : List[Loss], ruins : List[String]) : String = {
        val max = 1800
        val head = pick(openers).replace("{round}", round)
        val hitLines = hits.map { h =>
            val by = if (h.shooters.nonEmpty) h.shooters.mkString(", ") else "fire from " + faction(h.attacker)
            "• " + faction(h.attacker) + "'s " + by + " → " + faction(h.victim) + "'s " + h.unit + ": " +
                (if (h.damage > 0) "**" + h.damage + "** damage" else pick(quiet))
        }
        val lossLines = losses.map(l => "💀 " + line(l)) ++ ruins.map(x => "🏚️ The Building in " + x + " is rubble. The architects will be informed.")
        val tail = if (lossLines.isEmpty) "" else "\n**Losses:**"
        // the losses first in what is kept, as they are the news; then as many hit lines as fit
        def fit(lines : List[String], room : Int) : (List[String], Int) = {
            var used = 0
            val kept = lines.takeWhile { l => used += l.length + 1 ; used <= room }
            (kept, lines.size - kept.size)
        }
        // the losses take at most half the room when there are hits to list too
        val (keptLosses, moreLosses) = fit(lossLines, (max - head.length - tail.length - 120) / (if (hitLines.nonEmpty) 2 else 1))
        val lossText = if (lossLines.isEmpty) "" else tail + "\n" + keptLosses.mkString("\n") + (if (moreLosses > 0) "\n...and " + moreLosses + " more lost" else "")
        val (keptHits, moreHits) = fit(hitLines, max - head.length - lossText.length - 60)
        val body = if (hitLines.isEmpty && lossLines.isEmpty) "All quiet on the front. Nobody fired a shot. The Ministry will invent something." else keptHits.mkString("\n")
        head + "\n" + body + (if (moreHits > 0) "\n...and " + moreHits + " more units under fire" else "") + lossText
    }

    // the new events of one turn report ("<tag>" :: "<seat>" :: rest, as Heckler.jests parses them), in order: each Damage Phase's
    // hits and losses up to its "phase" event are one summary post (all noted in one action, so they come in one report); losses
    // outside a Damage Phase (Overwatch, a failed Assault's fall back...) are one bulletin a report
    def report(game : String, lobby : TurnPings.Lobby, events : List[List[String]]) : Unit = try {
        if (lobby.meta == "tactics" && TurnPings.webhookFor(lobby.meta, game).nonEmpty) {
            var hits = List[Hit]()
            var losses = List[Loss]()
            var ruins = List[String]()
            var posts = List[(String, String)]()
            events.foreach {
                case "hit" :: victim :: attacker :: unit :: damage :: rest =>
                    hits :+= Hit(victim, attacker, text(unit), damage.toIntOption.getOrElse(0), rest.headOption.filter(_ != "-").toList.flatMap(_.split('#').toList).map(text).filter(_.nonEmpty), rest.lift(1).contains("HE"))
                case "destroyed" :: victim :: killer :: unit :: rest =>
                    losses :+= Loss(victim, killer, text(unit), text(rest.headOption.getOrElse("")))
                case "ruined" :: _ :: _ :: hex :: _ =>
                    ruins :+= text(hex)
                case "phase" :: _ :: _ :: round :: _ =>
                    // every Damage Phase gets its post, a quiet one too (owner: one message per Damage Phase)
                    posts :+= (summary(round, hits, losses, ruins), gifFor(hits, losses, ruins.size))
                    hits = Nil
                    losses = Nil
                    ruins = Nil
                case _ =>
            }
            // losses with no Damage Phase closing them in this report
            if (losses.nonEmpty) {
                val body =
                    if (losses.size == 1) "📽️ " + line(losses.head)
                    else "📽️ **NEWSREEL BULLETIN: " + losses.size + " losses at the front! The Ministry reports:**\n" + losses.map(l => "• " + faction(l.victim) + "'s " + l.unit + ", by " + faction(l.killer)).mkString("\n")
                posts :+= (body.take(1800), gifFor(Nil, losses, 0))
            }
            posts.foreach { case (body, gif) => TurnPings.post(game, lobby, body, Nil, Heckler.persona(voice) + gif) }
        }
    }
    catch {
        case e : Exception => println("Casualties: " + e)
    }
}
