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
//
// ONE LINE AND A BUTTON (2026-12-17, Garrett: "I'm worried about the round updates clogging up the thread ... The Major posted a
// general message ... click this button to get the full action report ... a hidden message"; and "use a tone that fits the Major ...
// every round the Propaganda Bureau can just give a single snarky remark for the whole table"): each report is now The Major's one
// line (teaser: what was hit, lost and taken) with a "Full action report" button; a tap shows whoever pressed it, privately (Discord's
// ephemeral flag), the whole report in The Major's dry voice (summary, majorLines), with its GIF. The reports are kept in
// turns/reports.tsv by id (custom_id "cohreport:<id>", Lfg.interaction, show), so the button works after a restart. Then the Propaganda
// War says one snarky line about the whole round (remark), under its own name through the same webhook, with no GIF. Buttons need the
// bot to post or a webhook it made (Tournament.post's fallback): where neither can, the full report is posted as before.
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
        emblem(s) + "**" + n + "**"
    }

    // THE BOT'S EMOJIS (2026-12-17, Garrett: "use emojis as much as possible", and the Control Points taken "using these emojis"): the
    // faction's emblem before its name, each unit's token, the damage, HE, the flags, the teams and the Control Points' resources, from
    // The Major's library (tools/lfg-emoji.py, Lfg.cohEmoji). Only the bot can post them, so a bulletin holding one is posted by the bot
    // itself (Tournament.post's asBot), under its own name, the webhook posting it as the Propaganda War without them when it can't.
    def emoji(kind : String, name : String) : String = try { Lfg.cohEmoji(kind, name).map(e => Lfg.emojiText(e) + " ").getOrElse("") } catch { case _ : Exception => "" }
    def emblem(s : String) : String = if (s.isEmpty) "" else try { Lfg.sideEmoji(Lfg.coh, s).map(_ + " ").getOrElse("") } catch { case _ : Exception => "" }
    def unitIcon(token : String) = if (token.isEmpty || token == "-") "" else emoji("unit", token)
    def flagIcon(flag : String) = emoji("flag", flag.stripPrefix("flag-"))
    def teamIcon(team : String) = if (team.isEmpty) "" else emoji("team", team)
    // a team game: more than two seats, not a free-for-all; only there are the Allies' and Axis' markers shown (2026-12-17, Garrett:
    // "only use the Axes and Allies team icons in team games", as The Major showed them in 1v1 reports)
    def teamGame(lobby : TurnPings.Lobby) = lobby.lines.count(l => l.startsWith("user ") || l.startsWith("bot ")) > 2 &&
        !lobby.lines.exists(l => l.startsWith("options ") && l.split(' ').exists(o => try { Lfg.freeForAll(o) } catch { case _ : Exception => false }))
    // a point's resources: written "vp+manpower" by the client, but the server keeps only letters, digits and :/_-# of a jest, so
    // they come "vpmanpower" (2026-12-18: "the vpmunitions Control Point"); read off by name either way
    val resKinds = List("vp", "manpower", "munitions", "fuel")
    def resList(res : String) : List[String] = {
        val s = res.toLowerCase.filter(_.isLetter)
        if (s.isEmpty) Nil else resKinds.find(s.startsWith) match {
            case Some(k) => k :: resList(s.drop(k.length))
            case None => List(s)
        }
    }
    def resIcons(res : String) = resList(res).map(r => emoji("res", r)).mkString
    def resNames(res : String) = resList(res).map {
        case "vp" => "VP" case "manpower" => "Manpower" case "munitions" => "Munitions" case "fuel" => "Fuel" case r => r }.mkString(" and ")

    // the newsreel's lines, {victim}, {killer} and {unit}
    val lines = Map(
        "Infantry" -> List(
            "THIS JUST IN from the front: {killer} have cut down {victim}'s {unit}. Our cameras caught every glorious second.",
            "Bulletin! {victim}'s {unit} will not be coming home. {killer} saw to that.",
            "The Ministry is pleased to report {victim}'s {unit} wiped out by {killer}. Enemy morale: collapsing. Ours: magnificent.",
            "{killer} advance! {victim}'s {unit} falls back for the last time.",
            "EXTRA! {victim}'s {unit} lost to {killer}. Full footage in tonight's newsreel, before the main feature.",
            "Superior propaganda efforts confirm it: {victim}'s {unit} is no more. {killer} send their compliments.",
            "Another heroic action! {killer} have scattered {victim}'s {unit} to the four winds.",
            "The Ministry regrets nothing: {victim}'s {unit} has been struck from the rolls by {killer}.",
            "Victory in the hedgerows! {victim}'s {unit} meets {killer}, and does not walk away.",
            "Our correspondent reports {victim}'s {unit} routed and gone. {killer} did not even break a sweat.",
            "A grim day for {victim}: their {unit} is lost to {killer}. A splendid day for the newsreel.",
            "{victim}'s {unit} went forward bravely. {killer} made sure it went no further."),
        "Vehicle" -> List(
            "Steel and fire! {killer} have knocked out {victim}'s {unit}. Another wreck for the newsreels.",
            "{victim}'s {unit} brews up! {killer} claim the kill, and our cameramen claim the footage.",
            "Scratch one {unit}! {killer} have turned {victim}'s armor into scrap for the war effort.",
            "Bulletin from the front: {victim}'s {unit} is burning. {killer} are not taking questions.",
            "Citizens, rejoice! {victim}'s {unit} lies smoking in a field, courtesy of {killer}.",
            "KNOCKED OUT! {victim}'s {unit} will be towed away by the scrap merchants. {killer} have the honours.",
            "One less tank to worry about: {killer} have gutted {victim}'s {unit}. The footage is spectacular.",
            "The armour gave up before the crew did. {victim}'s {unit}, destroyed by {killer}.",
            "A pillar of black smoke marks the spot where {victim}'s {unit} met {killer}.",
            "{killer} find the weak spot! {victim}'s {unit} is finished."),
        "Emplacement" -> List(
            "{killer} have silenced {victim}'s {unit}. The position is quiet now. Very quiet.",
            "Fortifications fall! {victim}'s {unit} is rubble, courtesy of {killer}. The enemy's engineers weep.",
            "Dug in, and dug out again: {killer} have levelled {victim}'s {unit}.",
            "The concrete was thick. {killer} were thicker. {victim}'s {unit} is no more.",
            "{victim}'s {unit} held the line until {killer} erased it.",
            "Sandbags and all! {killer} have flattened {victim}'s {unit}."),
        "Plane" -> List(
            "{victim}'s {unit} goes down in flames! {killer} cheer from the ground.",
            "Out of the sky! {killer} have downed {victim}'s {unit}. Watch the skies, and our newsreels.",
            "Flak bursts, a trail of smoke, and {victim}'s {unit} is gone. {killer} claim the kill.",
            "{victim}'s {unit} will not be flying home. {killer} saw to that from below.",
            "A crater in the countryside: all that is left of {victim}'s {unit} after {killer} took aim."))

    def linesFor(kind : String) = kind match {
        case "Heavy Vehicle" | "Light Vehicle" => lines("Vehicle")
        case k => lines.getOrElse(k, lines("Infantry"))
    }

    // THE MAJOR'S REPORT (2026-12-17, Garrett: the reports in a tone that fits The Major; the newsreel's lines above are the Propaganda
    // War's, its remark quoting one): an officer's after-action report, dry and short, {victim}, {killer} and {unit}
    val majorLines = Map(
        "Infantry" -> List(
            "{killer} wiped out {victim}'s {unit}. Strike it from the roster.",
            "{victim}'s {unit} is gone, destroyed by {killer}. Somebody write the letters home.",
            "Confirmed: {victim}'s {unit} eliminated by {killer}.",
            "{victim}'s {unit} did not make it. {killer} hold that ground now.",
            "{killer} caught {victim}'s {unit} in the open. Squad lost.",
            "{victim}'s {unit} is out of the fight for good. Credit {killer}."),
        "Vehicle" -> List(
            "{killer} knocked out {victim}'s {unit}. One less engine on the road.",
            "{victim}'s {unit} is burning, courtesy of {killer}. No recovery possible.",
            "Confirmed vehicle kill: {victim}'s {unit}, by {killer}.",
            "{killer} found the thin armor. {victim}'s {unit} is scrap.",
            "{victim}'s {unit} brewed up. {killer} get the credit, the crew got out or didn't."),
        "Emplacement" -> List(
            "{killer} silenced {victim}'s {unit}. The position is clear.",
            "{victim}'s {unit} is rubble. {killer} did the engineering.",
            "Confirmed: {victim}'s {unit} destroyed by {killer}. Mark it off the map."),
        "Plane" -> List(
            "{victim}'s {unit} shot down by {killer}.",
            "{killer} brought down {victim}'s {unit}. Air cover lost.",
            "Scratch one aircraft: {victim}'s {unit}, by {killer}."))

    def majorFor(kind : String) = kind match {
        case "Heavy Vehicle" | "Light Vehicle" => majorLines("Vehicle")
        case k => majorLines.getOrElse(k, majorLines("Infantry"))
    }

    def majorLine(l : Loss) = pick(majorFor(l.kind)).replace("{victim}", faction(l.victim)).replace("{killer}", faction(l.killer)).replace("{unit}", unitIcon(l.token) + (if (l.unit.nonEmpty) l.unit else "unit"))

    case class Loss(victim : String, killer : String, unit : String, kind : String, token : String = "")
    case class Hit(victim : String, attacker : String, unit : String, damage : Int, shooters : List[String], he : Boolean, token : String = "", shooterTokens : List[String] = Nil)
    // a Control Point neutralized (taken = false; who the unit's side, from the holder) or captured (taken; who the capturer)
    case class Point(taken : Boolean, holder : String, who : String, hex : String, res : String, token : String, flag : String, team : String)

    val tookLines = List(
        "{who} {unit}raise the flag over {where}. The Ministry calls it liberation.",
        "A change of hands at {where}! {who} {unit}plant their colours, and the cameras roll.",
        "Ground gained: {who} {unit}hold {where}. Citizens are advised to look at the map.",
            "The map room moves a pin: {where} belongs to {who} {unit}now.",
            "{who} {unit}dig in at {where}. The Ministry has ordered more flags.",
            "VICTORY at {where}! {who} {unit}take the ground and the headlines.",
            "Up goes the flag at {where}. {who} {unit}will be holding it, the Ministry assures us.")
    val lostLines = List(
        "{who} {unit}tear down the flag of {holder} at {where}. The point stands neutral, for now.",
        "{holder} lose their grip on {where}: {who} {unit}see to that.",
        "Silence at {where}: the flag of {holder} is down. {who} {unit}did it.",
            "{where} is up for grabs: {who} {unit}have knocked {holder} off it.",
            "The Ministry announces with pleasure that {holder} no longer hold {where}. Thank {who} {unit}for that.",
            "{holder}'s flag at {where} hits the mud. {who} {unit}are not apologising.",
            "A blow to {holder}! {where} stands neutral after {who} {unit}moved in.")

    val majorTook = List(
        "{who} {unit}captured {where}. Move the pin.",
        "{where} taken by {who} {unit}. Now hold it.",
        "{who} {unit}secured {where}.",
        "{who} {unit}have the flag up at {where}. Expect a counterattack.")
    val majorLost = List(
        "{who} {unit}knocked {holder} off {where}. It stands neutral.",
        "{holder} lost {where} to {who} {unit}. Neutral for now.",
        "{where} neutralized by {who} {unit}. {holder}'s flag is down.")

    // the newsreel's line on a Control Point, the Propaganda War's remark now and then
    def newsreelPoint(p : Point) : String = {
        val where = flagIcon(p.flag) + "the " + resIcons(p.res) + "**" + (if (p.res.nonEmpty) resNames(p.res) + " " else "") + "Control Point in " + p.hex + "**"
        val unit = if (p.token.nonEmpty && p.token != "-") unitIcon(p.token) else ""
        pick(if (p.taken) tookLines else lostLines).replace("{who}", faction(p.who)).replace("{holder}", faction(p.holder)).replace("{unit}", unit).replace("{where}", where).replace(" .", ".")
    }

    def pointLine(p : Point) : String = {
        val where = flagIcon(p.flag) + "the " + resIcons(p.res) + "**" + (if (p.res.nonEmpty) resNames(p.res) + " " else "") + "Control Point in " + p.hex + "**"
        val unit = if (p.token.nonEmpty && p.token != "-") unitIcon(p.token) else ""
        if (p.taken) "🚩 " + teamIcon(p.team) + pick(majorTook).replace("{who}", faction(p.who)).replace("{unit}", unit).replace("{where}", where).replace(" .", ".")
        else "🏳️ " + pick(majorLost).replace("{who}", faction(p.who)).replace("{holder}", faction(p.holder)).replace("{unit}", unit).replace("{where}", where).replace(" .", ".")
    }

    def pick[T](l : List[T]) : T = l(scala.util.Random.nextInt(l.size))

    def text(s : String) = s.replace('_', ' ').trim

    def line(l : Loss) = pick(linesFor(l.kind)).replace("{victim}", faction(l.victim)).replace("{killer}", faction(l.killer)).replace("{unit}", unitIcon(l.token) + (if (l.unit.nonEmpty) l.unit else "unit"))

    // a Building the Damage Phase destroyed, as The Major reports it
    val ruinLines = List(
        "The Building in {where} is down. Update the maps.",
        "{where}: Building destroyed. No more cover there.",
        "The structure in {where} has collapsed. Nothing left standing.",
        "Scratch the Building in {where}. Anyone inside had better be moving.")

    // the report's opening line, in The Major's voice
    val openers = List(
        "📋 **AFTER-ACTION REPORT, ROUND {round}.** Damage Phase complete. Findings follow:",
        "📋 **SITREP, ROUND {round}.** Every gun has fired. Here is the tally:",
        "📋 **ROUND {round}, DAMAGE PHASE.** Reports from the line, as received at HQ:",
        "📋 **HQ SUMMARY, ROUND {round}.** Confirmed by the forward observers:",
        "📋 **ROUND {round}, AFTER ACTION.** Read it and plan accordingly:")
    val quiet = List("No damage. Tell them to aim lower.", "Missed. Ammunition is not free, gentlemen.", "Untouched. The cover did its job.",
        "Nothing got through.", "All saved. Somebody dug a good foxhole.", "Not a scratch. Check those sights.")

    // ONE REPORT A DAMAGE PHASE (2026-12-07, owner: exactly one, never split): who fired at whom and the damage each unit took, then the
    // units destroyed, with at most one GIF; a phase too big for Discord's 2000 characters (Tournament.post keeps 1900) is
    // condensed: the lines past what fits become "...and N more" rather than a second message
    // (since 2026-12-18 the button's full report is never condensed, as it is sent in pieces: max 1800 only for the post that goes
    // where no button can, the fallback; Garrett: the report should have everything)
    def summary(round : String, hits : List[Hit], losses : List[Loss], ruins : List[String], points : List[Point] = Nil, max : Int = 1800, opener : String = "") : String = {
        val head = (if (opener.nonEmpty) opener else pick(openers)).replace("{round}", round)
        val hitLines = hits.map { h =>
            val by = if (h.shooters.nonEmpty) h.shooters.zipAll(h.shooterTokens, "", "").filter(_._1.nonEmpty).map { case (n, t) => unitIcon(t) + n }.mkString(", ") else "fire from " + faction(h.attacker)
            "• " + faction(h.attacker) + "'s " + by + " → " + faction(h.victim) + "'s " + unitIcon(h.token) + h.unit + ": " +
                (if (h.damage > 0) emoji("symbol", "heart-cracked") + "**" + h.damage + "** damage" + (if (h.he) " " + emoji("damage", "he").trim else "") else pick(quiet))
        }
        val lossLines = losses.map(l => "💀 " + majorLine(l)) ++ ruins.map(x => "🏚️ " + pick(ruinLines).replace("{where}", x)) ++ points.map(pointLine)
        val tail = if (lossLines.isEmpty) "" else if (losses.isEmpty && ruins.isEmpty) "\n**Control Points:**" else "\n**Losses:**"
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
        val body = if (hitLines.isEmpty && lossLines.isEmpty) "Quiet round. Nobody fired a shot. Enjoy it while it lasts." else keptHits.mkString("\n")
        head + "\n" + body + (if (moreHits > 0) "\n...and " + moreHits + " more units under fire" else "") + lossText
    }

    // THE MAJOR'S ONE LINE (teaser): what the report holds, counted, over the button
    def count(n : Int, one : String, many : String) = n + " " + (if (n == 1) one else many)

    def tally(hits : List[Hit], losses : List[Loss], ruins : Int, points : List[Point]) : String = {
        val damaged = hits.count(_.damage > 0)
        val parts = List(
            if (hits.nonEmpty) Some(count(hits.size, "unit", "units") + " under fire" + (if (damaged < hits.size) ", " + damaged + " hurt" else "")) else None,
            if (losses.nonEmpty) Some(count(losses.size, "unit", "units") + " lost") else None,
            if (ruins > 0) Some(count(ruins, "Building", "Buildings") + " down") else None,
            if (points.exists(_.taken)) Some(count(points.count(_.taken), "Control Point", "Control Points") + " taken") else None,
            if (points.exists(!_.taken)) Some(count(points.count(!_.taken), "Control Point", "Control Points") + " neutralized") else None).flatten
        if (parts.isEmpty) "nothing hit, nothing lost" else parts.mkString(", ")
    }

    val teasers = List(
        "🎖️ **Round {round} is in the books:** {tally}. Full action report below, for those who read their briefings.",
        "🎖️ **Round {round} report on my desk:** {tally}. Tap for the details.",
        "🎖️ **Round {round}, Damage Phase done:** {tally}. The full report is one tap away.",
        "🎖️ **HQ has round {round}:** {tally}. Details below, eyes only.")
    val fieldTeasers = List(
        "🎖️ **Field report:** {tally}. Tap for the details.",
        "🎖️ **Word from the line:** {tally}. The full report is below.")

    def teaser(round : String, hits : List[Hit], losses : List[Loss], ruins : Int, points : List[Point]) : String =
        pick(if (round.nonEmpty) teasers else fieldTeasers).replace("{round}", round).replace("{tally}", tally(hits, losses, ruins, points))

    // THE PROPAGANDA WAR'S REMARK (2026-12-17, Garrett: "every round the Propaganda Bureau can just give a single snarky remark for the
    // whole table"): one line a report, on the whole round, picked by what happened most: a massacre, losses, damage, flags, nothing
    val remarks = Map(
        "quiet" -> List(
            "A great deal of noise and not a scratch on anyone. The Ministry will print it as a victory regardless.",
            "All that ammunition, no results. The Ministry suspects the gunners are on the enemy's payroll.",
            "Nothing but smoke this round. Perfect conditions for propaganda.",
            "Not one casualty. The Ministry's cameramen have been sent home without pay."),
        "damage" -> List(
            "Plenty of holes, no funerals. The Ministry calls it attrition, which sounds better than missing.",
            "{worst} took the worst of it and will call it a flesh wound. The Ministry has the photographs.",
            "Everybody bleeds, nobody dies. A dress rehearsal, the Ministry assures you.",
            "{best} hit hard this round. Not hard enough to make the papers, but close."),
        "losses" -> List(
            "{worst} lost {lost} this round. The Ministry recommends trying the other end of the rifle.",
            "{best} had a splendid round. {worst} had a round.",
            "{worst} is {lost} lighter. Their newsreel will be shorter tonight.",
            "Footage shows {worst} withdrawing in a manner the Ministry calls enthusiastic.",
            "The Ministry congratulates {best}, and has already drafted {worst}'s excuses for them."),
        "massacre" -> List(
            "{n} units lost in one round. The Ministry has run out of black armbands.",
            "A massacre. The Ministry thanks {best} for the footage and {worst} for standing still.",
            "{worst} lost {lost} in a single round. Even the censors couldn't cut that down to size.",
            "The front looks like a scrapyard. The Ministry is selling tickets."),
        "flags" -> List(
            "Flags changed hands. The Ministry has reprinted the map, again.",
            "Another Control Point flips. The Ministry's map room is out of pins.",
            "{best} is planting flags like it's a garden party. The Ministry approves."))

    // who came off worst (most units lost, else most damage taken) and best (most kills, else most damage dealt)
    def remark(hits : List[Hit], losses : List[Loss], points : List[Point]) : String = {
        def most(l : List[(String, Int)]) = l.filter(_._1.nonEmpty).groupMapReduce(_._1)(_._2)(_ + _).toList.sortBy(-_._2).headOption
        val worst = most(losses.map(l => (l.victim, 1))).orElse(most(hits.map(h => (h.victim, h.damage)).filter(_._2 > 0)))
        val best = most(losses.map(l => (l.killer, 1))).orElse(most(hits.map(h => (h.attacker, h.damage)).filter(_._2 > 0))).orElse(points.headOption.map(p => (p.who, 1)))
        val kind =
            if (losses.size >= 3) "massacre"
            else if (losses.nonEmpty) "losses"
            else if (points.nonEmpty) "flags"
            else if (hits.exists(_.damage > 0)) "damage"
            else "quiet"
        val pool = remarks(kind).filter(r => (!r.contains("{worst}") || worst.nonEmpty) && (!r.contains("{best}") || best.nonEmpty))
        val lost = worst.filter(_ => losses.nonEmpty).map(w => count(w._2, "unit", "units")).getOrElse("")
        // a single loss or a flag now and then gets the newsreel's own line about it instead
        val text =
            if (losses.size == 1 && scala.util.Random.nextInt(3) == 0) line(losses.head)
            else if (kind == "flags" && scala.util.Random.nextBoolean()) newsreelPoint(points(scala.util.Random.nextInt(points.size)))
            else pick(if (pool.nonEmpty) pool else remarks("quiet"))
        "📽️ " + text.replace("{worst}", worst.map(w => faction(w._1)).getOrElse("")).replace("{best}", best.map(b => faction(b._1)).getOrElse(""))
            .replace("{lost}", lost).replace("{n}", losses.size.toString)
    }

    // THE KEPT REPORTS (turns/reports.tsv: id, game, the GIF's embed (as gifFor gives it), the report with its line breaks written \n), for the button
    val kept = TurnPings.dir.resolve("reports.tsv")
    val reports = new java.util.concurrent.ConcurrentHashMap[String, (String, String)]()
    lazy val loaded = {
        try {
            if (java.nio.file.Files.exists(kept))
                java.nio.file.Files.readAllLines(kept, java.nio.charset.StandardCharsets.UTF_8).forEach { r =>
                    r.split("\t", -1).toList match {
                        case id :: _ :: gif :: body :: _ => reports.put(id, (unescape(body), gif))
                        case _ =>
                    }
                }
        } catch { case e : Exception => println("Casualties: reports not read: " + e) }
        true
    }
    def escape(s : String) = s.replace("\\", "\\\\").replace("\n", "\\n").replace("\t", " ")
    def unescape(s : String) = "\\\\(.)".r.replaceAllIn(s, m => scala.util.matching.Regex.quoteReplacement(if (m.group(1) == "n") "\n" else m.group(1)))

    def keep(game : String, body : String, gif : String) : String = synchronized {
        loaded
        var id = ""
        while (id.isEmpty || reports.containsKey(id))
            id = java.lang.Long.toString(System.currentTimeMillis, 36) + scala.util.Random.alphanumeric.take(4).mkString.toLowerCase
        reports.put(id, (body, gif))
        Ranking.append(kept, List(id, game, gif, escape(body)).mkString("\t"))
        id
    }

    // the "Full action report" button (custom_id "cohreport:<id>", Lfg.interaction): the report, only to whoever tapped it
    def button(id : String) = "[{\"type\":1,\"components\":[{\"type\":2,\"style\":2,\"label\":\"Full action report\",\"emoji\":{\"name\":\"📋\"},\"custom_id\":" + Tournament.json("cohreport:" + id) + "}]}]"

    // Discord waits only 3 seconds for an answer, and a whole Damage Phase's report (its emojis written out run past 2000
    // characters) didn't fit one message: "didn't respond in time" (2026-12-18, Bridge under Chapel). So the answer is deferred,
    // then the report is sent in pieces cut at line breaks, the first in place of "thinking", the rest as follow-ups, all private
    def show(id : String, app : String, token : String) : String = {
        if (app.isEmpty || token.isEmpty) return Lfg.privately("I couldn't open that report. Try again in a minute.")
        MyLinks.worker.execute { () => try {
            val (body, gif) = try { loaded ; Option(reports.get(id)).getOrElse(("That report has been filed away and I can't find it any more.", "")) }
                catch { case e : Throwable => println("Casualties: report " + id + " failed: " + e) ; ("Something went wrong finding that report. Try again in a minute.", "") }
            val parts = pieces(body, 1900).filter(_.trim.nonEmpty) match { case Nil => List("The report is empty.") case l => l }
            val hook = "https://discord.com/api/v10/webhooks/" + app + "/" + token
            // the kept GIF is the embed itself (gifFor), or a bare URL; wrapped twice, Discord refused the piece and it went without
            // its GIF (2026-12-18, Garrett: "I haven't seen a GIF")
            val embed = if (gif.trim.startsWith(",")) gif else if (gif.nonEmpty) Heckler.embed(gif) else ""
            // the edit of "thinking" carries no flags (it is private already, and Discord refuses an edit that sets Ephemeral:
            // 2026-12-18, the button stayed on "thinking" for good); the follow-ups need it to be private
            def message(part : String, edit : Boolean, withGif : Boolean) =
                "{\"content\":" + Lfg.json(part) + (if (edit) "" else ",\"flags\":64") + ",\"allowed_mentions\":{\"parse\":[]}" + (if (withGif) embed else "") + "}"
            def sent(part : String, i : Int, withGif : Boolean) : Boolean =
                try (if (i == 0) DiscordBot.send("PATCH", hook + "/messages/@original", message(part, true, withGif), None)
                     else DiscordBot.send("POST", hook, message(part, false, withGif), None)).nonEmpty
                catch { case e : Throwable => println("Casualties: report " + id + " piece " + i + " not sent: " + e) ; false }
            var ok = true
            parts.zipWithIndex.foreach { case (part, i) =>
                val last = i == parts.size - 1
                // a refused piece is sent again without the GIF, then as plain text with nothing Discord could refuse
                if (ok && !sent(part, i, last) && !(last && gif.nonEmpty && sent(part, i, false))) {
                    println("Casualties: report " + id + " piece " + i + " refused: " + part.length + " characters")
                    ok = sent(part.replaceAll("<a?:([A-Za-z0-9_]+):[0-9]+>", ":$1:").take(1900), i, false)
                }
            }
            if (!ok) sent("I couldn't send that report. Try again in a minute.", 0, false)
        } catch { case e : Throwable => println("Casualties: report " + id + " failed: " + e) ; e.printStackTrace() } }
        "{\"type\":5,\"data\":{\"flags\":64}}"
    }

    // a text cut into pieces of at most max characters at line breaks (a line too long alone cut at its last space), never
    // inside an emoji's <:name:id>
    def pieces(text : String, max : Int) : List[String] = {
        def cut(line : String) : List[String] = if (line.length <= max) List(line) else {
            var at = line.lastIndexOf(' ', max)
            if (at < max / 2) at = max
            val open = line.lastIndexOf('<', at)
            if (open > line.lastIndexOf('>', at) && open > 0) at = open
            line.take(at) :: cut(line.drop(at).trim)
        }
        val out = scala.collection.mutable.ListBuffer[String]()
        var cur = ""
        text.split("\n", -1).toList.flatMap(cut).foreach { l =>
            if (cur.isEmpty) cur = l
            else if (cur.length + 1 + l.length <= max) cur = cur + "\n" + l
            else { out += cur ; cur = l }
        }
        if (cur.trim.nonEmpty || out.isEmpty) out += cur
        out.toList
    }

    // the new events of one turn report ("<tag>" :: "<seat>" :: rest, as Heckler.jests parses them), in order: each Damage Phase's
    // hits and losses up to its "phase" event are one report (all noted in one action, so they come in one turn report); losses
    // outside a Damage Phase (Overwatch, a failed Assault's fall back...) are one report a turn report; then the Propaganda War's remark
    def report(game : String, lobby : TurnPings.Lobby, events : List[List[String]]) : Unit = try {
        if (lobby.meta == "tactics" && TurnPings.webhookFor(lobby.meta, game).nonEmpty) {
            var hits = List[Hit]()
            var losses = List[Loss]()
            var ruins = List[String]()
            var points = List[Point]()
            // all of the report's, for the remark
            var allHits = List[Hit]()
            var allLosses = List[Loss]()
            var allPoints = List[Point]()
            // each post: the full report, its GIF, The Major's line
            var posts = List[(String, String, String, String)]()
            // the last Damage Phase's, for its line when the Supply Phase's Control Points join its report
            var last = ("", List[Hit](), List[Loss](), 0, List[Point]())
            def field(l : List[String], i : Int) = l.lift(i).filter(_ != "-").getOrElse("")
            val teams = teamGame(lobby)
            def team(l : List[String]) = if (teams) field(l, 3) else ""
            events.foreach {
                case "hit" :: victim :: attacker :: unit :: damage :: rest =>
                    hits :+= Hit(victim, attacker, text(unit), damage.toIntOption.getOrElse(0), rest.headOption.filter(_ != "-").toList.flatMap(_.split('#').toList).map(text).filter(_.nonEmpty), rest.lift(1).contains("HE"),
                        field(rest, 2), field(rest, 3).split('#').toList.filter(_.nonEmpty))
                case "destroyed" :: victim :: killer :: unit :: rest =>
                    losses :+= Loss(victim, killer, text(unit), text(rest.headOption.getOrElse("")), field(rest, 1))
                case "ruined" :: _ :: _ :: hex :: _ =>
                    ruins :+= text(hex)
                // Control Points (2026-12-17, Garrett): neutralized in the Damage Phase come before its "phase", so they are in its report;
                // the Supply Phase's after it (captures and neutralizations) join the last report of the turn report, or are one of their own
                case "neutralized" :: holder :: who :: hex :: rest =>
                    points :+= Point(false, holder, who, text(hex), field(rest, 0), field(rest, 1), field(rest, 2), team(rest))
                case "took" :: who :: _ :: hex :: rest =>
                    points :+= Point(true, who, who, text(hex), field(rest, 0), field(rest, 1), field(rest, 2), team(rest))
                case "phase" :: _ :: _ :: round :: _ =>
                    // every Damage Phase gets its report, a quiet one too (owner: one message per Damage Phase)
                    val opener = pick(openers)
                    posts :+= (summary(round, hits, losses, ruins, points, Int.MaxValue, opener), gifFor(hits, losses, ruins.size), teaser(round, hits, losses, ruins.size, points), summary(round, hits, losses, ruins, points, 1800, opener))
                    allHits ++= hits
                    allLosses ++= losses
                    allPoints ++= points
                    last = (round, hits, losses, ruins.size, points)
                    hits = Nil
                    losses = Nil
                    ruins = Nil
                    points = Nil
                case _ =>
            }
            if (points.nonEmpty) {
                val lines = points.map(pointLine).mkString("\n")
                allPoints ++= points
                // the Supply Phase's Control Points always join the round's Damage Phase report, as the full report is sent in pieces
                // (2026-12-18, Garrett: one report with both; a long round put them in a report of their own, cut at 1700 characters
                // in the middle of an emoji); only the fallback, a single message, is kept short
                posts.lastOption match {
                    case Some((body, gif, _, short)) =>
                        val shortPoints = if (short.length + lines.length + 30 < 1900) "\n**Control Points:**\n" + lines else "\n**Control Points:** " + points.size + " changed hands."
                        posts = posts.init :+ (body + "\n**Control Points:**\n" + lines, gif, teaser(last._1, last._2, last._3, last._4, last._5 ++ points), short + shortPoints)
                    case _ =>
                        val body = "📋 **FIELD REPORT: CONTROL POINTS.** The map room reports:\n" + lines
                        posts :+= (body, "", teaser("", Nil, Nil, 0, points), pieces(body, 1800).head)
                }
            }
            // losses with no Damage Phase closing them in this report
            if (losses.nonEmpty) {
                val body =
                    if (losses.size == 1) "📋 " + majorLine(losses.head)
                    else "📋 **FIELD REPORT: " + losses.size + " units lost outside the Damage Phase.**\n" + losses.map(l => "• " + faction(l.victim) + "'s " + unitIcon(l.token) + l.unit + ", by " + faction(l.killer)).mkString("\n")
                allLosses ++= losses
                posts :+= (body, gifFor(Nil, losses, 0), teaser("", Nil, losses, 0, Nil), pieces(body, 1800).head)
            }
            // The Major's line with the button, the full report kept for it; where no button can go, the full report itself
            posts.foreach { case (body, gif, line, short) =>
                val id = keep(game, body, gif)
                TurnPings.post(game, lobby, line, Nil, components = button(id), fallback = Some((short, gif)))
            }
            // the Propaganda War's one remark on the round
            if (posts.nonEmpty)
                TurnPings.post(game, lobby, remark(allHits, allLosses, allPoints), Nil, Heckler.persona(voice))
        }
    }
    catch {
        case e : Exception => println("Casualties: " + e)
    }
}
