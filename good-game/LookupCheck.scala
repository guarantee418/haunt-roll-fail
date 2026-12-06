package hrf.gg

import java.nio.file.{Files, Paths}

// THE /card AND /rule CHECK (2026-12-06, asked for: "make sure /rules and /cards work 100% for the six games"): every entry of
// webp2/lfg/cards.tsv and the rules-<game>.tsv lists, run through the bot's own code as Discord would ask for it. Run from good-game:
//   sbt "runMain hrf.gg.LookupCheck ../haunt-roll-fail"
// It fails (exit 1) on a picture missing or not served by /art, a suggestion's value over Discord's 100 characters or shared by two
// entries, an entry its own suggestion or its name doesn't bring back, an answer that isn't JSON, or a game with no entries.
object LookupCheck {
    def main(args : Array[String]) : Unit = {
        Lfg.assets = args.headOption.getOrElse("../haunt-roll-fail")
        var bad = List[String]()
        def fail(s : String) = { bad :+= s ; if (bad.size <= 60) println("FAIL " + s) }
        def use(c : BotCommand, opts : (String, Any)*) : Lfg.J =
            Lfg.obj(Json.parse(c.run("1", "check", Map("options" -> opts.toList.map { case (k, v) => Map("name" -> k, "value" -> v) }))))
        def embeds(j : Lfg.J) = Lfg.obj(j.get("data")).get("embeds").collect { case l : List[_] => l.map(Lfg.obj) }.getOrElse(Nil)

        // /card
        val arts = CardLookup.arts
        Lookup.games.keys.foreach { g => val n = arts.count(_.game == g) ; println("card " + g + ": " + n) ; if (n == 0) fail("no cards for " + g) }
        arts.groupBy(a => a.path).filter(_._2.size > 1).keys.foreach(p => fail("card path listed twice: " + p))
        arts.foreach { a =>
            val v = "@" + a.path.stripPrefix("webp2/")
            if (v.length > 100) fail("card value over 100: " + v)
            if (!Files.isRegularFile(Paths.get(Lfg.assets, a.path))) fail("card picture missing: " + a.path)
            if (Lookup.artFile(a.path.stripPrefix("webp2/")).isEmpty) fail("card picture not served: " + a.path)
            val e = embeds(use(CardLookup, "name" -> v))
            if (e.size != 1 || !Lfg.str(Lfg.obj(e.head.get("image")).get("url")).endsWith(a.path.stripPrefix("webp2/"))) fail("card not found by its suggestion: " + a.label)
            if (!CardLookup.search(a.name, Some(a.game)).take(25).contains(a)) fail("card not suggested for its name: " + a.label)
        }

        // /rule
        val rules = RuleLookup.rules
        Lookup.ruleGames.keys.foreach { g => val n = rules.count(_.game == g) ; println("rule " + g + ": " + n) ; if (n == 0) fail("no rules for " + g) }
        rules.groupBy(r => r.game + ":" + r.id).filter(_._2.size > 1).keys.foreach(k => fail("rule listed twice: " + k))
        rules.foreach { r =>
            val v = "@" + r.game + ":" + r.id
            if (v.length > 100) fail("rule value over 100: " + v)
            if (r.path.nonEmpty && !Files.isRegularFile(Paths.get(Lfg.assets, r.path))) fail("rule page missing: " + r.path)
            if (r.path.nonEmpty && Lookup.artFile(r.path.stripPrefix("webp2/")).isEmpty) fail("rule page not served: " + r.path)
            if (r.path.isEmpty && r.text.trim.isEmpty) fail("rule with neither page nor text: " + v)
            val e = embeds(use(RuleLookup, "rule" -> v))
            if (e.size != 1 || Lfg.str(e.head.get("title")).isEmpty) fail("rule not found by its suggestion: " + v)
            val typed = if (r.game == "root") r.number else r.title
            if (!RuleLookup.search(typed, Some(r.game)).take(25).contains(r)) fail("rule not suggested for " + typed + ": " + v)
        }
        // a few typed the way players type them
        List("battle" -> None, "4.3" -> Some("root"), "7.1" -> Some("tactics"), "5" -> Some("tactics"), "combat" -> Some("nort"), "assault" -> Some("arcs"),
             "poseidon" -> Some("cyclades"), "royal seals" -> Some("pincer"), "harvest" -> None).foreach { case (q, g) =>
            val l = RuleLookup.search(q, g)
            println("rule \"" + q + "\"" + g.map(" in " + _).getOrElse("") + ": " + l.take(3).map(_.label).mkString(" | "))
            if (l.isEmpty) fail("nothing for " + q)
            val opts = Map("name" -> "rule", "value" -> q, "focused" -> true) :: g.toList.map(x => Map("name" -> "game", "value" -> x))
            Json.parse(RuleLookup.autocomplete(Map("options" -> opts)))
        }
        println(if (bad.isEmpty) "OK: " + arts.size + " cards, " + rules.size + " rules" else bad.size + " failures")
        if (bad.nonEmpty) sys.exit(1)
    }
}
