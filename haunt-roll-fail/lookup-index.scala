package hrf
//
// THE ART INDEX for the Discord bot's /card command (good-game/Lookup.scala; asked for on 2026-11-22): every Root, Northgard, Pincer, Company of Heroes, Cyclades and Arcs card,
// faction or clan board, unit and the like, by its name in the game, with its image file. Run it in the JVM host project (see
// nort/HANDOFF.md) after adding or renaming cards:
//   sbt "runMain hrf.LookupIndex <haunt-roll-fail directory>"
// It writes webp2/lfg/cards.tsv: game, kind, name, what it belongs to (a deck, a clan, ...), image path from the client's directory.
// Images are taken from the games' asset lists (Meta.assets), so they are the ones the site shows; a name with no image file is left out.
import hrf.colmat._
import hrf.meta._

import java.nio.file.{Files, Paths}

object LookupIndex {
    case class Entry(game : String, kind : String, name : String, group : String, path : String)

    def main(args : Array[String]) {
        val dir = args.headOption.getOrElse(".")

        // an asset's name -> its file, as the client loads it
        def sources(m : MetaGame) : Map[String, String] = m.assets./~(_.get)./(a => a.name -> ("webp2/" + m.path + "/images/" + a.copy(ext = "webp").src)).toMap

        val out = new scala.collection.mutable.ListBuffer[Entry]

        def add(game : String, kind : String, name : String, group : String, path : |[String]) =
            path.%(p => Files.exists(Paths.get(dir, p))).foreach { p =>
                if (out.exists(e => e.game == game && e.path == p).not)
                    out += Entry(game, kind, name.trim, group, p)
            }

        // ROOT
        {
            val src = sources(root.Meta)
            def deckOf(path : String) = path.split('/').reverse.drop(1).head match {
                case "deck" => "Might and Right"
                case "dusk" => "Dawn and Dusk"
                case "capitalists" => "Capitalists and Anarchists"
                case "franken" => "Frankendeck"
                case "dark" => "Dark Deck"
                case "action" => "Action! Deck Booster"
                case "upstarts" => "Upstarts & Renegades"
                case "sorcery" => "Sorcery of the Enchanted Woods"
                case "invasive" | "card" => "Lilypad Diaspora"
                case x => x
            }
            def card(c : root.DeckCard) = {
                val id = root.Deck.art(c.id)
                src.get(id).orElse(src.get(id.toLowerCase))
            }
            // the decks' cards in their usual art, then the Frankendeck's and the Dark Deck's art for the shared ones
            $((false, false), (true, false), (false, true)).foreach { case (franken, dark) =>
                root.Deck.frankenArt = franken
                root.Deck.darkArt = dark
                root.Deck.catalog.foreach {
                    case c : root.DeckCard =>
                        val name = c match {
                            case root.Ambush(s) => "Ambush (" + s.name + ")"
                            case _ => c.name
                        }
                        card(c).foreach(p => add("root", "card", name, deckOf(p), Some(p)))
                    case _ =>
                }
            }
            root.Deck.frankenArt = false
            root.Deck.darkArt = false
            // and the Capitalists and Anarchists deck's own art for its base cards (Sappers), drawn only while that deck is played
            root.Deck.capitalistsArt = true
            root.Deck.catalog.foreach {
                case c : root.DeckCard if root.Deck.capitalistsArtIds.has(c.id.toLowerCase) => card(c).foreach(p => add("root", "card", c.name, deckOf(p), Some(p)))
                case _ =>
            }
            root.Deck.capitalistsArt = false
            // the deck's crafted effects on one sheet (2026-12-11, asked for: "/card capitalists and anarchists"), by root/tools/deck-effects-sheet.py
            add("root", "card", "Capitalists and Anarchists", "Every crafted effect in the deck", Some("webp2/root/images/card/capitalists/ca-effects-sheet.webp"))
            // and the other decks' (2026-12-12, asked for)
            add("root", "card", "Exiles and Partisans", "Every crafted effect in the deck", Some("webp2/root/images/card/deck/ep-effects-sheet.webp"))
            add("root", "card", "Squires and Disciples", "Every crafted effect in the deck", Some("webp2/root/images/card/deck/sd-effects-sheet.webp"))
            add("root", "card", "Dawn and Dusk", "Every crafted effect in the deck", Some("webp2/root/images/card/dusk/dd-effects-sheet.webp"))

            root.Quest.all.foreach(q => add("root", "quest", q.name + " (" + q.suit.name + ")", "Vagabond quest", src.get("quest:" + q.id)))
            $("ferry" -> "Ferry", "lost-city" -> "Lost City", "tower" -> "Tower", "mousehold" -> "Mousehold", "foxburrow" -> "Foxburrow", "rabbittown" -> "Rabbittown").foreach { case (id, n) =>
                add("root", "landmark", n, "Landmark", src.get("landmark-card:" + id))
            }
            (root.Meta.hirelings ++ root.Meta.turnlings).foreach(h => add("root", "hireling", h.name, "Hireling", src.get("hireling-card:" + h.style + "-card")))
            (root.Meta.factions ++ root.Meta.hirelings).distinct.foreach { f =>
                val board = $("-board-h", "-board", "-board-v3", "-board-v2", "-board-v1")./(x => src.get(f.style.toLowerCase + x)).flatten.headOption
                add("root", "faction", f.name, "Faction board", board)
            }
            // the official factions' Advanced Setup cards (2026-12-16, asked for), saved by root/tools/adset-cards.py from the Leder Card Library
            $(root.MC, root.ED, root.WA, root.VB, root.RF, root.LC, root.UD, root.CC, root.LH, root.KI, root.TC, root.KD, root.LDvE).foreach { f =>
                add("root", "card", f.name + " (Advanced Setup)", "Advanced Setup card", Some("webp2/root/images/card/adset/" + f.style.toLowerCase + ".webp"))
            }
        }

        // NORTHGARD
        {
            import nort._
            val src = sources(nort.Meta)
            def info(kind : String, i : CardInfo, group : String) = add("nort", kind, i.name, group, src.get(i.image))

            Cards.start.values.$.foreach(i => info("card", i.copy(image = i.image.replace("card-start-", "card-start-blue-")), "Starting card"))
            Cards.start.values.$.foreach(i => info("card", i, "Starting card"))
            Cards.clan.foreach { case (f, l) => l.foreach(i => info("card", i, f.name + " Clan")) }
            CardVersions.all.foreach(v => info("card", v.info, v.edition + (v.card match { case ClanCard(f, _) => ", " + f.name + " Clan" ; case _ => "" })))
            Cards.developments.values.$.sortBy(_.name).foreach(i => info("card", i, "Development"))
            Cards.achievements.values.$.sortBy(_.name).foreach(i => info("card", i, "Achievement"))
            info("card", UnrestCard.info, "Unrest")
            (Creature.all ++ Creature.expansion ++ Creature.waste :+ Creature.hrimgandr).foreach(c => add("nort", "creature", c.info.name, "Creature, card " + c.n, src.get("card-creature-" + c.token.drop("creature-".length))))
            info("creature", BlainnCard.info, "Creature")
            EventCard.all.foreach(c => info("card", c.info, "Event"))
            VictoryCard.all.foreach(c => info("card", c.info, "Alternative victory"))
            RaidCard.all.foreach(c => info("card", c.info, "Raid"))
            // Training Grounds' seven Action cards, the yellow ones as printed (2026-12-13, with the sharper print file's pictures)
            Drill.all.foreach(d => add("nort", "card", d.label, "Training Grounds Action card, Combat Bonus " + d.bonus, src.get("training-yellow-" + d.id)))
            add("nort", "card", "Action card back", "Training Grounds", src.get("training-yellow-back"))
            nort.Meta.clans.foreach(f => add("nort", "board", f.name + " Clan", "Clan board", src.get("board-" + f.style)))
            Warchief.printedBoards.foreach(f => add("nort", "board", f.name + " Clan", "Clan board, printed", src.get("board-" + f.style + "-print")))
        }

        // PINCER (2026-11-28, asked for: /card for every game): its resource and Maneuver cards, the Royal Seals, the Player Reference
        {
            import pincer._
            val src = sources(pincer.Meta)
            Resource.all.foreach(r => add("pincer", "card", r.name, "Resource card", src.get("card:" + r.image)))
            Maneuver.all.foreach(m => add("pincer", "card", m.name, "Maneuver, " + m.resource.name + " deck", src.get("card:" + m.image)))
            Seal.all.foreach { s =>
                val kind = s match { case _ : Society => "Society" ; case _ : Company => "Company" ; case _ => "Badge" }
                add("pincer", "seal", s.name, "Royal Seal, " + kind, src.get("seal:" + s.image))
            }
            add("pincer", "card", "Player Reference", "Reference card", src.get("card:reference"))
            // the designer's "Map to Victory" sheet (2026-12-04, asked for as "victory"; not a game asset, so its file is named here)
            add("pincer", "card", "Victory", "Map to Victory sheet", Some("webp2/pincer/images/card/victory.webp"))
            // the Leaders and Lore fan module's cards (2026-12-03)
            LeadersAndLore.leaders.foreach(l => add("pincer", "leader", l.name, "Leader, Leaders and Lore", src.get("leader:" + l.image)))
            LeadersAndLore.lores.foreach(l => add("pincer", "lore", l.name, "Lore, Leaders and Lore", src.get("lore:" + l.image)))
            // the Embassy module (2026-12-05): the reworked Leaders and Peace of Westphalia, the court cards, the Ambassador, the Cabinet Noir
            LeadersAndLore.leaders.foreach(l => add("pincer", "leader", l.name + " (Embassy)", "Leader, Embassy module", src.get("leader:" + l.image + "-embassy")))
            add("pincer", "lore", Westphalia.name + " (Embassy)", "Lore, Embassy module", src.get("lore:westphalia-embassy"))
            Court.all.foreach(c => add("pincer", "card", c.name, c.kind + ", The Court", src.get("court:" + c.image)))
            add("pincer", "seal", CabinetNoir.name, "Royal Seal, The Court", src.get("seal:" + CabinetNoir.image))
            Faction.all.foreach(f => add("pincer", "unit", f.name + " Ambassador", "Ambassador, The Court", src.get("piece:ambassador-" + f.id)))
        }

        // COMPANY OF HEROES (2026-11-28): every faction's units, Commanders, Lost Brigades and Building Boards, and the Operations cards
        {
            import tactics._
            val src = sources(tactics.Meta)
            // each unit's row of its Building Board (2026-12-03, asked for: the unit's graphics from the board), and its token
            (UnitType.all./(t => t -> t.faction) ++ UnitType.shared).foreach { case (t, f) =>
                val row = t.id + "-" + f.id
                if (tactics.Meta.boardRows.contains(row))
                    add("tactics", "unit", t.name, f.name + " Building Board, Tier " + t.tier, src.get("row:" + row))
                add("tactics", "unit", t.name + tactics.Meta.boardRows.contains(row).??(" (token)"), f.name + " unit", src.get("token:" + row))
            }
            // the Transport icon of the Building Boards, drawn on a vehicle carrying a unit
            add("tactics", "icon", "Transport", "Building Board icon", src.get("status:transport"))
            Commander.all.foreach(c => add("tactics", "commander", c.name, c.faction.name + " Commander", src.get("commander:" + c.id)))
            Brigade.all.foreach(b => add("tactics", "brigade", b.name, b.faction.name + " Lost Brigade", src.get(b.image)))
            Faction.all.foreach(f => 1.to(3).foreach(t => add("tactics", "board", f.name + " Tier " + t, "Building Board", src.get("board:" + Tiers.board(f, t)))))
            0.until(Operations.designs.num).foreach(i => add("tactics", "card", "Operations card " + (i + 1), "Operations deck", src.get("ops:ops-" + i)))
        }

        // CYCLADES (2026-11-28): the Creatures (and the figures of those that stay on the board), the gods, buildings and cards
        {
            import cyclades._
            val src = sources(cyclades.Meta)
            Creature.all.foreach { c =>
                add("cyclades", "creature", c.name, "Creature", src.get("creature:" + c.id))
                if (c.figure) add("cyclades", "creature", c.name + " (figure)", "Creature figure", src.get("figure:" + c.id))
            }
            (God.main :+ Apollo).foreach(g => add("cyclades", "god", g.name, "God", src.get("god:" + g.id)))
            Building.all.foreach(b => add("cyclades", "building", b.name, "Building, " + b.god.name, src.get("building:" + b.id)))
            add("cyclades", "building", "Metropolis", "Building", src.get("building:metropolis"))
            add("cyclades", "card", "Priest", "Card", src.get("card:priest"))
            add("cyclades", "card", "Philosopher", "Card", src.get("card:philosopher"))
        }

        // ARCS (2026-12-05): the court cards of the base game, the Reach and the campaign, the leaders, lore and Fates
        {
            import arcs._
            val src = sources(arcs.Meta)
            def court(l : $[Any], deck : String) = l.foreach {
                case c : GuildCard => add("arcs", "card", c.name, deck, src.get(c.id))
                case c : VoxCard => add("arcs", "card", c.name, deck, src.get(c.id))
                case c : Lore => add("arcs", "lore", c.name, "Lore", src.get(c.id))
                case _ =>
            }
            court(BaseCards.base, "Base court")
            court(ReachCards.reach, "Beyond the Reach court")
            court(BlightCards.court, "Campaign court")
            (Leaders.all ++ Leaders.reach).foreach(l => add("arcs", "leader", l.name, "Leader", src.get(l.id)))
            Lores.all.foreach(l => add("arcs", "lore", l.name, "Lore", src.get(l.id)))
            (Fates.ready ++ Fates.kit1 ++ Fates.kit2 ++ Fates.kit3).foreach(f => add("arcs", "fate", f.name, "Fate, Act " + f.act, src.get(f.id)))
            // (2026-12-06) the action cards, artifacts, the Fated Leaders' support cards, Reach Politics and Features
            $("Administration", "Aggression", "Construction", "Mobilization").foreach { s =>
                1.to(7).foreach(n => add("arcs", "card", s + " " + n, "Action card", src.get(s.toLowerCase + "-" + n))) }
            add("arcs", "card", "Event", "Action card", src.get("event"))
            $("r" -> "Red", "y" -> "Yellow", "b" -> "Blue", "w" -> "White", "p" -> "Pink").foreach { case (c, n) => add("arcs", "card", "Mandate (" + n + ")", "Action card, five players", src.get("mandate-" + c)) }
            (Artifacts.all :+ Artifacts.testament).foreach(c => add("arcs", "card", c.effect.name, "Artifact", src.get(c.id)))
            1.to(6).foreach(n => add("arcs", "card", "Faithful Zeal / Faithful Wisdom " + n, "Fated Leaders", src.get("faithful-" + n)))
            add("arcs", "card", "Doctrine (Zeal / Wisdom)", "Fated Leaders", src.get("doctrine"))
            $("Material", "Fuel", "Weapon", "Relic", "Psionic").foreach(r => add("arcs", "card", r + " Seizing", "Fated Leaders", src.get("seizing-" + r.toLowerCase)))
            add("arcs", "card", "Evergreen Vaults", "Fated Leaders", src.get("evergreen-vaults"))
            add("arcs", "card", "Weapon Cartel", "Fated Leaders", src.get("fl15"))
            add("arcs", "card", "War Profiteering", "Fated Leaders", src.get("war-profiteering"))
            $("chaotic" -> "Chaotic", "corrupt" -> "Corrupt", "cordial" -> "Cordial", "bloody" -> "Bloody", "pragmatic" -> "Pragmatic", "conniving" -> "Conniving").foreach { case (k, n) =>
                add("arcs", "card", n + " Reach", "Reach Politics", src.get("reach-" + k)) }
            $("current" -> "The Current", "vaults" -> "Lost Vaults", "storm" -> "Psionic Storm", "void" -> "The Void").foreach { case (k, n) =>
                add("arcs", "card", n, "Reach Feature", src.get("reach-" + k)) }
            // the setup cards, by their names in the setup (game.scala's ViewSetupInfoAction)
            $(2 -> $("Frontiers", "Mix Up 1", "Homelands", "Mix Up 2"), 3 -> $("Mix Up", "Frontiers", "Homelands", "Core Conflict"),
              4 -> $("Mix Up 1", "Mix Up 2", "Frontiers", "Mix Up 3"), 5 -> $("Mix Up 1", "Mix Up 2", "Frontiers", "Extension", "Empires")).foreach { case (n, l) =>
                l.zipWithIndex.foreach { case (c, i) => add("arcs", "card", c + " (" + n + " players)", "Setup card", src.get("setup-" + n + "p-0" + (i + 1))) } }
            // each Fate's own cards: its guild and Vox cards, then its objectives, lore, laws, edicts, abilities and monopolies, read off
            // the fate-*.scala sources (case objects, which can't be listed otherwise)
            (Fates.ready ++ Fates.kit1 ++ Fates.kit2 ++ Fates.kit3).foreach { f =>
                Option(f.expansion).foreach(e => court(e.deck, f.name + " Fate"))
            }
            val decl = """case object \w+ extends (Objective|Lore|Law|Edict|Ability|Monopoly|ImperialCard)\("(f\d\d-\d\d[ab]?|[a-z]{2,3}\d\d[ab]?)", "([^"]+)"""".r
            val fateOf = (Fates.ready ++ Fates.kit1 ++ Fates.kit2 ++ Fates.kit3)./(f => f.id.stripPrefix("fate").stripPrefix("-") -> f.name).toMap
            Option(new java.io.File(dir, "arcs").listFiles).toList.flatMap(_.toList).filter(_.getName.endsWith(".scala")).sortBy(_.getName).foreach { file =>
                decl.findAllMatchIn(new String(Files.readAllBytes(file.toPath), "UTF-8")).foreach { m =>
                    val kind = m.group(1)
                    val id = m.group(2)
                    val group = if (kind == "ImperialCard") "Campaign, the Empire" else fateOf.get(if (id.startsWith("f") && id(1).isDigit) id.substring(1, 3) else id.take(2)).map(_ + " Fate, " + kind).getOrElse("Campaign, " + kind)
                    add("arcs", if (kind == "Lore") "lore" else "card", m.group(3), group, src.get(id))
                }
            }
        }

        val file = Paths.get(dir, "webp2", "lfg", "cards.tsv")
        Files.createDirectories(file.getParent)
        val lines = out.toList.sortBy(e => (e.game, e.name.toLowerCase, e.group))./(e => $(e.game, e.kind, e.name, e.group, e.path)./(_.replace('\t', ' ').replace('\n', ' ')).mkString("\t"))
        Files.write(file, ("game\tkind\tname\tgroup\tpath\n" + lines.mkString("\n") + "\n").getBytes("UTF-8"))
        println("LookupIndex: " + out.size + " entries, " + out.groupBy(e => e.game + " " + e.kind).view.mapValues(_.size).toList.sorted.mkString(", "))
    }
}
