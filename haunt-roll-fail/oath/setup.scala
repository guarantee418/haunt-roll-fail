package oath
//
//
//
//
import hrf.colmat._
import hrf.logger._
//
//
//
//

// What a game starts from, kept as data so that a later Chronicle game (rule 4) can be built from a finished one:
//  - Atlas: the numbers the card database lacks, read off the 24 site cards (starting favor and secrets, Recover difficulty, Forge
//    cost) and each site's powers that this site plays (Coast, Island, River, Mountain, Pass);
//  - FirstGame: the counts of the first game's setup (rule 3);
//  - World: one game's whole starting state (the sites in their slots with their cards, relics and resources, the decks, the
//    discard piles, each seat's denizens and legacies to choose from, the first player). `World.firstGame` builds it from the
//    shuffles; a Chronicle would build it from the Atlas box, the world deck and the lineages a finished game leaves.

case class SiteData(favor : Int, secrets : Int, recover : Int, forge : |[(Int, Int)], coast : Boolean = false, island : Boolean = false, river : Boolean = false, mountain : Boolean = false, pass : Boolean = false)

object Atlas {
    val sites : Map[String, SiteData] = Map(
        "OATH-S01-NF" -> SiteData(3, 0, 3, None, coast = true, island = true),         // Fair Isle
        "OATH-S02-NF" -> SiteData(0, 0, 6, None, coast = true, island = true),         // Sunken Isles
        "OATH-S03-NF" -> SiteData(0, 0, 0, None, coast = true, river = true),          // Tidal Marshes
        "OATH-S04-NF" -> SiteData(0, 2, 4, None, mountain = true),                     // Broken Peaks
        "OATH-S05-NF" -> SiteData(0, 0, 0, Some((0, 3))),                              // Standing Stones, Arcane Homeland
        "OATH-S06-NF" -> SiteData(0, 0, 4, None, mountain = true),                     // Hidden Place
        "OATH-S07-NF" -> SiteData(0, 2, 6, None),                                      // Solitary Pillar
        "OATH-S08-NF" -> SiteData(0, 0, 0, Some((3, 0)), river = true),                // Ancient City
        "OATH-S09-NF" -> SiteData(0, 0, 0, Some((2, 1))),                              // Painted Towers, Order Homeland
        "OATH-S10-NF" -> SiteData(0, 0, 5, None, coast = true),                        // Desolate Shore
        "OATH-S11-NF" -> SiteData(0, 0, 0, Some((1, 2))),                              // Deep Woods, Beast Homeland
        "OATH-S12-NF" -> SiteData(0, 0, 5, None, pass = true),                         // Narrow Pass
        "OATH-S13-NF" -> SiteData(3, 0, 5, None, mountain = true),                     // Mines
        "OATH-S14-NF" -> SiteData(0, 0, 2, None),                                      // Salt Flats
        "OATH-S15-NF" -> SiteData(0, 0, 0, Some((0, 3))),                              // Steppe, Nomad Homeland
        "OATH-S16-NF" -> SiteData(0, 0, 0, Some((3, 0))),                              // Golden Valley, Hearth Homeland
        "OATH-S17-NF" -> SiteData(0, 0, 0, None, river = true),                        // Riverbank
        "OATH-S18-NF" -> SiteData(0, 0, 4, None, mountain = true, river = true),       // Headwaters
        "OATH-S19-NF" -> SiteData(0, 0, 6, None),                                      // Buried Giant
        "OATH-S20-NF" -> SiteData(0, 0, 0, Some((2, 1))),                              // Great Slum, Discord Homeland
        "OATH-S21-NF" -> SiteData(0, 0, 0, None, coast = true),                        // Green Shore
        "OATH-S22-NF" -> SiteData(0, 0, 4, None),                                      // Dunes
        "OATH-S23-NF" -> SiteData(0, 0, 0, None, coast = true),                        // Rocky Coast
        "OATH-S24-NF" -> SiteData(1, 1, 5, None),                                      // Shrouded Woods
    )

    def apply(c : Card) = sites(c.id)
}

// rule 3: the first game, with no Empire
object FirstGame {
    val siteSlots = 8
    val denizensPerSuit = 10
    val discardsPerRegion = 2
    val dealt = 3
    val topStack = (10, 2)          // denizens, Visions
    val middleStack = (15, 3)
    val favorPerBank = 3
    val favorPerBankBig = 4         // with 5 players or more
    val peoplesFavor = 1
    val darkestSecret = 1
    val favor = 1
    val secrets = 1
    val warbands = 3
    val warbandsTotal = 14
    val supply = 7
    val legacies = 2
    val limiterRound = 4            // the Usurper Limiter's space: it comes off after round 3
    val rounds = 8
    val advisers = 3
}

case class SiteSetup(site : Card, cards : $[Card], relics : $[Card], favor : Int, secrets : Int, bandits : Int)

case class World(
    sites : $[SiteSetup],                    // in slot order: 0-1 Cradle, 2-4 Provinces, 5-7 Hinterland
    worldDeck : $[Card],                     // top first
    relicDeck : $[Card],
    discards : $[(Region, $[Card])],         // top first
    dealt : $[(Faction, $[Card])],           // the denizens each seat keeps one of
    legacies : $[(Faction, $[Card])],        // the legacies each seat keeps one of
    banks : $[(Suit, Int)],
    first : Faction,
    dispossessed : $[Card] = $                // denizens out of play that powers draw from
)

object World {
    // the first game (rule 3) from its shuffles: the Atlas box's 24 sites, the ruined edifices, the relics, the denizens, the
    // Visions, the two world deck stacks, the legacies and the first player
    def firstGame(players : $[Faction], sites : $[Card], ruined : $[Card], relics : $[Card], denizens : $[Card], visions : $[Card], top : $[Card], middle : $[Card], rest : $[Card], legacies : $[Card], first : Faction) : World = {
        val placed = sites.take(FirstGame.siteSlots)
        var relicDeck = relics

        val setups = placed./{ s =>
            val d = Atlas(s)
            val n = s.info.relicSlots
            val r = relicDeck.take(n)
            relicDeck = relicDeck.drop(n)
            val edifice = s.info.homeland./~(h => ruined.%(_.suit.has(h)).take(1))
            SiteSetup(s, edifice, r, d.favor, d.secrets, s.info.capacity)
        }

        val edifices = setups./~(_.cards)

        val discards = Region.all.zipWithIndex./{ case (r, i) => r -> denizens.drop(i * FirstGame.discardsPerRegion).take(FirstGame.discardsPerRegion) }
        val afterDiscards = denizens.drop(Region.all.num * FirstGame.discardsPerRegion)
        val dealt = players.zipWithIndex./{ case (f, i) => f -> afterDiscards.drop(i * FirstGame.dealt).take(FirstGame.dealt) }

        val banks = Suit.all./(s => s -> ((players.num >= 5).?(FirstGame.favorPerBankBig).|(FirstGame.favorPerBank) + edifices.count(_.suit.has(s))))

        val leg = players.zipWithIndex./{ case (f, i) => f -> legacies.drop(i * FirstGame.legacies).take(FirstGame.legacies) }

        // the Dispossessed starts with two denizens of each suit, from those the World didn't pick
        val picked = (top ++ middle ++ rest ++ denizens).toSet
        var counts = Map[Suit, Int]()
        val dispossessed = Cards.denizens.%!(picked.contains).%{ c =>
            val s = c.suit.get
            val n = counts.getOrElse(s, 0)
            if (n < 2) { counts += s -> (n + 1) ; true } else false
        }

        World(setups, top ++ middle ++ rest, relicDeck, discards, dealt, leg, banks, first, dispossessed)
    }

    // the denizens left after the discard piles and the deal: the first stack (with 2 Visions), the second (with 3), the rest
    def stacks(players : Int, denizens : $[Card]) : ($[Card], $[Card], $[Card]) = {
        val left = denizens.drop(Region.all.num * FirstGame.discardsPerRegion + players * FirstGame.dealt)
        (left.take(FirstGame.topStack._1), left.drop(FirstGame.topStack._1).take(FirstGame.middleStack._1), left.drop(FirstGame.topStack._1 + FirstGame.middleStack._1))
    }

    // 10 random denizens of each suit, in shuffled order
    def pick(shuffled : $[Card]) : $[Card] = {
        var counts = Map[Suit, Int]()
        shuffled.%{ c =>
            val s = c.suit.get
            val n = counts.getOrElse(s, 0)
            if (n < FirstGame.denizensPerSuit) { counts += s -> (n + 1) ; true } else false
        }
    }
}
