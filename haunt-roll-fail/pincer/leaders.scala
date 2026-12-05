package pincer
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

import hrf.meta._
import hrf.options._
import hrf.elem._

import pincer.elem._

// LEADERS AND LORE (fan module, the owner's design, 2026-12-02; doc "Pincer Leaders and Lore: design proposal"): after Arcs' Leaders & Lore,
// with real figures and events of about 1600 to 1765. Each player drafts one Leader (a different start and a lasting ability) and one Lore
// (a lasting edge) in a three-pass snake draft that includes placing the starting colony: on each turn of the draft a player takes a
// Leader, a Lore or places their colony, whichever they haven't yet. Rated in ranked games, as the owner asked.

case object LeadersAndLoreOption extends GameOption with ToggleOption {
    val group = "Embassy module (fan content)".txt
    def valueOn = "Leaders and Lore".hl
    override val explain = $[Elem](
        "Fan module (not the designer's). Each player drafts one historical Leader, with a different start and a lasting ability, and one Lore card, a lasting edge.".txt,
        "Setup is a snake draft of three passes: on each turn a player takes a Leader, takes a Lore or places their colony, whichever they haven't done yet. One more Leader and Lore than players are laid out. The player with the last turn of the third pass takes the first turn.".txt,
    )
}

// THE EMBASSY MODULE (court.scala; 2026-12-04): every new game gets the hidden EmbassyRework, and its Leaders a con each and five of them a
// court perk (only with the Court), Peace of Westphalia an Intrigue from the court for each peace; without the Court, Champlain and Peace of
// Westphalia, which only work at court, are left out of the draft. Older games keep the Leaders and Lore as they were.
case object EmbassyRework extends GameOption with ToggleOption {
    val group = "Embassy module (fan content)".txt
    def valueOn = "Leaders with cons and court perks".txt
}

sealed abstract class Leader(val name : String, val image : String, val who : String, val start : String, val title : String, val text : String) extends Record with Elementary {
    def elem = name.styled(styles.leader)
    def full : Elem = name.hlb ~ " " ~ ("(" + who + ")").spn(styles.small) ~ Break ~ "Start: ".hh ~ start.txt ~ Break ~ (title + ". ").hh ~ text.txt
    def con = LeadersAndLore.cons(this)
    def perk = LeadersAndLore.perks.get(this)
}

case object Champlain extends Leader("Samuel de Champlain", "champlain", "founded Quebec, 1608", "1 more Lumber.", "Founder", "A Colony costs 1 Stone less (2 Lumber, Stone, Iron, Wheat).")
case object DeRuyter extends Leader("Michiel de Ruyter", "de-ruyter", "Dutch admiral, the Raid on the Medway, 1667", "A Frigate in place of the Musketeer, on a water hex next to the starting Colony, which must be coastal.", "Admiral", "Frigates move up to 3 water hexes.")
case object Vauban extends Leader("Vauban", "vauban", "Louis XIV's engineer, some 300 fortresses", "1 more Stone.", "Engineer", "A Fort costs 2 Stone and Lumber; a repair costs only Stone.")
case object Colbert extends Leader("Jean-Baptiste Colbert", "colbert", "chartered the French East India Company, 1664", "1 card of your choice in place of the Iron.", "Charter", "Found a Trading Company with 4 matching cards instead of 5.")
case object Rupert extends Leader("Prince Rupert of the Rhine", "rupert", "Royalist cavalry general, first governor of the Hudson's Bay Company, 1670", "A Cavalry in place of the Musketeer.", "Cavalier", "A Cavalry costs Wheat and Mustang (one Wheat less).")
case object Gustavus extends Leader("Gustavus Adolphus", "gustavus", "Swedish king, light field guns, 1630s", "1 more Iron.", "Field guns", "A Cannon costs 3 Iron and is revived for 1 Iron.")
case object Wade extends Leader("George Wade", "wade", "built 250 miles of military roads in Scotland, 1725 to 1737", "A free Road from the starting Colony.", "Roadbuilder", "Once a turn, building a Road gives a second Road free.")
case object Hay extends Leader("Lord Charles Hay", "hay", "at Fontenoy, 1745: \"Gentlemen of the French Guard, fire first!\"", "1 more Wheat.", "Fire first", "Once on each other player's turn, when an enemy unit attacks your Musketeer, the Musketeer may first attack it, if it can reach it. An attacker injured this way can't attack.")

sealed abstract class Lore(val name : String, val image : String, val history : String, val text : String) extends Record with Elementary {
    def elem = name.styled(styles.lore)
    def full : Elem = name.hlb ~ " " ~ ("(" + history + ")").spn(styles.small) ~ Break ~ text.txt
}

case object Flintlock extends Lore("Flintlock Musket", "flintlock", "Marin le Bourgeoys's lock, about 1610", "Once a turn, revive a Musketeer for free.")
case object Wisselbank extends Lore("Amsterdam Wisselbank", "wisselbank", "the exchange bank of 1609", "Bank trades cost you one card less (never below 1:1).")
case object Westphalia extends Lore("Peace of Westphalia", "westphalia", "the treaties of 1648 that ended the Thirty Years' War", "Each time you make peace, take 1 resource card of your choice from the bank.")
case object SeedDrill extends Lore("Tull's Seed Drill", "seed-drill", "Jethro Tull's drill, 1701", "Once each harvest, one of your Colonies that gives Wheat gives 1 more.")
case object Coehoorn extends Lore("Coehoorn Mortar", "coehoorn", "Menno van Coehoorn's light mortar, 1673", "Your Cannons fire over mountains.")
case object Turnpike extends Lore("Turnpike Trust", "turnpike", "the first, in 1706, kept English roads in repair for tolls", "Your Roads and Bridges are cut off only where an enemy has annexed your Colony at one of their ends.")
case object Chronometer extends Lore("Harrison's Chronometer", "chronometer", "John Harrison's sea clock, 1761, solved longitude", "A passenger may disembark on the turn it embarked.")
case object Lloyds extends Lore("Lloyd's Coffee House", "lloyds", "Edward Lloyd's, 1688, where ships were insured", "When an enemy captures one of your Frigates, take 2 resource cards of your choice from the bank.")

object LeadersAndLore {
    val leaders = $[Leader](Champlain, DeRuyter, Vauban, Colbert, Rupert, Gustavus, Wade, Hay)
    val lores = $[Lore](Flintlock, Wisselbank, Westphalia, SeedDrill, Coehoorn, Turnpike, Chronometer, Lloyds)

    // the Embassy module's rework (leaders-art.py reads these for the "-embassy" cards): each Leader's con, and five Leaders' court perk
    val cons = Map[Leader, (String, String)](
        Champlain -> ("Far from Versailles", "Each Secure costs 1 more card of the card's resource."),
        DeRuyter -> ("A Republic's admiral", "A Cavalry costs 1 more Mustang."),
        Vauban -> ("Methodical", "Your Cavalry can't move and then attack."),
        Colbert -> ("Mercantilist", "Your bank trades cost 1 card more (never above 5:1)."),
        Rupert -> ("Pursues too far", "Your Cavalry make no Counter-Actions."),
        Gustavus -> ("Champion of the cause", "You may accept peace but never offer it."),
        Wade -> ("Roads for the enemy", "Other players' land units use your road networks as their own."),
        Hay -> ("A gentleman's war", "You can declare only a Gentleman's War, never a Boar's War."),
    )

    val perks = Map[Leader, (String, String)](
        Champlain -> ("Voyageurs", "Each Colony you found puts a free Ambassador on a court card."),
        Colbert -> ("Royal favour", "Secure a Charter with any one card."),
        Rupert -> ("Hudson's Bay governor", "Founding a Trading Company puts a free Ambassador on a court card."),
        Gustavus -> ("French subsidies", "Each enemy Ambassador you take hostage gives you 1 Iron."),
        Hay -> ("Courtesy", "When you make peace with a player, both of you get back your hostage Ambassadors."),
    )

    val westphaliaCourt = "Each time you make peace, take one Intrigue from the court row free; it takes effect at once."
}

// the draft: one more Leader and Lore than players, face up
case class ShuffleLeadersAction(then : ForcedAction) extends ForcedAction
case class ShuffledLeadersAction(shuffled : $[Leader], then : ForcedAction) extends ShuffledAction[Leader]
case class ShuffledLoresAction(shuffled : $[Lore], then : ForcedAction) extends ShuffledAction[Lore]

case class LeaderInfoAction(self : Faction, leader : Leader) extends BaseInfo(Break ~ "Leaders")((g : Game) => Image("leader:" + g.leaderImage(leader), styles.lnlCard)) with ViewObject[Leader] with OnClickInfo { def obj = leader ; def param = leader }
case class LoreInfoAction(self : Faction, lore : Lore) extends BaseInfo(Break ~ "Lore")((g : Game) => Image("lore:" + g.loreImage(lore), styles.lnlCard)) with ViewObject[Lore] with OnClickInfo { def obj = lore ; def param = lore }

case class TakeLeaderAction(self : Faction, leader : Leader, n : Int) extends BaseAction("Draft: take a Leader, a Lore, or place your Colony")("Take", leader, ("(" + leader.title + ")").spn(styles.small))
case class TakeLoreAction(self : Faction, lore : Lore, n : Int) extends BaseAction("Draft: take a Leader, a Lore, or place your Colony")("Take", lore)

// a Leader's start, once the player has both the Leader and a placed colony
case class LeaderStartAction(f : Faction, n : Int) extends ForcedAction
case class StartCardAction(self : Faction, r : Resource, n : Int) extends BaseAction(Colbert, "start: a card in place of the Iron")("Take", r)
case class StartFrigateAction(self : Faction, hex : Hex, n : Int) extends BaseAction(DeRuyter, "start: a Frigate in place of the Musketeer")("Frigate in", hex) with HexKey
case class StartRoadAction(self : Faction, a : Hex, b : Hex, n : Int) extends BaseAction(Wade, "start: a free Road")("Road between", a, "and", b) with HexKey { def hex = b }

// abilities
case class WadeRoadAction(self : Faction, a : Hex, b : Hex) extends BaseAction(Wade, "Roadbuilder: a second Road free")("Road between", a, "and", b) with HexKey { def hex = b }
case class WadeSkipAction(self : Faction) extends BaseAction(Wade)(Icons("decline") ~ "No second Road")
case class FireFirstAction(self : Faction, musketeer : Figure, attacker : Figure, f : Faction, target : Figure, counter : |[Counter]) extends BaseAction(Hay, "Fire first:", attacker, "attacks", target)(Icons("war") ~ "Fire first at", attacker) with FigureKey { def figure = attacker }
case class FireFirstSkipAction(self : Faction, attacker : Figure, f : Faction, target : Figure, counter : |[Counter]) extends BaseAction(Hay, "Fire first:", attacker, "attacks", target)(Icons("decline") ~ "Don't fire first")
// each faction listed takes a card of its choice from the bank (listed twice, two)
case class BankCardsAction(l : $[Faction], why : Lore, then : ForcedAction) extends ForcedAction
case class BankCardAction(self : Faction, r : Resource, l : $[Faction], why : Lore, then : ForcedAction) extends BaseAction(why, "take a card from the bank")("Take", r)
