package tactics
//
//
//
//
import hrf.colmat._
import hrf.logger._
import hrf.meta._
import hrf.options._
import hrf.elem._
//
//
//
//

// "Ironbotos" (asked for on 2026-12-14, after Northgard's Robotos): the Hard bot (bot-hard.scala), cheating. It starts with 2 more
// Infantry, gains 2 more Manpower, Munitions, Fuel and XP each Supply Phase, and spawns one Infantry squad for free each Supply Phase.
// Not on the setup screen: the game gets IronbotosOption for each side set to "Bot / Ironbotos" (Meta.botOptions, called by startGame
// in hrf.scala, so every client and every replay plays by the same rules)
case class IronbotosOption(side : Faction) extends GameOption {
    val group = "Ironbotos".txt
    def valueOn = side.name.txt
}

object IronbotosOption {
    def all : $[IronbotosOption] = Meta.factions./(IronbotosOption(_))
}

object Ironbotos {
    val extraInfantry = 2
    val extraIncome = 2
    // 2 more CP a turn, 5 in all (IronbotosFiveCP, every new game since 2026-12-19)
    val extraCP = 2

    // the Infantry squads its free recruit may be: the tier 1 ones that capture (not the weapon teams), as Starting Infantry are
    def freeTypes(g : Game, f : Faction) : $[UnitType] =
        UnitType.of(f).%(t => t.tier == 1 && t.kind == Infantry && t.commander.not && t.weaponTeam.not && t.purchasable).%(t => g.onBoard(f, t) < t.limit && g.overflowOr(f, g.spawnHexes(f, t)).any)
}

// the free recruit, before the purchases
case class IronFreeAction(fs : $[Faction]) extends ForcedAction
case class IronFreeSpawnAction(self : Faction, t : UnitType, hex : Hex, rest : $[Faction]) extends BaseAction("Ironbotos: spawn a free", t.elem)(hex) with HexKey
// the free Speed Die, after it (IronbotosFreeSpeed)
case class IronSpeedAction(fs : $[Faction]) extends ForcedAction
case class IronSpeedPickAction(self : Faction, squad : Squad, rest : $[Faction]) extends BaseAction("Ironbotos: a free +1 Speed Die for")(squad, "in", (g : Game) => g.where(squad).elem) with SquadKey
