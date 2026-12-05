package arcs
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

import hrf.tracker4._
import hrf.tracker4.implicits._
import hrf.elem._

import arcs.elem._


// The Herald, from the Blighted Reach "New Campaign" kit (a playtest prototype): Act III.
// The Herald's Guilds not held by players wait in FateDeck(Herald), tucked under the Herald's Duty; the Herald edicts
// not in play wait in game.heraldEdicts. Their priority is "95h", after the Radical's Call the Congress (also 95).
case object Herald extends Fate("Herald", "fate-he", 3) {
    override def expansion : FateExpansion = HeraldExpansion
}

case object HeraldTheVictor extends Objective("he01b", "Herald the Victor")

case object HeraldsDuty extends Lore("he07", "The Herald's Duty")

abstract class HeraldGuild(name : String, suit : Resource, val ambition : Ambition) extends GuildEffect(name, suit, 999)

case object TheBuilder extends HeraldGuild("The Builder", Material, Tycoon)
case object TheExplorer extends HeraldGuild("The Explorer", Fuel, Tycoon)
case object TheMonarch extends HeraldGuild("The Monarch", Weapon, Tyrant)
case object TheWarrior extends HeraldGuild("The Warrior", Weapon, Warlord)
case object ThePriest extends HeraldGuild("The Priest", Relic, Keeper)
case object TheAncestor extends HeraldGuild("The Ancestor", Psionic, Empath)

abstract class HeraldEdict(id : String, name : String) extends Edict(id, name, "95h")

case object HeraldOfTheEmperor extends HeraldEdict("he02", "Herald of the Emperor")
case object HeraldOfTheLowly extends HeraldEdict("he03", "Herald of the Lowly")
case object HeraldOfTheMighty extends HeraldEdict("he04", "Herald of the Mighty")
case object HeraldOfTheChosen extends HeraldEdict("he05", "Herald of the Chosen")
case object HeraldOfTheFounders extends HeraldEdict("he06", "Herald of the Founders")


case class HeraldEdictPickAction(self : Faction, e : HeraldEdict, then : ForcedAction) extends ForcedAction
case class HeraldGiveAction(self : Faction, c : GuildCard, e : Faction, then : ForcedAction) extends ForcedAction
case class MonarchInfluenceAction(self : Faction, then : ForcedAction) extends ForcedAction
case class WarriorBuildAction(self : Faction, then : ForcedAction) extends ForcedAction
case class HeraldCleanUpAction(then : ForcedAction) extends ForcedAction


object Heralds {
    val edicts = $[HeraldEdict](HeraldOfTheEmperor, HeraldOfTheLowly, HeraldOfTheMighty, HeraldOfTheChosen, HeraldOfTheFounders)

    def in(implicit game : Game) = game.expansions.has(Herald.expansion)

    def tucked(implicit game : Game) = in.??(FateDeck(Herald).$.of[GuildCard].%(_.effect.is[HeraldGuild]))

    def guilds(f : Faction)(implicit game : Game) = f.loyal.$.of[GuildCard]./~(_.effect.as[HeraldGuild])

    def edict(implicit game : Game) = game.edicts.of[HeraldEdict].single

    def targets(f : Faction, e : HeraldEdict)(implicit game : Game) : $[Faction] = e @@ {
        case HeraldOfTheEmperor => f.rivals.%(_.regent)
        case HeraldOfTheLowly => factions.%(_.power == factions./(_.power).min)
        case HeraldOfTheMighty => factions.%(_.power == factions./(_.power).max)
        case HeraldOfTheChosen => f.rivals
        case HeraldOfTheFounders => $(f)
    }

    // the ambitions a Herald's Guild makes its holder declare: its own, or another of the same number
    def demanded(f : Faction)(implicit game : Game) : $[Ambition] = {
        val n = guilds(f)./(_.ambition.strength).distinct

        unblocked(f, game.ambitions.%(a => n.has(a.strength)))
    }

    // the court cards the Monarch influences: not the Decided Imperial Council, nor an empty slot
    def monarchCards(implicit game : Game) = game.market.%(_.any).%!(_.has(ImperialCouncilDecided)).%!(m => m.index == 0 && Spymasters.jammed)

    def unblocked(f : Faction, l : $[Ambition])(implicit game : Game) : $[Ambition] = {
        l
            .%!(a => a == Tycoon && f.hasLore(IreOfTheTycoons))
            .%!(a => a == Tyrant && f.hasLore(VowOfSurvival))
            .%!(a => a == Warlord && f.hasLore(OathOfPeace))
            .%!(a => a == Keeper && f.hasLore(IreOfTheKeepers))
    }
}


object HeraldExpansion extends FateExpansion(Herald) {
    val deck = $(
        HeraldsDuty,
        GuildCard("he08", TheBuilder),
        GuildCard("he09", TheExplorer),
        GuildCard("he10", TheMonarch),
        GuildCard("he11", TheWarrior),
        GuildCard("he12", ThePriest),
        GuildCard("he13", TheAncestor),
    )

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // HERALD III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(HeraldTheVictor)

            f.progress = 14

            f.log("objective was set to", f.progress.hlb)

            FateDeck(fate) --> HeraldsDuty --> f.lores

            f.log("got", f.lores.last)

            game.heraldEdicts = Heralds.edicts

            Ask(f).group("Put on top of the", "Edicts".hh)
                .each(Heralds.edicts)(e => HeraldEdictPickAction(f, e, then).as(e))

        case HeraldEdictPickAction(f, e, then) =>
            game.heraldEdicts :-= e

            game.edicts = (game.edicts.%!(_.is[HeraldEdict]) :+ e).sortBy(_.priority)

            f.log("added", e, "to the", "Edicts".hh)

            then

        case ResolveEdictAction(priority, then) if Heralds.edict.exists(_.priority == priority) =>
            val next = ResolveNextEdictAction(priority, then)

            val e = Heralds.edict.get

            factions.%(_.fates.has(fate)).starting./ { f =>
                val l = Heralds.targets(f, e)

                if (l.any && Heralds.tucked.any)
                    Ask(f).group(e)
                        .some(Heralds.tucked)(c => l./(t => HeraldGiveAction(f, c, t, next).as("Give", c, "to", t)))
                else
                    Then(next)
            }.|(Then(next))

        case HeraldGiveAction(f, c, e, then) =>
            (c : CourtCard) --> e.loyal

            f.log("gave", c, "to", e)

            e.recalculateSlots()

            c.effect @@ {
                case TheBuilder => e.gain(Material, $("with", c))
                case TheExplorer => e.gain(Fuel, $("with", c))
                case ThePriest => e.gain(Relic, $("with", c))
                case TheAncestor => e.gain(Psionic, $("with", c))
                case _ =>
            }

            val r : Continue = c.effect match {
                case TheMonarch if Heralds.monarchCards.any && e.pooled(Agent) >= Heralds.monarchCards.num =>
                    Ask(e).group(c)
                        .add(MonarchInfluenceAction(e, AdjustResourcesAction(then)).as("Influence each card in the", "Court".hh))
                        .skip(AdjustResourcesAction(then))

                case TheWarrior if systems.exists(s => e.at(s).starports.any) && e.pooled(Ship) >= systems.%(s => e.at(s).starports.any).num =>
                    Ask(e).group(c)
                        .add(WarriorBuildAction(e, AdjustResourcesAction(then)).as("Build a", Ship.of(e), "at each", "Loyal".hh, "starport"))
                        .skip(AdjustResourcesAction(then))

                case _ =>
                    AdjustResourcesAction(then)
            }

            r

        case MonarchInfluenceAction(f, then) =>
            Heralds.monarchCards.foreach { m =>
                f.reserve --> Agent --> Influence(m.index)
            }

            f.log("influenced each card in the", "Court".hh)

            then

        case WarriorBuildAction(f, then) =>
            systems.%(s => f.at(s).starports.any).foreach { s =>
                f.reserve --> Ship --> s

                f.log("built a", Ship.of(f), "in", s)
            }

            then

        // a Herald's Guild makes its holder declare its ambition when leading
        case CheckAmbitionAction(f, d) if game.ambitionable.any && Heralds.in && Heralds.demanded(f).any =>
            val next = PrePreludeActionAction(f, d.suit, d.pips)

            DeclareAmbitionMainAction(f, Heralds.guilds(f).starting, Heralds.demanded(f), game.ambitionable.last, true, false, $, next)

        // cleanup: the objective, then the guilds go back, and the edict changes
        case CleanUpChapterAction(then) if game.heraldCleaned != game.act * 100 + game.chapter && factions.exists(_.fates.has(fate)) =>
            game.heraldCleaned = game.act * 100 + game.chapter

            factions.%(_.objective.has(HeraldTheVictor)).foreach { f =>
                game.winners.foreach { case (a, w) =>
                    val l = Heralds.guilds(w)

                    if (l.any)
                        f.advance(1 + l.exists(_.ambition == a).??(1), $(w, "won", a))
                }
            }

            factions.foreach { e =>
                e.loyal.$.of[GuildCard].%(_.effect.is[HeraldGuild]).foreach { c =>
                    (c : CourtCard) --> FateDeck(fate)

                    e.log("returned", c, "to the", HeraldsDuty)
                }

                e.recalculateSlots()
            }

            Heralds.edict.foreach { e =>
                game.edicts = game.edicts.but(e)

                log(e, "was scrapped")
            }

            val l = game.heraldEdicts

            factions.%(_.fates.has(fate)).starting.%(_ => l.any)./ { f =>
                Ask(f).group("Add a", "Herald".hh, "edict")
                    .each(l)(e => HeraldEdictPickAction(f, e, AdjustResourcesAction(CleanUpChapterAction(then))).as(e))
            }.|(Then(AdjustResourcesAction(CleanUpChapterAction(then))))

        // ...
        case _ => UnknownContinue
    }
}
