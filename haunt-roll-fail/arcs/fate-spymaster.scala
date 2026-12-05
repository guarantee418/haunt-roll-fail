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


// The Spymaster, from the Blighted Reach "New Campaign" kit (a playtest prototype): Acts II and III.
// A spy is an agent on a Guild card in a Rival's play area: the figure waits in its owner's SpyPost, and game.spies says
// which card it is on. Spymasters.watch sends a spy home once its card is no longer held by a Rival of its owner.
case object Spymaster extends Fate("Spymaster", "fate-sp", 2) {
    override def expansion : FateExpansion = SpymasterExpansion
}

case object CreateSpyNetwork extends Objective("sp01b", "Create a Spy Network")
case object KnowEverySecret extends Objective("sp09b", "Know Every Secret")

case object CommsJamming extends Lore("sp02", "Comms Jamming")
case object Spies extends Law("sp03", "Spies")
case object SecretWar extends VoxEffect("Secret War")
case object Finder extends GuildEffect("Finder", Relic, 2)
case object InfoDealer extends GuildEffect("Info Dealer", Weapon, 999)

case object InfiltrateHook extends Effect
case object ExposeHook extends Effect
case object CommsHook extends Effect
case object FinderHook extends Effect

case class SpyPost(f : Faction) extends SpecialRegion


case class InfiltrateMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class InfiltrateAction(self : Faction, c : GuildCard, cost : Cost, then : ForcedAction) extends ForcedAction
case class ExposeAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class ExposeRolledAction(self : Faction, e : Faction, rolled : Rolled, then : ForcedAction) extends RolledAction[$[BattleResult]]
case class SpiesCrisisAction(then : ForcedAction) extends ForcedAction
case class SecretWarRolledAction(rolled : Rolled, then : ForcedAction) extends RolledAction[$[BattleResult]]
case class CommsJamAction(self : Faction, then : ForcedAction) extends ForcedAction
case class CommsCrisisRolledAction(random1 : Int, random2 : Symbol) extends Random2Action[Int, Symbol]
case class FinderAction(self : Faction, then : ForcedAction) extends ForcedAction
case class InfoDealerAction(self : Faction, then : ForcedAction) extends ForcedAction
case class InfoDealerEndAction(self : Faction, then : ForcedAction) extends ForcedAction
case class SpymasterStealAction(self : Faction, then : ForcedAction) extends ForcedAction
case class CannotFollowAction(self : Faction) extends ForcedAction


object Spymasters {
    def law(implicit game : Game) = game.laws.has(Spies)

    def on(c : GuildCard)(implicit game : Game) : $[Figure] = game.spies.filter(_._2 == c).map(_._1)

    def holder(c : GuildCard)(implicit game : Game) : |[Faction] = factions.%(_.loyal.has(c)).single

    // the cards of Rivals a spy may go on: no spy yet
    def targets(f : Faction)(implicit game : Game) : $[GuildCard] = f.rivals./~(e => e.loyal.$.of[GuildCard].%(c => on(c).none))

    // a card with a spy has no suit
    def suits(f : Faction)(implicit game : Game) : $[Resource] = f.loyal.$.of[GuildCard].%(c => on(c).none)./(_.suit).distinct

    // Secret War in the court: infiltrating costs nothing
    def free(implicit game : Game) = Reach.inCourt(SecretWar)

    // Comms Jamming: no influence or secure on the Imperial Council, no event cards
    def jammed(implicit game : Game) = game.commsJammed

    def exposable(f : Faction)(implicit game : Game) = f.rivals.%(e => game.spies.exists { case (u, c) => u.faction == e && f.loyal.has(c) })

    def canExpose(f : Faction)(implicit game : Game) = law && f.used.has(ExposeHook).not && exposable(f).any

    def watch()(implicit game : Game) {
        if (game.spies.any) {
            val gone = game.spies.filter { case (u, c) => holder(c).forall(_ == u.faction) || SpyPost(u.faction.as[Faction].get).$.has(u).not }

            gone.foreach { case (u, c) =>
                val f = u.faction.as[Faction].get

                if (SpyPost(f).$.has(u))
                    u --> f.reserve
            }

            game.spies = game.spies.diff(gone)
        }
    }

    def remove(u : Figure)(implicit game : Game) {
        game.spies = game.spies.filter(_._1 != u)
    }

    def prelude(f : Faction, then : ForcedAction)(implicit builder : ActionCollector, game : Game) {
        if (law && f.used.has(InfiltrateHook).not && f.pool(Agent)) {
            val l = targets(f)

            + InfiltrateMainAction(f, then).as("Infiltrate".styled(f), "a", "Guild".hh, "card")(Spies)
                .!(l.none, "no rival guild cards")
                .!(free.not && l.forall(c => f.hasSpendableResource(c.suit).not), "no matching resource")
        }
    }

    def seized(f : Faction, then : ForcedAction)(implicit builder : ActionCollector, game : Game) {
        if (canExpose(f))
            exposable(f).foreach { e =>
                + ExposeAction(f, e, then).as("Expose", "Spies".styled(e))(Spies)
            }
    }

    // a spy exposed by the holder of its card: a hit makes it a Trophy, else a Captive
    def expose(h : Faction, l : $[(Figure, GuildCard)], rolled : Rolled)(implicit game : Game) {
        l.lazyZip(rolled).foreach { case ((u, c), r) =>
            remove(u)

            if (r.has(HitShip)) {
                u --> h.trophies

                h.log("exposed", u, "on", c, "and took it as a", "Trophy".hh)
            }
            else {
                u --> h.captives

                h.log("exposed", u, "on", c, "and took it as a", "Captive".hh)
            }
        }
    }

    def show(r : Rolled) = r./(x => Image("skirmish-die-" + (Skirmish.die.values.indexed.%(_ == x).indices.shuffle(0) + 1), styles.token))
}


object SpymasterExpansion extends FateExpansion(Spymaster) {
    val deck = $(
        CommsJamming,
        VoxCard("sp05", SecretWar),
        VoxCard("sp06", SecretWar),
        GuildCard("sp07", Whisperers),
        GuildCard("sp08", Finder),
        GuildCard("sp11", InfoDealer),
    )

    def secretWars(implicit game : Game) = FateDeck(fate).$.of[VoxCard].%(_.effect == SecretWar)

    def guilds(implicit game : Game) = FateDeck(fate).$.of[GuildCard].%(c => c.effect == Whisperers || c.effect == Finder)

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // SPYMASTER II
        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(CreateSpyNetwork)

            f.progress = 18

            f.log("objective was set to", f.progress.hlb)

            game.laws :+= Spies

            log("Added", Spies)

            FateDeck(fate) --> CommsJamming --> f.lores

            f.log("got", f.lores.last)

            Then(then)

        // INFILTRATE
        case InfiltrateMainAction(f, then) =>
            Ask(f).group("Infiltrate".hl)
                .some(Spymasters.targets(f)) { c =>
                    val e = Spymasters.holder(c).get

                    if (Spymasters.free)
                        $(InfiltrateAction(f, c, NoCost, then).as(c, "of", e))
                    else
                        f.spendable.resources.%<(_.is(c.suit))./ { case (r, k) => InfiltrateAction(f, c, PayResource(r, k), then).as(c, "of", e, "with", r -> k) }
                }
                .cancel

        case InfiltrateAction(f, c, x, then) =>
            f.pay(x)

            f.used :+= InfiltrateHook

            val u = f.reserve --> Agent.of(f)

            u --> SpyPost(f)

            game.spies :+= (u -> c)

            f.log("placed a spy on", c, "of", Spymasters.holder(c).get, x)

            if (f.objective.has(CreateSpyNetwork))
                f.advance(1, $("placing a spy"))

            AdjustResourcesAction(then)

        // EXPOSE
        case ExposeAction(f, e, then) =>
            f.used :+= ExposeHook

            val l = game.spies.filter { case (u, c) => u.faction == e && f.loyal.has(c) }

            f.log("exposed", "Spies".styled(e))

            Roll[$[BattleResult]](l.num.times(Skirmish.die), r => ExposeRolledAction(f, e, r, then))

        case ExposeRolledAction(f, e, rolled, then) =>
            f.log("rolled", Spymasters.show(rolled))

            Spymasters.expose(f, game.spies.filter { case (u, c) => u.faction == e && f.loyal.has(c) }, rolled)

            then

        // SPIES CRISIS: after the other crises, spies steal their cards (unless Protected) and go home
        case ResolveCrisesAction(cluster, symbol, then) if Spymasters.law && game.spies.any && then.is[SpiesCrisisAction].not =>
            ResolveCrisesAction(cluster, symbol, SpiesCrisisAction(then))

        case SpiesCrisisAction(then) =>
            if (game.spies.any) {
                log("Crisis", Spies)

                game.spies.foreach { case (u, c) =>
                    val f = u.faction.as[Faction].get

                    Spymasters.holder(c).foreach { e =>
                        if (c.keys < 999) {
                            e.loyal --> c --> f.loyal

                            Spymasters.remove(u)

                            u --> f.reserve

                            f.log("stole", c, "from", e, "with a spy")
                        }
                    }
                }

                factions.foreach(_.recalculateSlots())
            }

            AdjustResourcesAction(then)

        // SECRET WAR
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, SecretWar), then) =>
            val next : ForcedAction = BuryCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log(SingleLine)

            log("Crisis", v)

            if (game.spies.any)
                Roll[$[BattleResult]](game.spies.num.times(Skirmish.die), r => SecretWarRolledAction(r, next))
            else
                Then(next)

        case SecretWarRolledAction(rolled, then) =>
            log("Spies".hh, "rolled", Spymasters.show(rolled))

            game.spies.zip(rolled).foreach { case ((u, c), r) =>
                Spymasters.holder(c).foreach { h =>
                    Spymasters.expose(h, $((u, c)), $(r))
                }
            }

            Spymasters.watch()

            then

        case GainCourtCardAction(f, v @ VoxCard(_, SecretWar), lane, main, then) =>
            game.seized = |(f)

            f.log("seized the initative")

            Then(BuryVoxCardAction(f, v, Reach.seized(f, then)))

        // COMMS JAMMING: placed as its holder passes the initiative
        case PassAction(f) if f.hasLore(CommsJamming) && f.used.has(CommsHook).not && game.commsJammed.not && f.hand.any && factions.%(_.hand.any).num > game.passed + 1 =>
            val next = UseEffectAction(f, CommsHook, PassAction(f))

            Ask(f).group(f, "passes the initiative")
                .add(CommsJamAction(f, next).as("Jam communications this round")(CommsJamming))
                .skip(next)

        // a player holding only event cards can't follow while communications are jammed
        case FollowAction(f) if Spymasters.jammed && f.hand.notOf[EventCard].none =>
            NoAsk(f)(CannotFollowAction(f))

        case CannotFollowAction(f) =>
            f.log("could not follow with", CommsJamming)

            EndTurnAction(f)

        case LeadAction(f, d, suit) if f.used.has(CommsHook) =>
            f.used :-= CommsHook

            TryAgain

        case CommsJamAction(f, then) =>
            game.commsJammed = true

            f.log("jammed communications with", CommsJamming)

            then

        case EndRoundAction if game.commsJammed =>
            game.commsJammed = false

            log(CommsJamming, "was returned")

            log("Rolled", "Event Dice".styled(styles.titleW))

            Random2[Int, Symbol]($(1, 2, 3, 4, 5, 6), $(Arrow, Crescent, Hex), (i, s) => CommsCrisisRolledAction(i, s))

        case CommsCrisisRolledAction(cluster, symbol) =>
            ResolveCrisesAction(cluster, symbol, EndRoundAction)

        // FINDER
        case AmbitionDeclaredAction(f, a, used, then) if used.has(FinderHook).not && Reach.can(f, Finder) && game.court.$.of[GuildCard].any && (then match { case RefillToConspireAction(_, GuildCard(_, Finder), _, _) => false ; case _ => true }) =>
            val next = AmbitionDeclaredAction(f, a, used :+ FinderHook, then)

            Ask(f).group(Finder)
                .add(FinderAction(f, next).as("Draw and secure the bottommost", "Guild".hh, "card of the", "Court".hh, "deck"))
                .skip(next)

        case FinderAction(f, then) =>
            val c = game.court.$.of[GuildCard].last

            val same = f.loyal.$.of[GuildCard].%(_.effect != Finder).exists(_.suit == c.suit)

            (c : CourtCard) --> f.loyal

            f.log("drew and secured", c, "with", Finder)

            if (same)
                Reach.guildCard(f, Finder).foreach { d =>
                    (d : CourtCard) --> game.court

                    f.log("buried", d)
                }

            f.recalculateSlots()

            AdjustResourcesAction(then)

        case FateFailAction(f, `fate`, 2, then) =>
            guilds.foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            secretWars.foreach { c =>
                (c : CourtCard) --> CourtScrap

                f.log("scrapped", c)
            }

            ShuffleCourtDeckAction(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            (guilds ++ secretWars).foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            ShuffleCourtDeckAction(SpymasterStealAction(f, then))

        case SpymasterStealAction(f, then) =>
            game.spies.filter(_._1.faction == f).foreach { case (u, c) =>
                Spymasters.holder(c).foreach { e =>
                    e.loyal --> c --> f.loyal

                    Spymasters.remove(u)

                    u --> f.reserve

                    f.log("stole", c, "from", e)
                }
            }

            factions.foreach(_.recalculateSlots())

            AdjustResourcesAction(then)

        // the objective, as ambitions are scored
        case CleanUpChapterAction(then) if game.spymasterCleaned != game.act * 100 + game.chapter =>
            game.spymasterCleaned = game.act * 100 + game.chapter

            game.commsJammed = false

            factions.%(_.objective.has(CreateSpyNetwork)).foreach { f =>
                val won = game.winners.values.count(_ == f)
                val spies = game.spies.count(_._1.faction == f)

                if (won * spies > 0)
                    f.advance(won * spies, $("for", "Loyal".hh, "spies"))

                val own = Spymasters.suits(f).%(r => f.rivals.forall(e => Spymasters.suits(e).has(r).not))

                if (own.any)
                    f.advance(2 * own.num, $("for", own./(_.elem).comma))
            }

            Then(CleanUpChapterAction(then))

        // SPYMASTER III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(KnowEverySecret)

            f.progress = 0

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(InfoDealer)) --> f.loyal

            f.log("took", f.loyal.last)

            f.recalculateSlots()

            Then(then)

        // INFO DEALER: spies on Rival cards as Favors of that Rival, for the Summit its holder calls
        case StartSummitAction(f, then) if Reach.can(f, InfoDealer) && then.is[InfoDealerEndAction].not && game.spies.exists { case (u, c) => u.faction == f && Spymasters.holder(c).exists(_.pool(Agent)) } =>
            Ask(f).group(InfoDealer)
                .add(InfoDealerAction(f, StartSummitAction(f, InfoDealerEndAction(f, then))).as("Use spies as", "Favors".hh))
                .skip(StartSummitAction(f, InfoDealerEndAction(f, then)))

        case InfoDealerAction(f, then) =>
            game.spies.filter(_._1.faction == f).foreach { case (u, c) =>
                Spymasters.holder(c).%(_.pool(Agent)).foreach { e =>
                    Spymasters.remove(u)

                    u --> f.reserve

                    e.reserve --> Agent --> f.favors

                    game.dealt :+= (f, c)

                    f.log("turned the spy on", c, "into a", "Favor".styled(e))
                }
            }

            then

        case InfoDealerEndAction(f, then) =>
            game.dealt.filter(_._1 == f).foreach { case (_, c) =>
                Spymasters.holder(c).%(e => f.favors.$.ofc(e).any && f.pool(Agent) && Spymasters.on(c).none).foreach { e =>
                    f.favors.$.ofc(e).first --> e.reserve

                    val u = f.reserve --> Agent.of(f)

                    u --> SpyPost(f)

                    game.spies :+= (u -> c)

                    f.log("returned an unused", "Favor".styled(e), "to the spy on", c)
                }
            }

            game.dealt = game.dealt.filter(_._1 != f)

            then

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(KnowEverySecret) =>
            if (game.winners.get(Tyrant).forall(_ == f)) {
                f.grand += 1

                f.log("fulfilled a grand ambition with no rival winning", Tyrant)
            }

            if (f.rivals.forall(e => Spymasters.suits(e).num < Spymasters.suits(f).num)) {
                f.grand += 1

                f.log("fulfilled a grand ambition with the most suits of", "Guild".hh, "cards")
            }

            then

        // ...
        case _ => UnknownContinue
    }
}
