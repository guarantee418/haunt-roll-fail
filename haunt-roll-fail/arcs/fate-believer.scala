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


case object Believer extends Fate("Believer", "fate08", 1) {
    override val expansion = BelieverExpansion
}


case object SpreadTheGoodWord extends Objective("f08-01b", "Spread the Good Word")

case object FaithfulDisciples extends GuildEffect("Faithful Disciples", Relic, 999)
case object SpreadingTheFaith extends Ability("f08-03", "Spreading the Faith")
case object TheYoungLight extends GuildEffect("The Young Light", Psionic, 3)
case object TheProdigalOne extends GuildEffect("The Prodigal One", Psionic, 1)
case object TheProphet extends GuildEffect("The Prophet", Psionic, 999)
case object PlotToKidnap extends VoxEffect("Plot to Kidnap")


case object FaithfulCards extends Law("f08-13", "Faithful Cards")
case object PluralisticFaith extends Law("f08-14", "Pluralistic Faith")

case object DevelopTheIdeals extends Objective("f08-20b", "Develop the Ideals of your Faith")
case object SetDoctrine extends Edict("f08-21", "Set Doctrine", "90")
case object SetLayDoctrine extends Edict("f08-27", "Set Lay Doctrine", "90")
case object DoctrinalFaith extends Law("f08-23", "Doctrinal Faith")
case object RepressedFaith extends Law("f08-28", "Repressed Faith")
case object GuideTheFlock extends Objective("f08-29b", "Guide the Flock")
case object DominantFaith extends Law("f08-30", "Dominant Faith")
case object BreakingTheFaith extends Law("f08-31", "Breaking the Faith")

case class SetDoctrineAction(self : Faction, suit : Suit, then : ForcedAction) extends ForcedAction
case class BreakFaithMainAction(self : Faction, then : ForcedAction) extends ForcedAction
case class BreakFaithAction(self : Faction, a : Ambition, then : ForcedAction) extends ForcedAction


object Ideals {
    def faithful(f : Faction)(implicit game : Game) = f.displayed.exists(_.suit.in(Zeal, Wisdom))

    def laws(implicit game : Game) = game.laws.exists(_.in(DoctrinalFaith, RepressedFaith, DominantFaith))

    // the ambitions a Faithful card may declare under the Believer's laws: the Doctrine's Ideal, or none where an Ideal may still be placed
    def open(a : Ambition)(implicit game : Game) = laws && game.doctrineMarkers.get(a).none && game.laws.has(RepressedFaith).not

    // Dominant Faith: a non-Faithful card can't declare an ambition with an Ideal
    def allowed(ambitions : $[Ambition], faithful : Boolean)(implicit game : Game) =
        (game.laws.has(DominantFaith) && faithful.not).?(ambitions.%(a => game.doctrineMarkers.get(a).none)).|(ambitions)

    def place(f : Faction, a : Ambition)(implicit game : Game) {
        if (laws && game.laws.has(RepressedFaith).not && faithful(f) && game.doctrineMarkers.get(a).none && game.idealsScrapped.not && game.doctrineMarkers.size < 5)
            game.doctrine.foreach { d =>
                game.doctrineMarkers += a -> d

                f.log("placed an", "Ideal".hh, "of", d, "on", a)
            }
    }

    def won(f : Faction, a : Ambition, p : Int)(implicit game : Game) {
        if (f.objective.has(DevelopTheIdeals) && game.doctrineMarkers.contains(a) && p > 0)
            f.advance(p, $("winning an ambition with an", "Ideal".hh))
    }

    def broken(f : Faction, cities : $[Figure], then : ForcedAction)(implicit game : Game) : ForcedAction =
        if (game.laws.has(BreakingTheFaith) && cities./(_.faction).of[Faction].exists(b => b != f && b.fates.has(Believer)))
            BreakFaithMainAction(f, then)
        else
            then
}


case class BelieverCourtCard(card : ActionCard) extends CourtCard {
    val name = card.name
    val id = card.id
    override def elem = card.elem
}

case object BelieverScrap extends DeckCardLocation
case object BelieverDeck extends DeckCardLocation
case object BelieverCourtDeck extends CourtLocation
case object BelieverCourtSecured extends CourtLocation


case class TeachMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class TeachAction(self : Faction, cost : Cost, lane : Int, then : ForcedAction) extends ForcedAction

case class ReserveFaithfulMainAction(self : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction with Soft
case class ReserveFaithfulAction(self : Faction, c : GuildCard, o : DeckCard, d : DeckCard, blind : Boolean, then : ForcedAction) extends ForcedAction

case class TakeCardFromDeckAction(self : Faction, d : DeckCard, then : ForcedAction) extends ForcedAction


object BelieverExpansion extends FateExpansion(Believer) {
    val deck = $(
        GuildCard("f08-02", FaithfulDisciples),
        GuildCard("f08-16", TheYoungLight),
        VoxCard("f08-17", PlotToKidnap),
        GuildCard("f08-18", TheProdigalOne),
        GuildCard("f08-19", SecretOrder),
        GuildCard("f08-25", TheProphet),
        GuildCard("f08-26", SecretOrder),
    )

    val cards = $(
        ActionCard(Faithful, 9, 1),
        ActionCard(Faithful, 8, 1),
        ActionCard(Faithful, 7, 2),
        ActionCard(Faithful, 6, 2),
        ActionCard(Faithful, 5, 3),
        ActionCard(Faithful, 4, 3),
        ActionCard(Faithful, 3, 3),
        ActionCard(Faithful, 2, 4),
        ActionCard(Faithful, 1, 4),
    )

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // BELIEVER I
        case FateInitAction(f, `fate`, 1, then) =>
            f.objective = |(SpreadTheGoodWord)

            f.progress = game.factions.num @@ {
                case 2 => 10
                case 3 => 9
                case 4 => 8
            }

            f.log("objective was set to", f.progress.hlb)

            game.laws :+= FaithfulCards

            f.log("set", game.laws.last)

            game.laws :+= PluralisticFaith

            f.log("set", game.laws.last)

            f.abilities :+= SpreadingTheFaith

            f.log("gained", f.abilities.last)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(FaithfulDisciples)) --> f.loyal

            f.log("took", f.loyal.last)

            game.cards.register(BelieverScrap)
            game.cards.register(BelieverDeck, content = BelieverExpansion.cards)
            game.courtiers.register(BelieverCourtDeck, content = BelieverExpansion.cards./(BelieverCourtCard))
            game.courtiers.register(BelieverCourtSecured)

            Then(then)

        case TeachMainAction(f, x, then) =>
            Ask(f).group(SpreadingTheFaith, x)
                .each(game.market) { m =>
                    TeachAction(f, x, m.index, then).as(m.$)
                        .!(m.first.is[GuildCard].not, "not a guild card")
                        .!(m.first.as[GuildCard].get.suit.use(suit => systems.exists(s => game.resources(s).has(suit) && (f.at(s).cities.any || (game.updated && f.rules(s) && s.$.cities.any)))).not, "no matching city")
                        .!(m.num > 1, "already attached")
                }
                .cancel
                .needOk

        case TeachAction(f, x, n, then) =>
            f.pay(x)

            BelieverCourtDeck.first --> Market(n)

            game.deck.%(_.suit != Event).%(d => game.updated.not || d.suit != Faithful).starting.foreach { d =>
                d --> BelieverScrap

                f.log("scrapped", d)
            }

            f.log("taught", Market(n).first, "with", Market(n).last)

            then

        case GainCourtCardAction(f, c @ BelieverCourtCard(card), _, _, then) =>
            (c : CourtCard) --> BelieverCourtSecured

            (card : DeckCard) --> f.hand

            then

        case FateFailAction(f, `fate`, 1, then) =>
            f.abilities :-= SpreadingTheFaith

            f.log("lost", SpreadingTheFaith)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(TheProdigalOne)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(SecretOrder)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            BelieverCourtDeck.$.some.foreach { l =>
                l --> game.court

                f.log("added", l.intersperse(Comma), "to the court deck")
            }

            Then(then)

        case FateDoneAction(f, `fate`, 1, then) =>
            f.abilities :-= SpreadingTheFaith

            f.log("lost", SpreadingTheFaith)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(TheYoungLight)) --> f.loyal

            f.log("took", f.loyal.last)

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(PlotToKidnap)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            BelieverCourtDeck.$.some.foreach { l =>
                l --> game.court

                f.log("added", l.intersperse(Comma), "to the court deck")
            }

            Then(then)

        // BELIEVER II
        case ReserveFaithfulMainAction(f, c, then) =>
            YYSelectObjectsAction(f, f.hand)
                .withGroup(c, "discards a card")
                .withRule(_.strength > 0)
                .withThens(o =>
                    factions./~(e => e.played.%(_.suit == Faithful)./(d => ReserveFaithfulAction(f, c, o, d, false, then).as("Take", d))) ++
                    factions./~(e => e.blind .%(_.suit == Faithful)./(d => ReserveFaithfulAction(f, c, o, d, true , then).as("Take a card played by", e)))
                )
                .withExtras(CancelAction, NoHand)

        case ReserveFaithfulAction(f, c, o, d, blind, then) =>
            f.log("reserved", d, "with", c, "and discarded a card")

            f.hand --> o --> game.deck

            f.loyal --> c --> f.reclaimAfterRound

            if (blind)
                f.takingBlind :+= d
            else
                f.taking :+= d

            then

        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, PlotToKidnap), then) =>
            val next : ForcedAction = CourtCrisesContinueAction(cluster, symbol, lane, skip + 1, then)

            log("Crisis", v)

            factions.foreach { f =>
                f.loyal.of[GuildCard].%(_.effect == TheYoungLight).foreach { c =>
                    (c : CourtCard) --> Market(lane)

                    f.log("attached", c, "to", v)
                }
            }

            factions.foreach { f =>
                f.hand.%(_.suit == Faithful).sortBy(_.strength).ending.foreach { d =>
                    d --> game.deck

                    f.log("discarded the highest", Faithful, "card")
                }
            }

            next

        case GainCourtCardAction(f, v @ VoxCard(_, PlotToKidnap), lane, main, then) =>
            val next = DiscardVoxCardAction(f, v, then)

            val h = game.deck.%(_.suit == Faithful).sortBy(_.strength).ending

            YYSelectObjectsAction(f, game.deck)
                .withGroup(f.elem ~ " takes")
                .withRule(h.has)
                .withThens(d => $(TakeCardFromDeckAction(f, d, next).as("Take", d.elem)))
                .withExtra(h.none.$(next.as("No", Faithful, "cards")))

        case TakeCardFromDeckAction(f, d, then) =>
            game.deck --> d --> f.hand

            f.log("took a", (d.suit == Faithful).?(Faithful), "card from the deck")

            then


        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(DevelopTheIdeals)

            f.progress = game.factions.num @@ {
                case 2 => 20
                case 3 => 18
                case _ => 16
            }

            f.log("objective was set to", f.progress.hlb)

            game.edicts :+= SetDoctrine

            f.log("added", SetDoctrine, "to the edicts")

            game.doctrine = |((factions.first == f).?(Zeal).|(Wisdom))

            f.log("set the", Doctrine, "to", game.doctrine.get)

            game.laws :-= PluralisticFaith

            game.laws :+= DoctrinalFaith

            f.log("set", game.laws.last)

            Then(then)

        case ResolveEdictAction(priority, then) if priority == SetDoctrine.priority && game.edicts.has(SetDoctrine) && game.doctrine.any =>
            val next = ResolveNextEdictAction(priority, then)

            val holders = factions.%(e => e.hasGuild(TheYoungLight) || e.hasGuild(TheProphet))

            holders.single./ { e =>
                Ask(e).group(SetDoctrine)
                    .each($[Suit](Zeal, Wisdom).but(game.doctrine.get))(d => SetDoctrineAction(e, d, next).as("Change the", Doctrine, "to", d))
                    .skip(next) : Continue
            }.|(next)

        case ResolveEdictAction(priority, then) if priority == SetLayDoctrine.priority && game.edicts.has(SetLayDoctrine) && game.doctrine.any =>
            val next = ResolveNextEdictAction(priority, then)

            val revealed = factions./(e => e -> e.hand.%(_.suit == Faithful)./(_.strength).maxOr(0)).%>(_ > 0)

            revealed.foreach { case (e, n) => e.log("revealed a", Faithful, "card", n.hlb) }

            if (revealed.none)
                log("No one revealed a", Faithful, "card")

            val top = revealed.rights.maxOr(0)

            revealed.%>(_ == top).lefts.single./ { e =>
                Ask(e).group(SetLayDoctrine)
                    .each($[Suit](Zeal, Wisdom).but(game.doctrine.get))(d => SetDoctrineAction(e, d, next).as("Change the", Doctrine, "to", d))
                    .skip(next) : Continue
            }.|(next)

        case SetDoctrineAction(f, d, then) =>
            game.doctrine = |(d)

            f.log("changed the", Doctrine, "to", d)

            then

        case FateFailAction(f, `fate`, 2, then) =>
            log("Ideals".hh, ":", game.doctrineMarkers.$./{ case (a, d) => a.elem ~ " " ~ d.elem }.intersperse(Comma))

            game.idealsScrapped = true

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(TheProphet)) --> CourtScrap

            FateDeck(fate).%(c => c.id == "f08-26").foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            game.edicts :-= SetDoctrine
            game.edicts :+= SetLayDoctrine

            f.log("added", SetLayDoctrine, "to the edicts")

            game.laws :-= DoctrinalFaith
            game.laws :+= RepressedFaith

            f.log("set", game.laws.last)

            ShuffleCourtDeckAction(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            log("Ideals".hh, ":", game.doctrineMarkers.$./{ case (a, d) => a.elem ~ " " ~ d.elem }.intersperse(Comma))

            if (f.hasGuild(TheYoungLight)) {
                f.loyal.of[GuildCard].%(_.effect == TheYoungLight).foreach { c =>
                    f.loyal --> c --> CourtScrap

                    f.log("scrapped", c)
                }

                FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(TheProphet)) --> f.loyal

                f.log("took", f.loyal.last)
            }
            else
                FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(TheProphet)) --> CourtScrap

            FateDeck(fate).%(c => c.id == "f08-26") --> CourtScrap

            Then(then)

        // BELIEVER III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(GuideTheFlock)

            f.progress = 0

            game.laws :+= DominantFaith

            f.log("set", game.laws.last)

            game.laws :+= BreakingTheFaith

            f.log("set", game.laws.last)

            if (game.doctrine.any) {
                val zeal = game.doctrineMarkers.values.$.count(Zeal)
                val wisdom = game.doctrineMarkers.values.$.count(Wisdom)

                game.doctrine = |((zeal > wisdom).?(Zeal).|(Wisdom))

                f.log("set the", Doctrine, "to", game.doctrine.get)
            }

            Then(then)

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(GuideTheFlock) =>
            val n = game.declared.$./{ case (a, l) => game.doctrineMarkers.contains(a).??(l.num) }.sum

            if (n >= 2) {
                f.grand += 1

                f.log("fulfilled a grand ambition with two ambition markers on", "Ideals".hh)
            }

            if (n >= 3) {
                f.grand += 1

                f.log("fulfilled a grand ambition with three ambition markers on", "Ideals".hh)
            }

            Then(then)

        case BreakFaithMainAction(f, then) =>
            val l = game.doctrineMarkers.keys.$.%!(game.declared.contains)

            Ask(f).group(BreakingTheFaith)
                .each(l)(a => BreakFaithAction(f, a, then).as("Remove the", "Ideal".hh, "from", a))
                .skip(then)

        case BreakFaithAction(f, a, then) =>
            game.doctrineMarkers -= a

            f.log("removed the", "Ideal".hh, "from", a)

            then

        case FateFailAction(f, `fate`, 3, then) =>
            Then(then)

        case FateDoneAction(f, `fate`, 3, then) =>
            Then(then)

        // ...
        case _ => UnknownContinue
    }
}
