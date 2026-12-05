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


// The Socialite, from the Blighted Reach "New Campaign" kit (a playtest prototype): Acts II and III, not for two players.
// Highborn, Relic Auditor and Psionic Auditor are the Reach court's cards (game-reach-court.scala). The Grand Ball's
// cards are in GrandBallCards; game.ballOn stays true once it is in play, set aside or not.
case object Socialite extends Fate("Socialite", "fate-so", 2) {
    override def expansion : FateExpansion = SocialiteExpansion
}

case object ClaimTheLimelight extends Objective("so01b", "Claim the Limelight")
case object PlayTheBeautifulGame extends Objective("so11b", "Play the Beautiful Game")

case object DanceCaller extends GuildEffect("Dance Caller", Psionic, 999)
case object GrandBall extends Lore("so03", "The Grand Ball")
case object AnInvitation extends VoxEffect("An Invitation")
case object NectarDealer extends GuildEffect("Nectar Dealer", Fuel, 3)
case object DancePartners extends Lore("so12", "Dance Partners")
case object SpotlightTokens extends Law("so13", "Spotlight Tokens")

case object DanceHook extends Effect

case object GrandBallCards extends DeckCardLocation

trait KitNegotiationItem extends SingleNegotiationItem {
    def execute()(implicit game : Game) : Unit
}

case class NegotiationBallSwap(from : Faction, to : Faction, tucked : DeckCard, card : DeckCard) extends KitNegotiationItem {
    def elem(implicit game : Game) = game.desc("Swap".hh, card, "for", tucked, "of the", GrandBall, "for", to)

    def execute()(implicit game : Game) {
        if (GrandBallCards.$.has(tucked) && to.hand.has(card)) {
            to.hand --> card --> GrandBallCards
            (GrandBallCards : DeckCardLocation) --> tucked --> to.hand

            to.log("swapped", card, "for", tucked, "of the", GrandBall, "with", from, "consent")
        }
    }
}

case class NegotiationFuturePartner(from : Faction, to : Faction) extends KitNegotiationItem {
    def elem(implicit game : Game) = game.desc("Future Partner".hh, "token", "for", to)

    def execute()(implicit game : Game) {
        if (game.futurePartner.has(to).not) {
            game.futurePartner = |(to)

            from.log("gave the", "Future Partner".hh, "token to", to)
        }
    }
}


case class DanceCallMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class DanceCallAction(self : Faction, e : Faction) extends ForcedAction
case class InvitationAction(self : Faction, d : DeckCard, then : ForcedAction) extends ForcedAction
case class NectarMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class NectarAction(self : Faction, x : Cost, r : Resource, then : ForcedAction) extends ForcedAction
case class BallTuckAction(then : ForcedAction) extends ForcedAction
case class PartnerPickAction(self : Faction, d : DeckCard, then : ForcedAction) extends ForcedAction
case class PartnersSetAction(self : Faction, current : Faction, future : Faction, then : ForcedAction) extends ForcedAction


object Socialites {
    def in(implicit game : Game) = game.expansions.has(Socialite.expansion)

    def holder(implicit game : Game) = factions.%(_.hasLore(GrandBall)).single

    // the Grand Ball's consent: its holder's, else the Summit caller's
    def consent(implicit game : Game) = holder.orElse(game.summitCaller)

    def discards(implicit game : Game) = game.deck.$.diff(game.chapterDeck)

    def spotlights(f : Faction)(implicit game : Game) = game.spotlights.get(f).|(0)

    def negotiationItems(from : Faction, to : Faction)(implicit game : Game) : $[SingleNegotiationItem] = {
        if (game.updated.not || from == to || in.not)
            return $

        var l : $[SingleNegotiationItem] = $

        if (game.ballOn && consent.has(from))
            l ++= GrandBallCards.$./~(t => to.hand.$.notOf[EventCard]./(d => NegotiationBallSwap(from, to, t, d)))

        if (from.hasLore(DancePartners) && game.futurePartner.has(to).not)
            l :+= NegotiationFuturePartner(from, to)

        l
    }

    def prelude(f : Faction, then : ForcedAction)(implicit builder : ActionCollector, game : Game) {
        if (Reach.can(f, NectarDealer) && f.used.has(NectarDealer).not && f.played.$.of[ActionCard].exists(d => d.suit == Mobilization || d.suit == Administration))
            + NectarMainAction(f, then).as("Swap", ResourceRef(Fuel, None))(NectarDealer)
    }

    def watch(action : Action)(implicit game : Game) {
        if (in.not)
            return

        val key = game.act * 10000 + game.chapter * 100 + game.round

        action @@ {
            case LeadAction(f, d, _) if f.played.has(d) && game.limelight.has(key -> f).not =>
                game.limelight :+= key -> f

                if (f.objective.has(ClaimTheLimelight))
                    f.advance(1, $("playing with the initiative"))

                if (game.laws.has(SpotlightTokens) && game.spotlights.values.sum < 6) {
                    game.spotlights += f -> (spotlights(f) + 1)

                    f.log("took a", "Spotlight".hh, "token")
                }

                if (game.danceZero.has(f)) {
                    game.danceZero = None

                    f.zeroed = true

                    f.log("got the zero marker from", DanceCaller)
                }

            case SurpassAction(f, d, _) if f.played.has(d) && f.objective.has(ClaimTheLimelight) =>
                f.advance(2, $("surpassing the lead card"))

            case PassAction(f) if game.danceZero.has(f) =>
                game.danceZero = None

            case _ =>
        }
    }
}


object SocialiteExpansion extends FateExpansion(Socialite) {
    val deck = $(
        GuildCard("so02", DanceCaller),
        GrandBall,
        VoxCard("so06", AnInvitation),
        GuildCard("so07", NectarDealer),
        GuildCard("so08", Highborn),
        GuildCard("so09", RelicAuditor),
        GuildCard("so10", PsionicAuditor),
        DancePartners,
    )

    def court(l : $[GuildEffect])(implicit game : Game) = FateDeck(fate).$.of[GuildCard].%(c => l.has(c.effect))

    def invitation(implicit game : Game) = FateDeck(fate).$.of[VoxCard].%(_.effect == AnInvitation)

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // SOCIALITE II
        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(ClaimTheLimelight)

            f.progress = 12

            f.log("objective was set to", f.progress.hlb)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(DanceCaller)) --> f.loyal

            f.log("took", f.loyal.last)

            FateDeck(fate) --> GrandBall --> f.lores

            f.log("got", f.lores.last)

            game.ballOn = true

            if (ScrappedActionCards.$.has(EventCard(4))) {
                ScrappedActionCards --> EventCard(4) --> game.deck

                log("An extra", "Event".hh, "card was shuffled into the action deck")
            }

            f.recalculateSlots()

            Then(then)

        // THE GRAND BALL: two cards after dealing; Dance Partners pass a card each
        case StartRoundAction if game.ballOn && game.ballKey != game.act * 100 + game.chapter =>
            game.ballKey = game.act * 100 + game.chapter

            BallTuckAction(StartRoundAction)

        case BallTuckAction(then) =>
            val l = game.deck.$.take(2)

            l --> GrandBallCards

            log(GrandBall, "got", l.comma)

            game.chapterDeck = game.deck.$

            factions.%(_.hasLore(DancePartners)).single./~(f => game.currentPartner./(e => f -> e)) match {
                case Some((f, e)) if f.hand.notOf[EventCard].any && e.hand.notOf[EventCard].any =>
                    Ask(f).group(DancePartners, "pass a card to", e)
                        .each(f.hand.$.notOf[EventCard])(d => PartnerPickAction(f, d, then).as(d))
                        .needOk

                case _ =>
                    Then(then)
            }

        case PartnerPickAction(f, d, then) if game.partnerCard.none =>
            game.partnerCard = |(d)

            f.log("picked a card to pass")

            val e = game.currentPartner.get

            Ask(e).group(DancePartners, "pass a card to", f)
                .each(e.hand.$.notOf[EventCard])(c => PartnerPickAction(e, c, then).as(c))
                .needOk

        case PartnerPickAction(e, c, then) =>
            val d = game.partnerCard.get

            game.partnerCard = None

            val f = factions.%(_.hasLore(DancePartners)).only

            f.hand --> d --> e.hand
            e.hand --> c --> f.hand

            f.log("and", e, "passed a card to each other")

            then

        // DANCE CALLER
        case PassAction(f) if Reach.can(f, DanceCaller) && f.used.has(DanceHook).not && f.hand.any && factions.%(_.hand.any).num > game.passed + 1 =>
            val next = UseEffectAction(f, DanceHook, PassAction(f))

            Ask(f).group(f, "passes the initiative")
                .each(f.rivals.%(_.hand.notOf[EventCard].any))(e => DanceCallAction(f, e).as("Give the initiative to", e)(DanceCaller))
                .skip(next)

        case LeadAction(f, d, suit) if f.used.has(DanceHook) =>
            f.used :-= DanceHook

            TryAgain

        case DanceCallAction(f, e) =>
            f.used :+= DanceHook

            game.passed += 1

            game.factions = factions.dropWhile(_ != e) ++ factions.takeWhile(_ != e)

            game.current = |(e)

            f.log("gave the initative to", e, "with", DanceCaller)

            game.danceZero = |(e)

            game.round -= 1

            Milestone(StartRoundAction)

        // AN INVITATION
        case GainCourtCardAction(f, v @ VoxCard(_, AnInvitation), lane, main, then) =>
            val next = BuryVoxCardAction(f, v, then)

            val l = (game.deck.$ ++ f.rivals./~(_.hand.$)).of[ActionCard].diff(f.hand.$).sortBy(d => (d.suit.toString, d.strength))

            Ask(f).group(v, "declare a card")
                .each(l)(d => InvitationAction(f, d, next).as(d))
                .skip(next)

        case InvitationAction(f, d, then) =>
            f.log("declared", d)

            val e = f.rivals.%(_.hand.has(d)).single

            e.foreach { e =>
                e.hand --> d --> f.hand

                e.log("gave", d, "to", f)
            }

            val g = e.|(f)

            Socialites.discards.starting.foreach { c =>
                game.deck --> c --> g.hand

                g.log("drew the bottom card of the discard pile")
            }

            then

        // NECTAR DEALER
        case NectarMainAction(f, then) =>
            val fuel = f.spendable.resources.%<(_.is(Fuel))

            Ask(f).group(NectarDealer)
                .some(fuel) { case (t, k) => Resources.all.but(Fuel)./(r => NectarAction(f, PayResource(t, k), r, then).as("Swap", t -> k, "for", ResourceRef(r, None)).!(game.available(r).not)) }
                .each(f.spendable.resources.%<(_.is(Fuel).not)) { case (t, k) => NectarAction(f, PayResource(t, k), Fuel, then).as("Swap", t -> k, "for", ResourceRef(Fuel, None)).!(game.available(Fuel).not) }
                .cancel

        case NectarAction(f, x, r, then) =>
            f.used :+= NectarDealer

            f.pay(x)

            f.gain(r, $("with", NectarDealer, x))

            AdjustResourcesAction(then)

        case FateFailAction(f, `fate`, 2, then) =>
            (invitation ++ court($(RelicAuditor, PsionicAuditor))).foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            court($(NectarDealer, Highborn)).foreach { c =>
                (c : CourtCard) --> CourtScrap

                f.log("scrapped", c)
            }

            if (f.hasLore(GrandBall)) {
                f.lores --> GrandBall --> FateDeck(fate)

                f.log("set aside", GrandBall)
            }

            ShuffleCourtDeckAction(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            (invitation ++ court($(NectarDealer, Highborn))).foreach { c =>
                (c : CourtCard) --> game.court

                f.log("added", c, "to the court deck")
            }

            court($(RelicAuditor, PsionicAuditor)).foreach { c =>
                (c : CourtCard) --> CourtScrap

                f.log("scrapped", c)
            }

            ShuffleCourtDeckAction(then)

        // SOCIALITE III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(PlayTheBeautifulGame)

            f.progress = 0

            FateDeck(fate) --> DancePartners --> f.lores

            f.log("got", f.lores.last)

            game.laws :+= SpotlightTokens

            log("Added", SpotlightTokens)

            val l = f.rivals

            if (l.num >= 2)
                Ask(f).group("Partners".hh, "Current".hh, "and", "Future".hh)
                    .each(l./~(a => l.but(a)./(b => a -> b))) { case (a, b) => PartnersSetAction(f, a, b, then).as("Current", a, Comma, "Future", b) }
            else
                Then(then)

        case PartnersSetAction(f, a, b, then) =>
            game.currentPartner = |(a)
            game.futurePartner = |(b)

            f.log("gave", "Current Partner".hh, "to", a, "and", "Future Partner".hh, "to", b)

            then

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(PlayTheBeautifulGame) =>
            val n = Socialites.spotlights(f) + game.currentPartner./(Socialites.spotlights).|(0)

            if (n >= 3) {
                f.grand += 1

                f.log("fulfilled a grand ambition with", n.hlb, "Spotlight".hh, "tokens")
            }

            if (n >= 5) {
                f.grand += 1

                f.log("fulfilled a grand ambition with", 5.hlb, "or more", "Spotlight".hh, "tokens")
            }

            then

        // cleanup: the Grand Ball's cards, Spotlight power, the partners flip
        case CleanUpChapterAction(then) if game.socialiteCleaned != game.act * 100 + game.chapter =>
            game.socialiteCleaned = game.act * 100 + game.chapter

            game.danceZero = None

            if (GrandBallCards.$.any) {
                GrandBallCards.$ --> game.deck

                log(GrandBall, "cards were discarded")
            }

            factions.%(_.hasLore(DancePartners)).foreach { f =>
                f.rivals.%(e => game.currentPartner.has(e).not).foreach { e =>
                    val n = Socialites.spotlights(e)

                    if (n > 0) {
                        e.power += 2 * n

                        e.log("scored", (2 * n).power, "for", "Spotlight".hh, "tokens")
                    }
                }

                val c = game.currentPartner

                game.currentPartner = game.futurePartner
                game.futurePartner = c

                game.currentPartner.foreach(e => e.log("became the", "Current Partner".hh))
            }

            game.spotlights = Map()

            Then(CleanUpChapterAction(then))

        // ...
        case _ => UnknownContinue
    }
}
