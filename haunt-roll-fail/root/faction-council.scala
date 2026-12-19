package root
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

import hrf.elem._
import root.elem._

// Twilight Council, as published in Root: Homeland (Law of Root, section 17)

trait Council extends WarriorFaction with CommonLegal {
    val clashKey = TCvA

    val warrior = CouncilBat

    def abilities(options : $[Meta.O]) = $(CouncilGovernors, CouncilEntreating, CouncilPeacekeepers, EveningCraft)

    def pieces(options : $[Meta.O]) = CouncilBat *** 20 ++ ClosedAssembly *** 6 ++ GoverningAssembly *** 6

    override def note : Elem = HorizontalBreak ~ "Homeland"

    def advertising = ClosedAssembly.img(this) ~ GoverningAssembly.img(this) ~ ClosedAssembly.img(this) ~ GoverningAssembly.img(this) ~ ClosedAssembly.img(this)

    def motto = "Govern".styled(this)
}

case object TC extends Council {
    val name = "Twilight Council"
    override def funName = NameReference(name, this) ~ " Council"
    val short = "TC"
    val style = "TC"
    val priority = "S"
}

case object CouncilBat extends Warrior with CommonBatWarrior {
    override def id = "Bat"
    override def name = "Bat"
}

trait CouncilAssembly extends Token with CommonBatToken

case object ClosedAssembly extends CouncilAssembly {
    override def id = "Assembly"
    override def name = "Closed Assembly"
}

case object GoverningAssembly extends CouncilAssembly {
    override def id = "Convened"
    override def name = "Governing Assembly"
}

case object Loyalists extends SpecialRegion {
    def of(f : Faction, n : Int) = (n == 1).?("Loyalist").|("Loyalists").styled(f)
}

case object CouncilGovernors extends FactionEffect {
    val name = "Governors"
}

case object CouncilEntreating extends FactionEffect {
    val name = "Entreating"
}

case object CouncilPeacekeepers extends FactionEffect {
    val name = "Peacekeepers"
}

case object Banishing extends BattleEffect with DisplayEffect {
    val name = "Banish"
}


object Council {
    val maxLoyalists = 4
    val maxAssemblies = 6

    // Governors (17.2.3): an enemy of a Council cannot place, remove, flip or craft at its Governing assemblies, except in battle
    def governs(f : Faction, c : Clearing)(implicit game : Game) : Boolean =
        factions.but(f).of[Council].%(game.states.contains).exists(t => t.at(c).has(GoverningAssembly) && t.friends(f).not)

    def governedFor(f : Faction, l : $[Clearing])(implicit game : Game) : $[Clearing] = l.%!(c => governs(f, c))

    // GovernorsStopCrafting: the clearings of l a faction may craft with; older games let Lilypad and the Corvids craft anywhere
    def craftingIn(f : Faction, l : $[Clearing])(implicit game : Game) : $[Clearing] =
        (game.options.has(GovernorsStopCrafting) || game.governorsStopCrafting).?(governedFor(f, l)).|(l)

    // For bots: entreat only where the faction has something to do, that is, it has pieces there or rules the clearing
    def entreatNeeded(f : Faction, c : Clearing)(implicit game : Game) : Boolean =
        (f.present(c) || f.rules(c)) && game.scorched.has(c).not && game.flooded.has(c).not

    // An enemy of a Council could want to entreat it: a Governing assembly where it has pieces or rules
    def entreatWanted(f : Faction)(implicit game : Game) : Boolean =
        factions.but(f).of[Council].%(game.states.contains).%(_.friends(f).not).exists(t => t.all(GoverningAssembly).exists(c => entreatNeeded(f, c)))

    // a mountain path the Council could clear now, with a card in hand and pieces at one end (CouncilEveningClearPath)
    def clearPathWanted(f : Council)(implicit game : Game) : Boolean =
        game.rubble.any && f.used.has(ClearPath).not && f.hand.any && game.rubble.exists { case (a, b) => f.at(a).any || f.at(b).any }
}


class CouncilPlayer(val faction : Council)(implicit val game : Game) extends FactionState {
    val revealed = cards("revealed")

    val loyalists = location(Loyalists, u => u.faction == faction && u.piece == faction.warrior)

    def assemblies : $[Clearing] = clearings.%(c => at(c).of[CouncilAssembly].any)

    def placedAssemblies = all(ClosedAssembly).num + all(GoverningAssembly).num

    // Warriors removed by Empower, kept in the supply until they are placed in the Loyalists or not
    var empowered : Int = 0

    // The card revealed for the move or battle under way, already out of the hand (CouncilRevealOnce)
    var acting : |[DeckCard] = None

    def craft = assemblies./(_.asset)
}


case class CouncilRevealMainAction(f : Council) extends ForcedAction with Soft
case class CouncilRevealAction(self : Council, d : DeckCard) extends BaseAction("Reveal a card to act")(d.img) with ViewCard with Soft
case class CouncilRevealedAction(f : Council, d : DeckCard, spend : Boolean, then : ForcedAction) extends ForcedAction
case class CouncilRevealCardAction(f : Council, d : DeckCard, then : ForcedAction) extends ForcedAction

// A one-time fix for games started before CouncilRevealOnce, added to a live game's log by hand: from here a move or battle
// reveals only its own card (game.councilRevealOnce), then goes on with then
case class CouncilRevealOnceAction(then : ForcedAction) extends ForcedAction with SkipValidate

case class CouncilRecruitAction(self : Council, d : DeckCard, c : Clearing) extends ForcedAction
case class CouncilBattleAction(self : Council, d : DeckCard, c : Clearing) extends ForcedAction with Soft
case class CouncilAssembleAction(self : Council, d : DeckCard, c : Clearing) extends ForcedAction
case class CouncilPlaceLoyalistsAction(self : Council, c : Clearing, n : Int, then : ForcedAction) extends ForcedAction
case class CouncilAssembleDoneAction(self : Council, d : DeckCard, c : Clearing) extends ForcedAction

case class CouncilConveneMainAction(f : Council) extends ForcedAction with Soft
case class CouncilConveneCardAction(self : Council, d : DeckCard) extends BaseAction("Convene Woodfolk".styled(self), "return a card")(d.img) with ViewCard
// Returns every revealed card left to hand at once, taking none of their actions (17.6.1: each returned card "may" act)
case class CouncilConveneAllAction(self : Council) extends BaseAction("Convene Woodfolk".styled(self), "return a card")("Return all to hand", "(no actions)")
case class CouncilBanishAction(self : Council, c : Clearing, e : Faction) extends ForcedAction
case class CouncilAgitateAction(self : Council, d : DeckCard, c : Clearing) extends ForcedAction
case class CouncilEmpowerAction(self : Council, c : Clearing) extends ForcedAction
case class CouncilEmpowerRolledAction(self : Council, c : Clearing, n : Int) extends RolledAction[Int] { def rolled = $(n) }
case class CouncilEmpowerLoyalistsAction(self : Council, n : Int) extends ForcedAction
case class CouncilEmpowerScoreAction(self : Council, c : Clearing) extends ForcedAction
case class CouncilEmpowerSupplyAction(self : Council) extends ForcedAction
// A one-time fix for games started before BanishAfterIgnoredHits, added to a live game's log by hand: from here a banished defender
// ignores the first hit as in any battle (game.banishAfterIgnoredHits), then goes on with then
case class BanishAfterIgnoredHitsAction(then : ForcedAction) extends ForcedAction with SkipValidate
// A one-time fix for games started before BanishCaptainsLast, added to a live game's log by hand: from here a Banish moves the Knaves'
// Captains only after their other warriors there (game.banishCaptainsLast), then goes on with then
case class BanishCaptainsLastAction(then : ForcedAction) extends ForcedAction with SkipValidate
case class CouncilBanishDestinationAction(self : Council, b : Battle, e : Faction, l : $[Figure], t : Clearing, then : ForcedAction) extends ForcedAction

// A one-time fix for games started before CouncilEveningClearPath, added to a live game's log by hand: from here the Council may
// clear a mountain path in Evening (game.councilEveningClearPath), then goes on with then
case class CouncilEveningClearPathAction(then : ForcedAction) extends ForcedAction with SkipValidate
case class CouncilNoEveningClearPathAction(then : ForcedAction) extends ForcedAction with SkipValidate

case class CouncilInspireAction(f : Council) extends ForcedAction
case class CouncilAdjournMainAction(f : Council) extends ForcedAction with Soft
case class CouncilAdjournRemoveAction(self : Council, c : Clearing) extends ForcedAction
case class CouncilAdjournFlipAction(f : Council) extends ForcedAction
case class CouncilOverseeAction(f : Council) extends ForcedAction

case class CouncilSetupSecondAction(f : Council, start : Clearing) extends ForcedAction
case class CouncilSetupPlaceAction(f : Council, c : Clearing, n : Int, then : ForcedAction) extends ForcedAction

case class CouncilEntreatMainAction(self : Faction, t : Council, then : ForcedAction) extends BaseAction(None)("Entreat".styled(t), t) with Soft
case class CouncilEntreatAction(self : Faction, t : Council, c : Clearing, then : ForcedAction) extends ForcedAction

// A one-time fix for games started before GovernorsStopCrafting, added to a live game's log by hand: from here Lilypad's enclaves
// and the Corvids' plots can't craft at an enemy Council's Governing assemblies (game.governorsStopCrafting), then goes on with then
case class GovernorsStopCraftingAction(then : ForcedAction) extends ForcedAction with SkipValidate
// A one-time fix for games started before RiverfolkCraftUngoverned, added to a live game's log by hand: from here the Riverfolk crafts
// with its trade posts at an enemy Council's Governing assemblies too (game.riverfolkCraftUngoverned), then goes on with then
case class RiverfolkCraftUngovernedAction(then : ForcedAction) extends ForcedAction with SkipValidate
// A one-time fix for games started before GovernorsStopExposure, added to a live game's log by hand: from here a correct exposure at an
// enemy Council's Governing assembly doesn't remove the plot (game.governorsStopExposure), then goes on with then
case class GovernorsStopExposureAction(then : ForcedAction) extends ForcedAction with SkipValidate
case class CouncilEntreatGainAction(self : Council, then : ForcedAction) extends ForcedAction

case class CouncilRemoveLoyalistAction(self : Council, then : ForcedAction) extends ForcedAction


object CouncilExpansion extends FactionExpansion[Council] {
    def toLoyalists(f : Council, n : Int)(implicit game : Game) : Int = {
        val k = min(n, min(Council.maxLoyalists - f.loyalists.$.num, f.pooled(f.warrior)))

        if (k > 0)
            f.reserve --> k.times(f.warrior) --> f.loyalists

        k
    }

    // Banish moves warriors and can't hit buildings or tokens, so it does something only against warriors it can move,
    // or a Peaceful enclave, which battling makes the Lilypad Diaspora fear (2026-10-30; BanishNeedsWarriors)
    def banishable(c : Clearing, e : Faction)(implicit game : Game) : Boolean =
        e.at(c).of[Warrior].%(_ != Warlord).any || e.as[InvasiveEEE].?(_.at(c).has(PeacefulEEE))

    def flip(f : Council, c : Clearing, from : CouncilAssembly, to : CouncilAssembly)(implicit game : Game) {
        if (f.at(c).has(from)) {
            f.from(c) --> from --> f.reserve
            f.reserve --> to --> c
        }
    }

    // Entreat (17.2.4): offered to enemies during their turn
    def entreat(f : Faction)(implicit game : Game, ask : ActionCollector) {
        factions.but(f).of[Council].%(game.states.contains).%(_.friends(f).not).foreach { t =>
            if (t.all(GoverningAssembly).any)
                + CouncilEntreatMainAction(f, t, Repeat)
        }
    }

    override def birdsong(f : Faction)(implicit game : Game, ask : ActionCollector) = entreat(f)
    override def daylight(f : Faction)(implicit game : Game, ask : ActionCollector) = entreat(f)
    override def evening(f : Faction)(implicit game : Game, ask : ActionCollector) = entreat(f)

    // Entreating can be done any number of times at any point of an enemy's turn, so it is also
    // offered at the start of each phase, before the steps that run without a menu
    // (a Marquise's wood production, crafting, ...)
    def entreatWindow(f : Faction, phase : Phase, then : ForcedAction)(implicit game : Game) : Continue = {
        implicit val ask = builder

        entreat(f)

        Ask(f).add(RawElemGroup("Start of " ~ phase.elem)).add(ask.list).done(then)
    }

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        case GovernorsStopCraftingAction(then) =>
            game.governorsStopCrafting = true

            then

        case RiverfolkCraftUngovernedAction(then) =>
            game.riverfolkCraftUngoverned = true

            then

        case GovernorsStopExposureAction(then) =>
            game.governorsStopExposure = true

            then

        // SETUP
        case CreatePlayerAction(f : Council) =>
            game.states += f -> new CouncilPlayer(f)

            FactionInitAction(f)

        case FactionSetupAction(f : Council) if options.has(SetupTypeHomelands) =>
            val l = clearings.diff(game.homelands).%(f.canPlace)

            Ask(f).each(l)(c => StartingClearingAction(f, c).as(c)(f, "starts in")).needOk

        case FactionSetupAction(f : Council) =>
            StartingCornerAction(f)

        case StartingClearingAction(f : Council, c) =>
            if (options.has(SetupTypeHomelands))
                game.homelands :+= c

            f.reserve --> 4.times(f.warrior) --> c

            f.log("placed", 4.hl, f.warrior.sof(f), "in", c)

            CouncilSetupSecondAction(f, c)

        case CouncilSetupSecondAction(f, start) =>
            Ask(f).group(f, "places", 2.hl, f.warrior.sof(f), "in")
                .each(clearings.but(start).%(f.canPlace))(c => CouncilSetupPlaceAction(f, c, 2, SetupFactionsAction).as(c))
                .needOk

        case CouncilSetupPlaceAction(f, c, n, then) =>
            f.reserve --> n.times(f.warrior) --> c

            f.log("placed", n.hl, f.warrior.sof(f), "in", c)

            then

        // HELPER
        case BattlePostHitInAction(b, e, f : Council, CouncilBat, then) =>
            e.log("grounded", CouncilBat.of(f))

            then

        case BattlePostHitInAction(b, e, f : Council, p : CouncilAssembly, then) =>
            e.log("dispersed", p.of(f))

            then

        // Assemblies (17.2.2): when an enemy removes an assembly, also remove 1 Loyalist
        case ForcedRemoveTargetEffectAction(e, c, f : Council, p : CouncilAssembly, then) if e != f =>
            CouncilRemoveLoyalistAction(f, then)

        case CouncilRemoveLoyalistAction(f, then) =>
            if (f.loyalists.$.any) {
                f.loyalists --> f.warrior --> f.reserve

                f.log("lost a", Loyalists.of(f, 1))
            }

            then

        // Governors: no removal outside battle at Governing assemblies
        case NukeAction(e, affects, l, nuke, then) if nuke != NukeType.Sweeping && l.exists(c => Council.governs(e, c)) =>
            val g = l.%(c => Council.governs(e, c))

            g.foreach(c => e.log("could not remove pieces in", c, "due to", CouncilGovernors.of(factions.of[Council].%(_.at(c).has(GoverningAssembly)).first)))

            NukeAction(e, affects, l.diff(g), nuke, then)

        // Entreat
        case BirdsongNAction(11, f) if game.current == f && Council.entreatWanted(f) =>
            soft()

            entreatWindow(f, Birdsong, Next)

        case DaylightNAction(1, f) if game.current == f && Council.entreatWanted(f) =>
            soft()

            entreatWindow(f, Daylight, Next)

        case EveningNAction(1, f) if game.current == f && Council.entreatWanted(f) =>
            soft()

            entreatWindow(f, Evening, Next)

        case CouncilEntreatMainAction(f, t, then) =>
            Ask(f).group("Entreat".styled(t), "to close an", GoverningAssembly.of(t))
                .each(t.all(GoverningAssembly))(c => CouncilEntreatAction(f, t, c, then).as(c))
                .cancel

        case CouncilEntreatAction(f, t, c, then) =>
            flip(t, c, GoverningAssembly, ClosedAssembly)

            f.log("entreated", t, "to close the assembly in", c)

            val l = t.loyalists.$.num
            val gain = t.loyalists.$.num < Council.maxLoyalists && t.pool(t.warrior)

            // with no Loyalists to place there, gaining one is the only choice that does anything (EntreatGainUnasked)
            if (options.has(EntreatGainUnasked) && (l == 0 || t.canPlace(c).not))
                gain.?[ForcedAction](CouncilEntreatGainAction(t, then)).|(then)
            else
                Ask(t).group(t, "was entreated in", c)
                    .add(CouncilEntreatGainAction(t, then).as("Gain", 1.hl, Loyalists.of(t, 1)).!(gain.not))
                    .each(1.to(l).toList.reverse)(n => CouncilPlaceLoyalistsAction(t, c, n, then).as("Place", n.hl, Loyalists.of(t, n), "in", c).!(t.canPlace(c).not))
                    .skip(then)

        case CouncilEntreatGainAction(t, then) =>
            if (toLoyalists(t, 1) > 0)
                t.log("gained a", Loyalists.of(t, 1))

            then

        case CouncilPlaceLoyalistsAction(f, c, n, then) =>
            f.loyalists --> n.times(f.warrior) --> c

            f.log("placed", n.hl, Loyalists.of(f, n), "in", c)

            then

        // Peacekeepers (17.2.5): Council warriors join the defense at an assembly
        case BattleDefenderPreRollAction(b) if b.codef.none && b.defender.is[Hero].not && b.defender.is[Council].not && b.attacker.is[Council].not &&
            factions.of[Council].%(t => t != b.attacker && t != b.defender && t.friends(b.attacker).not && t.friends(b.defender).not)
                .exists(t => t.at(b.clearing).of[CouncilAssembly].any && t.at(b.clearing).of[Warrior].any) =>
            val t = factions.of[Council].%(t => t.at(b.clearing).of[CouncilAssembly].any && t.at(b.clearing).of[Warrior].any).first

            t.log("joined the defense of", b.defender, "in", b.clearing, "as", CouncilPeacekeepers.of(t))

            BattleDefenderPreRollAction(b.copy(codef = Some(t)))

        // Banish (17.6.1.I): ignore rolled hits taken
        case BattleFinishRollAction(b, f : Council, o, fs, os, fr, or, fh, oh) if oh > 0 && f.used.has(Banishing) =>
            f.log("ignored rolled", "Hits".styled(styles.hit), "while banishing")

            BattleFinishRollAction(b, f, o, fs, os, fr, or, fh, 0)

        // Banish: defending warriors move instead of being removed; buildings and tokens cannot be hit. With BanishAfterIgnoredHits, a
        // defender that ignores the first hit (Hundreds' Stubborn, Armored, ...) does so first, so one warrior fewer is banished
        case BattleAssignHitsAction(o, b, n, s, then) if n + s > 0 && o == b.defender && b.attacker.as[Council].?(_.used.has(Banishing)) &&
            ((options.has(BanishAfterIgnoredHits) || game.banishAfterIgnoredHits).not || BattleExpansion.ignoresFirstHit(o, b).not) =>
            val t = b.attacker.as[Council].get
            // With BanishCaptainsLast, warriors that are hit only once no other warrior of theirs is left (the Knaves' Captains, Rearguard)
            // are banished last, as they would be removed last
            val captainsLast = options.has(BanishCaptainsLast) || game.banishCaptainsLast
            val l = o.from(b.clearing).$.%(_.piece.is[Warrior]).%(_.piece != Warlord).sortBy(x => (x.piece.priority, captainsLast && x.piece.is[Rearguard])).take(n + s)
            val dest = game.connected(b.clearing)

            if (l.none || dest.none) {
                o.log("had no warriors to banish")

                then
            }
            else
                Ask(t).group("Banish", l./(_.elem).comma, "from", b.clearing, "to")
                    .each(dest)(d => CouncilBanishDestinationAction(t, b, o, l, d, then).as(d))
                    .needOk

        case BanishAfterIgnoredHitsAction(then) =>
            game.banishAfterIgnoredHits = true

            then

        case BanishCaptainsLastAction(then) =>
            game.banishCaptainsLast = true

            then

        case CouncilBanishDestinationAction(t, b, o, l, d, then) =>
            game.highlights :+= MoveHighlight(b.clearing, d)

            o.from(b.clearing) --> l./(_.piece) --> d

            t.log("banished", l./(_.elem).comma, "from", b.clearing, "to", d)

            // Banished warriors are forced to move, treated as a single move by their owner for other effects (Outrage)
            MoveCompleteAction(o, o, b.clearing, d, l./(_.piece), $, then)

        // BIRDSONG
        case BirdsongNAction(30, f : Council) =>
            CouncilRevealMainAction(f)

        case CouncilRevealMainAction(f) =>
            Ask(f)
                .each(f.hand)(d => CouncilRevealAction(f, d))
                .done(Next)
                .birdsong(f)

        case CouncilRevealAction(f, d) =>
            def matching(c : Clearing) = c.cost.matched(d.suit)

            val mv = f.moveFrom.of[Clearing].%(matching)
            val rc = clearings.%(matching).%(f.canPlace)
            val bt = clearings.%(matching).%(f.canAttackIn)
            val asm = clearings.%(matching).%(c => f.at(c).of[CouncilAssembly].none).%(f.canPlace)

            Ask(f).group("Reveal", d, "to")
                .add(MoveInitAction(f, f, $, NoMessage, mv, f.movable, $(CancelAction), CouncilRevealedAction(f, d, false, Repeat)).as("Move".styled(f), "from", mv.comma).!(mv.none))
                .each(rc)(c => CouncilRecruitAction(f, d, c).as("Recruit".styled(f), f.warrior.imgd(f), "in", c).!(f.pool(f.warrior).not))
                .each(bt)(c => CouncilBattleAction(f, d, c).as("Battle".styled(f), "in", c, f.at(c).of[CouncilAssembly].any.?("(discard)")))
                .each(asm)(c => CouncilAssembleAction(f, d, c).as("Assemble".styled(f), ClosedAssembly.imgd(f), "in", c).!(f.placedAssemblies >= Council.maxAssemblies))
                .cancel

        // Revealed cards go into the play area before the action and cannot be used for any other purposes during Birdsong,
        // so move the card out of the hand once a move or battle is committed (not in the soft steps before it)
        case MoveListAction(self, f : Council, t, m, from, to, l, then @ CouncilRevealedAction(_, d, _, _)) if f.hand.has(d) =>
            CouncilRevealCardAction(f, d, ForceAction(MoveListAction(self, f, t, m, from, to, l, then)))

        case MoveListAlliedAction(self, f : Council, t, m, from, to, l, a, al, then @ CouncilRevealedAction(_, d, _, _)) if f.hand.has(d) =>
            CouncilRevealCardAction(f, d, ForceAction(MoveListAlliedAction(self, f, t, m, from, to, l, a, al, then)))

        case BattleStartAction(self, f : Council, a, m, c, o, i, then @ CouncilRevealedAction(_, d, _, _)) if f.hand.has(d) =>
            CouncilRevealCardAction(f, d, BattleStartAction(self, f, a, m, c, o, i, then))

        case CouncilRevealCardAction(f, d, then) =>
            if (f.hand.has(d)) {
                f.hand --> d --> f.revealed

                f.log("revealed", d)

                if (options.has(CouncilRevealOnce) || game.councilRevealOnce)
                    f.acting = Some(d)
            }

            then

        case CouncilRevealOnceAction(then) =>
            game.councilRevealOnce = true

            then

        // A move or battle has revealed its card already, and the hand may hold another copy of it by now (the Ferry draws a
        // card), so only the revealed card is spent, and nothing more is revealed (CouncilRevealOnce)
        case CouncilRevealedAction(f, d, spend, then) if f.acting.has(d) =>
            f.acting = None

            if (spend && f.revealed.has(d)) {
                f.revealed --> d --> discard.quiet

                f.log("discarded", d)
            }

            then

        case CouncilRevealedAction(f, d, spend, then) =>
            if (spend && f.hand.has(d)) {
                f.hand --> d --> discard.quiet

                f.log("discarded", d)
            }
            else
            if (spend && f.revealed.has(d)) {
                f.revealed --> d --> discard.quiet

                f.log("discarded", d)
            }
            else
            if (spend.not && f.hand.has(d)) {
                f.hand --> d --> f.revealed

                f.log("revealed", d)
            }

            then

        case CouncilRecruitAction(f, d, c) =>
            game.highlights :+= PlaceHighlight($(c))

            f.reserve --> f.warrior --> c

            f.log("recruited in", c, "with", d)

            CouncilRevealedAction(f, d, false, Repeat)

        case CouncilBattleAction(f, d, c) =>
            val spend = f.at(c).of[CouncilAssembly].any

            BattleInitAction(f, f, NoMessage, $(c), $(CancelAction), CouncilRevealedAction(f, d, spend, Repeat))

        case CouncilAssembleAction(f, d, c) =>
            f.reserve --> ClosedAssembly --> c

            f.log("assembled in", c, "with", d)

            val n = f.loyalists.$.num

            if (n > 0)
                Ask(f).group("Place", Loyalists.of(f, 2), "in", c)
                    .each(1.to(n).toList.reverse)(k => CouncilPlaceLoyalistsAction(f, c, k, CouncilAssembleDoneAction(f, d, c)).as(k.hl, Loyalists.of(f, k)))
                    .skip(CouncilAssembleDoneAction(f, d, c))
            else
                CouncilAssembleDoneAction(f, d, c)

        case CouncilAssembleDoneAction(f, d, c) =>
            CouncilRevealedAction(f, d, f.rules(c).not, Repeat)

        // DAYLIGHT
        case DaylightNAction(30, f : Council) =>
            val l = f.all(GoverningAssembly).%(c => f.enemies.exists(_.rules(c)))

            l.foreach { c =>
                flip(f, c, GoverningAssembly, ClosedAssembly)

                f.log("went to", "Sleep".styled(f), "in", c)
            }

            Next

        case DaylightNAction(60, f : Council) =>
            soft()

            Ask(f).daylight(f).done(Next)

        // EVENING
        case EveningNAction(20, f : Council) =>
            CouncilConveneMainAction(f)

        case CouncilConveneMainAction(f) =>
            if (f.revealed.any)
                Ask(f).each(f.revealed.$)(d => CouncilConveneCardAction(f, d)).add(CouncilConveneAllAction(f))
            else
                NoAsk(f)(Next)

        case CouncilConveneCardAction(f, d) =>
            f.revealed --> d --> f.hand

            f.log("returned", d, "to hand")

            val g = "Convene Woodfolk".styled(f) ~ " with " ~ d.elem

            val ask = if (d.suit == Bird) {
                val l = f.assemblies

                Ask(f).group(g)
                    .each(l)(c => CouncilEmpowerAction(f, c).as("Empower".styled(f), "in", c).!(f.at(c).of[Warrior].none, "no warriors"))
                    .add(l.none.??($(Info("No assemblies"))))
                    .skip(CouncilConveneMainAction(f))
            }
            else {
                val l = f.assemblies.%(_.cost.matched(d.suit))

                Ask(f).group(g)
                    .some(l)(c => f.enemies.%(_.present(c)).%(f.canAttack(c)).%(_.is[Hero].not).%(e => options.has(BanishNeedsWarriors).not || banishable(c, e))./(e => CouncilBanishAction(f, c, e).as("Banish".styled(f), e, "in", c)))
                    .each(l)(c => CouncilAgitateAction(f, d, c).as("Agitate".styled(f), "in", c, "(spend card)"))
                    .add(l.none.??($(Info("No assembly in a", d.suit, "clearing"))))
                    .skip(CouncilConveneMainAction(f))
            }

            // With nothing to do but skip, the menu used to be skipped by itself, so the card went back to hand
            // without a word (2026-10-18); wait for the skip, which is soft, so no recorded moves change
            ask.needOkIf(ask.choice.not)

        // Skips the rest of Convene Woodfolk: the cards go back to hand, as they must, and none of them act (asked for on 2026-11-22).
        // Only adds a choice, so no option
        case CouncilConveneAllAction(f) =>
            val l = f.revealed.$

            f.revealed --> l --> f.hand

            f.log("returned", l./(_.elem).comma, "to hand")

            Next

        case CouncilBanishAction(f, c, e) =>
            f.used :+= Banishing

            BattleStartAction(f, f, f, WithEffect(Banishing), c, e, None, CouncilConveneMainAction(f))

        case CouncilAgitateAction(f, d, c) =>
            f.hand --> d --> discard.quiet

            f.log("agitated in", c, "with", d)

            if (toLoyalists(f, 1) > 0)
                f.log("gained a", Loyalists.of(f, 1))

            if (f.at(c).has(ClosedAssembly)) {
                flip(f, c, ClosedAssembly, GoverningAssembly)

                f.log("opened the assembly in", c)
            }

            CouncilConveneMainAction(f)

        case CouncilEmpowerAction(f, c) =>
            Roll[Int]($(D4), r => CouncilEmpowerRolledAction(f, c, r(0)), f.elem ~ " empowers in " ~ c.elem)

        case CouncilEmpowerRolledAction(f, c, r) =>
            val n = min(r, f.at(c).count(f.warrior))

            f.log("rolled", r.roll, "and removed", n.hl, f.warrior.nof(n)(f), "in", c)

            f.from(c) --> n.times(f.warrior) --> f.reserve

            f.empowered = n

            val canScore = f.rules(c)

            Ask(f).group("Empower".styled(f), "in", c)
                .add(CouncilEmpowerLoyalistsAction(f, n).as("Place", n.hl, f.warrior.nof(n)(f), "in", Loyalists.of(f, 2)).!(n == 0))
                .add(CouncilEmpowerScoreAction(f, c).as("Score", 1.vp).!(canScore.not, "don't rule"))
                .skip(CouncilEmpowerSupplyAction(f))

        case CouncilEmpowerLoyalistsAction(f, n) =>
            val k = toLoyalists(f, n)

            f.log("gained", k.hl, Loyalists.of(f, k))

            f.empowered -= k

            CouncilEmpowerSupplyAction(f)

        case CouncilEmpowerScoreAction(f, c) =>
            f.oscore(1)("empowering in", c)

            CouncilEmpowerSupplyAction(f)

        // The removed warriors not placed in the Loyalists stay in the supply (Coffin Makers' Homeland errata takes them)
        case CouncilEmpowerSupplyAction(f) =>
            if (options.has(ErrataCoffinMakers))
                f.reserve --> min(f.empowered, f.pooled(f.warrior)).times(f.warrior) --> game.unreplaced

            f.empowered = 0

            CouncilConveneMainAction(f)

        // Clear Path (Mountain map) after Convene Woodfolk: the Council reveals its cards in Birdsong and gets them back only in
        // Evening, so its Daylight has an empty hand and the path could never be cleared (2026-11-04; CouncilEveningClearPath).
        // Once a turn, as in Daylight; then goes on to Craft
        case EveningNAction(30, f : Council) if (options.has(CouncilEveningClearPath) || game.councilEveningClearPath) && game.councilNoEveningClearPath.not && Council.clearPathWanted(f) =>
            soft()

            Ask(f).group(ClearPath, "in", Evening)
                .add(ClearPathMainAction(f, Repeat))
                .skip(Next)

        case CouncilEveningClearPathAction(then) =>
            game.councilEveningClearPath = true

            then

        // Clearing a path is Daylight only (2026-11-25): switches a running game that has CouncilEveningClearPath back
        case CouncilNoEveningClearPathAction(then) =>
            game.councilNoEveningClearPath = true

            then

        case EveningNAction(40, f : Council) =>
            XCraftMainAction(f)

        // Craft or Inspire (17.6.2): if nothing was crafted, draw a card per card draw icon showing on the Assemblies track
        case EveningNAction(45, f : Council) =>
            CouncilInspireAction(f)

        case CouncilInspireAction(f) =>
            val n = f.placedAssemblies / 2

            if (f.crafted.none && n > 0) {
                f.log("was inspired")

                DrawCardsAction(f, n, NoMessage, AddCardsAction(f, Next))
            }
            else
                Next

        // Adjourn (17.6.3)
        case EveningNAction(50, f : Council) =>
            CouncilAdjournMainAction(f)

        case CouncilAdjournMainAction(f) =>
            Ask(f).group("Adjourn".styled(f), "remove assemblies")
                .each(f.assemblies)(c => CouncilAdjournRemoveAction(f, c).as(f.at(c).of[CouncilAssembly]./(_.imgd(f)).merge, "in", c))
                .done(CouncilAdjournFlipAction(f))
                .evening(f)

        case CouncilAdjournRemoveAction(f, c) =>
            f.at(c).of[CouncilAssembly].foreach(p => f.from(c) --> p --> f.reserve)

            f.log("adjourned the assembly in", c)

            CouncilAdjournMainAction(f)

        case CouncilAdjournFlipAction(f) =>
            f.all(ClosedAssembly).%(f.rules).foreach { c =>
                flip(f, c, ClosedAssembly, GoverningAssembly)

                f.log("began governing in", c)
            }

            Next

        // Oversee (17.6.4)
        case EveningNAction(60, f : Council) =>
            CouncilOverseeAction(f)

        case CouncilOverseeAction(f) =>
            val l = f.all(GoverningAssembly).%(c => f.enemies.exists(e => e.at(c).exists(p => p.is[Building] || p.is[Token])))

            val n = l.num match {
                case 0 => 0
                case 1 => 1
                case 2 | 3 => 2
                case 4 => 3
                case _ => 4
            }

            if (n > 0)
                f.oscore(n)("overseeing", l./(c => c.elem : Elem).comma)

            Next

        case NightStartAction(f : Council) =>
            EveningDrawAction(f, 1)

        case FactionCleanUpAction(f : Council) =>
            CleanUpAction(f)

        case _ => UnknownContinue
    }

}
