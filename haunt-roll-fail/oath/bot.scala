package oath
//
//
//
//
import hrf.colmat._
import hrf.compute._
import hrf.logger._
//
//
//
//

// The Easy bot: it musters and searches to grow, takes bandit sites and weaker rulers' sites it expects to beat (the
// Oathkeeper of Supremacy rules the most sites), raids for relics and banners, recovers relics, and ends its turn when
// nothing it values is left. It never moves pieces back and forth for nothing.
class BotXX(f : Faction) extends EvalBot {
    def eval(actions : $[UserAction])(implicit game : Game) : Compute[$[ActionEval]] = {
        val ev = new GameEvaluation(game, f)
        actions./{ a => ActionEval(a, ev.eval(a)) }
    }
}

class GameEvaluation(val game : Game, val self : Faction) {
    import game._

    val attackPerDie = 0.92
    val defensePerDie = 0.85

    def siteDefense(s : Card) = s.info.defense * defensePerDie + warbandsAt(s)

    def expectedDefense(c : Campaign) : Double = {
        val title = c.defender.%(oathkeeper.has)./(_ => usurper.?(2).|(1)).|(0)
        if (c.raid)
            (2 + title + c.loot./{
                case LootRelic(r) => r.info.defense
                case LootBanner(b) => b.card.info.defense
            }.sum) * defensePerDie + c.defender./(_.board).|(0)
        else
            title * defensePerDie + c.sites./(siteDefense).sum
    }

    def odds(c : Campaign) = self.board * attackPerDie + max(0, self.board - 2) * 0.5 - expectedDefense(c)

    // a site this bot could take from where it stands, with what is on its board
    def takeable(s : Card) = capacity(s) > 0 && ruler(s).has(self).not && warbandsAt(s) > 0 && self.board * attackPerDie > siteDefense(s) + 1.5

    lazy val suitsAtSite = denizensAt(self.pawn)./~(_.suit)

    def cardValue(c : Card) : Int =
        if (c == Cards.conspiracy) 250
        else if (c.isVision) 300
        else 100 + suitsAtSite.count(c.suit.has) * 40

    def eval(a : Action) : $[Evaluation] = {
        var result : $[Evaluation] = Nil

        implicit class condToEval(val bool : Boolean) {
            def |=> (e : (Int, String)) { if (bool) result +:= Evaluation(e._1, e._2) }
        }

        a.unwrap match {
            // setup
            case SetupPawnAction(_, s) =>
                true |=> (200 - (warbandsAt(s) + s.info.defense) * 30 + denizensAt(s).num * 20 + (favorOn.getOrElse(s, 0) + secretsOn.getOrElse(s, 0)) * 30 + random(40)) -> "start"
            case SetupLegacyAction(_, _) =>
                true |=> random(100) -> "legacy"
            case SetupAdviserAction(_, c) =>
                true |=> (100 + random(50)) -> "adviser"

            // wake
            case TakeWealthAction(_, favor) =>
                true |=> (favor.?(300).|(320)) -> "take wealth"
            case RiverAction(_, s) =>
                true |=> (takeable(s).?(150).|(-100)) -> "river"
            case WakeDoneAction(_) =>
                true |=> 0 -> "act"

            // search
            case SearchAction(_, world, cost) =>
                true |=> (220 - cost * 40 + world.??(30) - (self.advisers.num >= 3 && full(self.pawn)).??(150)) -> "search"
            case KeepCardAction(_, c) =>
                true |=> cardValue(c) -> "keep"
            case PlaySiteAction(_, c, d) =>
                true |=> (220 + c.suit.exists(s => banks.getOrElse(s, 0) > 0).??(60) - d.any.??(40)) -> "play to site"
            case PlayAdviserAction(_, c, up, d) =>
                true |=> (up.?(150 + suitsAtSite.count(c.suit.has) * 60).|(60) - d.any.??(80)) -> "adviser"
            case RevealVisionAction(_, c) =>
                true |=> (self.vision.none.?(400).|(-100)) -> "vision"
            case ConspiracyAction(_, _, _, loot) =>
                true |=> (loot.is[LootBanner].?(450).|(350)) -> "conspiracy"
            case DiscardKeptAction(_, _) =>
                true |=> -200 -> "discard"

            // travel
            case TravelAction(_, s, cost) =>
                val gain = takeable(s).??(260) + (emptyDenizens(s).any && self.favor > 0 && self.board < 4).??(80) + (relicsAt.getOrElse(s, $[Card]()).any && siteData(s).recover <= 4).??(60)
                true |=> (gain - cost * 60 - 40 + random(20)) -> "travel"

            // campaign
            case CampaignGoAction(_, c) =>
                val o = odds(c)
                val worth = c.raid.?(150 + c.loot.num * 150).|(200 + c.sites.num * 120)
                true |=> ((o > 1.0).?(worth + (o * 30).toInt).|(-300)) -> "campaign"
            case SacrificeAction(_, c, attack, n) =>
                val need = expectedDefense(c)
                true |=> ((attack + n > need + 0.5).?(300 - n * 40).|(-n * 50)) -> "sacrifice"
            case OccupyAction(_, c, s, n) =>
                val want = min(self.board, 2)
                true |=> ((n == 0).?(-200).|(250 - (n - want).abs * 50)) -> "occupy"
            case ExileAction(_, e, s) =>
                true |=> (travelCost(e.pawn, s) * 20 + random(20)) -> "exile"

            // muster, trade, forge, recover, challenge
            case MusterAction(_, d, n) =>
                true |=> ((self.board < 6).?(260 + n * 60).|(40)) -> "muster"
            case TradeFavorAction(_, d, n) =>
                true |=> ((self.favor < 3).?(180 + n * 50).|(20)) -> "trade for favor"
            case TradeSecretsAction(_, d, n) =>
                true |=> ((self.secrets < 1).?(80 + n * 40).|(-50)) -> "trade for secrets"
            case ForgeAction(_) =>
                true |=> 220 -> "forge"
            case RecoverAction(_) =>
                val d = siteData(self.pawn).recover
                true |=> ((d <= 3).?(260).|((d <= 4).?(160).|(-50))) -> "recover"
            case RecoverTakeAction(_, r) =>
                true |=> (500 + r.info.defense * 10) -> "recover take"
            case RecoverMoreAction(_, dice) =>
                true |=> ((siteData(self.pawn).recover - Dice.shields(dice) <= 2).?(100).|(-100)) -> "recover more"
            case RecoverStopAction(_) =>
                true |=> 0 -> "recover stop"
            case ChallengeAction(_, b, n) =>
                true |=> ((n == bannerValue(b) + 1).?(180).|(-50 * (n - bannerValue(b)))) -> "challenge"

            // minor
            case FlipAdviserAction(_, _) =>
                true |=> -10 -> "flip"
            case DiscardAdviserAction(_, _) =>
                true |=> -300 -> "discard adviser"
            case RevealRelicAction(_, _) =>
                true |=> -20 -> "reveal relic"
            case WarbandToBoardAction(_) =>
                true |=> -300 -> "to board"
            case WarbandToSiteAction(_) =>
                true |=> ((warbandsAt(self.pawn) < 2 && self.board > 3).?(30).|(-300)) -> "to site"
            case MobFavorAction(_) =>
                true |=> -150 -> "mob favor"
            case FlameMoveAction(_, s) =>
                true |=> -150 -> "flame move"
            case FlameSecretAction(_, _) =>
                true |=> -150 -> "flame secret"

            case EndActAction(_) =>
                true |=> 0 -> "end turn"

            case _ =>
        }

        result
    }
}
