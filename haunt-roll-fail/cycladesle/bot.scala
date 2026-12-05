package cycladesle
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

// The Easy bot: it offers modestly to the god that brings it nearest a Metropolis (Athena's Philosophers, a building it lacks),
// keeps a few Fleets and Troops, claims empty land areas and attacks weaker ones within reach, and builds Metropolises when it can.
class BotXX(f : Faction) extends EvalBot {
    def eval(actions : $[UserAction])(implicit game : Game) : Compute[$[ActionEval]] = {
        val ev = new GameEvaluation(game, f)
        actions./{ a => ActionEval(a, ev.eval(a)) }
    }
}

class GameEvaluation(val game : Game, val self : Faction) {
    import game._

    lazy val mine = lands(self)
    lazy val missing = Building.all.%(b => basicCount(self, b) == 0)
    lazy val room = freeSites(self).any

    def strengthAt(l : Land) = groupAt(l).strength + minotaurOn(l).??(2) + effectCount(l, Fortress)

    // the land areas its units could take: empty ones, and weaker ones
    def attackable(l : Land, n : Int) = owner.get(l) match {
        case None => true
        case Some(e) if ally(self, e) => false
        case Some(e) => defended(l).not || n > strengthAt(l) + 1
    }

    lazy val troopChance = mine.exists(l => groupAt(l).num > 0 && targets(self, l, AresMove, Group.empty).exists(x => attackable(x, groupAt(l).strength)))

    def godValue(g : God) : Int = g match {
        case Athena => 260 + self.philosophers * 90 + (missing.has(University) && room).??(60)
        case Poseidon => (fleetsOn(self) < 2).?(300).|(150) + (missing.has(Port) && room).??(60)
        case Ares => (troopsOn(self) < 2).?(260).|(140) + troopChance.??(220) + (missing.has(Fortress) && room).??(60)
        case Zeus => 150 + (self.priestesses < 2).??(80) + (missing.has(Temple) && room).??(60)
        case Hera => 160 + (missing.size >= 2 && room).??(120) + (self.heroes.none && self.gold >= 6).??(100)
        case Apollo => 120 + (self.gold < 4).??(200)
    }

    def eval(a : Action) : $[Evaluation] = {
        var result : $[Evaluation] = Nil

        implicit class condToEval(val bool : Boolean) {
            def |=> (e : (Int, String)) { if (bool) result +:= Evaluation(e._1, e._2) }
        }

        a.unwrap match {
            case ClaimAction(_, l, _) =>
                true |=> (board.prosperity(l) * 120 + board.sites(l) * 40 + board.priestess(l).??(60)) -> "claim"
            case StartFleetAction(_, s, _) =>
                true |=> (board.prosperity(s) * 100) -> "fleet"
            case StartTroopAction(_, l, _) =>
                true |=> (board.landsAround(l).count(x => owner.get(x).%(_ != self).any) * 50) -> "troop"
            case BidMenuAction(_, g, _, _) =>
                true |=> godValue(g) -> "god"
            case BidAction(_, g, n, _, _) =>
                true |=> (godValue(g) - payment(self, n) * 45) -> "offering"
            case ApolloBidAction(_, _, _) =>
                true |=> godValue(Apollo) -> "Apollo"
            case KeepFigureAction(_, c, _) =>
                true |=> 100 -> "keep"
            case ReleaseFigureAction(_, c, _) =>
                true |=> 0 -> "release"
            case StayFigureAction(_, _, _) =>
                true |=> 100 -> "stay"
            case RecruitPhilosopherAction(_, c) =>
                true |=> (900 - c * 60 + self.philosophers * 50) -> "philosopher"
            case RecruitPriestessAction(_, c) =>
                (c == 0) |=> 600 -> "free"
                (self.priestesses < 2) |=> 300 -> "priestess"
                true |=> -100 -> "enough"
            case RecruitFleetAction(_, s, c, _) =>
                (c == 0 || fleetsOn(self) < 3) |=> (550 - c * 80 + board.prosperity(s) * 100) -> "fleet"
                true |=> -100 -> "enough fleets"
            case RecruitTroopAction(_, l, c, _) =>
                (c == 0 || troopsOn(self) < 4) |=> (550 - c * 60 + (metroCount(l) > 0).??(100)) -> "troop"
                true |=> -100 -> "enough troops"
            case RecruitMercAction(_, l, c, _) =>
                (c == 0 || troopsOn(self) + mercs.filter(x => owner.get(x._1).has(self)).values.sum < 5) |=> (500 - c * 60) -> "merc"
                true |=> -100 -> "enough troops"
            case RecruitHeroAction(_, h, _) =>
                (self.heroes.none) |=> 500 -> "a hero"
                true |=> -100 -> "has one"
            case PlaceHeroAction(_, h, l, _) =>
                true |=> (board.landsAround(l).count(x => owner.get(x).%(_ != self).any) * 60 + groupAt(l).num * 20) -> "front"
            case BuildAction(_, b, s, _, _) =>
                missing.has(b) |=> 800 -> "a building it lacks"
                true |=> (100 + board.sites(s.land) * 10) -> "build"
            case ReplaceAction(_, b, _, o, _) =>
                (missing.has(b) && basicCount(self, o) > 1) |=> 600 -> "swap a double"
                true |=> -300 -> "replace"
            case ForgoBuildAction(_, _, _) =>
                true |=> 0 -> "forgo"
            case PeekAction(_) =>
                (self.gold >= 1) |=> 150 -> "peek"
            case PlayTopAction(_, c) =>
                true |=> 200 -> "cheap creature"
            case PutBackAction(_, _) =>
                true |=> 0 -> "put back"
            case BuyCreatureAction(_, _, c, cost) =>
                (c == Satyr && self.philosophers == 3 && setup.exists(e => e != self && e.philosophers > 0)) |=> 950 -> "a metropolis"
                (c == Graeae && revenue(self) > cost + 2) |=> 400 -> "income"
                true |=> (-150 - cost * 40) -> "save"
            case TroopsFromAction(_, from, mode, _) =>
                val n = groupAt(from).strength
                targets(self, from, mode, Group.empty).exists(x => attackable(x, n)) |=> 400 -> "can attack"
                true |=> -200 -> "stay"
            case TroopsToAction(_, from, to, _, _, _) =>
                val n = groupAt(from).strength
                (owner.get(to).none) |=> 700 -> "claim"
                (owner.get(to).%(_ != self).any && attackable(to, n)) |=> (700 + board.prosperity(to) * 50 + metroCount(to) * 400) -> "attack"
                owner.get(to).has(self) |=> 100 -> "regroup"
                true |=> -100 -> "risky"
            case SelectAction(_, from, to, _, sel, add, _) =>
                val left = groupAt(from) - sel - add
                (left.num >= 1 || owner.get(to).none.not) |=> 300 -> "take"
                (left.num == 0 && defended(to).not) |=> -200 -> "leave one"
                true |=> (add.num * 20) -> "more"
            case TroopsMoveAction(_, from, to, _, sel, _) =>
                (owner.get(to).none || attackable(to, sel.strength)) |=> 500 -> "go"
                true |=> 50 -> "go"
            case HeroicMoveAction(_, h, c) =>
                (self.gold > c + 2) |=> 100 -> "heroic"
                true |=> -100 -> "save"
            case FleetsFromAction(_, s) =>
                true |=> -100 -> "move fleets"
            case FleetsToAction(_, s, to) =>
                val enemy = fleets.get(to).%(_.f != self)
                (enemy.any && enemy.exists(e => ownFleets(self, s) > e.n + 1)) |=> 500 -> "attack fleet"
                enemy.any |=> -500 -> "stronger fleet"
                (board.prosperity(to) > 0 && fleets.contains(to).not) |=> 300 -> "income"
                true |=> 0 -> "move"
            case FleetsMoveAction(_, s, to, n) =>
                true |=> (n * 10) -> "all"
            case FightOnAction(_, b, defender) =>
                true |=> 200 -> "fight"
            case RetreatAction(_, b, _) =>
                val mine = (b.defender == self).?(defenseStrength(b)).|(b.a.strength)
                val theirs = (b.defender == self).?(b.a.strength).|(defenseStrength(b))
                (mine + 1 < theirs) |=> 300 -> "retreat"
                true |=> -100 -> "hold"
            case LoseAction(_, _, _, _, what, to) =>
                (what == "merc") |=> 300 -> "merc first"
                (what == "troop") |=> 200 -> "troop"
                to.any |=> 100 -> "perseus"
                (what == "minotaur") |=> 50 -> "minotaur"
                true |=> 0 -> "hero"
            case RerollAction(_, b, r, _) =>
                val mine = (b.attacker == self).?(r(0)).|(r(1))
                (mine <= 1) |=> 300 -> "reroll"
                true |=> -100 -> "keep"
            case PlaceMetropolisAction(_, s, _) =>
                true |=> (groupAt(s.land).strength * 50 + effectCount(s.land, Fortress) * 60 - structures.contains(s).??(100)) -> "metropolis"
            case PenthesileaMetropolisAction(_, _) =>
                true |=> 1000 -> "safe metropolis"
            case ProsperityAction(_, x, _) =>
                true |=> (x.as[Land]./(l => groupAt(l).num * 30 + metroCount(l) * 100).|(fleets.get(x.asInstanceOf[Sea])./(_.n * 30).|(0))) -> "prosperity"
            case BonusTroopAction(_, l, _, _) =>
                true |=> (groupAt(l).num * 10) -> "troop"
            case BonusFleetAction(_, s, _, _) =>
                true |=> 10 -> "fleet"
            case PlaceFigureAction(_, c, area, _) =>
                area match {
                    case l : Land =>
                        val own = owner.get(l).has(self)
                        (c == Medusa && own.not && groupAt(l).num > 0) |=> 300 -> "freeze"
                        (c == Minotaur && own) |=> (200 + metroCount(l) * 200) -> "guard"
                        (c == Cerberus && own.not) |=> (areaIncome(l) * 100) -> "income"
                        (c == Hydra && own) |=> (areaIncome(l) * 100) -> "income"
                        (c == Polyphemus) |=> board.seasAround(l)./(s => fleets.get(s)./(st => (st.f == self).?(-200).|(100)).|(0)).sum -> "push"
                    case s : Sea =>
                        fleets.get(s).%(_.f != self).foreach(e => true |=> (200 + e.n * 100) -> "sink")
                        fleets.get(s).%(_.f == self).foreach(e => true |=> (c == Hydra).?(200).|(-500) -> "own")
                }
            case MoveFigureAction(_, _, _, _) =>
                true |=> 50 -> "move"
            case PushAction(_, _, to, _, _) =>
                true |=> to.any.?(0).|(100) -> "push"
            case HarpyAction(_, l, _, _) =>
                owner.get(l).has(self) |=> -800 -> "own"
                true |=> (metroCount(l) * 200 + 100) -> "harass"
            case FleetsPathToAction(_, s, to, c) =>
                fleets.get(to).%(_.f != self).foreach(e => true |=> ((ownFleets(self, s) > e.n + 1).?(400).|(-500)) -> "attack fleet")
                true |=> (-50 * c) -> "far"
            case GriffinAction(_, e, _) =>
                true |=> e.gold * 20 -> "gold"
            case GiantAction(_, l, _) =>
                true |=> mercsAt(l) * 100 -> "mercs"
            case GiantPlaceAction(_, l, _, _) =>
                true |=> groupAt(l).num * 10 -> "place"
            case DryadAction(_, e, _) =>
                true |=> (e.priestesses * 50) -> "steal"
            case SatyrAction(_, e, _) =>
                true |=> (e.philosophers * 50) -> "steal"
            case CyclopsAction(_, _, b, to, _) =>
                (missing.has(to) && basicCount(self, b) > 1) |=> 600 -> "complete"
                missing.has(to) |=> 100 -> "complete"
                true |=> -100 -> "no use"
            case SylphAction(_, x, y, _) =>
                true |=> 0 -> "sylph"
            case SacrificeAction(_, h, power) =>
                (power == Hector) |=> (self.priestesses >= 4).?(300).|(-200) -> "hector"
                (power == Perseus) |=> -200 -> "perseus"
                true |=> 900 -> "metropolis"
            case HectorAction(_, _) =>
                true |=> 300 -> "philosopher"
            case EndGodTurnAction(_) =>
                true |=> 100 -> "done"
            case _ =>
        }

        result.none |=> 0 -> "none"

        true |=> -((1 + math.random() * 60).round.toInt) -> "random"

        result.sortBy(v => -v.weight.abs)
    }
}

// The Normal bot: the Easy bot's habits, with a plan. It values each god by how near it brings a Metropolis (one this cycle
// above all), offers enough that the players who need that god can't outbid it cheaply, keeps a god away from an opponent
// it would give a Metropolis, saves a few GP for its god's actions, and attacks land areas holding enemy Metropolises.
class BotNormal(f : Faction) extends EvalBot {
    def eval(actions : $[UserAction])(implicit game : Game) : Compute[$[ActionEval]] = {
        val ev = new PlanEvaluation(game, f)
        actions./{ a => ActionEval(a, ev.eval(a)) }
    }
}

class PlanEvaluation(g0 : Game, f0 : Faction) extends GameEvaluation(g0, f0) {
    import game._

    def lacking(f : Faction) = Building.all.%(b => basicCount(f, b) == 0)
    def teamLacking(f : Faction) = teams.?(Building.all.%(b => teamBasic(f, b) == 0)).|(lacking(f))

    // whether building b now gives f a Metropolis: its last missing building (or the team's), on a free site or one with a spare
    def finishes(f : Faction, b : Building) = lands(f).any && (
        (lacking(f) == $(b) && (freeSites(f).any || basicSites(f).exists(p => basicCount(f, p._2) > 1))) ||
        (teams && teamLacking(f) == $(b) && lacking(f).has(b) && (freeSites(f).any || basicSites(f).exists(p => teamBasic(f, p._2) > 1))))

    // whether winning god g gives f a Metropolis this cycle, with `left` GP after the offering
    def metroWith(f : Faction, g : God, left : Int) : Boolean = g match {
        case Athena => f.philosophers >= 3 || (f.philosophers == 2 && left >= 4)
        case Hera => lacking(f).exists(b => finishes(f, b))
        case Apollo => false
        case g => Building.of(g).exists(b => finishes(f, b))
    }

    def lastOne(f : Faction) = teams.?(teamMetros(f)).|(metropolisesOf(f)) + 1 >= goal

    // an enemy Metropolis it could take with Ares (one more Troop counted, Ares' free one)
    def metroTarget(extra : Int) = mine.exists(l => groupAt(l).num > 0 &&
        targets(self, l, AresMove, Group.empty).exists(x => metroCount(x) > 0 && owner.get(x).exists(e => ally(self, e).not) && attackable(x, groupAt(l).strength + extra)))

    def wants(e : Faction, g : God) : Double =
        if (metroWith(e, g, e.gold)) 1.0
        else if (g != Apollo && (g == Hera || g == Athena && e.philosophers >= 2 || Building.of(g).exists(b => lacking(e).has(b)))) 0.4
        else 0.15

    // steps toward a Metropolis beyond this cycle: the third and fourth Philosophers, a building that leaves one missing
    def progress(g : God) : Int = g match {
        case Athena => if (self.philosophers == 2) (self.gold >= 5).?(500).|(250) else (self.philosophers == 1).??(150)
        case Hera => (room && lacking(self).num == 2).??(300)
        case Apollo => 0
        case g => Building.of(g).exists(b => lacking(self).has(b) && room).??((4 - lacking(self).num) * 120)
    }

    def offerValue(g : God, n : Int, queue : $[Faction]) : Int = {
        val pay = payment(self, n)
        val left = self.gold - pay
        var v = godValue(g) + progress(g) - pay * 45

        // a Metropolis this cycle: worth offering more, so that those still to offer can't take the god back cheaply
        if (metroWith(self, g, left)) {
            v += lastOne(self).?(3000).|(1200)
            v -= queue.%(e => ally(self, e).not && maxBid(e) >= n + 1)./(e => (wants(e, g) * 600).round.toInt).sum
        }
        else
        if (g == Ares && metroTarget(1))
            v += 900

        // the god kept away from an enemy it would give a Metropolis
        val near = enemies(self).%(e => apollo.has(e).not && metroWith(e, g, e.gold - 1))
        if (near.any && near.forall(e => maxBid(e) < n + 1))
            v += near.exists(lastOne).?(1200).|(300)

        v
    }

    // what paying for something leaves for the rest of the god's actions
    def spend(c : Int) = (self.gold - c < 2).??((2 - (self.gold - c)) * 80)

    override def eval(a : Action) : $[Evaluation] = a.unwrap match {
        case BidAction(_, g, n, queue, _) =>
            $(Evaluation(offerValue(g, n, queue), "offering"), Evaluation(-((1 + math.random() * 30).round.toInt), "random"))

        case RecruitPhilosopherAction(_, c) if self.philosophers >= 3 =>
            $(Evaluation(5000, "metropolis"))

        case BuildAction(_, b, s, _, _) if finishes(self, b) =>
            $(Evaluation(5000 + board.sites(s.land) * 10, "metropolis"))

        case TroopsToAction(_, from, to, _, _, _) if metroCount(to) > 0 && owner.get(to).exists(e => ally(self, e).not) && attackable(to, groupAt(from).strength) =>
            $(Evaluation(3000 + metroCount(to) * 500 + owner.get(to).exists(lastOne).??(1000), "take a metropolis"))

        case RecruitTroopAction(_, l, c, _) if c > 0 && targets(self, l, AresMove, Group.empty).exists(x => metroCount(x) > 0 && owner.get(x).exists(e => ally(self, e).not) &&
                attackable(x, groupAt(l).strength + 1) && attackable(x, groupAt(l).strength).not) =>
            $(Evaluation(1500 - c * 50, "strike force"))

        case RecruitTroopAction(_, _, c, _) if c > 0 =>
            super.eval(a)./(e => (e.desc == "random").?(e).|(Evaluation(e.weight - spend(c), e.desc)))
        case RecruitFleetAction(_, _, c, _) if c > 0 =>
            super.eval(a)./(e => (e.desc == "random").?(e).|(Evaluation(e.weight - spend(c), e.desc)))
        case RecruitMercAction(_, _, c, _) if c > 0 =>
            super.eval(a)./(e => (e.desc == "random").?(e).|(Evaluation(e.weight - spend(c), e.desc)))

        case BuyCreatureAction(_, _, Satyr, cost) if enemies(self).exists(e => e.philosophers >= 3) =>
            $(Evaluation(800 - cost * 40, "keep them from a metropolis"))
        case BuyCreatureAction(_, _, Dryad, cost) if self.priestesses < 2 && enemies(self).exists(_.priestesses >= 2) && self.gold - cost >= 3 =>
            $(Evaluation(300 - cost * 40, "a priestess"))

        case _ => super.eval(a)
    }
}

// For the headless tests (CYCLADESLE_RANDOM in host.scala): any choice at random, to reach every rule
class BotRandom(f : Faction) extends EvalBot {
    def eval(actions : $[UserAction])(implicit game : Game) : Compute[$[ActionEval]] =
        actions./{ a => ActionEval(a, $(Evaluation(a.unwrap match {
            case _ : EndGodTurnAction => (math.random() * 300).round.toInt - 100
            case _ => (math.random() * 400).round.toInt
        }, "random"))) }
}
