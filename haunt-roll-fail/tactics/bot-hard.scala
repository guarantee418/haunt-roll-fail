package tactics
//
//
//
//
import hrf.colmat._
import hrf.compute._
import hrf.logger._

object HardSyntax {
    implicit class HardBool(val b : Boolean) extends AnyVal {
        def ?~(d : => Double) : Double = if (b) d else 0.0
    }
}
import HardSyntax._
//
//
//

// The "Hard" bot. It values each choice in Manpower-like points (1 Manpower = 1 point, a Victory Point 4) on the game as it
// stands, trying a unit on the hex a move would take it to (its position, facing, Sandbags are put back right after):
// - the damage each hex would take next Damage Phase from the enemy units that can reach it, worked out with the real dice
//   (the Defense Matrix, Cover, Buildings, Frontal Armor, the unit's Defense, the HE die's faces and the Defense Dice), and the
//   chance it is destroyed there, against what the unit is worth (its cost, and the VP and XP the enemy gets for it);
// - the damage it can deal from there, to whom, and the Overwatch of set-up machine guns along the way;
// - the Control Points: what each gives a round (VP first), capturing the free and the enemy's, holding its own when the enemy
//   is near, and the side of the map with more points near its Spawn Area;
// - in the Damage Phase, the targets by the damage and kill chance the dice add to what is already assigned (focus fire, no
//   overkill), machine guns pinning Infantry first (most of all those on Control Points), HE splash against the friendly fire;
// - purchases that counter the enemy's units (anti-tank against vehicles, HE and indirect fire against set-up machine guns and
//   Infantry in Buildings), enough Infantry to capture, the tiers unlocked in time, and Retreats when a unit is likely lost.
//
// What the board game's players and its designer advise (BoardGameGeek's Company of Heroes strategy forum, 2025-2026: "How to
// deal with Wehrmacht MG42?", "Catch up mechanics?", "Retreat. Do you use it?", "Imbalance Wehrmacht vs. US"):
// - read the map: commit to the side with more Control Points near your Spawn Area and hold over half the VP; the 3 bonus VP at
//   the end for the most VP Control Points decide close games;
// - make good unit trades: know where a unit is safe from the enemy's damage, and pull a hurt unit back rather than feed the
//   enemy VP and XP;
// - never take a set-up MG head on: flank it (two units from two sides), or answer it with mortars, light vehicles and HE;
// - don't rush the big tanks: cheaper anti-tank units counter them;
// - spread Infantry against HE splash; keep fragile, valuable units in Buildings.
//
// Choices it has no value for are valued as the Easy bot does (`GameEvaluation`).
//
// Measured with `tactics.Host` (TACTICS_HARD, 2026-12-14): against the Easy bot it won 515 of 560 games (92%), 40 from each seat on
// Moro River (US and Wehrmacht, British and OKW), Across the Don, Between Two Rivers, Ardennes Forest, Road to Moscow and Frozen
// Lake, 77 of 80 with the First Game Rules and 58 of 60 as a team in 2v2. What made it: distances walked round the rivers
// (HardPaths), a steady pull toward far Control Points with CP cheap to spend (CP not spent are lost), and buying the stronger
// units (resources left at the end score nothing); HARD_OFF, HARD_TIER, HARD_COST, HARD_APPROACH and HARD_CP try other values.
//
// Made harder on 2026-12-19 (Garrett: "the hard bot needs to be harder and smarter"), measured against a copy of the bot as it
// was, each seat in turn, on Moro River, Across the Don, Between Two Rivers, Ardennes Forest, Frozen Lake, Road to Moscow, Siege of
// Leningrad (2v2) and Between Two Rivers (2v2): it won 448 of 640 games (70%), and 313 of 320 (98%) against the Easy bot. What made it:
// - focus: a unit is placed by what its dice add to the dice its team's other units already put on a target (`mateFire`), so
//   units gather where their fire together destroys a unit (61% on its own);
// - claim: a Control Point a teammate's capturer is nearer to pulls half as hard (`claimedBy`), so the team spreads out (54%);
// - upg: upgrades valued by what they add against the enemy's units as they are (`upgradeWorth`; 57%);
// - a little less caution: the damage a hex would take counts 0.7 (`riskW`; 55%).
// Tried and dropped (no better, or worse): the starting units valued as purchases, one machine gun among them, the Operation card
// by who is ahead, Commander tiers before upgrades, other weights for tiers, cost, Control Points and Retreats. HARD_OLD=focus,claim,upg
// plays without those parts; HARD_RISK, HARD_OFFENSE, HARD_POINT, HARD_POT and HARD_RETREAT try other weights.

class BotHard(f : Faction) extends EvalBot {
    def eval(actions : $[UserAction])(implicit game : Game) : Compute[$[ActionEval]] = {
        val ev = new HardEvaluation(game, f)
        actions./{ a =>
            val v = try { ev.eval(a) } catch { case e : Throwable => HardEvaluation.failed(a, e) ; None }
            v match {
                case Some(x) => ActionEval(a, $(Evaluation((x * 100).round.toInt, "hard"), Evaluation(-((math.random() * 20).round.toInt + 1), "random")))
                case None =>
                    if (HardEvaluation.stats) HardEvaluation.fallback(a.unwrap.getClass.getSimpleName)
                    ActionEval(a, new GameEvaluation(game, f).eval(a))
            }
        }
    }
}

object HardEvaluation {
    var failures = 0

    // HARD_STATS=1 (headless host): counts the kinds of choices left to the Easy bot's values, printed every 2000
    val stats = sys.env.get("HARD_STATS").contains("1")
    // HARD_OFF=move,stance,retreat,fire,buy,other (headless host): leaves those kinds of choices to the Easy bot's values, to measure each part
    val approachK = sys.env.get("HARD_APPROACH")./(_.toDouble).|(0.1)
    val cpW = sys.env.get("HARD_CP")./(_.toDouble).|(0.3)
    val tierW = sys.env.get("HARD_TIER")./(_.toDouble).|(6.0)
    val costW = sys.env.get("HARD_COST")./(_.toDouble).|(0.05)
    val riskW = sys.env.get("HARD_RISK")./(_.toDouble).|(0.7)
    val offenseW = sys.env.get("HARD_OFFENSE")./(_.toDouble).|(0.7)
    val pointW = sys.env.get("HARD_POINT")./(_.toDouble).|(1.0)
    val potentialW = sys.env.get("HARD_POT")./(_.toDouble).|(0.3)
    val retreatAt = sys.env.get("HARD_RETREAT")./(_.toDouble).|(0.35)
    val off = sys.env.get("HARD_OFF")./(_.split(",").toList).|(Nil)
    // HARD_OLD=focus,claim,upg (headless host): plays without those parts of 2026-12-19, to measure each
    val old = sys.env.get("HARD_OLD")./(_.split(",").toList).|(Nil)
    def on(k : String) = old.contains(k).not

    // Ironbotos (2026-12-19, Garrett: "Ironbotos should play extremely aggressively and just try to overwhelm people and control
    // points"): the same bot with other weights. IRON_CALM=all (or OKW,WM: those seats) plays it as the Hard bot; IRON_RISK, IRON_RETREAT, IRON_POINT,
    // IRON_OFFENSE, IRON_ENEMY, IRON_CHASE and IRON_ASSAULT try other values
    val ironCalm = sys.env.get("IRON_CALM")./(_.split(",").toList).|(Nil)
    val ironRisk = sys.env.get("IRON_RISK")./(_.toDouble).|(0.3)
    val ironRetreat = sys.env.get("IRON_RETREAT")./(_.toDouble).|(0.75)
    val ironPoint = sys.env.get("IRON_POINT")./(_.toDouble).|(1.5)
    val ironOffense = sys.env.get("IRON_OFFENSE")./(_.toDouble).|(1.0)
    val ironEnemy = sys.env.get("IRON_ENEMY")./(_.toDouble).|(1.5)
    val ironChase = sys.env.get("IRON_CHASE")./(_.toDouble).|(1.5)
    val ironAssault = sys.env.get("IRON_ASSAULT")./(_.toDouble).|(4.0)
    var fallbacks = Map[String, Int]()
    var fallbackCount = 0
    def fallback(k : String) {
        fallbacks += k -> (fallbacks.getOrElse(k, 0) + 1)
        fallbackCount += 1
        if (fallbackCount % 2000 == 0)
            println("FALLBACKS " + fallbacks.toList.sortBy(-_._2).take(25).map { case (k, n) => k + " " + n }.mkString(", "))
    }

    def failed(a : Action, e : Throwable) {
        failures += 1
        if (failures <= 5) {
            println("HARD BOT could not value " + a + ": " + e)
            e.printStackTrace()
        }
    }
}

// walking distances: hexes a unit can cross, round Water (Across the Don's and Between Two Rivers' rivers), through the
// edges the map leaves open (Board.joined); a hex not reached counts as far
object HardPaths {
    private var cache = Map[(MapData, Hex), Map[Hex, Int]]()

    def from(p : Hex) : Map[Hex, Int] = cache.getOrElse((Board.current, p), {
        var d = Map(p -> 0)
        var edge = $(p)
        var n = 0
        while (edge.any) {
            n += 1
            edge = edge./~(h => Board.neighbors(h).%(x => Board.joined(h, x) && d.contains(x).not && Board.terrain(x) != Water && Board.terrain(x) != Anchorage)).distinct
            edge.foreach(x => d += x -> n)
        }
        cache += (Board.current, p) -> d
        d
    })

    def walk(a : Hex, b : Hex) : Int = from(b).getOrElse(a, Board.distance(a, b) + 6)
}

// the odds of the white Damage Die
object HardOdds {
    // an HE die: (damage, a success for the Defense Matrix, chance)
    def heFaces(second : Boolean) : $[(Int, Boolean, Double)] = Face.faces(second)./(f => (f.crit.?(2).|(f.success.??(1)), f.success, 1.0 / 6))

    // a Defense Die saves one damage on a success
    def pSave(second : Boolean) = Face.faces(second).count(_.success) / 6.0

    def binomial(n : Int, p : Double) : Array[Double] = {
        val a = Array.fill(n + 1)(0.0)
        a(0) = 1.0
        (1 to n).foreach { i =>
            (i to 1 by -1).foreach { k => a(k) = a(k) * (1 - p) + a(k - 1) * p }
            a(0) = a(0) * (1 - p)
        }
        a
    }

    // the damage dealt: `plain` AI and AP dice, `he` HE dice, `flame` Flame dice, `defense` Defense Dice before the HE dice add theirs
    // (`heResisted`: each successful HE die gives one, as for vehicles)
    def damage(plain : Int, he : Int, heResisted : Boolean, flame : Int, defense : Int, second : Boolean) : Map[Int, Double] = {
        var heDist = Map[(Int, Int), Double]((0, 0) -> 1.0)
        val faces = heFaces(second)
        1.to(he).foreach { _ =>
            var next = Map[(Int, Int), Double]()
            heDist.foreach { case ((v, s), p) =>
                faces.foreach { case (dv, ds, q) =>
                    val k = (v + dv, s + ds.??(1))
                    next += k -> (next.getOrElse(k, 0.0) + p * q)
                }
            }
            heDist = next
        }
        val ps = pSave(second)
        var out = Map[Int, Double]()
        heDist.foreach { case ((v, s), p) =>
            val n = defense + heResisted.??(s)
            val saves = binomial(n, ps)
            saves.indices.foreach { k =>
                val d = max(0, plain + v - k) + flame
                out += d -> (out.getOrElse(d, 0.0) + p * saves(k))
            }
        }
        out
    }

    def expected(d : Map[Int, Double]) = d.map { case (k, p) => k * p }.sum

    def atLeast(d : Map[Int, Double], n : Int) = d.filter(_._1 >= n).values.sum
}

class HardEvaluation(val game : Game, val self : Faction) {
    import game._

    val second = secondEditionDie

    val easy = new GameEvaluation(game, self)

    // Ironbotos plays to overwhelm: the Control Points first (the enemy's most of all), into the fight, little caution, late Retreats
    val aggro = ironbotos.has(self) && HardEvaluation.ironCalm.has("all").not && HardEvaluation.ironCalm.has(self.short).not
    val riskW = aggro.?(HardEvaluation.ironRisk).|(HardEvaluation.riskW)
    val retreatAt = aggro.?(HardEvaluation.ironRetreat).|(HardEvaluation.retreatAt)
    val pointW = aggro.?(HardEvaluation.ironPoint).|(HardEvaluation.pointW)
    val offenseW = aggro.?(HardEvaluation.ironOffense).|(HardEvaluation.offenseW)

    // POINTS: what things are worth, 1 Manpower = 1 point

    val vpWorth = 4.0

    def costWorth(c : Cost) = c.mp * 1.0 + c.mun * 1.3 + c.fuel * 1.7

    // a unit: its cost, the VP the enemy gains when it is destroyed and the XP it gives
    def worth(u : Squad) : Double = {
        val c = u.utype.cost
        val base = costWorth(c) + bought.getOrElse(u, $[Bought]()).num * 1.5
        val special = (u.utype.tierBuilding > 0 || u.utype.retreatPoint).?~(6.0)
        base + special + vpWorth + 1
    }

    def perHealth(u : Squad) = worth(u) / max(1, maxHealth(u))

    // rounds left, roughly: a point taken now pays at the Supply Phase of this round and the next ones
    def roundsLeft : Double = {
        val mine = teamVP(team(self))
        val best = teams.indices.$./(teamVP).max
        val left = endVP - best
        val pace = max(3, setup./(e => income(e, VP)).sum / teams.num.toDouble)
        (left / pace).max(1.0).min(4.0)
    }

    // a Control Point's income each round, in points
    def pointWorth(h : Hex) : Double = Board.points.get(h).$.flatten./{
        case VP => vpWorth
        case Manpower => 1.0
        case Munitions => 1.3
        case Fuel => 1.7
        case _ => 0.0
    }.sum

    lazy val rounds = roundsLeft

    def isPoint(h : Hex) = Board.points.contains(h) && lostPoint(h).not

    def capturer(u : Squad) = (u.kind == Infantry) || u.kind == Emplacement || (u.utype.vehicle && captures(u))

    // what standing on h at the Supply Phase is worth to u: taking a free point, neutralizing an enemy one, guarding its own
    def pointValue(u : Squad, h : Hex) : Double = {
        if (isPoint(h).not)
            0.0
        else {
            val w = pointWorth(h)
            control.get(h) match {
                case Some(e) if foe(e, self).not =>
                    // guarding: only worth it with an enemy near enough to step on it
                    val near = enemies(self)./~(units).exists(e => pos.contains(e) && isPassenger(e).not && Board.distance(where(e), h) <= 2)
                    near.?~(w * 1.2)
                case Some(_) =>
                    // an enemy point: neutralizing it costs them its income, and next round it may be taken
                    w * (rounds.min(2.0)) + capturer(u).?~(w * 0.5)
                case None =>
                    capturer(u).?~(w * rounds + w)
            }
        }
    }

    // the points a unit should head for: free and enemy ones, the nearest and richest first; the side of the map with more points
    // near its Spawn Area counts double
    lazy val wanted : $[Hex] = Board.points.keys.$.%(isPoint).%(h => control.get(h).forall(e => foe(e, self)))

    lazy val homeSide : Map[Hex, Double] = {
        val spawn = Board.spawn(team(self))
        val enemy = Board.spawn((team(self) + 1) % max(2, teams.num))
        Board.points.keys.$./{ h =>
            val dm = spawn./(HardPaths.walk(h, _)).minOr(20)
            val de = enemy./(HardPaths.walk(h, _)).minOr(20)
            h -> ((dm < de).?(1.3).|((dm == de).?(1.0).|(0.75)))
        }.toMap
    }

    def approach(u : Squad, h : Hex) : Double = {
        if (capturer(u)) {
            // a steady pull for every hex nearer (a hyperbola left the far points no pull at all, so on the big maps the units
            // stayed at home): each point's worth, less a share for each hex to walk, less most of it when a mate is already there
            val k = HardEvaluation.approachK
            val l = wanted./{ p =>
                val claimed = HardEvaluation.on("claim") && claimedBy(p, u, HardPaths.walk(h, p))
                val enemy = aggro && control.get(p).exists(e => foe(e, self))
                val side = aggro.?(1.0).|(homeSide.getOrElse(p, 1.0))
                val w = pointWorth(p) * side * enemy.?(HardEvaluation.ironEnemy).|(1.0) * occupiedByMate(p, u).?(0.4).|(1.0) * claimed.?(0.5).|(1.0)
                w * (2.0 - k * HardPaths.walk(h, p)).max(0.1 * (1.0 / (1 + HardPaths.walk(h, p))))
            }
            l.maxOr(0.0)
        }
        else {
            // fighting units: toward the enemy, to within their range
            val es = enemies(self)./~(units).%(e => pos.contains(e) && isPassenger(e).not)
            val r = max(1, rangeOf(u))
            val d = es./(e => HardPaths.walk(h, where(e))).minOr(10)
            -(max(0, d - r)) * aggro.?(HardEvaluation.ironChase).|(0.8)
        }
    }

    // another capturer of its team is nearer to p, so it is likely to go there
    lazy val mateCapturers = setup.%(e => foe(e, self).not)./~(units).%(v => pos.contains(v) && isPassenger(v).not && capturer(v) && weaponTeam(v).not)
    // (a purchase's dummy, valued on a spawn hex, may be on the board when this is first worked out: it is never a mate)
    def claimedBy(p : Hex, u : Squad, d : Int) = mateCapturers.exists(v => v != u && pos.contains(v) && HardPaths.walk(where(v), p) < d)

    def occupiedByMate(p : Hex, u : Squad) = occupant(p).exists(x => x != u && foe(x.faction, self).not)

    // DAMAGE

    // the Defense Dice a target gets against dice from those hexes (resolveFull, without the rarer Commander abilities)
    def defenseDice(t : Squad, dice : $[Attack], from : $[Hex], splash : Boolean = false) : Int = {
        val h = where(t)
        val resisted = dice.count(a => (a.dmg == AI || a.dmg == AP) && Matrix.resist(t.kind, a.dmg).has(true))
        val others = from.distinct.%(_ != h)
        val cover =
            if (t.kind != Infantry || assaulting(t)) 0
            else if (inBuilding(h)) (others.%(x => sameBuilding(x, h).not).any || splash).??(staticCover(t, $))
            else if (splash) 0
            else staticCover(t, others)
        val frontal = (t.kind == HeavyVehicle && dice.exists(_.dmg == AP) && others.exists(x => inArc(t, x))).??(2)
        val hull = hullDown.contains(t).??(2)
        resisted + cover + frontal + hull + defenseOf(t)
    }

    def damageOf(t : Squad, dice : $[Attack], from : $[Hex], splash : Boolean = false) : Map[Int, Double] = {
        val d = dice.%(a => Matrix.resist(t.kind, a.dmg).any)
        val plain = d.count(a => a.dmg == AI || a.dmg == AP)
        val he = d.count(_.dmg == HE)
        val flame = d.count(_.dmg == Flame)
        HardOdds.damage(plain, he, Matrix.resist(t.kind, HE).has(true), flame, defenseDice(t, d, from, splash), second)
    }

    // the worth of a distribution of damage on t: its health lost and, if destroyed, the rest of it
    def damageWorth(t : Squad, d : Map[Int, Double]) : Double = {
        val hp = health.getOrElse(t, maxHealth(t))
        d.map { case (k, p) => p * (min(k, hp) * perHealth(t) * 0.5 + (k >= hp).?~(worth(t))) }.sum
    }

    // with u standing on h (and facing e, set up or not), what is run
    def at[T](u : Squad, h : Hex, face : |[Int] = None, up : |[Boolean] = None)(body : => T) : T = {
        val p = pos
        val fa = facing
        val su = setUp
        val us = used
        pos += u -> h
        face.foreach(e => facing += u -> e)
        up.foreach(b => setUp = b.?(setUp + u).|(setUp - u))
        if (phase != "Damage")
            used = Map()
        try body finally {
            pos = p
            facing = fa
            setUp = su
            used = us
        }
    }

    def enemyUnits = enemies(self)./~(units).%(e => pos.contains(e) && isPassenger(e).not && retreating.contains(e).not)

    def readyToFire(e : Squad) = (setsUp(e).not || setUp.contains(e)) && pinned.contains(e).not && noFire.contains(e).not

    // the damage u would take where it stands (once moved there), and the chance it is destroyed
    def incoming(u : Squad) : (Double, Double) = {
        val hp = health.getOrElse(u, maxHealth(u))
        val h = where(u)
        var dice = $[Attack]()
        var from = $[Hex]()
        var potential = 0.0
        enemyUnits.foreach { e =>
            val d = diceOnFull(e, u)
            if (d.any) {
                if (readyToFire(e)) {
                    dice ++= d
                    from :+= where(e)
                }
                else
                    potential += HardOdds.expected(damageOf(u, d, $(where(e)))) * 0.5
            }
            else
            if (setsUp(e).not && HardPaths.walk(where(e), h) <= rangeOf(e) + 2 && e.kind != Emplacement) {
                // it may move into range before the Damage Phase
                val raw = attacksOf(e).%(a => Matrix.resist(u.kind, a.dmg).any)
                if (raw.any)
                    potential += HardOdds.expected(damageOf(u, raw, $(where(e)))) * HardEvaluation.potentialW
            }
        }
        val d = dice.any.?(damageOf(u, dice, from)).|(Map(0 -> 1.0))
        (HardOdds.expected(d) * 0.75 + potential, HardOdds.atLeast(d, hp) * 0.75)
    }

    def riskCost(u : Squad) : Double = {
        val (dmg, kill) = incoming(u)
        dmg * perHealth(u) * 0.6 + kill * worth(u)
    }

    // the best damage u could deal from where it stands; with "focus", what its dice add to its team's other units' dice on
    // that target, so units gather where their fire together can destroy a unit
    def offense(u : Squad) : Double = {
        if (setsUp(u) && setUp.contains(u).not)
            0.0
        else
            enemyUnits./{ t =>
                val d = diceOnFull(u, t)
                d.any.?~{
                    val dmg = if (HardEvaluation.on("focus")) {
                        val (md, mf) = mateFire(u, t)
                        damageWorth(t, damageOf(t, md ++ d, mf :+ where(u))) - md.any.?~(damageWorth(t, damageOf(t, md, mf)))
                    }
                    else
                        damageWorth(t, damageOf(t, d, $(where(u))))
                    dmg + (u.utype.machineGun && t.kind == Infantry && inBuilding(where(t)).not).?~(pinWorth(t))
                }
            }.maxOr(0.0)
    }

    // the dice the team's other units can put on t from where they stand, and from where
    private var mateFireCache = Map[(Squad, Squad), ($[Attack], $[Hex])]()
    def mateFire(u : Squad, t : Squad) : ($[Attack], $[Hex]) = mateFireCache.getOrElse((u, t), {
        val ms = setup.%(e => foe(e, self).not)./~(units).%(m => m != u && pos.contains(m) && isPassenger(m).not && readyToFire(m) && retreating.contains(m).not)
        var dice = $[Attack]()
        var from = $[Hex]()
        ms.foreach { m =>
            val d = diceOnFull(m, t)
            if (d.any) {
                dice ++= d
                from :+= where(m)
            }
        }
        val r = (dice, from)
        mateFireCache += (u, t) -> r
        r
    })

    // pinning an Infantry unit: it doesn't fire, neutralize or capture this round
    def pinWorth(t : Squad) : Double = (pinned.contains(t) || escorted(t)).?(0.0).|(2.0 + isPoint(where(t)).?~(pointWorth(where(t)) * 1.5) + attacksOf(t).num * 1.5)

    // a unit standing on h: what it is worth there
    def placeScore(u : Squad, h : Hex, face : |[Int] = None, up : |[Boolean] = None) : Double = at(u, h, face, up) {
        pointValue(u, h) * pointW + offense(u) * offenseW - riskCost(u) * riskW + approach(u, h)
    }

    // the Overwatch of the enemy's set-up machine guns on a path (one damage each, certain)
    def overwatchCost(u : Squad, path : $[Hex]) : Double = {
        if (full.not || u.kind != Infantry || escorted(u))
            0.0
        else {
            val mgs = enemyUnits.%(m => m.utype.machineGun && setUp.contains(m))
            var hp = health.getOrElse(u, maxHealth(u))
            var cost = 0.0
            path.foreach { h =>
                val n = at(u, h)(mgs.count(m => covers(m, h) && spottedIn(m.faction, u, h)))
                if (hp > 0 && n > 0) {
                    cost += min(n, hp) * perHealth(u)
                    if (n >= hp)
                        cost += worth(u)
                    hp -= n
                }
            }
            cost
        }
    }

    val cpWorth = HardEvaluation.cpW

    def moveValue(u : Squad, path : $[Hex], face : |[Int] = None) : Double = {
        val now = placeScore(u, where(u))
        val then = placeScore(u, path.last, face)
        then - now - overwatchCost(u, path) - path.num * cpWorth
    }

    // PURCHASES

    def enemyKinds : $[Kind] = enemyUnits./(_.kind)

    // how well a unit type fights the enemy's units as they are (expected damage a round, against each, valued)
    def typeFight(t : UnitType) : Double = {
        val es = enemyUnits
        if (es.none)
            t.attacks.num * 1.5
        else
            es./{ e =>
                val d = t.attacks.%(a => Matrix.resist(e.kind, a.dmg).any)
                val hv = d.count(a => a.dmg == AI || a.dmg == AP) + d.count(_.dmg == HE) * (second.?(5.0 / 6).|(1.0)) + d.count(_.dmg == Flame)
                val resisted = d.count(a => Matrix.resist(e.kind, a.dmg).has(true))
                val cover = (e.kind == Infantry && inBuilding(where(e))).??(3) + (e.kind == Infantry && inBuilding(where(e)).not).??(1)
                val saved = (resisted + cover * d.any.??(1) + defenseOf(e)) * HardOdds.pSave(second)
                val dmg = max(0.0, hv - saved) + d.count(_.dmg == Flame) * 0.0
                // indirect HE against set-up machine guns and Infantry in Buildings
                val bonus = (e.utype.machineGun && setUp.contains(e) && t.attacks.exists(a => a.dmg == HE)).?~(1.0) + (e.kind == Infantry && inBuilding(where(e)) && t.attacks.exists(a => a.dmg == HE || a.dmg == Flame)).?~(0.8)
                (dmg + bonus) * perHealth(e)
            }.sum / es.num * 3
    }

    def typeValue(t : UnitType) : Double = {
        val mine = units(self)
        val fight = typeFight(t) * (1.0 + (t.range - 2).max(0) * 0.15) + t.health * 0.8
        // enough units that capture to go for half the points (Road to Moscow's twelve want six)
        val capturers = mine.count(u => capturer(u) && weaponTeam(u).not)
        val wantCap = max(3, (Board.points.size + 1) / 2)
        val takes = capturer(Squad(self, t, 9999)) && t.weaponTeam.not
        val needCapture = takes.?~(5.0 * max(0, wantCap - capturers) + 1.0)
        val same = mine.count(_.utype == t)
        val dup = same * 2.5 + (t.weaponTeam && mine.count(u => weaponTeam(u)) >= 2).?~(6.0)
        // anti-tank when the enemy has vehicles and we have little AP
        val enemyVehicles = enemyUnits.count(_.utype.vehicle)
        val myAP = mine./(u => attacksOf(u).count(_.dmg == AP)).sum
        val at = (enemyVehicles > 0 && myAP < enemyVehicles * 2 && t.attacks.exists(_.dmg == AP)).?~(4.0 * enemyVehicles / (1 + myAP))
        val mgs = enemyUnits.count(e => e.utype.machineGun)
        val antiMG = (mgs > 0 && t.attacks.exists(a => a.dmg == HE && a.indirect)).?~(3.0 * mgs)
        fight + needCapture + at + antiMG - dup
    }

    // what an upgrade adds, against the enemy's units as they are
    def upgradeWorth(u : Squad, e : Effect) : Double = {
        val vehicles = enemyUnits.count(_.utype.vehicle)
        val infantry = enemyUnits.count(_.kind == Infantry)
        val all = max(1, enemyUnits.num)
        def attack(a : Attack) = a.dmg match {
            case AP => 1.0 + 3.0 * vehicles / all
            case AI => 1.0 + 3.0 * infantry / all
            case HE | Flame => 2.5
            case _ => 1.5
        }
        e match {
            case AddAttack(a) => attack(a)
            case AddAttacks(a) => attack(a) * 2
            case HealthUp => perHealth(u) * 0.6
            case HealthTwo | BredaUp => perHealth(u) * 1.2
            case HealthNoSlow => perHealth(u) * 0.6 + 1.0
            case DefenseUp => perHealth(u) * 0.5
            case SplashUp => 1.5
            case RangeUp | SightRangeUp | GurkhaRecon => 1.5
            case Camouflage => 1.0
            case SpeedUp | RemoveSlow => 0.5
            case ReinforceUp => 0.5
            case _ => 0.0
        }
    }

    // keep resources for the next tier once there are enough units to hold the map
    def savingForTier(c : Cost) : Boolean = self.tier < 3 && self.base != OKW && units(self).num >= 4 && unlockable(self).none && {
        val tc = tierCost(self, self.tier + 1)
        val after = (self.stock(Manpower) - c.mp, self.stock(Munitions) - c.mun, self.stock(Fuel) - c.fuel)
        val short = max(0, tc.mp - self.stock(Manpower)) + max(0, tc.mun - self.stock(Munitions)) + max(0, tc.fuel - self.stock(Fuel))
        short <= 4 && (after._1 < tc.mp || after._2 < tc.mun || after._3 < tc.fuel)
    }

    // a dummy of type t on h, to value a spawn hex
    def spawnScore(t : UnitType, h : Hex) : Double = {
        val u = Squad(self, t, 9999)
        val hp = health
        health += u -> t.health
        try at(u, h)(approach(u, h) * 0.5 - riskCost(u) * 0.5) finally { health = hp }
    }

    // THE DAMAGE PHASE

    // the worth of adding dice to what is already assigned to t
    def assignValue(u : Squad, t : Squad, dice : $[Attack]) : Double = {
        val before = assignments.%(_.target == t)
        val oldDice = before./~(_.dice)
        val from = before./(a => where(a.attacker))
        val was = oldDice.any.?~(damageWorth(t, damageOf(t, oldDice, from)))
        val now = damageWorth(t, damageOf(t, oldDice ++ dice, from :+ where(u)))
        now - was
    }

    def eval(a : Action) : |[Double] = {
        val off = HardEvaluation.off
        val kind = a.unwrap match {
            case _ : MoveAction | _ : LongMoveAction | _ : HeavyMoveAction | _ : BlitzMoveAction | _ : EndTurnAction => "move"
            case _ : SetUpAction | _ : SetUpFacingAction | _ : PackUpAction | _ : SandbagsAction | _ : AssaultAction | _ : EmbarkAction | _ : DisembarkAction => "stance"
            case _ : RetreatAction | _ : FinalRetreatAction | _ : RetreatDoneAction => "retreat"
            case _ : TargetAction | _ : StrafeAction | _ : NoStrafeAction | _ : SplashAction | _ : ShotAction | _ : HoldFireAction => "fire"
            case _ : SpawnAction | _ : UnlockAction | _ : ConvertAction | _ : UpgradeAction | _ : PassAction => "buy"
            case _ => "other"
        }
        if (off.contains(kind)) None else eval0(a)
    }

    def eval0(a : Action) : |[Double] = a.unwrap match {
        case MoveAction(_, u, p, _) => Some(moveValue(u, p))
        case LongMoveAction(_, u, p, _) => Some(moveValue(u, p))
        case HeavyMoveAction(_, u, p, e, _) => Some(moveValue(u, p, Some(e)))
        case BlitzMoveAction(_, u, p, _) => Some(moveValue(u, p) + p.num * cpWorth - 1.0)
        case EndTurnAction(_, _) => Some(0.0)

        case SetUpAction(_, u, _) =>
            Some(placeScore(u, where(u), None, Some(true)) - placeScore(u, where(u)) - cpWorth)
        case SetUpFacingAction(_, u, e, _) =>
            Some(placeScore(u, where(u), Some(e), Some(true)) - placeScore(u, where(u)) - cpWorth)
        case PackUpAction(_, u, _) =>
            // packed up, it can move toward the enemy next
            val fire = offense(u)
            val bestMove = Board.neighbors(where(u)).%(n => mayEnd(u, n))./(n => at(u, n, None, Some(false))(approach(u, n) - riskCost(u))).maxOr(-99.0)
            Some((fire <= 0.5).?~(bestMove - at(u, where(u), None, Some(false))(approach(u, where(u)) - riskCost(u))) - (fire > 0.5).?~(fire + 5) - cpWorth)

        case SandbagsAction(_, u, e, _) =>
            val h = where(u)
            val before = riskCost(u)
            val old = sandbags
            sandbags += h -> (sandbags.getOrElse(h, Set[Int]()) ++ Sandbags.edges(e))
            val after = try riskCost(u) finally { sandbags = old }
            Some((before - after) * 1.5 + isPoint(h).?~(1.0) - cpWorth)

        case AssaultAction(_, u, h, e, _) =>
            occupant(h) match {
                case Some(d) =>
                    // an Assault: both units fight at range 0 this Damage Phase; worth it against a weak defender, risky else
                    val mine = attacksOf(u).%(x => Matrix.resist(d.kind, x.dmg).any)
                    val theirs = attacksOf(d).%(x => Matrix.resist(u.kind, x.dmg).any)
                    val gain = at(u, h)(damageWorth(d, damageOf(d, mine, $(h))))
                    val loss = at(u, h)(damageWorth(u, damageOf(u, theirs, $(h))))
                    Some(gain - loss * aggro.?(0.7).|(1.2) + isPoint(h).?~(pointWorth(h)) - cpWorth - 3.0 + aggro.?~(HardEvaluation.ironAssault))
                case None => None
            }

        case RetreatAction(_, u, _, end, _) =>
            val (dmg, kill) = incoming(u)
            val stay = placeScore(u, where(u))
            val go = at(u, end)(approach(u, end) - 0.2 * riskCost(u))
            // a unit likely lost is better saved, unless it holds a point
            Some((kill > retreatAt).?(kill * worth(u) + go - stay * 0.3 - 4).|(-20.0))
        case FinalRetreatAction(_, u, _, e, _) =>
            if (retreating.contains(u))
                Some(10.0 - Board.distance(e, where(u)))
            else {
                val (dmg, kill) = incoming(u)
                Some((kill > aggro.?(retreatAt).|(0.4)).?(kill * worth(u) - pointValue(u, where(u)) - 4).|(-20.0))
            }
        case RetreatDoneAction(_, _) => Some(0.0)

        case EmbarkAction(_, u, v, _, _) => Some(-3.0)
        case DisembarkAction(_, u, h, _) => Some(moveValue(u, $(h)) + 2)

        // Damage Phase
        case TargetAction(_, u, t, d, step, _) =>
            val pin = (step == 1 && u.utype.machineGun).?~(pinWorth(t))
            val cost = (u.kind == Plane && d == u.utype.alt).?~(3 * 1.3) + (u.utype == Firefly && d.num == 3 && d.forall(_.dmg == HE)).?~(2 * 1.3) + (has(u, ObserverUp) && d.forall(_ == UnitType.heIndirect)).?~(3 * 1.3)
            Some(assignValue(u, t, d) + pin - cost + 0.5)
        case StrafeAction(_, u, t, d, _, _) => Some(assignValue(u, t, d) + 0.5)
        case NoStrafeAction(_, _, _, _) => Some(0.0)
        case SplashAction(_, u, h, n, _, _) =>
            val dice = n.times(UnitType.he)
            val hit = splashed(u, h)./{ t =>
                val w = damageWorth(t, damageOf(t, dice, $(where(u)), true))
                foe(t.faction, self).?(w).|(-w * 1.5)
            }.sum
            Some(hit)
        case ShotAction(_, u, h, d, _, _) =>
            // firing at a Building or defenses: only when it shelters an enemy or blocks the way
            Some(standing(h).exists(t => foe(t.faction, self)).?(1.0).|(-2.0))
        case HoldFireAction(_, _, _, _) => Some(0.0)

        // Supply Phase
        case SpawnAction(_, t, h) =>
            val c = spawnCost(self, t, h)
            val n = units(self).num
            // stronger units are worth their price against bots and people alike: resources left at the end score nothing
            val v = typeValue(t) + t.tier * HardEvaluation.tierW + t.vehicle.?~(2.0) - costWorth(c) * HardEvaluation.costW + spawnScore(t, h)
            // the OKW's truck for the next Tier Building, the British Infantry Sections that build the Emplacements
            val special = (t == SWSTruck).?~((self.tier < 3 && units(self).exists(_.utype == SWSTruck).not && n >= 3).?(8.0).|(-10.0)) +
                (t == InfantrySection && units(self).count(_.utype == InfantrySection) < 2).?~(6.0)
            Some(v + special + 4 - savingForTier(c).?~(12.0))
        case UnlockAction(_, t) =>
            Some((units(self).num >= 3 || round >= 3).?(30.0).|(4.0))
        case ConvertAction(_, t, v) =>
            Some((units(self).num >= 3).?(28.0).|(4.0))
        case UpgradeAction(_, u, i, e) =>
            val (dmg, kill) = incoming(u)
            Some(6.0 + u.utype.tier * 2 + health.getOrElse(u, 0) * 0.5 - kill * 8 + HardEvaluation.on("upg").?~(upgradeWorth(u, e) * (1 - kill)))
        case PassAction(_) => Some(0.0)
        // Ironbotos' free Infantry squad
        case IronFreeSpawnAction(_, t, h, _) => Some(typeValue(t) + spawnScore(t, h))
        // and its free Speed Die
        case IronSpeedPickAction(_, u, _) =>
            val (dmg, kill) = incoming(u)
            Some(u.utype.tier * 2 + health.getOrElse(u, 0) * 0.5 - kill * 8 + upgradeWorth(u, SpeedUp) * (1 - kill))

        case _ => None
    }
}
