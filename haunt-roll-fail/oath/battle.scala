package oath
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
import oath.elem._
import oath.Powers.f2p

// CAMPAIGN (7.3) with battle plans (9.5): the steps from the pools to the remaining battle plans

class BattleState(val c : Campaign) {
    var attack = 0                          // dice in the attack pool
    var defense = 0                         // dice in the defense pool
    var used = $[(Faction, Card)]()
    var attackerIgnoresSkulls = false
    var ignoreHollow = false                // Rusting Ray: the attacker's hollow swords count for nothing
    var ignoreSingleShields = false
    var ignoreSkullFaces = false            // War Tortoise against the attacker
    var ignoreDoubleShields = false         // War Tortoise against the defender
    var double = false
    var half = false
    var zealots = false
    var weeping = false
    var defenderWins = false
    var noSacrifice = false
    var noKill = Set[Faction]()
    var killAll = Set[Faction]()
    var noOtherPlans = Set[Faction]()
    var noPlans = Set[Faction]()
    var bandits = false
    var attackerWon = false
    var killed = 0                          // enemy warbands the attacker killed
}

case class PlansAction(c : Campaign, attacker : Boolean) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Battle.plans(c, attacker)
}
case class UsePlanAction(self : Faction, c : Campaign, p : Card, attacker : Boolean) extends BaseAction("Battle plans", Break, (g : Game) => Battle.status(g))(p, (g : Game) => Battle.planCost(self, p)(g)) with ViewCardKey with SelfPerform {
    def card = p
    def perform(soft : Void)(implicit g : Game) = Battle.usePlan(self, c, p, attacker)
}
case class PlansDoneAction(self : Faction, c : Campaign, attacker : Boolean) extends BaseAction(None)("Done with battle plans".hl) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = if (attacker) PlansAction(c, false) else Battle.roll(c)
}
case class CampaignGoAction(self : Faction, c : Campaign) extends BaseAction(None)("Attack".hl) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Battle.go(self, c)
}
case class AttackRolledAction(c : Campaign, rolled : $[AttackFace]) extends RolledAction[AttackFace] with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Battle.attackResult(c, rolled)
}
case class SacrificeAction(self : Faction, c : Campaign, attack : Int, n : Int) extends BaseAction("Attack", attack.hl, Break, "Sacrifice warbands, one more attack each")((n == 0).?("None").|(n.hl ~ " (attack " ~ (attack + n).hl ~ ")")) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Battle.sacrifice(self, c, attack, n)
}
case class DefendAction(c : Campaign, attack : Int) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Battle.defend(c, attack)
}
case class DefenseRolledAction(c : Campaign, attack : Int, rolled : $[DefenseFace]) extends RolledAction[DefenseFace] with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Battle.defenseResult(c, attack, rolled)
}
case class OccupyAskAction(c : Campaign) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Battle.occupyAsk(c)
}
case class OccupyAction(self : Faction, c : Campaign, s : Card, n : Int) extends BaseAction("Conquest", Break, "Place your warbands on", s)((n == 0).?("None").|(n.hl ~ " warband" ~ (n > 1).??("s"))) with ViewCardKey with SelfPerform {
    def card = s
    def perform(soft : Void)(implicit g : Game) = {
        if (n > 0) {
            g.states(self).board -= n
            g.troops += s -> Troop(Some(self), n)
            g.log(self, "took", s, "with", n.hl, "warband" + (n > 1).??("s"))
        }
        else
            g.troops += s -> Troop(None, 0)
        OccupyAskAction(c)
    }
}
case class RaidSpoilsAction(c : Campaign) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Battle.raidSpoils(c)
}
case class ExileAction(self : Faction, victim : Faction, site : Card) extends BaseAction("Raid", Break, "Place", victim, "pawn at")(site) with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = {
        g.movePawn(victim, site)
        g.log(self, "placed", victim.elem ~ "'s", "pawn at", site)
        PlansEndAction(g.battle.get)
    }
}
case class PlansEndAction(c : Campaign) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = Battle.plansEnd(c)
}
case class CampaignEndAction(c : Campaign) extends ForcedAction with SelfPerform {
    def perform(soft : Void)(implicit g : Game) = {
        g.battle = None
        g.bs = None
        // Herald: another player's campaign against a player gives its holder a favor, from the fullest bank (a reading)
        if (c.defender.any)
            g.factions.but(c.attacker).%(e => Powers.hasAdviser(e, C.herald)).foreach { e =>
                val b = Suit.all.maxBy(g.banks.getOrElse(_, 0))
                if (g.banks.getOrElse(b, 0) > 0) {
                    g.banks += b -> (g.banks(b) - 1)
                    g.states(e).favor += 1
                    g.log(e, "gained a favor from the", b, "bank with", C.herald)
                }
            }
        g.checkOathkeeper()
        ActAction(c.attacker)
    }
}

object Battle {
    def status(g : Game) : Elem = g.bs./(b => "Attack pool " ~ b.attack.hl ~ ", defense pool " ~ b.defense.hl).|(Empty)

    def extraSecret(f : Faction, c : Campaign)(implicit g : Game) = enemyOf(f, c).exists(e => Powers.hasAdviser(e, C.gleamingArmor)).??(1)
    def extraBurn(f : Faction, c : Campaign)(implicit g : Game) = enemyOf(f, c).exists(e => Powers.hasAdviser(e, C.insectSwarm)).??(1)

    def planCost(f : Faction, p : Card)(implicit g : Game) : Elem = Powers.costElem(p)

    def enemyOf(f : Faction, c : Campaign) : |[Faction] = (f == c.attacker).?(c.defender).|(Some(c.attacker))

    def side(attacker : Boolean, p : Card) : Boolean = {
        // red: the attacker's, blue: the defender's, gradient: either (read off the cards)
        val defense = $(C.extraProvisions, C.wrestlers, C.bearTraps, C.keep, C.shieldWall, C.walledGarden, C.stormCaller, C.hospital, C.fearsomeShield,
            C.heartsAndMinds, C.peaceEnvoy, C.billowingFog, C.travelingDoctor, C.weepingBanner, C.spiralDungeons, C.mountedPatrol, C.rustingRay)
        val attack = $(C.fireTalkers, C.kindredWarriors, C.rangers, C.crackingGround, C.disgracedCaptain, C.bookBurning, C.zealots, C.saltTheEarth,
            C.scouts, C.specialist, C.encirclement, C.relicHunter, C.lancers, C.mercenaries, C.secondWind, C.blackSword, C.bagOfSiegeworks,
            C.banditStandard, C.spiralCastle, C.horseArchers, C.theGreatLevy)
        if (defense.has(p)) attacker.not
        else if (attack.has(p)) attacker
        else true
    }

    // the battle plans a player rules (9.5.1), and facedown advisers they may play faceup for them
    def plansOf(f : Faction, c : Campaign, attacker : Boolean)(implicit g : Game) : $[Card] = {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        if (b.noPlans.contains(f) || b.noOtherPlans.contains(f))
            return $
        val ruledCards = ruled(f)./~(denizensAt) ++ f.advisers.%(a => f.faceup.contains(a) || a.info.restriction != "site") ++ f.relics.%(f.relicsUp.contains) ++
            Powers.holdsRelic(f, C.banditCrown).??(c.defender.any.??(slots.%(bandited)./~(denizensAt)))
        val enemy = enemyOf(f, c)
        ruledCards.distinct.%(_.info.battlePlan).%(p => b.used.exists(_._2 == p).not).%(p => side(attacker, p)).%{ p =>
            enemy.forall { e =>
                (Powers.hasAdviser(e, C.trueNames) && e.faceupAdvisers.exists(a => a.suit.any && a.suit == p.suit)).not &&
                (Powers.hasAdviser(e, C.beastTamer) && (p.suit.has(Beast) || p.suit.has(Nomad))).not
            }
        }.%(p => planUsable(f, c, p, attacker)).%(p => Powers.canPay(f, p, extraSecret(f, c), true) && f.secrets >= Powers.secretCost(p) + Powers.burnSecretCost(p) + extraSecret(f, c) && f.favor >= Powers.favorCost(p) + Powers.burnFavorCost(p) + extraBurn(f, c))
    }

    def planUsable(f : Faction, c : Campaign, p : Card, attacker : Boolean)(implicit g : Game) : Boolean = {
        import g.{implicitGame => _, faction2player => _, _}
        val e = enemyOf(f, c)
        p match {
            case C.fireTalkers | C.rustingRay => Powers.hasDarkest(f)
            case C.disgracedCaptain => c.defender.exists(d => (ruled(d)./~(denizensAt) ++ d.faceupAdvisers).exists(_.suit.has(Order)))
            case C.crackedSage => e.exists(_.faceupAdvisers.exists(_.suit.has(Arcane)))
            case C.rivalKhan => e.exists(_.faceupAdvisers.exists(_.suit.has(Nomad)))
            case C.encirclement => force(c, true) > force(c, false)
            case C.peaceEnvoy => e.exists(_.pawn == f.pawn)
            case C.walledGarden => g.siteOf(p).exists(c.sites.has)
            case C.banditStandard => c.sites.forall(bandited(_).not)
            case C.bagOfSiegeworks => c.raid.not
            case C.bookBurning | C.saltTheEarth => true
            case C.relicHunter | C.martialCulture | C.theGrandScepter | C.wildMounts | C.secondWind => false
            case C.keep | C.spiralCastle => c.raid
            case C.wrestlers => force(c, false) > 0
            case _ => true
        }
    }

    def force(c : Campaign, attacker : Boolean)(implicit g : Game) : Int = {
        import g.{implicitGame => _, faction2player => _, _}
        if (attacker) c.attacker.board
        else c.raid.?(c.defender./(_.board).|(0)).|(c.sites./(warbandsAt).sum)
    }

    def go(f : Faction, c : Campaign)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        if (c.free.not)
            spend(f, 2)
        else
            f.acted += 1
        battle = Some(c)
        val b = new BattleState(c)
        bs = Some(b)
        val who = c.defender./(_.elem).|("the bandits".txt)
        if (c.raid)
            log(f, "raided", who, c.loot.any.?("for"), c.loot./(_.elem).comma)
        else
            log(f, "campaigned against", who, "for", c.sites./(_.elem).comma)

        // 7.3.2: the pools
        val title = c.defender.%(oathkeeper.has)./(_ => usurper.?(2).|(1)).|(0)
        val sealing = c.defender.%(d => Powers.hasAdviser(d, C.sealingWard))./(_ => c.loot.count { case LootRelic(_) => true ; case _ => false }).|(0)
        b.attack = f.board
        // the Ramparts: +1 (Cracked) or +2 (Towering) when their site is targeted, the Towering one also when its ruler's pawn is there
        val ramparts = g.slots./{ t =>
            val ds = g.denizensAt(t)
            val targeted = c.sites.has(t)
            val home = c.defender.exists(d => g.ruler(t).has(d) && g.states(d).pawn == t)
            ds.has(C.toweringRampart).??((targeted || home).??(2)) + ds.has(C.crackedRampart).??(targeted.??(1))
        }.sum
        if (ramparts > 0) log("The ramparts added", ramparts.hl, "defense di" + (ramparts > 1).?("ce").|("e"))
        b.defense = c.raid.?(2 + c.loot./{
            case LootRelic(r) => r.info.defense
            case LootBanner(bn) => bn.card.info.defense
        }.sum).|(c.sites./(_.info.defense).sum) + title + sealing + ramparts
        if (title > 0) log("The", "Oathkeeper".styled(styles.title), "title added", title.hl, "defense di" + (title > 1).?("ce").|("e"))

        // Marsh Spirit: no battle plans for players targeting its site; Vow of Peace: no sacrifices against its holder
        if (c.sites.exists(s => denizensAt(s).has(C.marshSpirit)))
            b.noPlans += f
        if (c.defender.exists(d => Powers.hasAdviser(d, C.vowOfPeace)))
            b.noSacrifice = true

        lastBattle = $
        PlansAction(c, true)
    }

    def plans(c : Campaign, attacker : Boolean)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        val who = attacker.?(Some(c.attacker)).|(c.defender)
        who match {
            case Some(f) =>
                val l = plansOf(f, c, attacker)
                if (l.none)
                    attacker.?(Force(PlansAction(c, false))).|(roll(c))
                else
                    Ask(f).each(l)(p => UsePlanAction(f, c, p, attacker)).add(PlansDoneAction(f, c, attacker))
            case None =>
                // the bandits use the battle plans they rule that cost no favor or secrets (7.3.3)
                if (b.bandits.not) {
                    b.bandits = true
                    c.sites./~(denizensAt).%(_.info.battlePlan).%(_.info.cost.isEmpty).%(p => side(false, p)).foreach { p =>
                        if (planUsableByBandits(c, p)) {
                            log("The bandits used", p)
                            effect(None, c, p, false)
                            b.used :+= (null, p)
                        }
                    }
                }
                roll(c)
        }
    }

    def planUsableByBandits(c : Campaign, p : Card)(implicit g : Game) = p match {
        case C.walledGarden => g.siteOf(p).exists(c.sites.has)
        case C.wrestlers | C.peaceEnvoy | C.keep | C.hospital => false
        case _ => true
    }

    def usePlan(f : Faction, c : Campaign, p : Card, attacker : Boolean)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        if (f.advisers.has(p) && f.faceup.contains(p).not) {
            f.faceup += p
            playedFaceup :+= p
            log(f, "played", p, "faceup")
        }
        Powers.pay(f, p)
        val es = extraSecret(f, c)
        val eb = extraBurn(f, c)
        if (es > 0) { f.secrets -= es ; f.secretsDown += es }
        if (eb > 0) burnFavor(f, eb)
        b.used :+= (f, p)
        log(f, "used", p)
        effect(Some(f), c, p, attacker)
        PlansAction(c, attacker)
    }

    def addAttack(n : Int)(implicit g : Game) {
        val b = g.bs.get
        b.attack += n
    }

    def removeAttack(n : Int)(implicit g : Game) {
        val b = g.bs.get
        1.to(n).foreach { _ =>
            if (b.attack > 0) b.attack -= 1
            else b.defense += 1
        }
    }

    // "±N attack dice": the attacker adds, the defender removes
    def pm(attacker : Boolean, n : Int)(implicit g : Game) {
        if (attacker) addAttack(n) else removeAttack(n)
    }

    def effect(by : |[Faction], c : Campaign, p : Card, attacker : Boolean)(implicit g : Game) {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        val f = by.|(null)
        val enemy = by.flatMap(enemyOf(_, c))
        def enemyHas(s : Suit) = enemy.exists(_.faceupAdvisers.exists(_.suit.has(s)))
        def enemyPF = enemy.exists(holds(_, PeoplesFavor))
        p match {
            case C.fireTalkers | C.mercenaries | C.horseArchers => pm(attacker, 3)
            case C.kindredWarriors =>
                if (attacker) b.attackerIgnoresSkulls = true
                pm(attacker, by./(f => Suit.all.%(s => (ruled(f)./~(denizensAt) ++ f.faceupAdvisers).exists(_.suit.has(s))).num - 1).|(0).max(0))
            case C.rangers =>
                b.attackerIgnoresSkulls = true
                if (b.defense >= 4) addAttack(2)
            case C.natureWorship => pm(attacker, by./(Powers.suitCount(_, Beast)).|(0))
            case C.crackingGround => pm(attacker, c.sites.num)
            case C.disgracedCaptain => addAttack(4)
            case C.crackedSage | C.rivalKhan | C.brassArmy => pm(attacker, 4)
            case C.villageConstable => if (enemyPF.not) pm(attacker, 2)
            case C.theGreatLevy =>
                if (enemyPF.not) {
                    pm(attacker, 3)
                    if (attacker) b.attackerIgnoresSkulls = true
                }
            case C.mountainGiant => pm(attacker, 3)
            case C.greatCrusade => pm(attacker, by./(f => (ruled(f)./~(denizensAt) ++ f.faceupAdvisers).count(_.suit.has(Nomad))).|(0))
            case C.longbows => pm(attacker, 1)
            case C.codeOfHonor =>
                pm(attacker, 2)
                by.foreach(f => b.noOtherPlans += f)
            case C.encirclement => pm(attacker, 2)
            case C.blackSword => addAttack(5)
            case C.banditStandard => addAttack(slots.%(s => regionOf(s) == region(c.attacker)).%(bandited)./(warbandsAt).sum)
            case C.extraProvisions | C.stormCaller | C.fearsomeShield => b.defense += 2
            case C.shieldWall =>
                b.defense += 2
                by.foreach(f => b.killAll += f)
            case C.wrestlers =>
                b.defense += 1
                if (c.raid) c.defender.foreach(_.board -= 1)
                else c.sites.find(warbandsAt(_) > 0).foreach(s => Powers.kill(ChooseSite(s)))
            case C.walledGarden => b.defense += slots./~(denizensAt).count(_.suit.has(Beast))
            case C.bearTraps =>
                removeAttack(1)
                if (c.attacker.board > 0) {
                    c.attacker.board -= 1
                    log("A warband on", c.attacker.elem ~ "'s", "board was killed")
                }
            case C.specialist => c.defender.foreach(d => b.noPlans += d)
            case C.outriders => b.attackerIgnoresSkulls = true
            case C.rustingRay => b.ignoreHollow = true
            case C.rainBoots | C.bagOfSiegeworks => b.ignoreSingleShields = true
            case C.warTortoise => if (attacker) b.ignoreDoubleShields = true else b.ignoreSkullFaces = true
            case C.lancers => b.double = true
            case C.mountedPatrol => b.half = true
            case C.zealots => b.zealots = true
            case C.weepingBanner => b.weeping = true
            case C.billowingFog | C.travelingDoctor => by.foreach(f => b.noKill += f)
            case C.heartsAndMinds => b.defenderWins = true
            case C.peaceEnvoy =>
                by.foreach(f => b.noOtherPlans += f)
                enemy.foreach { e =>
                    val k = min(b.defense, f.favor)
                    f.favor -= k
                    e.favor += k
                    log(f, "gave", k.hl, "favor to", e)
                }
                b.defenderWins = true
                by.foreach(f => b.noKill += f)
                b.noKill += c.attacker
            case C.scouts =>
                by.foreach(f => Powers.gainSupply(f, 1))
            case C.warningSignals =>
                by.foreach { f =>
                    if (c.raid) {
                        ruled(f).foreach { s =>
                            val k = warbandsAt(s) - 1
                            if (k > 0) { troops += s -> Troop(Some(f), 1) ; f.board += k }
                        }
                    }
                    else c.sites.find(ruler(_).has(f)).foreach { s =>
                        troops += s -> Troop(Some(f), warbandsAt(s) + f.board)
                        f.board = 0
                    }
                }
            case _ =>
        }
        log(Battle.status(g))
    }

    def roll(c : Campaign)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        val n = b.half.?(b.attack / 2).|(b.attack)
        if (n > 0)
            Roll[AttackFace](1.to(n).$./(_ => Dice.attack), AttackRolledAction(c, _))
        else
            Battle.attackResult(c, $)
    }

    def attackResult(c : Campaign, l : $[AttackFace])(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        val f = c.attacker
        var attack = l.count(Sword) + (b.ignoreHollow.not).??(l.count(HollowSword) / 2)
        var killed = 0
        val skulls = l.count(Skull) * b.weeping.?(2).|(1)
        if (b.attackerIgnoresSkulls)
            attack += b.ignoreSkullFaces.?(0).|(2 * l.count(Skull))
        else
            1.to(skulls).foreach { i =>
                if (f.board > 0) {
                    f.board -= 1
                    killed += 1
                    if (i <= l.count(Skull) && b.ignoreSkullFaces.not)
                        attack += 2
                }
            }
        if (b.double)
            attack *= 2
        if (l.any)
            log(f, "rolled", Dice.show(l), "for", attack.hl, "attack", (killed > 0).?("(skulls killed " ~ killed.hl ~ " of their warbands)"))
        if (b.noSacrifice || b.defenderWins)
            Battle.sacrifice(f, c, attack, 0)
        else
            Ask(f).each(0.to(f.board).$)(n => SacrificeAction(f, c, attack, n))
    }

    def sacrifice(f : Faction, c : Campaign, attack : Int, n : Int)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        if (n > 0) {
            f.board -= n
            log(f, "sacrificed", n.hl, "warband" + (n > 1).??("s"))
        }
        val per = (b.zealots && force(c, false) > force(c, true) + n).?(3).|(1)
        DefendAction(c, attack + n * per)
    }

    def defend(c : Campaign, attack : Int)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        if (b.defense > 0 && b.defenderWins.not)
            Roll[DefenseFace](1.to(b.defense).$./(_ => Dice.defense), DefenseRolledAction(c, attack, _))
        else
            Battle.defenseResult(c, attack, $)
    }

    def shields(l : $[DefenseFace])(implicit g : Game) = {
        val b = g.bs.get
        val kept = l.%{
            case Shield => b.ignoreSingleShields.not
            case TwoShields => b.ignoreDoubleShields.not
            case _ => true
        }
        Dice.shields(kept)
    }

    def killWarbands(f : Faction, n : Int)(implicit g : Game) : Int = {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        if (b.noKill.contains(f)) 0
        else {
            val k = min(n, f.board)
            f.board -= k
            hospital(f, k)
            k
        }
    }

    // Hospital: warbands that would be killed go to its site, if its user still rules it
    def hospital(f : Faction, k : Int)(implicit g : Game) {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        if (k > 0 && b.used.exists(u => u._1 == f && u._2 == C.hospital))
            g.siteOf(C.hospital).%(s => ruler(s).has(f)).foreach { s =>
                troops += s -> Troop(Some(f), warbandsAt(s) + k)
                log(k.hl, "warbands went to the", C.hospital, "instead")
            }
    }

    def defenseResult(c : Campaign, attack : Int, l : $[DefenseFace])(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        val f = c.attacker
        val force = Battle.force(c, false)
        val shown = shields(l)
        val defense = shown + force
        val who = c.defender./(_.elem).|("the bandits".txt)
        if (l.any)
            log(who, "rolled", Dice.show(l), "for", shown.hl, "shields")
        log("Attack", attack.hl, "against defense", defense.hl, (force > 0).?("(" ~ force.hl ~ " warbands)"))

        if (attack > defense && b.defenderWins.not) {
            b.attackerWon = true
            log(f, "was victorious")
            c.defender match {
                case None =>
                    b.killed += c.sites./(warbandsAt).sum
                    c.sites.foreach { s => troops -= s }
                    log("The bandits at", c.sites./(_.elem).comma, "were killed")
                case Some(e) if c.raid =>
                    val k = if (b.killAll.contains(e)) e.board else e.board / 2
                    val d = killWarbands(e, k)
                    b.killed += d
                    if (d > 0) log(e, "lost", d.hl, "warband" + (d > 1).??("s"))
                case Some(e) =>
                    val all = b.killAll.contains(e)
                    val k = b.noKill.contains(e).?(0).|(all.?(force).|(force / 2))
                    var left = k
                    c.sites.sortBy(s => -warbandsAt(s)).foreach { s =>
                        val n = warbandsAt(s)
                        val d = min(left, n)
                        left -= d
                        e.board += n - d
                        troops -= s
                    }
                    b.killed += k
                    hospital(e, k)
                    log(e, "lost", k.hl, "warband" + (k != 1).??("s") + ", the rest went back to their board")
            }

            if (c.raid)
                RaidSpoilsAction(c)
            else
                OccupyAskAction(c)
        }
        else {
            log(who, c.defender.any.?("was").|("were"), "victorious")
            val all = b.killAll.contains(f)
            val k = killWarbands(f, all.?(f.board).|(f.board / 2))
            if (k > 0) log(f, "lost", k.hl, "warband" + (k > 1).??("s"))
            PlansEndAction(c)
        }
    }

    def occupyAsk(c : Campaign)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val f = c.attacker
        c.sites.%(warbandsAt(_) == 0).%(s => troops.contains(s).not).headOption match {
            case Some(s) if f.board > 0 =>
                Ask(f).each(0.to(f.board).$.reverse)(n => OccupyAction(f, c, s, n))
            case _ =>
                PlansEndAction(c)
        }
    }

    def raidSpoils(c : Campaign)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val f = c.attacker
        val e = c.defender.get
        c.loot.foreach {
            case LootRelic(r) =>
                takeRelic(f, e, r)
                log(f, "took", r)
            case LootBanner(bn) =>
                holder += bn -> f
                log(f, "took", bn)
                if (Powers.holdsRelic(e, C.secretTestament)) {
                    val v = bannerValue(bn)
                    if (bn == PeoplesFavor) e.favor += v else e.secrets += v
                    bannerValue += bn -> 0
                    log(e, "took what was on the", bn, "with the", C.secretTestament)
                }
                bannerCampaign(bn)
        }
        val down = e.facedownAdvisers ++ playedFaceup.%(e.advisers.has)
        if (down.any) {
            e.advisers = e.advisers.%!(down.has)
            e.faceup --= down
            discard(e, down.but(Cards.conspiracy))
            log(e, "discarded", down.num.hl, "facedown adviser" + (down.num > 1).??("s"))
        }
        val relics = e.relics.%!(e.relicsUp.contains)
        if (relics.any) {
            e.relics = e.relics.%(e.relicsUp.contains)
            log(e, "lost", relics.num.hl, "facedown relic" + (relics.num > 1).??("s"), "for the rest of the game")
        }
        val burn = e.favor / 2
        if (burn > 0) {
            burnFavor(e, burn, Some(f))
            log(e, "burned", burn.hl, "favor")
        }

        // Keep: the defeated defender goes to the Keep's site instead; Spiral Castle: the attacker sends them there
        val b = bs.get
        val keep = b.used.find(u => u._1 == e && u._2 == C.keep)./~(u => g.siteOf(u._2))
        val castle = b.used.find(u => u._1 == f && u._2 == C.spiralCastle)./~(u => g.siteOf(u._2))
        keep.orElse(castle) match {
            case Some(s) =>
                movePawn(e, s)
                if (castle.any && keep.none) e.supply = max(0, e.supply - 2)
                log(e, "went to", s)
                PlansEndAction(c)
            case None =>
                Ask(f).each(slots.but(e.pawn))(s => ExileAction(f, e, s))
        }
    }

    // 7.3.9: the battle plans resolved at the end, or on victory or defeat
    def plansEnd(c : Campaign)(implicit g : Game) : Continue = {
        import g.{implicitGame => _, faction2player => _, _}
        val b = bs.get
        val won = b.attackerWon
        b.used.foreach { case (by, p) =>
            val owner = Option(by)
            val attacker = owner.has(c.attacker)
            val victorious = attacker == won
            val enemy = owner.flatMap(enemyOf(_, c))
            def discardPlan() {
                owner.foreach { o =>
                    if (o.advisers.has(p)) { o.advisers = o.advisers.but(p) ; o.faceup -= p ; discard(o, $(p)) }
                    else g.siteOf(p).foreach(_ => discardFromSite(o, p))
                    log(o, "discarded", p)
                }
            }
            p match {
                case C.battleHonors if victorious => owner.foreach(o => { val k = gainFavor(o, Order, 2) ; log(o, "gained", k.hl, "favor") })
                case C.fieldPromotion if victorious => owner.foreach(o => { val k = gainWarbands(o, 3) ; log(o, "gained", k.hl, "warbands") })
                case C.militaryParade if victorious => owner.foreach(o => enemy.foreach(e => e.faceupAdvisers./~(_.suit).foreach(s => gainFavor(o, s, 1))))
                case C.bookBurning if victorious && c.raid => c.defender.foreach { d => val k = max(0, d.secrets - 1) ; if (k > 0) { burnSecrets(d, k) ; log(d, "burned", k.hl, "secrets") } }
                case C.saltTheEarth if victorious && c.raid.not => c.sites.headOption.foreach { s => denizensAt(s).foreach { d => removeFromSite(s, d) ; buryDenizen(d) } ; log("The denizens at", s, "were buried") }
                case C.stickyFire if victorious => enemy.foreach { e =>
                    val k = e.board
                    if (k > 0) {
                        e.board = 0
                        if (owner.exists(_.favor > 0)) { owner.foreach(_.favor -= 1) ; e.favor += 1 }
                        log("All", k.hl, "warbands of", e, "were killed")
                    }
                }
                case C.cursedCauldron if victorious => owner.foreach(o => { val k = gainWarbands(o, b.killed) ; log(o, "gained", k.hl, "warbands") })
                case C.obsidianCage if victorious => enemy.foreach { e =>
                    val k = e.board
                    e.board = 0
                    caged += e -> (caged.getOrElse(e, 0) + k)
                    if (k > 0) log(k.hl, "warbands of", e, "went into the", C.obsidianCage)
                }
                case C.spiralDungeons if victorious && attacker.not =>
                    g.siteOf(p).foreach { s => movePawn(c.attacker, s) ; c.attacker.supply = max(0, c.attacker.supply - 2) ; log(c.attacker, "was thrown into the", p) }
                case C.mercenaries | C.travelingDoctor if victorious.not => discardPlan()
                case C.heartsAndMinds => if (owner.forall(holds(_, PeoplesFavor).not)) discardPlan()
                case C.rainBoots | C.horseArchers | C.warningSignals | C.lancers | C.mountainGiant | C.rivalKhan | C.mountedPatrol | C.greatCrusade | C.stormCaller => discardPlan()
                case _ =>
            }
        }
        playedFaceup = $
        CampaignEndAction(c)
    }
}
