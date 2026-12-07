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

// The Move's "who goes" step as a counter, like Northgard's (asked for on Discord, 2026-12-06): after the destination, one
// panel with a "−", a count and a "+" for each kind of piece that can move, and the button that does it. Only the
// panel is new: the button is the same recorded MoveListAction as before, picked from the same parties, so games recorded
// before it load and replay unchanged, and bots and move checks see the same choices through MoveExplodeAction.
// The counter and the old list of every combination are the player's own "Movement" setting (MoveCounter, the default, or
// MoveClassic), which only changes what the player's screen shows (`MoveCounterPanel.classic` in `root/ui.scala`).

trait MoveCounterPart

// Every button the panel can lead to, for bots and move checks, and what the Classic setting shows in the panel's place
case class MoveExplodeAction(self : Faction, all : $[UserAction]) extends HiddenChoice with HalfExplode with MoveCounterPart {
    def expand(target : |[Action]) = all
}

case class MoveCountAction(self : Faction, f : Faction, tt : $[$[Transport]], m : Message, from : Region, to : Region, then : ForcedAction, t : $[Transport], n : $[Int], i : Int, d : Int)
    extends BaseAction(g => MoveCounter.question(m, from, to)(g))((d < 0).?("−").|("+")) with Soft with NoExplode with NoClear with SkipValidate with SelfPerform with MoveCounterPart {
    def perform(soft : Void)(implicit game : Game) = MoveCounter.panel(self, f, tt, m, from, to, then, t, n.updated(i, n(i) + d))
}

case class MoveCountInfo(self : Faction, f : Faction, k : Movable, n : Int, max : Int, m : Message, from : Region, to : Region)
    extends BaseInfo(g => MoveCounter.question(m, from, to)(g))(g => k.img(f) ~ " " ~ n.hl ~ " of " ~ max.hl) with MoveCounterPart

case class MoveTransportAction(self : Faction, f : Faction, tt : $[$[Transport]], m : Message, from : Region, to : Region, then : ForcedAction, t : $[Transport], on : Boolean, n : $[Int])
    extends BaseAction(g => MoveCounter.question(m, from, to)(g))(g => (t.none).?("On foot".txt).|(t./(_.img).merge) ~ ":", on.?("Yes".hl).|("No".txt)) with Soft with NoExplode with NoClear with SkipValidate with SelfPerform with Selectable with MoveCounterPart {
    def selected = on
    def perform(soft : Void)(implicit game : Game) = MoveCounter.panel(self, f, tt, m, from, to, then, t, MoveCounter.fit(MoveCounter.parties(self, f, tt, m, from, to), f.at(from).of[Movable].distinct, t, n))
}

case class MoveNoneInfo(self : Faction, m : Message, from : Region, to : Region)
    extends BaseInfo(g => MoveCounter.question(m, from, to)(g))("Pick who moves") with MoveCounterPart

object MoveCounter {
    def question(m : Message, from : Region, to : Region)(g : Game) = (m == SlipTo).?(m.elem(g)).|("Move " ~ m.elem(g) ~ " from " ~ from.elem(g) ~ " to") ~ " " ~ to.elem(g)

    // Every group that can move, the same ones, in the same order, as the list of buttons always had
    def parties(self : Faction, f : Faction, tt : $[$[Transport]], m : Message, from : Region, to : Region)(implicit game : Game) : $[Party] = {
        val mv = f.at(from).of[Movable]
        val cm = 1.to(mv.num)./~(n => mv.combinations(n))

        tt./~(t => cm.%(l => t.forall(_.allows(f, from, to, l)) && OutsidersMaps.mayEnter(f, to, l))./(l => l.sortBy(m => t./(_.sortBy(m)).sum))./(Party(t, _))).sortBy(p => p.transport./(t => t.order(p.movable)).sum)
    }

    def counts(l : $[Movable], ks : $[Movable]) : $[Int] = ks./(k => l.%(_ == k).num)

    // The counts to start from with this transport: everyone if they can all go, else the biggest group that can
    def fit(pp : $[Party], ks : $[Movable], t : $[Transport], n : $[Int]) : $[Int] = {
        val of = pp.%(_.transport == t)

        of.%(p => counts(p.movable, ks) == n).any.?(n).|(of.sortBy(p => -p.movable.num).headOption./(p => counts(p.movable, ks)).|(n))
    }

    // The old list: a button for every group (also when there is nothing to count, 0 or 1 groups)
    def list(self : Faction, f : Faction, tt : $[$[Transport]], m : Message, from : Region, to : Region, then : ForcedAction, pp : $[Party]) : $[UserAction] =
        pp./(p => MoveListAction(self, f, p.transport, m, from, to, p.movable, then))

    def entry(self : Faction, f : Faction, tt : $[$[Transport]], m : Message, from : Region, to : Region, then : ForcedAction)(implicit game : Game) : Ask = {
        val pp = parties(self, f, tt, m, from, to)

        if (pp.num < 2)
            Ask(self)
                .each(pp)(p => MoveListAction(self, f, p.transport, m, from, to, p.movable, then))
                .ocancel
                .bailout(CantMoveAction(self, f, tt, m, from, to, then))
        else {
            val ks = f.at(from).of[Movable].distinct
            val t = pp.head.transport

            panel(self, f, tt, m, from, to, then, t, fit(pp, ks, t, counts(f.at(from).of[Movable], ks)))
        }
    }


    def panel(self : Faction, f : Faction, tt : $[$[Transport]], m : Message, from : Region, to : Region, then : ForcedAction, t : $[Transport], n : $[Int])(implicit game : Game) : Ask = {
        val pp = parties(self, f, tt, m, from, to)
        val mv = f.at(from).of[Movable]
        val ks = mv.distinct
        val ts = pp./(_.transport).distinct
        val max = counts(mv, ks)
        val ok = pp.%(p => p.transport == t && counts(p.movable, ks) == n).headOption

        val a = Ask(self).add(MoveExplodeAction(self, list(self, f, tt, m, from, to, then, pp)))

        val c = (ts.num > 1).?(ts.foldLeft(a)((a, x) => a.add(MoveTransportAction(self, f, tt, m, from, to, then, x, x == t, n)))).|(a)

        val d = ks.indices.foldLeft(c) { (a, i) =>
            a
                .add(MoveCountAction(self, f, tt, m, from, to, then, t, n, i, -1).!(n(i) <= 0))
                .add(MoveCountInfo(self, f, ks(i), n(i), max(i), m, from, to))
                .add(MoveCountAction(self, f, tt, m, from, to, then, t, n, i, +1).!(n(i) >= max(i)))
        }

        d
            .add(ok./(p => MoveListAction(self, f, p.transport, m, from, to, p.movable, then)).|(MoveNoneInfo(self, m, from, to)))
            .ocancel
    }
}
