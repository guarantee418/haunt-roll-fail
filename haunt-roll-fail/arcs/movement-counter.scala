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

// The Move's "who goes" step as a counter, like Northgard's (asked for on Discord, 2026-12-06): after the destination, one panel
// with a "−", a count and a "+" for each kind of figure that can move (a player's fresh ships, damaged ships, flagship, ...), and
// the button that does it. Only the panel is new: the button is the same recorded MoveListAction as before, picked from the same
// combinations, so games recorded before it load and replay unchanged, and bots and move checks see the same choices through
// MoveExplodeAction. The counter and the old list of every combination are the player's own "Movement" setting
// (MoveCounterSetting, the default, or MoveClassic), which only changes what the player's screen shows (`ask` in `arcs/ui.scala`).

trait MoveCounterPart

// Every button the panel can lead to, for bots and move checks, and what the Classic setting shows in the panel's place
case class MoveExplodeAction(self : Faction, all : $[UserAction]) extends HiddenChoice with HalfExplode with MoveCounterPart {
    def expand(target : |[Action]) = all
}

case class MoveKind(c : Color, p : Piece, damaged : Boolean)

case class MoveCountAction(self : Faction, s : System, d : System, l : $[Figure], cascade : Boolean, x : Cost, effect : |[Effect], then : ForcedAction, n : $[Int], i : Int, k : Int)
    extends BaseAction(Empty)((k < 0).?("−").|("+")) with Soft with NoExplode with NoClear with SkipValidate with SelfPerform with MoveCounterPart {
    def perform(soft : Void)(implicit game : Game) = MoveCounter.panel(self, s, d, l, cascade, x, effect, then, n.updated(i, n(i) + k))
}

case class MoveCountInfo(self : Faction, shown : Elem, n : Int, max : Int) extends BaseInfo(Empty)(shown ~ " " ~ n.hl ~ " of " ~ max.hl) with MoveCounterPart

case class MoveNoneInfo(self : Faction) extends BaseInfo(Empty)("Pick who moves") with MoveCounterPart

object MoveCounter {
    // Every group that can move, as the list of buttons always had them
    def combos(f : Faction, l : $[Figure])(implicit game : Game) : $[$[Figure]] = {
        val combinations = l.groupBy(u => (u.faction, u.piece)).$.sortBy(_._1._2 @@ {
            case Flagship => 1
            case Ship => 2
            case Witness => 3
            case Blight => 4
        })./{ case ((c, p), l) =>
            val n = f.hasTrait(Disorganized).?(l.num.hi(2)).|(l.num)
            val (damaged, fresh) = l.partition(c.damaged.has)
            val combinations = 0.to(n).reverse./~(k => max(0, k - fresh.num).to(min(k, damaged.num))./(i => fresh.take(k - i) ++ damaged.take(i)))
            combinations
        }.reduceLeft((aa, bb) => aa./~(a => bb./(b => a ++ b))).%(_.any).%(l => l.ofc(Empire).num <= l.ofc(f).ships.num || f.officers)

        combinations
    }

    def choice(f : Faction, s : System, d : System, l : $[Figure], cascade : Boolean, x : Cost, effect : |[Effect], then : ForcedAction, u : $[Figure], label : |[$[Elem]] = None)(implicit game : Game) : UserAction = {
        val cat = (cascade
            && game.campaign.??(f.rivals.exists(e => e.rules(d) && (e.regent && f.regent && u.ofc(Empire).any).not)).not
            && game.campaign.??(u.exists(_.piece == Blight)).not
        )

        MoveListAction(f, s, d, u, cat, x, effect, then).as(label.|(u./(v => game.showFigure(v))))
    }

    def kinds(l : $[Figure])(implicit game : Game) : $[MoveKind] = l./(u => MoveKind(u.faction, u.piece, u.damaged)).distinct.sortBy(k => (k.p @@ {
        case Flagship => 1
        case Ship => 2
        case Witness => 3
        case Blight => 4
    }, k.damaged))

    def of(u : Figure, k : MoveKind)(implicit game : Game) = u.faction == k.c && u.piece == k.p && u.damaged == k.damaged

    def counts(l : $[Figure], ks : $[MoveKind])(implicit game : Game) : $[Int] = ks./(k => l.%(of(_, k)).num)

    def entry(f : Faction, s : System, d : System, l : $[Figure], cascade : Boolean, x : Cost, effect : |[Effect], then : ForcedAction)(implicit game : Game) : Ask = {
        val all = combos(f, l)

        if (all.num < 2)
            Ask(f).group("Move".hh, effect./("with" -> _), "from", s, "to", d)
                .each(all)(u => choice(f, s, d, l, cascade, x, effect, then, u))
                .cancel
        else {
            val ks = kinds(l)

            // everyone if they can all go, else the biggest group that can
            val start = all.find(u => counts(u, ks) == counts(l, ks)).|(all.maxBy(_.num))

            panel(f, s, d, l, cascade, x, effect, then, counts(start, ks))
        }
    }


    def panel(f : Faction, s : System, d : System, l : $[Figure], cascade : Boolean, x : Cost, effect : |[Effect], then : ForcedAction, n : $[Int])(implicit game : Game) : Ask = {
        val all = combos(f, l)
        val ks = kinds(l)
        val max = counts(l, ks)
        val ok = all.find(u => counts(u, ks) == n)

        ks.indices.foldLeft(Ask(f).group("Move".hh, effect./("with" -> _), "from", s, "to", d)
            .add(MoveExplodeAction(f, all./(u => choice(f, s, d, l, cascade, x, effect, then, u))))) { (a, i) =>
            a
                .add(MoveCountAction(f, s, d, l, cascade, x, effect, then, n, i, -1).!(n(i) <= 0))
                .add(MoveCountInfo(f, game.showFigure(l.find(of(_, ks(i))).get), n(i), max(i)))
                .add(MoveCountAction(f, s, d, l, cascade, x, effect, then, n, i, +1).!(n(i) >= max(i)))
        }
            // one figure of each kind with how many go, not a figure for each (2026-12-15, asked for)
            .add(ok./(u => choice(f, s, d, l, cascade, x, effect, then, u, Some(ks.indices.$.%(i => n(i) > 0)./(i => game.showFigure(l.find(of(_, ks(i))).get) ~ " ×" ~ n(i).hl)))).|(MoveNoneInfo(f)))
            .cancel
    }
}
