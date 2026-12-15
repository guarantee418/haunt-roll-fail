package hrf
//
//
//
//
import hrf.colmat._
//
//
//
//

// What the core needs of particular games, for the games this build holds (2026-12-15): this file is in the JVM build too, where
// sites/*/site.scala, with the menus, isn't
object SiteGames {
    // a move of a game written out, for the validation error (base.scala)
    def write(game : Any, a : Any) : |[String] = game match {
        case _ : arcs.Game => |(arcs.Serialize.write(a))
        case _ => None
    }

    // the faction whose turn it is, for the undo pane's info (grey.scala)
    def current(game : Any) : |[Any] = game match {
        case g : arcs.Game => g.current
        case _ => None
    }

    // a game "Replay from here" advances in place and clones (runner.scala), Arcs'
    def clones(game : Any) : Boolean = game.isInstanceOf[arcs.Game]
    def cloned(game : Any) : Any = game.asInstanceOf[arcs.Game].cloned()
}
