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

// What the core needs of particular games: this build holds none of them (sites/all/games.scala)
object SiteGames {
    def write(game : Any, a : Any) : |[String] = None
    def current(game : Any) : |[Any] = None
    def clones(game : Any) : Boolean = false
    def cloned(game : Any) : Any = game
}
