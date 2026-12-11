package hrf.gg

import java.nio.file.{Path, Paths}

// Resigning an online game (2026-12-11, asked for: "a resign option at the bottom of every online game", so players can get
// unwanted games off their list). A player's "Resign" (the in-game menu, every game) posts POST /resign/<user>/<secret>/<lobby>,
// and the game ends for everyone (Garrett's pick): nobody could play the resigner's seat, so the game couldn't go on.
//   - the lobby gets the line "resigned <faction> <user>", so every client opening the game shows it over and read-only;
//   - the game's journal takes no more moves (the append is refused, and the client reloads to show why);
//   - My Online Games lists it under Completed Games for every player, "🏳️ <name> resigned";
//   - its turn pings stop, and its Discord thread says who resigned;
//   - when the client sent a result (a ranked game with people on two sides or more), it is the game's result: the resigner's
//     side lost, every other side won, so in the Elo the resigner loses to each other side and the others' ratings don't move
//     against each other. An unranked or bot game is reported as such and rates no one, as a finished one.
// Nothing is written to the game's own log, so no game's replay changes.
//
// File resigned.tsv in the server's working directory: game journal, lobby journal, faction (the lobby's seat), user, time
object Resign {
    import Backup.{rows, row}

    val file : Path = Paths.get("resigned.tsv").toAbsolutePath

    case class Resigned(game : String, lobby : String, faction : String, user : String, time : Long)

    private var all : Map[String, Resigned] =
        rows(file).collect { case g :: l :: f :: u :: t :: _ => g -> Resigned(g, l, f, u, t.toLongOption.getOrElse(0L)) }.toMap

    def of(game : String) : Option[Resigned] = synchronized { all.get(game) }

    def resigned(game : String) : Boolean = synchronized { all.contains(game) }

    // false if the game was already resigned
    def add(r : Resigned) : Boolean = synchronized {
        if (all.contains(r.game))
            false
        else {
            all += r.game -> r
            Ranking.append(file, row(r.game, r.lobby, r.faction, r.user, r.time))
            true
        }
    }
}
