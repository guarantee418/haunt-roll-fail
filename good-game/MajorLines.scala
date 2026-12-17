package hrf.gg

// THE MAJOR'S PING LIBRARY (2026-12-17, Garrett: "Build out the ping library for coh"): Company of Heroes turn pings say why a seat
// is asked in The Major's voice (the tactics-turns webhook's persona, the bot's nickname in Bad Crow Games' server), several lines for
// each reason, picked at random, instead of one fixed phrase. TurnPings.reasonOf fills the symbols from the bot's emoji library
// ({cubes} the seat's three CP cubes, {setup}, {ops}, {range}, {defense}, {retreat}, {he}, {res} the three resources, {smoke}), which
// the webhook leaves out when the bot can't post. Each line follows "<@player>, " and is followed by " in **<game>** (<seat>).", so
// it starts in lower case and ends with no stop. The reasons are tactics/online.scala's TurnReasons. A reminder (12 hours on) starts
// with one of the reminder openers.
object MajorLines {
    val lines : Map[String, List[String]] = Map(
        "setup" -> List(
            "time to set up {setup}",
            "deploy your opening force {setup}",
            "the map is laid out, put your men on it {setup}",
            "your starting units await their orders {setup}",
            "HQ needs your opening deployment {setup}"),
        "ops" -> List(
            "pick the Operation card {ops}",
            "Command wants your Operation card {ops}, choose the length of this round",
            "the Operations deck is on your desk {ops}: pick one",
            "how long does this round run? Your call {ops}"),
        "fire" -> List(
            "Damage Phase: assign your fire {range}",
            "guns up! Assign your fire {range}",
            "pick your targets {range}, the Damage Phase is waiting on you",
            "every barrel is loaded: tell them where to point {range}",
            "fire missions needed {range}: assign your attacks"),
        "brace" -> List(
            "your targeted units can brace {defense}",
            "incoming! Brace your targeted units {defense}?",
            "shells are on the way: spend to brace {defense}, or take it on the chin",
            "dig in? Your targeted units may brace {defense}"),
        "smoke" -> List(
            "smoke your vehicles {smoke}?",
            "pop smoke {smoke}? Your vehicles can hide",
            "a smoke screen is ready for your vehicles {smoke}"),
        "retreat" -> List(
            "Final Retreats {retreat}",
            "fall back or hold? Final Retreats {retreat}",
            "pick who pulls back {retreat}, Final Retreats",
            "the line is breaking somewhere: Final Retreats {retreat}"),
        "demolish" -> List(
            "demolitions {he}",
            "the charges are set: demolitions {he}",
            "blow it or keep it? Demolitions {he}"),
        "supply" -> List(
            "Supply Phase: purchase and spawn {res}",
            "the supply trucks are in {res}: buy, upgrade and spawn",
            "requisitions are open {res}: spend it before Command takes it back",
            "fresh troops and fuel are waiting {res}: Supply Phase",
            "reinforcements on the line {res}: make your purchases"),
        "turn" -> List(
            "it's your turn {cubes}",
            "your move, soldier {cubes}",
            "orders, please {cubes}: three CP and a front to move",
            "the front is yours {cubes}: maneuver",
            "boots on the ground, your turn {cubes}",
            "HQ is waiting on your orders {cubes}",
            "the men are looking at you {cubes}: your turn"),
        "asked" -> List(
            "you're needed {cubes}",
            "a decision is on your desk {cubes}",
            "Command needs an answer from you {cubes}"))

    val reminders = List(
        "a reminder: ",
        "still waiting on you: ",
        "the men are getting restless: ",
        "HQ asks again: ",
        "the radio is still crackling for you: ")

    def pick[T](l : List[T]) : T = l(scala.util.Random.nextInt(l.size))

    def line(tag : String, fill : String => String) : String =
        "\\{([a-z]+)\\}".r.replaceAllIn(pick(lines.getOrElse(tag, lines("turn"))), m => scala.util.matching.Regex.quoteReplacement(fill(m.group(1))))
            .replaceAll(" +", " ").replace(" :", ":").replace(" ,", ",").replace(" ?", "?").trim
}
