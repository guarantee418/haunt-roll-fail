package hrf.gg

// The Root tournament's round robin (asked for on 2026-12-13, from Tournament 2 on; Tournament.scala). First 16 players at tables of
// 4 (the affine plane of order 4); since 2026-12-15 (Garrett: the tournament was filling up, "everyone plays 6 simultaneously", each
// player in one 5-player game and the rest 4-player) 20 players, each playing 6 games, one at a table of 5 and five at tables of 4, and
// meeting each of the 19 others exactly once. That is the transversal design TD(4, 5): the players are 4 groups of 5, (g, x) with x in
// Z5; each group is a table of 5, and the 25 tables of 4 are {(g, a + g b) : g = 0..3} for a, b in Z5, which seat one player of each
// group, so two players of different groups meet at exactly one of them. Each b is a round of 5 tables of 4 seating everyone, and the
// groups the round of 4 tables of 5: 6 rounds. "Random tables" is a random placing of the players, a random order of the rounds and
// tables, and a random seat order at each table (the owner, 2026-12-13: the seats are left random, not balanced). The four best go to
// the final: the best win rate (a win at a table of 5 worth 1.25, at a table of 4 worth 1; Garrett, 2026-12-15), then head to head,
// then the total of their VP over the six games.
object RoundRobin {
    val rounds = 6
    val players = 20
    val groups = 4
    val groupSize = 5
    val letters = List("A", "B", "C", "D", "E")

    // a win's worth in the standings, by the table's size
    def winWorth(seats : Int) : Double = if (seats >= 5) 1.25 else 1.0

    // a dominance win counts as 30 VP in the totals
    val dominanceVP = 30

    // the 6 rounds: 5 rounds of 5 tables of 4, and the round of the 4 groups, the tables of 5; player (g, x) is numbered 5g + x
    def classes : List[List[List[Int]]] = {
        val crossing = 0.until(groupSize).toList.map(b => 0.until(groupSize).toList.map(a => 0.until(groups).toList.map(g => groupSize * g + (a + g * b) % groupSize)))
        val fives = 0.until(groups).toList.map(g => 0.until(groupSize).toList.map(x => groupSize * g + x))
        crossing :+ fives
    }

    def tableId(round : Int, table : Int) = (round + 1).toString + letters(table)

    // the round of a table id ("3B" is round 3), None for other ids (the final, a classic tournament's tables)
    def roundOf(id : String) : Option[Int] = if (id.length == 2 && id(0).isDigit && letters.contains(id.drop(1))) Some(id(0).asDigit) else None

    // the tables, in order: (id, the names in seat order)
    def schedule(names : List[String], random : scala.util.Random = new scala.util.Random()) : List[(String, List[String])] = {
        require(names.size == players)
        val placed = random.shuffle(names).toVector
        val tables = random.shuffle(classes).map(cl => random.shuffle(cl).map(line => random.shuffle(line.map(placed))))

        tables.zipWithIndex.flatMap { case (round, r) => round.zipWithIndex.map { case (table, l) => (tableId(r, l), table) } }
    }

    // a finished table: its players in seat order, its winner and each player's final score ("27", or "D" for a dominance win)
    case class Result(id : String, names : List[String], winner : Option[String], scores : Map[String, String]) {
        def vp(k : String) : Int = scores.get(k) match {
            case Some("D") => dominanceVP
            case Some(s) => s.toIntOption.getOrElse(0)
            case None => 0
        }
        // a finished ahead of b here: a won, or neither won and a has more VP
        def ahead(a : String, b : String) : Option[Boolean] =
            if (!names.contains(a) || !names.contains(b)) None
            else if (winner.contains(a)) Some(true)
            else if (winner.contains(b)) Some(false)
            else if (vp(a) != vp(b)) Some(vp(a) > vp(b))
            else None
    }

    // a player's line in the standings; tied: no rule tells them from the next player, so the organizer decides
    case class Standing(name : String, played : Int, wins : Int, points : Double, vp : Int, rank : Int, tied : Boolean, how : String) {
        def rate = if (played == 0) 0.0 else points / played
        // the points as shown: "4", "4.25"
        def pointsText = showPoints(points)
    }

    def showPoints(p : Double) = if (p == p.floor) p.toInt.toString else BigDecimal(p).bigDecimal.stripTrailingZeros.toPlainString

    // the standings after the results so far: win rate (the points of the wins, 1.25 at a table of 5 and 1 at a table of 4, over the
    // games played; by points once everyone has played every game), then
    // head to head among the tied (two players: who finished ahead at the table where they met; three or more: how many of the other
    // tied players each finished ahead of), then total VP
    def standings(names : List[String], results : List[Result]) : List[Standing] = {
        def played(k : String) = results.count(_.names.contains(k))
        def wins(k : String) = results.count(_.winner.contains(k))
        def vp(k : String) = results.map(_.vp(k)).sum
        def points(k : String) = results.filter(_.winner.contains(k)).map(r => winWorth(r.names.size)).sum
        def rate(k : String) = if (played(k) == 0) 0.0 else points(k) / played(k)
        def ahead(a : String, b : String) = results.flatMap(_.ahead(a, b)).headOption

        // a group tied on win rate, in order, each with how it was placed and whether it is still tied with the next
        def breakTie(group : List[String]) : List[(String, String, Boolean)] = group match {
            case k :: Nil => List((k, "", false))
            case a :: b :: Nil => ahead(a, b) match {
                case Some(true) => List((a, "head to head", false), (b, "head to head", false))
                case Some(false) => List((b, "head to head", false), (a, "head to head", false))
                case None => byVP(group, "VP")
            }
            case _ =>
                val beats = group.map(k => k -> group.count(o => o != k && ahead(k, o).contains(true))).toMap
                group.groupBy(beats).toList.sortBy(-_._1).flatMap { case (_, l) =>
                    if (l.size == 1) List((l.head, "head to head", false)) else byVP(l, "head to head, then VP")
                }
        }

        def byVP(group : List[String], how : String) : List[(String, String, Boolean)] =
            group.groupBy(vp).toList.sortBy(-_._1).flatMap { case (_, l) =>
                val s = l.sorted
                s.zipWithIndex.map { case (k, i) => (k, how, i < s.size - 1) }
            }

        val ordered = names.groupBy(rate).toList.sortBy(-_._1).flatMap { case (_, l) => breakTie(l.sorted) }

        ordered.zipWithIndex.map { case ((k, how, tied), i) => Standing(k, played(k), wins(k), points(k), vp(k), i + 1, tied, how) }
    }

    // the four finalists in order, unless a tie the rules can't break reaches into the top four (then the organizer decides)
    def finalists(st : List[Standing]) : Option[List[String]] =
        if (st.take(4).exists(_.tied)) None else Some(st.take(4).map(_.name))
}
