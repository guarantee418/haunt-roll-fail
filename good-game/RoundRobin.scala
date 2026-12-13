package hrf.gg

// The Root tournament's round robin (asked for on 2026-12-13, from Tournament 2 on; Tournament.scala): 16 players, each playing 5
// games at tables of 4 and meeting each of the 15 others exactly once. That is the affine plane of order 4: the players are the 16
// points of GF(4)², each round one of its 5 parallel classes and each table one of the class's 4 lines. "Random tables" is a random
// placing of the players on the points, a random order of the rounds and tables, and seats spread so each player sits in every seat
// once or twice. The four best go to the final: most wins, then head to head, then the total of their VP over the five games.
object RoundRobin {
    val rounds = 5
    val tablesPerRound = 4
    val players = 16
    val seats = 4
    val letters = List("A", "B", "C", "D")

    // a dominance win counts as 30 VP in the totals
    val dominanceVP = 30

    // GF(4): 0, 1, ω = 2, ω² = 3; addition is XOR
    private val mul = Array(
        Array(0, 0, 0, 0),
        Array(0, 1, 2, 3),
        Array(0, 2, 3, 1),
        Array(0, 3, 1, 2))

    // the 5 parallel classes of the plane, each 4 lines of 4 points (x, y) numbered 4x + y
    def classes : List[List[List[Int]]] = {
        val sloped = 0.until(4).toList.map(m => 0.until(4).toList.map(b => 0.until(4).toList.map(x => 4 * x + (mul(m)(x) ^ b))))
        val vertical = 0.until(4).toList.map(x => 0.until(4).toList.map(y => 4 * x + y))
        sloped :+ vertical
    }

    def tableId(round : Int, table : Int) = (round + 1).toString + letters(table)

    // the round of a table id ("3B" is round 3), None for other ids (the final, a classic tournament's tables)
    def roundOf(id : String) : Option[Int] = if (id.length == 2 && id(0).isDigit && letters.contains(id.drop(1))) Some(id(0).asDigit) else None

    // the tables, in order: (id, the four names in seat order)
    def schedule(names : List[String], random : scala.util.Random = new scala.util.Random()) : List[(String, List[String])] = {
        require(names.size == players)
        val placed = random.shuffle(names).toVector
        val tables = random.shuffle(classes).map(cl => random.shuffle(cl).map(line => random.shuffle(line.map(placed))))

        // seats spread: hill climbing on swaps within a table, until every player sits in each seat once or twice
        val t = tables.map(_.map(_.toArray).toArray).toArray
        def counts = {
            val m = scala.collection.mutable.Map[(String, Int), Int]().withDefaultValue(0)
            t.foreach(_.foreach(_.zipWithIndex.foreach { case (k, s) => m((k, s)) += 1 }))
            m
        }
        def cost = { val c = counts ; names.map(k => 0.until(seats).map(s => { val x = c((k, s)) ; if (x == 0) 4 else if (x > 2) 9 * (x - 2) else 0 }).sum).sum }
        var best = cost
        var tries = 0
        while (best > 0 && tries < 20000) {
            val (r, l, a, b) = (random.nextInt(rounds), random.nextInt(tablesPerRound), random.nextInt(seats), random.nextInt(seats))
            if (a != b) {
                val row = t(r)(l)
                val x = row(a) ; row(a) = row(b) ; row(b) = x
                val now = cost
                if (now <= best) best = now
                else { row(b) = row(a) ; row(a) = x }
            }
            tries += 1
        }

        t.toList.zipWithIndex.flatMap { case (round, r) => round.toList.zipWithIndex.map { case (table, l) => (tableId(r, l), table.toList) } }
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
    case class Standing(name : String, played : Int, wins : Int, vp : Int, rank : Int, tied : Boolean, how : String) {
        def rate = if (played == 0) 0.0 else wins.toDouble / played
    }

    // the standings after the results so far: win rate (wins over games played; by wins once everyone has played every game), then
    // head to head among the tied (two players: who finished ahead at the table where they met; three or more: how many of the other
    // tied players each finished ahead of), then total VP
    def standings(names : List[String], results : List[Result]) : List[Standing] = {
        def played(k : String) = results.count(_.names.contains(k))
        def wins(k : String) = results.count(_.winner.contains(k))
        def vp(k : String) = results.map(_.vp(k)).sum
        def rate(k : String) = if (played(k) == 0) 0.0 else wins(k).toDouble / played(k)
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

        ordered.zipWithIndex.map { case ((k, how, tied), i) => Standing(k, played(k), wins(k), vp(k), i + 1, tied, how) }
    }

    // the four finalists in order, unless a tie the rules can't break reaches into the top four (then the organizer decides)
    def finalists(st : List[Standing]) : Option[List[String]] =
        if (st.take(seats).exists(_.tied)) None else Some(st.take(seats).map(_.name))
}
