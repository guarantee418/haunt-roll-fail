package hrf.gg

// a check of the round robin schedule (sbt "runMain hrf.gg.RoundRobinCheck"): everyone meets everyone once, every round seats
// everyone, and everyone plays one game at a table of 5 and the rest at tables of 4
object RoundRobinCheck {
    def main(args : Array[String]) {
        val names = 1.to(RoundRobin.players).map("p" + _).toList
        val all = names.combinations(2).size
        1.to(200).foreach { i =>
            val sch = RoundRobin.schedule(names, new scala.util.Random(i))
            assert(sch.size == 29, "tables " + i)
            assert(sch.map(_._1).distinct.size == 29, "ids " + i)
            val pairs = sch.flatMap(_._2.combinations(2).map(_.sorted))
            assert(pairs.size == all && pairs.distinct.size == all, "pairs " + i)
            sch.groupBy(s => RoundRobin.roundOf(s._1)).values.foreach(l => assert(l.flatMap(_._2).sorted == names.sorted, "round " + i))
            assert(sch.map(s => RoundRobin.roundOf(s._1)).forall(_.nonEmpty), "round ids " + i)
            names.foreach { k =>
                val mine = sch.filter(_._2.contains(k))
                assert(mine.size == RoundRobin.rounds && mine.count(_._2.size == 5) == 1, "games " + k + " " + i)
            }
        }
        println("200 schedules ok")
        val sch = RoundRobin.schedule(names, new scala.util.Random(7))
        sch.foreach(println)
        val rnd = new scala.util.Random(3)
        val results = sch.map { case (id, l) =>
            val sc = l.map(k => k -> (10 + rnd.nextInt(20)).toString).toMap
            val w = l.maxBy(k => sc(k).toInt)
            RoundRobin.Result(id, l, Some(w), sc + (w -> "30"))
        }
        val st = RoundRobin.standings(names, results)
        st.foreach(println)
        st.foreach(s => println(s.rank + " " + s.name + " " + s.pointsText + " points (" + s.wins + " wins) of " + s.played))
        println(RoundRobin.finalists(st))
    }
}
