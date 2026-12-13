package hrf.gg

// a check of the round robin schedule (sbt "runMain hrf.gg.RoundRobinCheck"): everyone meets everyone once, every round seats everyone
object RoundRobinCheck {
    def main(args : Array[String]) {
        val names = 1.to(16).map("p" + _).toList
        1.to(200).foreach { i =>
            val sch = RoundRobin.schedule(names, new scala.util.Random(i))
            assert(sch.size == 20)
            val pairs = sch.flatMap(_._2.combinations(2).map(_.sorted))
            assert(pairs.size == 120 && pairs.distinct.size == 120, "pairs " + i)
            sch.groupBy(s => RoundRobin.roundOf(s._1)).values.foreach(l => assert(l.flatMap(_._2).sorted == names.sorted, "round " + i))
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
        RoundRobin.standings(names, results).foreach(println)
        println(RoundRobin.finalists(RoundRobin.standings(names, results)))
    }
}
