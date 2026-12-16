package hrf.gg

// /newcode [name] (asked for on 2026-12-01, after a player who wanted a second device had to send a "Lost my code" request and wait
// for the owner's "key" change): the bot gives the one who asked, privately (Discord's "only you can see this" flag, Lfg.privately),
// a new 24-letter player code for their ranking name, and adds its SHA-256 to the name's keys (a names.tsv row with the hash, as the
// "key" change and a sign-in do). The code signs any device in as the name with "Use a code from another device"; the name's other
// devices and codes keep working, so nothing is taken away. Their Discord proves the name is theirs: a name whose stored Discord ID
// (Tournament.storedId: given from a device holding the name, set by the owner's "discord" change, or learned from an LFG seat) is
// this user's, as /mylinks trusts it. Only the hash is kept. One new code a user every 10 minutes (in memory).
object NewCode extends BotCommand {
    import Backup.row

    val name = "newcode"

    override def global = true

    def registration = "{\"name\":\"newcode\",\"type\":1,\"description\":\"Get a new player code for your name on the site, to sign in on another device (only you see it)\"," +
        "\"options\":[{\"name\":\"name\",\"description\":\"Your ranking name, if your Discord is linked to more than one\",\"type\":3,\"required\":false}]}"

    val pause = 10 * 60 * 1000L
    val last = scala.collection.concurrent.TrieMap[String, Long]()
    val random = new java.security.SecureRandom()

    def code() = 0.until(24).map(_ => "abcdefghijklmnopqrstuvwxyz".charAt(random.nextInt(26))).mkString

    def display(k : String) = Ranking.claims().get(k).map(_.display).getOrElse(k)

    def run(uid : String, user : String, data : Lfg.J) : String = try {
        val kk = MyLinks.names(uid).toList.sorted
        val asked = Option(options(data).getOrElse("name", null)).map(_.toString).map(Ranking.clean).filter(_.nonEmpty).map(_.toLowerCase)
        val now = System.currentTimeMillis

        if (kk.isEmpty)
            Lfg.privately("No ranking name on the site has your Discord yet, so I can't tell which name is yours. On a device signed in as your name, " +
                "open **My Account** (or Rankings) and give your Discord there. If you have no such device, use **Lost my code** under Rankings and the owner will help.")
        else
        if (asked.exists(a => !kk.contains(a)))
            Lfg.privately("**" + Lfg.clean(asked.get) + "** isn't linked to your Discord. Your names: " + kk.map(k => "**" + Lfg.clean(display(k)) + "**").mkString(", ") + ".")
        else
        if (asked.isEmpty && kk.size > 1)
            Lfg.privately("Your Discord is linked to " + kk.map(k => "**" + Lfg.clean(display(k)) + "**").mkString(", ") + ". Use `/newcode name:` with the one you want a code for.")
        else
        if (last.get(uid).exists(t => now - t < pause))
            Lfg.privately("You got a new code a few minutes ago. Try again in " + ((pause - (now - last(uid))) / 60000 + 1) + " minutes.")
        else {
            val k = asked.getOrElse(kk.head)
            val c = code()
            Ranking.append(Ranking.names, row(k, display(k), Ranking.sha(c), Ranking.now()))
            last(uid) = now
            println("newcode: a new player code for " + k + " from Discord " + uid)
            Lfg.privately("🔑 **A new player code for " + Lfg.clean(display(k)) + "** (only you see this; anyone with it can play as you, so keep it to yourself):\n`" + c + "`\n" +
                "On the new device, open **My Account** (or Rankings), tap **Use a code from another device**, and enter your name and this code. Your other devices keep working.")
        }
    } catch { case e : Exception => println("newcode failed: " + e) ; Lfg.privately("Something went wrong making your code. Try again in a minute.") }
}
