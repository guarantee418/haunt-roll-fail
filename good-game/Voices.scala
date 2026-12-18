package hrf.gg

import java.nio.file.{Files, Path}
import java.nio.charset.StandardCharsets.UTF_8

// MESSAGES FROM THE VOICES, BEHIND A BUTTON (2026-12-18, Garrett: "moving all turn pings over to the bot to help keep all threads tidy
// and promote table talk ... the bot would then say, you know, here's a message from, tap to see it. And that way, if there's a whole
// bunch of text and a GIF, it doesn't fill up a whole page in a thread", for every game and every system). A post in a game's thread
// that speaks as one of the voices (a webhook persona: the hecklers' jabs and jests, the Herald's war reports, the Propaganda War's
// remark) goes out from the bot as one short line, "<the voice's picture> A message from **The Court Crow**", with a button; a tap shows
// whoever tapped it, and only them (Discord's ephemeral flag), the message itself: the voice's picture and name as its author line, the
// words, the GIF. A Roast Me turn ping keeps its ping line visible (the player must be pinged) and only the jab goes behind the button.
// Only the bot can answer a tap privately, and a private answer always shows the bot's own name above it, so the voice is the embed's
// author. The messages are kept in turns/said.tsv (id, game, name, avatar URL, GIF URL, the words with line breaks written \n), so a
// button works after a restart. Where the bot can't post (no token, no thread yet, refused), the post goes as before, whole, through
// the webhook under the voice's name (TurnPings.post).
object Voices {
    val kept : Path = TurnPings.dir.resolve("said.tsv")

    case class Said(name : String, avatar : String, gif : String, text : String)

    val said = new java.util.concurrent.ConcurrentHashMap[String, Said]()

    lazy val loaded = {
        try {
            if (Files.exists(kept))
                Files.readAllLines(kept, UTF_8).forEach { r =>
                    r.split("\t", -1).toList match {
                        case id :: _ :: name :: avatar :: gif :: body :: _ => said.put(id, Said(name, avatar, gif, Casualties.unescape(body)))
                        case _ =>
                    }
                }
        } catch { case e : Exception => println("Voices: messages not read: " + e) }
        true
    }

    // the persona's fields (Heckler.persona): its username and avatar_url
    def field(persona : String, key : String) : String =
        ("\"" + key + "\"\\s*:\\s*\"((?:[^\"\\\\]|\\\\.)*)\"").r.findFirstMatchIn(persona).map(m => Casualties.unescape(m.group(1).replace("\\\"", "\""))).getOrElse("")

    // the GIF a post's embeds show (Heckler.embed), or a bare URL
    def gifOf(extra : String) : String =
        "\"url\"\\s*:\\s*\"([^\"]+)\"".r.findFirstMatchIn(extra).map(_.group(1)).getOrElse(if (extra.trim.startsWith("http")) extra.trim else "")

    def keep(game : String, s : Said) : String = synchronized {
        loaded
        var id = ""
        while (id.isEmpty || said.containsKey(id))
            id = java.lang.Long.toString(System.currentTimeMillis, 36) + scala.util.Random.alphanumeric.take(4).mkString.toLowerCase
        said.put(id, s)
        Ranking.append(kept, List(id, game, s.name, s.avatar, s.gif, Casualties.escape(s.text)).map(_.replace("\t", " ")).mkString("\t"))
        id
    }

    // the voice's picture as the bot's emoji (tools/lfg-emoji.py, "voice:<file name>"), from its avatar URL
    def emoji(avatar : String) : Option[(String, String, Boolean)] = {
        val stem = avatar.split('/').lastOption.getOrElse("").stripSuffix(".png")
        if (stem.isEmpty) None else Lfg.iconEmoji("voice:" + stem)
    }

    // the visible line
    def teaser(s : Said) : String = emoji(s.avatar).map(e => Lfg.emojiText(e) + " ").getOrElse("📨 ") + "A message from **" + s.name + "**"

    // the button, put beside the post's own (a turn ping's 🔗): components is a JSON array of action rows, or ""
    def button(id : String, s : Said, components : String) : String = {
        val e = emoji(s.avatar).map(e => "{\"name\":" + Tournament.json(e._1) + ",\"id\":" + Tournament.json(e._2) + "}").getOrElse("{\"name\":\"💬\"}")
        val b = "{\"type\":2,\"style\":1,\"label\":\"Tap to see\",\"emoji\":" + e + ",\"custom_id\":" + Tournament.json("said:" + id) + "}"
        // into the first row, which holds at most 5 buttons (the turn pings' have one)
        val row = "\"components\":["
        if (components.contains(row)) components.replaceFirst(java.util.regex.Pattern.quote(row), java.util.regex.Matcher.quoteReplacement(row + b + ","))
        else "[{\"type\":1,\"components\":[" + b + "]}]"
    }

    // a tap (custom_id "said:<id>", Lfg.interaction): the message, only to whoever tapped
    def show(id : String) : String = {
        val s = try { loaded ; Option(said.get(id)) } catch { case e : Throwable => println("Voices: " + id + " failed: " + e) ; None }
        s match {
            case None => Lfg.privately("That message has gone missing. Whatever it said, it was probably rude.")
            case Some(s) =>
                val author = "{\"name\":" + Tournament.json(s.name) + (if (s.avatar.nonEmpty) ",\"icon_url\":" + Tournament.json(s.avatar) else "") + "}"
                val embed = "{\"color\":8798896,\"author\":" + author + ",\"description\":" + Tournament.json(s.text.take(4000)) +
                    (if (s.gif.nonEmpty) ",\"image\":{\"url\":" + Tournament.json(s.gif) + "}" else "") + "}"
                "{\"type\":4,\"data\":{\"flags\":64,\"allowed_mentions\":{\"parse\":[]},\"embeds\":[" + embed + "]}}"
        }
    }
}
