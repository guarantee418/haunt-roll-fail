version := "0.8.140"

scalaVersion := "2.13.16"

scalacOptions := Seq(
    "-unchecked",
    "-deprecation",
    "-feature",
    "-language:postfixOps",
    "-language:implicitConversions",
    "-Xlint:infer-any",
    "-Wconf:" + List(
        "will become a keyword",
        "procedure syntax",
        "a number and a",
        "implicitConversions visible",
        "outer reference in this type test",
        "match may not be exhaustive",
        "unreachable code",
        "analysis reached max recursion depth",
        "definition should have explicit type"
    ).map("msg=" + _ + ":s").mkString(",")
)

// Which site the client is built for (2026-12-15): HRF_SITE=tactics or HRF_SITE=nort builds a separate site's client, holding only
// that game (sites/<game>/site.scala), into target/site-<game>/scala-2.13/hrf-<game>-opt.js; unset, the main site's, with every game
val hrfSite = sys.env.get("HRF_SITE").map(_.trim).filter(_.nonEmpty).getOrElse("all")

val hrfGames = Seq("root", "cthw", "dwam", "vast", "arcs", "doms", "inis", "coup", "suok", "sehi", "yarg", "nort", "bsg", "pincer", "tactics", "cyclades", "cycladesle", "oath")

Compile / unmanagedSourceDirectories ++= (if (hrfSite == "all") hrfGames else Seq(hrfSite)).map(baseDirectory.value / _)

Compile / unmanagedSourceDirectories += baseDirectory.value / "sites" / hrfSite

name := (if (hrfSite == "all") "HRF" else "HRF-" + hrfSite)

target := (if (hrfSite == "all") baseDirectory.value / "target" else baseDirectory.value / "target" / ("site-" + hrfSite))

libraryDependencies += "com.lihaoyi" %%% "fastparse" % "3.0.2"

libraryDependencies += "com.lihaoyi" %%% "pprint" % "0.7.0"

libraryDependencies += "com.lihaoyi" %%% "fansi" % "0.4.0"

libraryDependencies += "pt.kcry" %%% "blake3" % "3.1.2"

libraryDependencies += "org.scala-lang.modules" %%% "scala-collection-contrib" % "0.3.0"

Compile / sourceGenerators += Def.task {
    val file = (Compile / sourceManaged).value / "info.scala"
    IO.write(file, """package hrf { object BuildInfo { val name = "%s" ; val version = "%s" ; val time = %d ; val seed = "%s" } }""".stripMargin.format(name.value, version.value, System.currentTimeMillis % (24 * 60 * 60 * 1000), scala.util.Random.alphanumeric.take(16)))
    Seq(file)
}

Global / onChangedBuildSource := IgnoreSourceChanges

bspEnabled := false

maxErrors := 5
