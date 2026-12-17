scalaVersion := "2.13.18"

/** For packaging (jpackage, native-image): the game as the-wall.jar plus its libraries, in target/jars. */
lazy val stageJars = taskKey[Unit]("Copies the game jar and its libraries to target/jars")

lazy val root = rootProject
  .settings(
    name := "wall",
    libraryDependencies ++= Seq(
      "org.scala-lang.modules" %% "scala-swing" % "3.0.0",
      "org.typelevel"          %% "cats-core"   % "2.13.0",
      "org.scalameta"          %% "munit"       % "1.2.3" % Test
    ),
    Compile / mainClass := Some("wall.Main"),
    run / fork := true,
    // Uncached: it writes files, so it must run every time (sbt 2 would otherwise skip it on a cache hit).
    stageJars := Def.uncached {
      val converter = fileConverter.value
      val game      = converter.toPath((Compile / packageBin).value).toFile
      val libraries = (Runtime / dependencyClasspathAsJars).value.map(entry => converter.toPath(entry.data).toFile)
        .filterNot(_.getName == game.getName) // sbt 2 lists the game's own jar among them too
      val out       = baseDirectory.value / "target" / "jars"
      IO.delete(out)
      IO.copyFile(game, out / "the-wall.jar")
      libraries.foreach(jar => IO.copyFile(jar, out / jar.getName))
    }
  )
