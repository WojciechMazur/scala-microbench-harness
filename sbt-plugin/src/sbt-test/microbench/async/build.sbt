lazy val benchmarks = FixtureBuild.matrix("jvm", "native", "js", "wasm") { platform =>
  FixtureBuild.fixtureDirectories("async") ++ Seq(
    Compile / sources := (Compile / sources).value.filterNot(_.getName == "AsyncMain.scala")
  ) ++ AsyncChecks.settings(baseDirectory)
}

// SMH's own JVM harness, which awaits asynchronous results; the JMH plugin row is upstream JMH, which refuses them.
lazy val smh = project
  .in(file("smh"))
  .settings(
    scalaVersion := sys.props("microbench.scala.version"),
    libraryDependencies += sys.props("plugin.organization") %% "microbench" % sys.props("plugin.version"),
    Compile / unmanagedSourceDirectories += FixtureBuild.fixtures / "async",
    Compile / sources := (Compile / sources).value.filterNot(_.getParentFile.getName == "js"),
    run / fork := true,
    // The forked JVM writes results to its working directory, the project directory.
    AsyncChecks.settings(baseDirectory)
  )

lazy val root = project.in(file(".")).settings(FixtureBuild.commands)
