lazy val benchmarks = FixtureBuild.matrix("jvm", "native", "js", "wasm") { platform =>
  FixtureBuild.fixtureDirectories("profilers") ++ FixtureBuild.only("ProfilerBenchmarks.scala")
}

// SMH's own JVM harness, which `microbench.run` uses without the plugin; the JMH plugin row is upstream JMH.
lazy val smh = project
  .in(file("smh"))
  .settings(
    scalaVersion := sys.props("microbench.scala.version"),
    libraryDependencies += sys.props("plugin.organization") %% "microbench" % sys.props("plugin.version"),
    Compile / unmanagedSourceDirectories += FixtureBuild.fixtures / "profilers",
    run / fork := true
  )

lazy val root = project.in(file(".")).settings(FixtureBuild.commands, ProfilerChecks.rootSettings)
