import BuildSettings.*
import sbtbuildinfo.BuildInfoPlugin

addSbtPlugin("com.eed3si9n" % "sbt-buildinfo" % "0.13.2")
addSbtPlugin("org.scala-native" % "sbt-scala-native" % scalaNativeVersion)
addSbtPlugin("org.scala-js" % "sbt-scalajs" % sbtScalaJSVersion)
addSbtPlugin("pl.project13.scala" % "sbt-jmh" % sbtJmhVersion)
addSbtPlugin("com.github.sbt" % "sbt-ci-release" % "1.12.1")

Compile / unmanagedSourceDirectories += baseDirectory.value.getParentFile / "sbt-plugin/src/main/scala"

// The build uses the plugin sources for the example matrices as well.
enablePlugins(BuildInfoPlugin)
pluginBuildInfoSettings

Compile / unmanagedSources ++= reportingSources(baseDirectory.value.getParentFile)

libraryDependencies += "com.lihaoyi" %% "scalatags" % scalaTagsVersion
