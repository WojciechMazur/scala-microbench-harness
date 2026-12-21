import scala.scalanative.build.LTO
import scala.scalanative.sbtplugin.ScalaNativePlugin.autoImport.nativeConfig

import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.scalaJSLinkerConfig

lazy val benchmarks = FixtureBuild.matrix("native", "js", "wasm") { platform =>
  val optimized = platform match {
    case "native" =>
      Seq(
        nativeConfig ~= (_.withDump(true))
      )
    case "wasm" =>
      // The Wasm inspector reads the text format, which the linker only emits when pretty-printing.
      FixtureBuild.nodeImport(IntegrityChecks.observeHost) :+ (scalaJSLinkerConfig ~= (_.withPrettyPrint(true)))
    case _ =>
      FixtureBuild.nodeImport(IntegrityChecks.observeHost)
  }
  optimized ++ FixtureBuild.only("IntegrityBenchmark.scala") ++ IntegrityChecks.settings(platform)
}

lazy val root = project.in(file(".")).settings(FixtureBuild.commands)
