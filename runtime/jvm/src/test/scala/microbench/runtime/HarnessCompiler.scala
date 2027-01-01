package microbench.runtime

import java.io.File
import java.net.URLClassLoader
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import microbench.internal.InventoryEntry

/** Compiles benchmark sources and then, as the sbt plugin does, a generated source that derives their harnesses. */
object HarnessCompiler:

  val classpath: String =
    val stream = getClass.getResourceAsStream("/harness-test.classpath")
    try new String(stream.readAllBytes(), UTF_8)
    finally stream.close()

  private def scalac(output: Path, sources: Seq[Path]): Boolean = scalacReporting(output, sources)._1

  /** Compiles and returns whether it succeeded, with the warnings it reported. */
  private def scalacReporting(output: Path, sources: Seq[Path]): (Boolean, Vector[String]) =
    val arguments = Array("-classpath", output.toString + File.pathSeparator + classpath, "-d", output.toString)
    val reporter = dotty.tools.dotc.Main.process(arguments ++ sources.map(_.toString))
    (!reporter.hasErrors, reporter.allWarnings.map(_.message).toVector)

  private def generatedName(cls: String): String = cls.substring(cls.lastIndexOf('.') + 1)

  /** Second compilation stage: one object per benchmark class, holding its harness and inventory. */
  def derive(output: Path, classes: Seq[String]): Boolean = deriveReporting(output, classes)._1

  private def deriveReporting(output: Path, classes: Seq[String]): (Boolean, Vector[String]) =
    val source = output.getParent.resolve("Generated.scala")
    val objects = classes.map { cls =>
      s"""object ${generatedName(cls)} {
         |  val suite: microbench.runtime.Suite = microbench.runtime.Harness.derive[$cls]
         |  val inventory: Array[microbench.internal.InventoryEntry] = microbench.internal.Inventory.of[$cls]
         |}""".stripMargin
    }
    Files.write(source, objects.mkString("package generated\n", "\n", "\n").getBytes(UTF_8))
    scalacReporting(output, Seq(source))

  private def generated(loader: ClassLoader, cls: String): AnyRef =
    loader.loadClass("generated." + generatedName(cls) + "$").getField("MODULE$").get(null)

  def suite(loader: ClassLoader, cls: String): Suite =
    val module = generated(loader, cls)
    module.getClass.getMethod("suite").invoke(module).asInstanceOf[Suite]

  def inventory(loader: ClassLoader, cls: String): Vector[InventoryEntry] =
    val module = generated(loader, cls)
    module.getClass.getMethod("inventory").invoke(module).asInstanceOf[Array[InventoryEntry]].toVector

  /** Recompiles `sources` into an existing output directory, without deriving harnesses. */
  def recompile(output: Path, sources: Path*): Boolean = scalac(output, sources)

  def compile(source: String, derive: Seq[String] = Seq("bench.Example"))(check: (Boolean, Path) => Unit): Unit =
    compileReporting(source, derive)((success, output, _) => check(success, output))

  /** [[compile]], also passing the warnings of deriving the harnesses. */
  def compileReporting(source: String, derive: Seq[String] = Seq("bench.Example"))(
      check: (Boolean, Path, Vector[String]) => Unit
  ): Unit =
    val directory = Files.createTempDirectory("benchmark-harness-")
    val output = Files.createDirectory(directory.resolve("classes"))
    val input = directory.resolve("Benchmark.scala")
    Files.write(input, source.getBytes(UTF_8))
    try
      val (derived, warnings) =
        if !scalac(output, Seq(input)) then (false, Vector.empty)
        else if derive.isEmpty then (true, Vector.empty)
        else deriveReporting(output, derive)
      check(derived, output, warnings)
    finally
      val files = Files.walk(directory)
      try files.iterator().asScala.toVector.reverse.foreach(Files.delete)
      finally files.close()

  def withLoader[A](output: Path)(body: URLClassLoader => A): A =
    val loader = new URLClassLoader(Array(output.toUri.toURL), getClass.getClassLoader)
    try body(loader)
    finally loader.close()

end HarnessCompiler
