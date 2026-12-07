package org.algorab.test

import java.net.URI
import java.net.URL
import java.nio.file.FileSystems
import java.nio.file.Path
import java.nio.file.Paths
import java.nio.file.Files
import java.util.stream.Collectors
import java.util.NoSuchElementException
import scala.jdk.CollectionConverters.*
import scala.quoted.*
import utest.*
import scala.util.Using
import scala.io.Source
import org.algorab.parsing.ExprParser
import org.algorab.AlgorabProgram
import org.algorab.runProgram
import scala.annotation.tailrec
import java.nio.charset.StandardCharsets
import scala.concurrent.Await
import scala.concurrent.duration.DurationInt
import scala.concurrent.Future
import scala.concurrent.ExecutionContext
import org.algorab.util.FileName
import org.algorab.show.Printer

object resources:

  def getResourcePath(url: URL): Path =
    if url.getProtocol == "file" then Paths.get(url.toURI)
    else
      val strings = url.toString.split("!")
      val jarFS = FileSystems.newFileSystem(URI.create(strings(0)), java.util.HashMap())
      jarFS.getPath(strings(1))

  def getResourcePath(path: String): Path = getResourcePath(this.getClass.getResource(path))

  def listResources(path: Path): List[Path] =
    Files
      .list(path)
      .collect(Collectors.toList())
      .asScala
      .toList

  def listResourceTree(path: Path): List[Path] =
    if Files.isRegularFile(path) then List(path)
    else listResources(path).flatMap(listResourceTree)

  def readResource(path: String): String =
    Using.resource(Source.fromInputStream(classOf[resources.type].getResourceAsStream(path)))(_.mkString)

  def readAllResources(root: String): List[(FileName, String)] =
    val rootPath = getResourcePath(root)
    listResourceTree(rootPath).map(path =>
      val relativized = rootPath.relativize(path).toString
      
      (
        FileName.assume(if relativized.isBlank then path.getFileName().toString() else relativized),
        Files.readString(path, StandardCharsets.UTF_8)
      )
    )

  def readResourceLines(path: String): Iterable[String] =
    Using.resource(Source.fromInputStream(classOf[resources.type].getResourceAsStream(path)))(_.getLines().toSeq)

  def runGoldenTest(codes: List[(FileName, String)], input: String, expectedOutput: Option[String]): Unit =
    val (consoleOut, result) = Await.result(
      Future(
        AlgorabProgram.withInput(input)(runProgram(codes*))
      )(using ExecutionContext.global),
      3.seconds
    )

    val errors = result.printedErrors
    assert(
      consoleOut != null,
      errors.isEmpty,
      result.output.isDefined,
      consoleOut.isInstanceOf[Any] && expectedOutput.forall(_ == consoleOut)
    )

  /** Transparent inline entry point that triggers [[goldenTestsImpl]] at the call site.
    *
    * Inlining is required so that the generated utest `test(…)` calls are placed directly
    * in the surrounding `Tests` block, where utest can register them.
    */
  transparent inline def goldenTests(): Unit =
    ${goldenTestsImpl()}

  /** Compile-time macro that synthesises one `test(filename) { … }` expression per `.algo` file.
    *
    * At compile time:
    *   1. [[listResources]] scans `golden/good/` for `.algo` files.
    *   1. For each file, it lifts the filename, presence of a `.output` sibling, and presence
    *      of a `.input` sibling as `Expr` literals.
    *   1. A `Block` of utest `test(…)` calls is returned, to be spliced at the call site.
    *
    * Adding a new `.algo` file to the resources directory automatically creates a new test
    * case on the next compilation — no manual test registration is required.
    *
    * @return a `Expr[Unit]` whose tree is a block of utest `test(…)` calls
    */
  def goldenTestsImpl()(using Quotes): Expr[Unit] =
    import quotes.reflect.*

    def isTestCase(path: Path): Boolean =
      (Files.isDirectory(path) && !path.toString.endsWith(".disabled")) || path.toString.endsWith(".algo")

    val cases: List[Expr[Unit]] = listResources(getResourcePath("/golden/good")).filter(isTestCase).map(file =>
      val fileStr = file.getFileName().toString
      val fileName = Expr(fileStr)
      val fileBase =
        if fileStr.endsWith(".algo") then fileStr.substring(0, fileStr.length - 5)
        else fileStr
      val outputFile = s"$fileBase.output"
      val outputName = Expr(outputFile)
      val hasOutput = Expr(Files.exists(file.resolveSibling(outputFile)))
      val inputFile = s"$fileBase.input"
      val inputName = Expr(inputFile)
      val hasInput = Expr(Files.exists(file.resolveSibling(inputFile)))
      '{
        test($fileName):
          val codes = readAllResources("/golden/good/" + $fileName)
          val expectedOutput =
            if $hasOutput then Some(readResource("/golden/good/" + $outputName).replaceAll("\r\n|\r", "\n"))
            else None
          val input =
            if $hasInput then readResource("/golden/good/" + $inputName)
            else ""
          runGoldenTest(codes, input, expectedOutput)
      }
    )

    Block(cases.map(_.asTerm).toList, '{()}.asTerm).asExprOf[Unit]