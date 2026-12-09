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

  def runGoodGoldenTest(codes: List[(FileName, String)], input: String, expectedOutput: Option[String]): Unit =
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

  def runBadGoldenTest(codes: List[(FileName, String)], input: String): Unit =
    val (consoleOut, result) = Await.result(
      Future(
        AlgorabProgram.withInput(input)(runProgram(codes*))
      )(using ExecutionContext.global),
      3.seconds
    )

    val errors = result.printedErrors
    
    assert(!errors.isEmpty)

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

    def getSiblingFile(file: Path, fileBase: String, extension: String): Option[String] =
      val siblingFile = s"$fileBase.$extension"
      val hasSibling = Files.exists(file.resolveSibling(siblingFile))
      if hasSibling then Some(siblingFile)
      else None

    def getTestInfo(file: Path): (String, String, Option[String]) =
      val fileName = file.getFileName().toString
      val fileBase =
        if fileName.endsWith(".algo") then fileName.substring(0, fileName.length - 5)
        else fileName
      (
        fileName,
        fileBase,
        getSiblingFile(file, fileBase, "input")
      )

    val goodCases: List[Expr[Unit]] = listResources(getResourcePath("/golden/good")).filter(isTestCase).map(file =>
      val (fileName, fileBase, inputFile) = getTestInfo(file)
      val outputFile = getSiblingFile(file, fileBase, "output")
      val fileNameExpr = Expr(fileName)
      val inputFileExpr = Expr(inputFile)
      val outputFileExpr = Expr(outputFile)
      '{
        test($fileNameExpr):
          val codes = readAllResources("/golden/good/" + $fileNameExpr)
          val expectedOutput = $outputFileExpr.map(file => readResource("/golden/good/" + file).replaceAll("\r\n|\r", "\n"))
          val input = $inputFileExpr.fold("")(file => readResource("/golden/good/" + file))
          runGoodGoldenTest(codes, input, expectedOutput)
      }
    )

    val badCases: List[Expr[Unit]] = listResources(getResourcePath("/golden/bad")).filter(isTestCase).map(file =>
      val (fileName, fileBase, inputFile) = getTestInfo(file)
      val fileNameExpr = Expr(fileName)
      val inputFileExpr = Expr(inputFile)
      '{
        test($fileNameExpr):
          val codes = readAllResources("/golden/bad/" + $fileNameExpr)
          val input = $inputFileExpr.fold("")(file => readResource("/golden/bad/" + file))
          runBadGoldenTest(codes, input)
      }
    )

    val allCases = goodCases ++ badCases

    '{
      test("good"):
        ${Block(goodCases.map(_.asTerm).toList, '{()}.asTerm).asExprOf[Unit]}

      test("bad"):
        ${Block(badCases.map(_.asTerm).toList, '{()}.asTerm).asExprOf[Unit]}   
    }