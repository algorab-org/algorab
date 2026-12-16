package org.algorab

import org.algorab.ast.typed.Program
import org.algorab.compilation.Compilation
import org.algorab.compilation.Compiler
import org.algorab.parsing.AlgorabParser
import org.algorab.parsing.ExprParser
import org.algorab.parsing.FileInfo
import org.algorab.parsing.TokenLexer
import org.algorab.resolution.Resolution
import org.algorab.resolution.Resolver
import org.algorab.runtime.VM
import org.algorab.show.ShowContext
import org.algorab.typing.Typer
import org.algorab.util.FileName
import org.algorab.thisLowering.ThisLowerer
import purelogic.*
import org.algorab.util.Table
import org.algorab.ast.SymbolId
import org.algorab.ast.Symbol
import org.algorab.inheritance.InheritancePhase

/**
 * Analyze an Algorab program represented by its sources.
 * It's typically all the frontend phases.
 *
 * @param sources the program sources
 * @return the typed modules
 */
def analyzeProgram(sources: (FileName, String)*): AlgorabProgram[(Table[SymbolId, Symbol], Seq[Program])] =
  val sourceInfos = sources.map((name, source) => name -> (FileInfo.fromSource(name, source), source))
  AlgorabProgram.registerSources(sourceInfos.toMap)
  val parsed = sourceInfos.map((_, infoSource) => AlgorabParser(infoSource._1, infoSource._2))
  val (resolvedContext, resolvedPrograms) = Resolver(parsed)
  AlgorabProgram.registerSymbols(resolvedContext.symbols.entries)

  val (typeContext, typedPrograms) = Typer(resolvedContext.symbols, resolvedContext.scopes, resolvedContext.declarations)(resolvedPrograms)
  (
    typeContext.symbols,
    InheritancePhase(
      typeContext.symbols.entries,
      resolvedContext.scopes.entries,
      typeContext.types.collect:
        case (id, Some(tpe)) => (id, tpe)
    )(typedPrograms)
  )

/**
 * Run an Algorab program.
 *
 * @param sources the sources of the program, typically a [[String]] by source file
 * @return currently a sequence of typed programs, probably [[Unit]] or an exit code in the future.
 */
def runProgram(sources: (FileName, String)*): AlgorabProgram[Unit] =
  val (symbols, typed) = AlgorabProgram.abortIfErrors(analyzeProgram(sources*))
  val compiled = Compiler(ThisLowerer(symbols)(typed))

  VM(compiled)
