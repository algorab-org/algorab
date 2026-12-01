package org.algorab.typing

import org.algorab.AlgorabProgram
import org.algorab.ast.Symbol
import org.algorab.ast.SymbolId
import org.algorab.ast.resolved.Definition
import org.algorab.util.Table
import purelogic.*
import org.algorab.ast.ScopeId
import org.algorab.resolution.ResolutionScope

/**
 * A program to be evaluated during the typing phase.
 */
type Typing[+A] = (State[TypeContext], Writer[TypeError]) ?=> A

object Typing:

  /**
   * Partially evaluate the given [[Typing]] program to an [[AlgorabProgram]].
   *
   * @param symbols the symbol table generated during the name resolution phase
   * @param declarations the declaration of each user-defined symbol generated during the name resolution phase
   * @param program the program to evaluate
   * @return an [[AlgorabProgram]] describing the same computation, with phase-specific effects evaluated
   */
  def apply[A](symbols: Table[SymbolId, Symbol], scopes: Table[ScopeId, ResolutionScope], declarations: Map[SymbolId, Definition])
    (program: Typing[A]): AlgorabProgram[(Table[SymbolId, Symbol], A)] =
    val (ctx, result) = State(TypeContext.default(symbols, scopes, declarations))(program)
    (ctx.symbols, result)
