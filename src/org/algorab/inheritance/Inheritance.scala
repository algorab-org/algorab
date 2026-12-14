package org.algorab.inheritance

import purelogic.State
import org.algorab.AlgorabProgram
import org.algorab.util.Table
import org.algorab.ast.SymbolId
import org.algorab.ast.Symbol
import org.algorab.ast.ScopeId
import org.algorab.resolution.ResolutionScope

type Inheritance[+A] = State[InheritanceContext] ?=> A

object Inheritance:

  def apply[A](symbols: Map[SymbolId, Symbol], scopes: Map[ScopeId, ResolutionScope])(program: Inheritance[A]): AlgorabProgram[A] =
    State(InheritanceContext(symbols, scopes, Map.empty))(program)._2