package org.algorab.inheritance

import purelogic.State
import org.algorab.AlgorabProgram
import org.algorab.util.Table
import org.algorab.ast.SymbolId
import org.algorab.ast.Symbol
import org.algorab.ast.ScopeId
import org.algorab.resolution.ResolutionScope
import org.algorab.ast.typed.Type
import purelogic.Writer

type Inheritance[+A] = (State[InheritanceContext], Writer[InheritanceError]) ?=> A

object Inheritance:

  def apply[A](
    symbols: Map[SymbolId, Symbol],
    scopes: Map[ScopeId, ResolutionScope],
    types: Map[SymbolId, Type]
  )(program: Inheritance[A]): AlgorabProgram[A] =
    State(InheritanceContext(symbols, scopes, types, Map.empty))(program)._2