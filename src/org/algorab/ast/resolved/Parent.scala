package org.algorab.ast.resolved

import org.algorab.ast.SymbolId
import org.algorab.util.SourcePosition

enum Parent:
  case Class(symbol: SymbolId, typeArgs: List[Type], args: List[Argument], position: SourcePosition)
  case Trait(symbol: SymbolId, typeArgs: List[Type], position: SourcePosition)

  def symbol: SymbolId

  def typeArgs: List[Type]

  def position: SourcePosition