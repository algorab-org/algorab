package org.algorab.ast.typed

import org.algorab.ast.SymbolId
import org.algorab.util.SourcePosition

enum Parent:
  case Class(symbol: SymbolId, args: List[Expr], position: SourcePosition)
  case Trait(symbol: SymbolId, position: SourcePosition)

  def symbol: SymbolId

  def position: SourcePosition