package org.algorab.thisLowering

import org.algorab.util.Table
import org.algorab.ast.SymbolId
import org.algorab.ast.Symbol
import purelogic.*

case class ThisLoweringContext(
  symbols: Table[SymbolId, Symbol]
)

object ThisLoweringContext:

  def getOwningClass(symbol: SymbolId): ThisLowering[Option[SymbolId]] =
    read[ThisLoweringContext].symbols(symbol).owner.filter(read.symbols(_).isInstanceOf[Symbol.Class])