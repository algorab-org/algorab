package org.algorab.thisLowering

import purelogic.*
import org.algorab.util.Table
import org.algorab.ast.SymbolId
import org.algorab.ast.Symbol

type ThisLowering[+A] = Reader[ThisLoweringContext] ?=> A

object ThisLowering:

  def apply[A](symbols: Table[SymbolId, Symbol])(program: ThisLowering[A]): A =
    Reader(ThisLoweringContext(symbols))(program)