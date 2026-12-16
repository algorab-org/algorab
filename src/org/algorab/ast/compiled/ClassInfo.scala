package org.algorab.ast.compiled

import org.algorab.ast.SymbolId
import org.algorab.ast.FunctionId

case class ClassInfo(parent: SymbolId, constructor: FunctionId, methods: Map[SymbolId, FunctionId]):

  def withMethod(symbol: SymbolId, function: FunctionId): ClassInfo = this.copy(
    methods = methods.updated(symbol, function)
  )