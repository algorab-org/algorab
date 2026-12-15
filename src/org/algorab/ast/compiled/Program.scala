package org.algorab.ast.compiled

import org.algorab.ast.SymbolId
import org.algorab.ast.FunctionId

/**
 * A compiled program.
 *
 * @param modules the compiled modules
 * @param functions the compiled functions
 * @param owners the module owner of each global symbol
 */
case class Program(
    modules: Map[SymbolId, Module],
    functions: Map[FunctionId, Function],
    classes: Map[SymbolId, ClassInfo],
    owners: Map[SymbolId, SymbolId]
)
