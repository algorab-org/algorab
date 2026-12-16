package org.algorab.ast.raw

import org.algorab.ast.Identifier

/**
 * An algorab argument such as variable or function declaration.
 */
enum Argument:
  case Positional(expr: Expr, variadic: Boolean)
