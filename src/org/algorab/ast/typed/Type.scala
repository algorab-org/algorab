package org.algorab.ast.typed

import org.algorab.ast.Symbol
import org.algorab.ast.SymbolId

/**
 * A parsed type.
 */
enum Type derives CanEqual:

  // TODO make it a pseudoclass?
  case Nothing

  /**
   * A reference to a declared class.
   *
   * @param symbol the unique id of the referenced class
   */
  case Instance(symbol: SymbolId)

  /**
   * The type of a function.
   *
   * @param inputs the type of the function's parameters
   * @param output the return type of the function
   */
  case Function(inputs: List[Type], output: Type)

  case TypeFunction(params: List[SymbolId], output: Type)

  case Apply(tpe: Type, args: List[Type])

  /**
   * An inferred type aka not explicitly typed in the source.
   */
  case Invalid

object Type:

  val Any: Type = Type.Instance(SymbolId.AnyType)
  val Unit: Type = Type.Instance(SymbolId.UnitType)
  val Boolean: Type = Type.Instance(SymbolId.BooleanType)
  val Int: Type = Type.Instance(SymbolId.IntType)
  val Float: Type = Type.Instance(SymbolId.FloatType)
  val Char: Type = Type.Instance(SymbolId.CharType)
  val String: Type = Type.Instance(SymbolId.StringType)
  val Array: Type = Type.Instance(SymbolId.ArrayType)

  def ArrayOf(tpe: Type): Type = Type.Apply(Type.Array, List(tpe))
