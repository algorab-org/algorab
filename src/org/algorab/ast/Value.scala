package org.algorab.ast

import org.algorab.ast.typed.Type
import org.algorab.runtime.Runtime
import scala.collection.mutable

opaque type Value <: Value.Raw = Value.Raw
object Value:
  type Raw = Boolean | Int | Double | Char | String | Unit | Array[Any]
  | FunctionRef | MethodRef | BuiltinFunction | Instance | Null

  given CanEqual[Value, Value] = CanEqual.derived

  inline def apply(value: Raw): Value = value

  inline def unapply(value: Raw): Value = value

  def default(tpe: Type): Value = tpe match
    case Type.Boolean => false
    case Type.Int     => 0
    case Type.Float   => 0.0
    case Type.Char    => '\u0000'
    case _            => null

  def toString(value: Value): String = value match
    case FunctionRef(id)    => s"<function $id>"
    case BuiltinFunction(f) => "<builtin function>"
    case _: Unit            => "Unit"
    case array: Array[Any]  => array.map(value => Value.toString(value.asInstanceOf[Value])).mkString("Array(", ", ", ")")
    case _                  => value.toString()

  case class FunctionRef(id: FunctionId)

  object FunctionRef:
    def apply(id: FunctionId): Value = new FunctionRef(id)

  case class MethodRef(id: FunctionId, receiver: Value)

  object MethodRef:
    def apply(id: FunctionId, receiver: Value): Value = new MethodRef(id, receiver)

  case class BuiltinFunction(f: Seq[Value] => Runtime[Value])

  object BuiltinFunction:
    def apply(f: Seq[Value] => Runtime[Value]): Value = new BuiltinFunction(f)

  case class Instance(classId: SymbolId, fields: mutable.Map[SymbolId, Value])

  object Instance:
    def apply(classId: SymbolId, fields: mutable.Map[SymbolId, Value]): Value = new Value.Instance(classId, fields)