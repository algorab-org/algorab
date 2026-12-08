package org.algorab.ast

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import org.algorab.util.Table

/**
 * A reference relative name. Does not have to be unique since shadowing is allowed.
 */
type Identifier = Identifier.T
object Identifier extends RefinedSubtype[String, Match["[a-zA-Z][a-zA-Z0-9]*"]]

/**
 * An unique symbol identifier.
 */
type SymbolId = SymbolId.T
object SymbolId extends RefinedType[Int, GreaterEqual[-2]]:

  extension (x: SymbolId)

    /**
     * Add a positive integer to this symbol id.
     *
     * @param y a positive integer
     * @return this symbol id's value + [[y]]
     */
    def +(y: Int :| Positive0): SymbolId = SymbolId.assume(x.value + y)

    /**
     * Like [[scala.math.max]] but for [[SymbolId]].
     *
     * @param y the other symbol id to compare
     * @return the biggest symbol id between this one and [[y]]
     */
    def max(y: SymbolId): SymbolId = SymbolId.assume(math.max(x.value, y.value))

  given CanEqual[SymbolId, SymbolId] = CanEqual.derived
  given Table.Key[SymbolId] = Table.Key.refined

  val ThisTerm: SymbolId = SymbolId(-2)
  val Invalid: SymbolId = SymbolId(-1)
  val Root: SymbolId = SymbolId(0)

  val AnyType: SymbolId = SymbolId(1)
  val UnitType: SymbolId = SymbolId(2)
  val BooleanType: SymbolId = SymbolId(3)
  val IntType: SymbolId = SymbolId(4)
  val FloatType: SymbolId = SymbolId(5)
  val CharType: SymbolId = SymbolId(6)
  val StringType: SymbolId = SymbolId(7)
  val ArrayType: SymbolId = SymbolId(8)

  val UnitTerm: SymbolId = SymbolId(9)
  val ToFloatTerm: SymbolId = SymbolId(10)
  val PrintLnTerm: SymbolId = SymbolId(11)
  val ReadIntTerm: SymbolId = SymbolId(12)
  val ReadFloatTerm: SymbolId = SymbolId(13)
  val ArrayTerm: SymbolId = SymbolId(14)
  val ArraySizeTerm: SymbolId = SymbolId(15)

/**
 * An unique scope identifier.
 */
type ScopeId = ScopeId.T
object ScopeId extends RefinedType[Int, GreaterEqual[-1]]:

  extension (x: ScopeId)
    /**
     * Add a positive integer to this scope id.
     *
     * @param y a positive integer
     * @return this scope id's value + [[y]]
     */
    def +(y: Int :| Positive0): ScopeId = ScopeId.assume(x.value + y)

  given Table.Key[ScopeId] = Table.Key.refined

  val Invalid: ScopeId = ScopeId(-1)
  val Root: ScopeId = ScopeId.Root

type InstructionPosition = InstructionPosition.T
object InstructionPosition extends RefinedType[Int, Positive0]:

  extension (x: InstructionPosition)

    /**
     * Add a positive integer to this instruction position.
     *
     * @param y a positive integer
     * @return this position's value + [[y]]
     */
    def +(y: Int :| Positive0): InstructionPosition = InstructionPosition.assume(x.value + y)

    /**
     * Substract an integer from this instruction position.
     * Note that this operation can lead to a negative instruction position.
     *
     * @param y an integer
     * @return this position's value + [[y]]
     */
    def -(y: Int): InstructionPosition = InstructionPosition.assume(x.value - y)

type ParamCount = ParamCount.T
object ParamCount extends RefinedType[Int, Positive0]

type FunctionId = FunctionId.T
object FunctionId extends RefinedType[Int, Positive0]:

  // inline def fromSymbol(id: SymbolId): FunctionId = FunctionId.applyUnsafe(id.value)

  given CanEqual[FunctionId, FunctionId] = CanEqual.derived
  given Table.Key[FunctionId] = Table.Key.refined

  val Root: FunctionId = FunctionId(0)