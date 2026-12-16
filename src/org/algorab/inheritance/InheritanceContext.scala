package org.algorab.inheritance

import org.algorab.ast.ScopeId
import org.algorab.ast.Symbol
import org.algorab.ast.SymbolId
import org.algorab.util.Table
import purelogic.*
import scala.annotation.tailrec
import org.algorab.resolution.ResolutionScope
import org.algorab.ast.typed.Type

case class InheritanceContext(
    symbols: Map[SymbolId, Symbol],
    scopes: Map[ScopeId, ResolutionScope],
    types: Map[SymbolId, Type],
    overrides: Map[SymbolId, SymbolId]
)

object InheritanceContext:

  def getSymbol(symbol: SymbolId): Inheritance[Symbol] = get.symbols(symbol)

  def getScope(scope: ScopeId): Inheritance[Option[ResolutionScope]] = get.scopes.get(scope)

  def findParentDefinition(symbol: SymbolId, member: SymbolId): Inheritance[Option[SymbolId]] =
    val name = getSymbol(member).name
    
    @tailrec
    def rec(symbol: SymbolId, currentMatch: Option[SymbolId]): Option[SymbolId] = getSymbol(symbol) match
      case clazz: Symbol.Class => rec(clazz.classParent, getScope(clazz.memberScope).flatMap(_.localTerms.get(name)).map(_._1).orElse(currentMatch))
      case obj: Symbol.Object  => getScope(obj.memberScope).flatMap(_.localTerms.get(name).map(_._1).orElse(currentMatch))
      case Symbol.Invalid      => currentMatch
      case _                   => throw AssertionError("Instance of non-object/class")

    getSymbol(symbol) match
      case clazz: Symbol.Class => rec(clazz.classParent, None)
      case obj: Symbol.Object  => None
      case _                   => throw AssertionError(s"Instance of non-object/class")
    
  def getType(symbol: SymbolId): Inheritance[Type] = get.types(symbol)

    /**
   * Check if the first type is a subtype of the second.
   *
   * @param typeA the expected subtype
   * @param typeB the expected supertype
   * @return `true` if `typeA <: typeB`
   */
  def isSubtype(typeA: Type, typeB: Type): Inheritance[Boolean] = (typeA, typeB) match
    case (Type.Invalid, _)                                                          => true
    case (_, Type.Invalid)                                                          => true
    case (Type.Nothing, _)                                                          => true
    case (_, Type.Any)                                                              => true
    case (Type.Apply(Type.Array, List(elemA)), Type.Apply(Type.Array, List(elemB))) => isSubtype(elemA, elemB)
    case (Type.Function(inputsA, outputA), Type.Function(inputsB, outputB)) =>
      inputsA.sizeCompare(inputsB) == 0 && inputsB.zip(inputsA).forall(isSubtype) && isSubtype(outputA, outputB)
    case (Type.Instance(classA), Type.Instance(classB)) if classA != classB =>
      if classA == SymbolId.Invalid then false
      else isSubtype(
        Type.Instance(getSymbol(classA).asInstanceOf[Symbol.Class].classParent),
        typeB
      )
    case _                                                                          => typeA == typeB

  def declareOverride(overriding: SymbolId, overrided: SymbolId): Inheritance[Unit] = update(ctx =>
    ctx.copy(
      overrides = ctx.overrides.updated(overriding, overrided)
    )
  )

  def getOverrided(symbol: SymbolId): Inheritance[SymbolId] = get.overrides.getOrElse(symbol, symbol)
