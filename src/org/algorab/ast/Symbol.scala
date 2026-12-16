package org.algorab.ast

import org.algorab.util.SourcePosition

/**
 * A symbol represents a declared member like a variable or a function.
 */
sealed trait Symbol derives CanEqual:

  /**
   * The id of this symbol.
   */
  def id: SymbolId

  /**
   * The namespace owner of this symbol.
   */
  def owner: Option[SymbolId]

  /**
   * The name of this symbol, usually used for reporting purpose.
   */
  def name: Identifier

object Symbol:

  /**
   * A valid symbol.
   */
  sealed trait Valid extends Symbol:

    /**
     * The source position of this symbol's declaration.
     */
    def position: SourcePosition

    /**
     * Set the owner of this symbol.
     *
     * @param owner the new owner of this symbol
     * @return a copy of this symbol with the new owner
     */
    def withOwner(owner: SymbolId): Symbol.Valid = this match
      case Variable(id, name, _, mutable, position)          => Variable(id, name, Some(owner), mutable, position)
      case Function(id, name, _, open, overriding, position) => Function(id, name, Some(owner), open, overriding, position)
      case Class(id, name, _, memberScope, constructor, classParent, companionObject, open, position) =>
        Class(id, name, Some(owner), memberScope, constructor, classParent, companionObject, open, position)
      case Object(id, name, _, memberScope, companionClass, position) => Object(id, name, Some(owner), memberScope, companionClass, position)
      case TypeAlias(id, name, _, position)                           => TypeAlias(id, name, Some(owner), position)
      case _                                                          => throw AssertionError(s"withOwner with $this")

  /**
   * A symbol that can be referenced by a namespace.
   */
  sealed trait Namespace extends Symbol, Valid:

    /**
     * The scope containing this symbol's members.
     */
    def memberScope: ScopeId

  /**
   * A variable.
   *
   * @param id the id of this symbol
   * @param name the name of this symbol
   * @param owner the owner of this symbol
   * @param mutable whether or not this variable is mutable
   * @param position the source position of this symbol's declaration
   */
  case class Variable(
      id: SymbolId,
      name: Identifier,
      owner: Option[SymbolId],
      mutable: Boolean,
      position: SourcePosition
  ) extends Valid

  /**
   * A function.
   *
   * @param id the id of this symbol
   * @param name the name of this symbol
   * @param owner the owner of this symbol
   * @param position the source position of this symbol's declaration
   */
  case class Function(
      id: SymbolId,
      name: Identifier,
      owner: Option[SymbolId],
      open: Boolean,
      overriding: Boolean,
      position: SourcePosition
  ) extends Valid

  // TODO add Map[Identifier, Definition (SymbolId)]

  /**
   * A class.
   *
   * @param id the id of this symbol
   * @param name the name of this symbol
   * @param owner the owner of this symbol
   * @param position the source position of this symbol's declaration
   */
  case class Class(
      id: SymbolId,
      name: Identifier,
      owner: Option[SymbolId],
      memberScope: ScopeId,
      constructor: SymbolId,
      classParent: SymbolId,
      companionObject: SymbolId,
      open: Boolean,
      position: SourcePosition
  ) extends Valid

  /**
   * An object.
   *
   * @param id the id of this symbol
   * @param name the name of this symbol
   * @param owner the owner of this symbol
   * @param position the source position of this symbol's declaration
   */
  case class Object(
      id: SymbolId,
      name: Identifier,
      owner: Option[SymbolId],
      memberScope: ScopeId,
      companionClass: Option[SymbolId],
      position: SourcePosition
  ) extends Valid

  /**
   * A type alias.
   *
   * @param id the id of this symbol
   * @param name the name of this symbol
   * @param owner the owner of this symbol
   * @param position the source position of this symbol's declaration
   */
  case class TypeAlias(
      id: SymbolId,
      name: Identifier,
      owner: Option[SymbolId],
      position: SourcePosition
  ) extends Valid

  /**
   * A package.
   *
   * @param id the id of this symbol
   * @param name the name of this symbol
   * @param owner the owner of this symbol
   * @param memberScope the scope containing this symbol's members
   */
  case class Package(id: SymbolId, name: Identifier, owner: Option[SymbolId], memberScope: ScopeId) extends Namespace:
    override def position: SourcePosition = SourcePosition.BuiltIn

  /**
   * The root symbol, ancestor of all symbols.
   *
   * @param id the id of this symbol
   * @param name the name of this symbol
   * @param owner the owner of this symbol
   * @param memberScope the scope containing this symbol's members
   */
  case object Root extends Namespace:
    override def id: SymbolId = SymbolId.Root
    override def name: Identifier = Identifier("root")
    override def owner: Option[SymbolId] = None
    override def memberScope: ScopeId = ScopeId.Root
    override def position: SourcePosition = SourcePosition.BuiltIn

  /**
   * An invalid symbol.
   */
  case object Invalid extends Symbol:
    override def id: SymbolId = SymbolId.Invalid
    override def owner: Option[SymbolId] = None

    override def name: Identifier = Identifier.assume("<invalid>")
