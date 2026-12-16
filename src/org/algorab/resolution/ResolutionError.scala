package org.algorab.resolution

import fansi.Str
import org.algorab.AlgorabError
import org.algorab.ast.Identifier
import org.algorab.ast.Modifier
import org.algorab.ast.Symbol
import org.algorab.ast.SymbolId
import org.algorab.show.Show
import org.algorab.show.str
import org.algorab.util.SourcePosition

/**
 * An error occurring during the name resolution phase.
 */
enum ResolutionError extends AlgorabError.Frontend:

  /**
   * The referenced name does not exist.
   *
   * @param name the queried name
   * @param position the source position where the error occurred
   */
  case UnknownName(name: Identifier, position: SourcePosition)

  /**
   * The referenced symbol is used before its declaration/having been initialized.
   * This usually occurs for variables being used before their declaration.
   *
   * @param symbol the symbol used before its declaration
   * @param position the source position where the error occurred
   */
  case ForwardDeclaration(symbol: Symbol.Valid, position: SourcePosition)

  /**
   * The declared symbol has already been declared.
   *
   * @param symbol the symbol that was already declared under the same name
   * @param position the source position where the error occurred
   */
  case AlreadyDeclared(symbol: Symbol.Valid, position: SourcePosition)

  /**
   * The symbol was used as a namespace (e.g in a package declaration) while not being a namespace symbol.
   *
   * @param symbol the symbol unexpectedly used as a namespace
   * @param position the source position where the error occurred
   */
  case NotANamespace(symbol: Symbol, position: SourcePosition)

  /**
   * A non-definition statement is at the top-level of a non-script module, which is forbidden.
   *
   * @param position the source position where the error occurred
   */
  case TopLevelStatementInModule(position: SourcePosition)

  /**
   * A program can only have one script file, not multiple.
   *
   * @param position the source position where the error occurred
   */
  case MultipleScriptFiles(position: SourcePosition)

  /**
   * Nested functions are not implemented yet.
   *
   * @param position the source position where the error occurred
   */
  case NestedFunctionNotImplemented(position: SourcePosition)

  case MemberReferenceWithoutThis(member: Identifier, clazz: Identifier, position: SourcePosition)

  /**
   * The `this` keyword is used outside of a class.
   *
   * @param position the source position where the error occurred
   */
  case InvalidThis(position: SourcePosition)

  case InvalidClassParent(parent: Symbol, position: SourcePosition)

  /**
   * The symbol was used as a variable while not being a variable.
   *
   * @param symbol the symbol unexpectedly used as a variable
   * @param position the source position where the error occurred
   */
  case AssignNotVariable(symbol: Symbol, position: SourcePosition)

  /**
   * The symbol was changed like a mutable while not being mutable.
   *
   * @param symbol the symbol unexpectedly changed like a mutable
   * @param position the source position where the error occurred
   */
  case NotMutable(symbol: Symbol, position: SourcePosition)

  case InvalidModifiers(symbol: Symbol, modifiers: List[Modifier], position: SourcePosition)

  case MissingOpenClass(symbol: Symbol, parent: Symbol, position: SourcePosition)

  override def message: Show[Str] = this match
    case UnknownName(name, _)                         => str"No variable, function or type named $name found. Is it imported?"
    case ForwardDeclaration(symbol, _)                => str"${symbol.name} is used before its declaration. It is declared at ${symbol.position}."
    case AlreadyDeclared(symbol, _)                   => str"${symbol.name} is already declared at ${symbol.position}."
    case NotANamespace(symbol, _)                     => str"${symbol.name} cannot be used as a namespace."
    case TopLevelStatementInModule(_)                 => str"Top-level statements are not allowed in non-script modules."
    case MultipleScriptFiles(_)                       => "You can only have one script file per project."
    case NestedFunctionNotImplemented(_)              => "You can only declare functions at the top level of the file."
    case MemberReferenceWithoutThis(member, clazz, _) => str"$member is a member of class $clazz. Use `this.$member` instead."
    case InvalidThis(_)                               => str"${Identifier("this")} can only be used inside a class."
    case InvalidClassParent(parent, _)                => str"A class can only extend a class or a trait but ${parent.name} is neither."
    case AssignNotVariable(symbol, _)                 => str"${symbol.name} is not a variable"
    case NotMutable(symbol, _)                        => str"${symbol.name} is not mutable"
    case InvalidModifiers(symbol, modifiers, _) =>
      str"${symbol.name} cannot have the following modifiers: ${modifiers.map(_.name).mkString("\n- ", "\n- ", "")}"
    case MissingOpenClass(symbol, parent, _) => str"${parent.name} needs to be open for ${symbol.name} to extend it"
