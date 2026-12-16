package org.algorab.ast.raw

import org.algorab.ast.Identifier
import org.algorab.ast.raw.Expr
import org.algorab.ast.raw.Type
import org.algorab.util.SourcePosition
import org.algorab.ast.Modifier

/**
 * A definition such as variable or function declaration.
 */
enum Definition:

  /**
   * A variable declaration.
   *
   * @param name the variable's name
   * @param tpe the variable's declared type
   * @param expr the variable's RHS
   * @param mutable whether or not this variable is mutable
   * @param position the source position of this definition
   */
  case Val(modifiers: List[Modifier], name: Identifier, tpe: Type, expr: Expr, position: SourcePosition)

  /**
   * A function declaration.
   *
   * @param name the function's name
   * @param typeParams the function's type parameters
   * @param params the function's parameters
   * @param retType the function's return type
   * @param expr the function's RHS
   * @param position the source position of this definition
   */
  case Function(modifiers: List[Modifier], name: Identifier, typeParams: List[Identifier], params: List[Param], retType: Type, body: Expr, position: SourcePosition)

  /**
   * A class declaration.
   *
   * @param name the class's name
   * @param typeParams the constructor's type parameters
   * @param params the constructor's parameters
   * @param parents the parents this class extends
   * @param definitions the class's members
   * @param position the source position of this definition
   */
  case Class(modifiers: List[Modifier], name: Identifier, typeParams: List[Identifier], params: List[Param], parents: List[Parent], definitions: List[Definition], position: SourcePosition)

  def modifiers: List[Modifier]

  /**
   * The source position of this definition.
   */
  def position: SourcePosition