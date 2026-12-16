package org.algorab.ast.resolved

import org.algorab.ast.Identifier
import org.algorab.ast.SymbolId
import org.algorab.util.SourcePosition

/**
 * An Algorab expression.
 */
enum Expr:

  /**
   * A boolean literal.
   *
   * @param value the literal's value
   * @param position the source position of this expression
   */
  case LBool(value: Boolean, position: SourcePosition)

  /**
   * An integer literal.
   *
   * @param value the literal's value
   * @param position the source position of this expression
   */
  case LInt(value: Int, position: SourcePosition)

  /**
   * A float literal.
   *
   * @param value the literal's value
   * @param position the source position of this expression
   */
  case LFloat(value: Double, position: SourcePosition)

  /**
   * A character literal.
   *
   * @param value the literal's value
   * @param position the source position of this expression
   */
  case LChar(value: Char, position: SourcePosition)

  /**
   * A string literal.
   *
   * @param value the literal's value
   * @param position the source position of this expression
   */
  case LString(value: String, position: SourcePosition)

  /**
   * A boolean not.
   *
   * @param expr the expression to invert
   * @param position the source position of this expression
   */
  case Not(expr: Expr, position: SourcePosition)

  /**
   * An equality test.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case Equal(left: Expr, right: Expr, position: SourcePosition)

  /**
   * An non-equality test.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case NotEqual(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A numeric inferiority test.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case Less(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A numeric inferiority or equality test.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case LessEqual(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A numeric superiority test.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case Greater(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A numeric superiority and equality test.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case GreaterEqual(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A numeric plus. Usually does nothing.
   *
   * @param expr the prefixed expression
   * @param position the source position of this expression
   */
  case Plus(expr: Expr, position: SourcePosition)

  /**
   * A numeric negation.
   *
   * @param expr the prefixed expression to negate
   * @param position the source position of this expression
   */
  case Minus(expr: Expr, position: SourcePosition)

  /**
   * An addition.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case Add(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A subtraction.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case Sub(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A multiplication.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case Mul(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A decimal division.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case Div(left: Expr, right: Expr, position: SourcePosition)

  /**
   * An integer division.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case IntDiv(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A modulo aka the remainder of an euclidean division.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case Mod(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A boolean and.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case And(left: Expr, right: Expr, position: SourcePosition)

  /**
   * An boolean or.
   *
   * @param left the LHS
   * @param right the RHS
   * @param position the source position of this expression
   */
  case Or(left: Expr, right: Expr, position: SourcePosition)

  /**
   * A variable call.
   *
   * @param symbol the unique id of the variable to call
   * @param position the source position of this expression
   */
  case VarCall(symbol: SymbolId, position: SourcePosition)

  /**
   * A value assignation to a variable.
   *
   * @param symbol the unique id of the variable to assign to
   * @param expr the expression whose value is to be assigned
   * @param position the source position of this expression
   */
  case Assign(symbol: SymbolId, expr: Expr, position: SourcePosition)

  /**
   * A reference to the member of an expression.
   * At this point, [[Select]] always represents an instance member:
   * qualified names are turned into a single [[VarCall]] pointing to the right [[SymbolId]].
   *
   * @param expr the expression to select from
   * @param member the name of the member to select
   * @param position the source position of this declaration
   */
  case Select(expr: Expr, member: Identifier, position: SourcePosition)

  /**
   * A value assignation to a field.
   *
   * @param expr the expression whose value is to be assigned
   * @param member the name of the variable to assign to
   * @param right the RHS
   * @param position the source position of this declaration
   */
  case AssignField(expr: Expr, member: Identifier, right: Expr, position: SourcePosition)

  /**
   * A reference to the current instance.
   *
   * @param position the source position of this declaration
   */
  case This(classId: SymbolId, position: SourcePosition)

  case Instantiate(classId: SymbolId, typeArgs: List[Type], args: List[Expr], position: SourcePosition)

  /**
   * A function application.
   *
   * @param expr the function to apply
   * @param args the arguments to pass to the function
   * @param position the source position of this expression
   */
  case Apply(expr: Expr, args: List[Argument], position: SourcePosition)

  case TypeApply(expr: Expr, args: List[Type], position: SourcePosition)

  /**
   * A block of one or more statements.
   *
   * @param statements this block's statements
   * @param position the source position of this expression
   */
  case Block(statements: List[Statement], position: SourcePosition)

  /**
   * An if-else expression.
   *
   * @param cond the condition to test
   * @param ifTrue the body to evaluate if the condition is true
   * @param ifFalse the body to evaluate if the condition is false
   * @param position the source position of this expression
   */
  case If(cond: Expr, ifTrue: Expr, ifFalse: Expr, position: SourcePosition)

  /**
   * A while loop.
   *
   * @param cond the condition to test for each iteration
   * @param body the body to evaluate at each iteration
   * @param position the source position of this expression
   */
  case While(cond: Expr, body: Expr, position: SourcePosition)

  /**
   * A for loop.
   *
   * @param iterator the iterator's unique id
   * @param iterable the collection to iterate on
   * @param body the body to evaluate at each iteration
   * @param position the source position of this expression
   */
  case For(iterator: SymbolId, iterable: Expr, body: Expr, position: SourcePosition)

  /**
   * An invalid expression.
   *
   * @param position the source position of this expression
   */
  case Invalid(position: SourcePosition)

  /**
   * The source position of this expression.
   */
  def position: SourcePosition

object Expr:

  object Array:
    def apply(exprs: List[Expr], position: SourcePosition): Expr = Apply(
      VarCall(SymbolId.ArrayTerm, position),
      exprs.map(Argument.Positional(_, false)),
      position
    )

    def unapply(expr: Expr): Option[(List[Expr], SourcePosition)] = expr match
      case Apply(VarCall(SymbolId.ArrayTerm, _), elements, position) => Some(elements.map(_.expr), position)
      case _                                                         => None
