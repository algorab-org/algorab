package org.algorab.ast.typed

/**  
* A visitor for the typed AST.
*/
trait ASTVisitor:

  /**
   * Visit a program.
   * @param program the program to visit
   */
  def visitProgram(program: Program): Program = program match
    case Program.Script(statements)         => Program.Script(statements.map(visitStatement))
    case Program.Module(owner, definitions) => Program.Module(owner, definitions.map(visitDefinition))

  
  /**
   * Visit a statement.
   * @param statement the statement to visit
   */
  def visitStatement(statement: Statement): Statement = statement match
    case definition: Definition => visitDefinition(definition)
    case expr: Expr             => visitExpr(expr)

  /**
   * Visit a definition.
   * @param definition the definition to visit
   */
  def visitDefinition(definition: Definition): Definition = definition match
    case Definition.Val(symbol, tpe, expr, mutable, position)         => Definition.Val(symbol, tpe, visitExpr(expr), mutable, position)
    case Definition.Function(symbol, params, retType, body, position) => Definition.Function(symbol, params, retType, visitExpr(body), position)
    case Definition.Class(symbol, params, classParent, definitions, position) =>
      Definition.Class(symbol, params, classParent, definitions.map(visitDefinition), position)
    case Definition.Object(symbol, definitions, position) => Definition.Object(symbol, definitions.map(visitDefinition), position)

  /**
   * Visit a Expr.
   * @param expr the Expr to visit
   */
  def visitExpr(expr: Expr): Expr = expr match
    case Expr.LBool(value, tpe, position)                     => Expr.LBool(value, tpe, position)
    case Expr.LInt(value, tpe, position)                      => Expr.LInt(value, tpe, position)
    case Expr.LFloat(value, tpe, position)                    => Expr.LFloat(value, tpe, position)
    case Expr.LChar(value, tpe, position)                     => Expr.LChar(value, tpe, position)
    case Expr.LString(value, tpe, position)                   => Expr.LString(value, tpe, position)
    case Expr.Not(expr, tpe, position)                        => Expr.Not(visitExpr(expr), tpe, position)
    case Expr.Equal(left, right, tpe, position)               => Expr.Equal(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.NotEqual(left, right, tpe, position)            => Expr.NotEqual(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.Less(left, right, tpe, position)                => Expr.Less(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.LessEqual(left, right, tpe, position)           => Expr.LessEqual(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.Greater(left, right, tpe, position)             => Expr.Greater(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.GreaterEqual(left, right, tpe, position)        => Expr.GreaterEqual(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.Plus(expr, tpe, position)                       => Expr.Plus(visitExpr(expr), tpe, position)
    case Expr.Minus(expr, tpe, position)                      => Expr.Minus(visitExpr(expr), tpe, position)
    case Expr.Add(left, right, tpe, position)                 => Expr.Add(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.Sub(left, right, tpe, position)                 => Expr.Sub(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.Mul(left, right, tpe, position)                 => Expr.Mul(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.Div(left, right, tpe, position)                 => Expr.Div(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.IntDiv(left, right, tpe, position)              => Expr.IntDiv(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.Mod(left, right, tpe, position)                 => Expr.Mod(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.And(left, right, tpe, position)                 => Expr.And(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.Or(left, right, tpe, position)                  => Expr.Or(visitExpr(left), visitExpr(right), tpe, position)
    case Expr.VarCall(symbol, tpe, position)                  => Expr.VarCall(symbol, tpe, position)
    case Expr.Assign(symbol, expr, tpe, position)             => Expr.Assign(symbol, visitExpr(expr), tpe, position)
    case Expr.Apply(expr, args, tpe, position)                => Expr.Apply(visitExpr(expr), args.map(visitExpr), tpe, position)
    case Expr.Select(expr, member, tpe, position)             => Expr.Select(visitExpr(expr), member, tpe, position)
    case Expr.Instantiate(classId, args, tpe, position)       => Expr.Instantiate(classId, args.map(visitExpr), tpe, position)
    case Expr.Block(statements, tpe, position)                => Expr.Block(statements.map(visitStatement), tpe, position)
    case Expr.If(cond, ifTrue, ifFalse, tpe, position)        => Expr.If(visitExpr(cond), visitExpr(ifTrue), visitExpr(ifFalse), tpe, position)
    case Expr.While(cond, body, tpe, position)                => Expr.While(visitExpr(cond), visitExpr(body), tpe, position)
    case Expr.Invalid(tpe, position)                          => Expr.Invalid(tpe, position)
    case Expr.AssignField(expr, member, right, tpe, position) => Expr.AssignField(visitExpr(expr), member, visitExpr(right), tpe, position)
