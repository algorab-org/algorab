package org.algorab.inheritance

import org.algorab.ast.typed.ASTVisitor
import org.algorab.ast.typed.Expr
import org.algorab.ast.typed.Definition
import org.algorab.ast.Symbol
import org.algorab.resolution.ResolutionScope
import org.algorab.ast.ScopeId
import org.algorab.ast.SymbolId
import org.algorab.ast.typed.Program
import org.algorab.AlgorabProgram

object InheritancePhase:

  val visitor: Inheritance[ASTVisitor] = new:

    override def visitDefinition(definition: Definition): Definition = definition match
      case Definition.Function(symbol, params, retType, body, position) =>
        val overridedOpt = 
          for
            ownerId <- InheritanceContext
              .getSymbol(symbol)
              .owner
            
            if InheritanceContext.getSymbol(ownerId).isInstanceOf[Symbol.Class | Symbol.Object]

            overrided <- InheritanceContext.findParentDefinition(ownerId, symbol)
          yield
            overrided

        overridedOpt match
          case Some(overrided) =>
            InheritanceContext.declareOverride(symbol, overrided)

            val overridedSymbol = InheritanceContext.getSymbol(symbol)
            //TODO check overriding symbol signature

            if !InheritanceContext.isSubtype(InheritanceContext.getType(symbol), InheritanceContext.getType(overrided)) then
              ???

            Definition.Function(overrided, params, retType, body, position)
          case _ => super.visitDefinition(definition)
        
      case _ => super.visitDefinition(definition)

    override def visitExpr(expr: Expr): Expr = expr match
      case Expr.Select(expr, member, tpe, position) =>
        super.visitExpr(Expr.Select(expr, InheritanceContext.getOverrided(member), tpe, position))
      case _ => super.visitExpr(expr)

  def apply(symbols: Map[SymbolId, Symbol], scopes: Map[ScopeId, ResolutionScope])(programs: Seq[Program]): AlgorabProgram[Seq[Program]] =
    Inheritance(symbols, scopes)(programs.map(visitor.visitProgram))