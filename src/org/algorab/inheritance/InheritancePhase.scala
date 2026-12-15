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
import org.algorab.ast.typed.Type
import purelogic.write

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
            (ownerId, overrided)

        overridedOpt match
          case Some(ownerId, overrided) =>
            InheritanceContext.declareOverride(symbol, overrided)

            val overridedSymbol = InheritanceContext.getSymbol(symbol)
            //TODO check overriding symbol signature

            val signature = InheritanceContext.getType(symbol)
            val overridedSignature = InheritanceContext.getType(overrided)

            if !InheritanceContext.isSubtype(InheritanceContext.getType(symbol), InheritanceContext.getType(overrided)) then
              write(InheritanceError.ParentSignatureMismatch(
                name = overridedSymbol.name,
                owningClass = ownerId,
                parentClass = overridedSymbol.owner.get,
                signature = signature,
                parentSignature = overridedSignature,
                position
              ))

            Definition.Function(overrided, params, retType, body, position)
          case _ => super.visitDefinition(definition)
        
      case _ => super.visitDefinition(definition)

    override def visitExpr(expr: Expr): Expr = expr match
      case Expr.Select(expr, member, tpe, position) =>
        super.visitExpr(Expr.Select(expr, InheritanceContext.getOverrided(member), tpe, position))
      case _ => super.visitExpr(expr)

  def apply(
    symbols: Map[SymbolId, Symbol],
    scopes: Map[ScopeId, ResolutionScope],
    types: Map[SymbolId, Type]
  )(programs: Seq[Program]): AlgorabProgram[Seq[Program]] =
    Inheritance(symbols, scopes, types)(programs.map(visitor.visitProgram))