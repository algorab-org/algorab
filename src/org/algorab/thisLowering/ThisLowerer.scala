package org.algorab.thisLowering

import org.algorab.ast.SymbolId
import org.algorab.ast.Symbol
import org.algorab.ast.typed.*
import purelogic.Reader
import org.algorab.util.Table

object ThisLowerer:

  val visitor: ThisLowering[ASTVisitor] = new:

    override def visitDefinition(definition: Definition): Definition = definition match
      case Definition.Function(symbol, params, retType, body, position) =>
        println(purelogic.read)
        ThisLoweringContext.getOwningClass(symbol) match
          case Some(classId) => Definition.Function(symbol, (SymbolId.ThisTerm, Type.Instance(classId)) :: params, retType, visitExpr(body), position)
          case None          => super.visitDefinition(definition)

      case _ => super.visitDefinition(definition)

  def apply(symbols: Table[SymbolId, Symbol])(programs: Seq[Program]): Seq[Program] = ThisLowering(symbols)(programs.map(visitor.visitProgram))