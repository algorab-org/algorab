package org.algorab.ast.raw

import org.algorab.ast.Identifier
import org.algorab.util.SourcePosition

case class Parent(name: Identifier, typeArgs: List[Type], args: List[Argument], position: SourcePosition)