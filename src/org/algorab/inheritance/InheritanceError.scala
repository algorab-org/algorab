package org.algorab.inheritance

import org.algorab.AlgorabError
import org.algorab.ast.SymbolId
import org.algorab.ast.typed.Type
import org.algorab.util.SourcePosition
import org.algorab.show.Show
import fansi.Str
import org.algorab.show.str
import org.algorab.ast.Identifier
import org.algorab.show.strStripMargin

enum InheritanceError extends AlgorabError.Frontend:
  case ParentSignatureMismatch(
    name: Identifier,
    owningClass: SymbolId,
    parentClass: SymbolId,
    signature: Type,
    parentSignature: Type,
    position: SourcePosition
  )
  case MissingOverride(symbol: SymbolId, parentClass: SymbolId, position: SourcePosition)

  case InvalidOverride(symbol: SymbolId, position: SourcePosition)

  case MissingOpenMethod(symbol: SymbolId, owningClass: SymbolId, parentClass: SymbolId, position: SourcePosition)

  override def message: Show[Str] = this match
    case ParentSignatureMismatch(name, owningClass, parentClass, signature, parentSignature, _) =>
      str"""$name's signature in $owningClass does not match its parent's defined in $parentClass
           |In $owningClass: $signature
           |In $parentClass: $parentSignature""".strStripMargin

    case MissingOverride(symbol, parentClass, _) => str"$symbol is already defined in parent $parentClass and therefore needs the `override` keyword"

    case InvalidOverride(symbol, _) => str"$symbol overrides nothing"

    case MissingOpenMethod(symbol, owningClass, parentClass, _) => str"$symbol needs to be open in $parentClass to be overriden in $owningClass"