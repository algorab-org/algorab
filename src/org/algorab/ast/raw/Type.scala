package org.algorab.ast.raw

import org.algorab.ast.Identifier
import org.algorab.ast.SymbolId

/**
 * A parsed type.
 */
enum Type derives CanEqual:

  /**
   * A reference to a declared definition.
   *
   * @param name the name of the definition
   */
  case Ref(name: Identifier)

  /**
   * A reference to an applied definition.
   *
   * @param tpe the type of the applied definition
   * @param args the type arguments of the applied definition
   */
  case Apply(tpe: Type, args: List[Type])

  /**
   * An inferred type aka not explicitly typed in the source.
   */
  case Inferred
