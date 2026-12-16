package org.algorab.ast

enum Modifier derives CanEqual:
  case Mutable

  def name: String = this match
    case Mutable => "mut"