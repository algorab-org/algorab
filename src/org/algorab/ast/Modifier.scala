package org.algorab.ast

enum Modifier derives CanEqual:
  case Mutable
  case Override

  def name: String = this match
    case Mutable  => "mut"
    case Override => "override"
