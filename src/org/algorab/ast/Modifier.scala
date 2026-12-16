package org.algorab.ast

enum Modifier derives CanEqual:
  case Mutable
  case Open
  case Override

  def name: String = this match
    case Mutable  => "mut"
    case Open     => "open"
    case Override => "override"
