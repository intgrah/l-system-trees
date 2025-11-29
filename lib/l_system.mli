module type Context_free = sig
  type symbol

  val axiom : symbol list
  val rewrite : symbol -> symbol list
end

module Make : (R : Context_free) -> sig
  type symbol = R.symbol

  val generate : int -> R.symbol list
end

module type Turtle = sig
  type symbol = Turtle.symbol

  val axiom : symbol list
  val rewrite : symbol -> symbol list
end

module BinaryTree : Turtle
module FractalTree : Turtle
module WillowTree : Turtle
module BushyTree : Turtle
