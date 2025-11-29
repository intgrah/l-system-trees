open Turtle

module type Context_free = sig
  type symbol

  val axiom : symbol list
  val rewrite : symbol -> symbol list
end

module Make (R : Context_free) = struct
  type symbol = R.symbol

  let generate =
    let rec iterate state = function
      | 0 -> state
      | n -> iterate (List.concat_map R.rewrite state) (n - 1)
    in
    iterate R.axiom
end

module type Turtle = Context_free with type symbol = Turtle.symbol

module BinaryTree : Turtle = struct
  type symbol = Turtle.symbol

  let axiom = [ X ]

  let rewrite = function
    | X -> [ F; M; L; L; X; R; P; X; R; P; F; L; P; F; X; R; M; X ]
    | F -> [ F; F ]
    | s -> [ s ]
end

module FractalTree : Turtle = struct
  type symbol = Turtle.symbol

  let axiom = [ F ]
  let rewrite = function F -> [ F; L; P; F; R; F; L; M; F; R; F ] | s -> [ s ]
end

module WillowTree : Turtle = struct
  type symbol = Turtle.symbol

  let axiom = [ X ]

  let rewrite = function
    | X -> [ F; L; P; X; R; L; M; X; R; F; X ]
    | F -> [ F; F ]
    | s -> [ s ]
end

module BushyTree : Turtle = struct
  type symbol = Turtle.symbol

  let axiom = [ F ]

  let rewrite = function
    | F -> [ F; F; P; L; P; F; M; F; M; F; R; M; L; M; F; P; F; P; F; R ]
    | s -> [ s ]
end
