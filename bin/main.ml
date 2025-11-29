open L_system_trees
open Turtle

module BinaryTree : L_system.Turtle = struct
  type symbol = Turtle.symbol

  let axiom = [ X ]

  let rewrite = function
    | X -> [ F; M; L; L; X; R; P; X; R; P; F; L; P; F; X; R; M; X ]
    | F -> [ F; F ]
    | s -> [ s ]
end

module FractalTree : L_system.Turtle = struct
  type symbol = Turtle.symbol

  let axiom = [ F ]
  let rewrite = function F -> [ F; L; P; F; R; F; L; M; F; R; F ] | s -> [ s ]
end

module WillowTree : L_system.Turtle = struct
  type symbol = Turtle.symbol

  let axiom = [ X ]

  let rewrite = function
    | X -> [ F; L; P; X; R; L; M; X; R; F; X ]
    | F -> [ F; F ]
    | s -> [ s ]
end

module BushyTree : L_system.Turtle = struct
  type symbol = Turtle.symbol

  let axiom = [ F ]

  let rewrite = function
    | F -> [ F; F; P; L; P; F; M; F; M; F; R; M; L; M; F; P; F; P; F; R ]
    | s -> [ s ]
end

(* Pear tree: central trunk with layered horizontal branches *)
module PearTree : L_system.Turtle = struct
  type symbol = Turtle.symbol

  let axiom = [ X ]

  let rewrite = function
    | X -> [ F; L; P; P; X; R; L; M; M; X; R; F; L; P; X; R; L; M; X; R ]
    | F -> [ F; F ]
    | s -> [ s ]
end

let generate_tree name (module Preset : L_system.Turtle) angle iterations =
  let module Tree = L_system.Make (Preset) in
  let filename = Printf.sprintf "%s_tree.png" name in

  Tree.generate iterations
  |> Turtle.render_paths ~angle_delta:angle ~step_size:10.0 ~thickness:3.0
       ~thickness_decay:0.9
  |> Turtle.render_to_bitmap ~width:800 ~height:600 ~stroke_color:Color.black
       ~bg_color:Color.white ~start_pos:(400.0, 550.0)
  |> Turtle.save_png filename;

  Printf.printf "Generated %s\n" filename

let () =
  generate_tree "binary" (module BinaryTree) 22.5 6;
  generate_tree "fractal" (module FractalTree) 25.7 5;
  generate_tree "willow" (module WillowTree) 25.0 6;
  generate_tree "bushy" (module BushyTree) 22.5 5;
  generate_tree "pear" (module PearTree) 18.0 6
