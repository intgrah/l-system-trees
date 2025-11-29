open L_system_trees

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
  generate_tree "binary" (module L_system.BinaryTree) 22.5 6;
  generate_tree "fractal" (module L_system.FractalTree) 25.7 5;
  generate_tree "willow" (module L_system.WillowTree) 25.0 6;
  generate_tree "bushy" (module L_system.BushyTree) 22.5 5
