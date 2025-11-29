type symbol = F | P | M | L | R | X
type point = float * float
type state = { pos : point; angle : float; thickness : float }
type path_segment = { start : point; finish : point; thickness : float }

let deg_to_rad d = d *. Float.pi /. 180.0

let render_paths ~angle_delta ~step_size ~thickness ~thickness_decay symbols =
  let rec render paths stack state = function
    | [] -> paths
    | sym :: rest -> (
        match sym with
        | F ->
            let x, y = state.pos in
            let new_x = x +. (step_size *. cos (deg_to_rad state.angle)) in
            let new_y = y +. (step_size *. sin (deg_to_rad state.angle)) in
            let new_pos = (new_x, new_y) in
            let segment =
              {
                start = state.pos;
                finish = new_pos;
                thickness = state.thickness;
              }
            in
            render (segment :: paths) stack { state with pos = new_pos } rest
        | P ->
            render paths stack
              { state with angle = state.angle +. angle_delta }
              rest
        | M ->
            render paths stack
              { state with angle = state.angle -. angle_delta }
              rest
        | L ->
            let new_thickness = state.thickness *. thickness_decay in
            render paths (state :: stack)
              { state with thickness = new_thickness }
              rest
        | R -> (
            match stack with
            | [] -> render paths stack state rest
            | saved :: stack' -> render paths stack' saved rest)
        | X -> render paths stack state rest)
  in
  let initial_state = { pos = (0.0, 0.0); angle = -90.0; thickness } in
  render [] [] initial_state symbols

let render_to_bitmap ~width ~height ~stroke_color ~bg_color ~start_pos paths =
  let bitmap = Bitmap.create ~width ~height ~bg_color in
  let offset_x, offset_y = start_pos in
  List.iter
    (fun segment ->
      let x0, y0 = segment.start in
      let x1, y1 = segment.finish in
      Bitmap.draw_line bitmap
        (x0 +. offset_x, y0 +. offset_y)
        (x1 +. offset_x, y1 +. offset_y)
        segment.thickness stroke_color)
    paths;
  bitmap

let save_ppm filename bitmap =
  let oc = open_out_bin filename in
  output_bytes oc (Bitmap.to_ppm bitmap);
  close_out oc

let save_png filename bitmap = Png.save filename bitmap
