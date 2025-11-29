type t = { width : int; height : int; data : bytes }

let create ~width ~height ~bg_color =
  let data = Bytes.create (width * height * 3) in
  let r, g, b = bg_color in
  for i = 0 to (width * height) - 1 do
    Bytes.set data (i * 3) r;
    Bytes.set data ((i * 3) + 1) g;
    Bytes.set data ((i * 3) + 2) b
  done;
  { width; height; data }

let set_pixel bitmap x y color =
  if x >= 0 && x < bitmap.width && y >= 0 && y < bitmap.height then (
    let r, g, b = color in
    let idx = ((y * bitmap.width) + x) * 3 in
    Bytes.set bitmap.data idx r;
    Bytes.set bitmap.data (idx + 1) g;
    Bytes.set bitmap.data (idx + 2) b)

let draw_line bitmap (x0, y0) (x1, y1) thickness color =
  let dx = abs_float (x1 -. x0) in
  let dy = abs_float (y1 -. y0) in
  let sx = if x0 < x1 then 1.0 else -1.0 in
  let sy = if y0 < y1 then 1.0 else -1.0 in
  let rec loop x y err =
    let thick_int = int_of_float (thickness +. 0.5) in
    for dx = -thick_int / 2 to thick_int / 2 do
      for dy = -thick_int / 2 to thick_int / 2 do
        set_pixel bitmap (int_of_float x + dx) (int_of_float y + dy) color
      done
    done;
    if abs_float (x -. x1) < 1.0 && abs_float (y -. y1) < 1.0 then ()
    else
      let e2 = 2.0 *. err in
      let err', x', y' =
        let err1 = if e2 > -.dy then err -. dy else err in
        let x1 = if e2 > -.dy then x +. sx else x in
        let err2 = if e2 < dx then err1 +. dx else err1 in
        let y1 = if e2 < dx then y +. sy else y in
        (err2, x1, y1)
      in
      loop x' y' err'
  in
  loop x0 y0 (dx -. dy)

let to_ppm bitmap =
  let header = Printf.sprintf "P6\n%d %d\n255\n" bitmap.width bitmap.height in
  Bytes.cat (Bytes.of_string header) bitmap.data
