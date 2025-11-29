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
