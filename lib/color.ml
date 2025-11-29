type t = char * char * char

let make ~r ~g ~b = (char_of_int r, char_of_int g, char_of_int b)
let black = ('\000', '\000', '\000')
let white = ('\255', '\255', '\255')
