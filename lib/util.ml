(* read file content into one string *)
let read_all path =
  In_channel.with_open_bin path In_channel.input_all |> String.trim

(* read file content into list of strings *)
let read_lines path = In_channel.with_open_bin path In_channel.input_lines

(* always get positive modulo *)
let pmod a n = ((a mod n) + n) mod n
