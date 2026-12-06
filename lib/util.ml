(* read file content into one string *)
let read_all path =
  In_channel.with_open_bin path In_channel.input_all |> String.trim

(* read file content into list of strings *)
let read_lines path = In_channel.with_open_bin path In_channel.input_lines

(* always get positive modulo *)
let pmod a n = ((a mod n) + n) mod n

(* each element paired with the list minus that element *)
let rec select = function
  | [] -> []
  | x :: xs -> (x, xs) :: List.map (fun (y, ys) -> (y, x :: ys)) (select xs)

(* ordered selections of exactly k elements *)
let rec perms k lst =
  if k = 0 then [ [] ]
  else
    List.concat_map
      (fun (x, rest) -> List.map (List.cons x) (perms (k - 1) rest))
      (select lst)

let digit_char n = Char.chr (Char.code '0' + n)
