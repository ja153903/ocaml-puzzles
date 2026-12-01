type operand = Lit of int | Wire of string

type gate =
  | Value of operand
  | Not of operand
  | And of operand * operand
  | Or of operand * operand
  | Lshift of operand * int
  | Rshift of operand * int

let operand s =
  match int_of_string_opt s with Some n -> Lit n | None -> Wire s

let parse line =
  match String.split_on_char ' ' line with
  | [ a; "->"; out ] -> (out, Value (operand a))
  | [ "NOT"; a; "->"; out ] -> (out, Not (operand a))
  | [ a; "AND"; b; "->"; out ] -> (out, And (operand a, operand b))
  | [ a; "OR"; b; "->"; out ] -> (out, Or (operand a, operand b))
  | [ a; "LSHIFT"; n; "->"; out ] -> (out, Lshift (operand a, int_of_string n))
  | [ a; "RSHIFT"; n; "->"; out ] -> (out, Lshift (operand a, int_of_string n))
  | _ -> failwith ("bad instruction: " ^ line)

module GateMap = Map.Make (struct
  type t = String

  let compare = compare
end)

(* TODO: Finish this up later *)
let part1 lines =
  let mp = GateMap.empty in
  let operations = List.map parse lines in
  0

let part2 lines = 0

let () =
  let lines = Util.read_lines "./yr2015_d07.input" in
  Printf.printf "part 1: %d\n" (part1 lines);
  Printf.printf "part 2: %d\n" (part2 lines)
