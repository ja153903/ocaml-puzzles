type button =
  | Append of int
  | Mul of int
  | Oct
  | Replace of int * int
  | Backspace
  | Div of int

let map_to_button s =
  match s with
  | "[oct]" -> Oct
  | "[bksp]" -> Backspace
  | s when String.starts_with ~prefix:"[*" s ->
      Mul (Scanf.sscanf s "[*%d]" Fun.id)
  | s when String.starts_with ~prefix:"[/" s ->
      Div (Scanf.sscanf s "[/%d]" Fun.id)
  | s when String.contains s '>' ->
      let a, b = Scanf.sscanf s "[%d->%d]" (fun a b -> (a, b)) in
      Replace (a, b)
  | s -> Append (Scanf.sscanf s "[%d]" Fun.id)

let parse_buttons lines =
  lines |> String.split_on_char ' ' |> List.map map_to_button

let press value button =
  match button with
  | Mul v -> value * v
  | Div v -> value / v
  | Append v -> (value * 10) + v
  | Replace (a, b) ->
      let a_ch = Util.digit_char a in
      let b_ch = Util.digit_char b in
      value |> string_of_int
      |> String.map (fun c -> if c = a_ch then b_ch else c)
      |> int_of_string
  | Backspace -> value / 10
  | Oct -> Printf.sprintf "%o" value |> int_of_string

module IntSet = Set.Make (Int)

let step ~limit buttons frontier =
  IntSet.fold
    (fun v acc ->
      List.fold_left
        (fun acc b ->
          let r = press v b in
          if r <= limit then IntSet.add r acc else acc)
        acc buttons)
    frontier IntSet.empty

let reachable ?(presses = max_int) ~limit buttons =
  let rec loop n frontier seen =
    if n = 0 || IntSet.is_empty frontier then seen
    else
      let next = IntSet.diff (step ~limit buttons frontier) seen in
      loop (n - 1) next (IntSet.union seen next)
  in
  let start = IntSet.singleton 0 in
  loop presses start start

let sum s = IntSet.fold ( + ) s 0

let part1 lines =
  parse_buttons lines |> reachable ~presses:3 ~limit:max_int |> sum

let part2 lines = parse_buttons lines |> reachable ~limit:9999 |> sum

let () =
  let lines = Util.read_all "./yr2026_d05.input" in
  Printf.printf "part 1: %d\n" (part1 lines);
  Printf.printf "part 2: %d\n" (part2 lines)
