let map_level = function '(' -> 1 | ')' -> -1 | _ -> 0
let part1 s = String.fold_left (fun acc c -> acc + map_level c) 0 s

let part2 s =
  let rec go i floor =
    if floor < 0 then Some i
    else if i >= String.length s then None
    else go (i + 1) (floor + map_level s.[i])
  in
  go 0 0

let () =
  let file_content = Util.read_all "./yr2015_d01.input" in
  Printf.printf "part1: %d\n" (part1 file_content);
  match part2 file_content with
  | Some pos -> Printf.printf "part 2: %d\n" pos
  | None -> print_endline "part 2: never enters the basement"
