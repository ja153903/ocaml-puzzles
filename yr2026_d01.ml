module IntMap = Map.Make (struct
  type t = int

  let compare = compare
end)

let count ids =
  List.fold_left
    (fun acc id ->
      IntMap.update id (function None -> Some 1 | Some v -> Some (v + 1)) acc)
    IntMap.empty ids

let product_of_ids pairs = pairs |> List.map fst |> List.fold_left ( * ) 1
let desc (_, a) (_, b) = compare b a
let asc (_, a) (_, b) = compare a b

let solve cmp ids =
  ids |> count |> IntMap.bindings |> List.sort cmp |> List.take 3
  |> product_of_ids

let part1 = solve desc
let part2 = solve asc

let () =
  let lines =
    "./yr2026_d01.input" |> Util.read_lines |> List.map int_of_string
  in
  Printf.printf "part 1: %d\n" (part1 lines);
  Printf.printf "part 2: %d\n" (part2 lines)
