let rank c = String.index "roygbv" c

let dist cur next =
  let d = (((rank next - rank cur) mod 6) + 6) mod 6 in
  if d = 0 then 6 else d

let part1 input =
  input
  |> String.fold_left (fun (tot, prev) ch -> (tot + dist prev ch, ch)) (0, 'r')
  |> fst

(* all 'r's first, then the rest by descending rank *)
let rearrange input =
  let pos c = String.index "rvbgyo" c in
  input |> String.to_seq |> List.of_seq
  |> List.sort (fun a b -> compare (pos a) (pos b))
  |> List.to_seq |> String.of_seq

let part2 input = input |> rearrange |> part1

let () =
  let input = "./yr2026_d02.input" |> Util.read_all |> String.trim in
  Printf.printf "part 1: %d\n" (part1 input);
  Printf.printf "part 2: %d\n" (part2 input)
