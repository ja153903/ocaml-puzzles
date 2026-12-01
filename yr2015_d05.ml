let is_vowel = function 'a' | 'e' | 'i' | 'o' | 'u' -> true | _ -> false

let count_vowels s =
  String.fold_left (fun acc c -> if is_vowel c then acc + 1 else acc) 0 s

let has_pair s =
  let chars = String.to_seq s in
  Seq.zip chars (Seq.drop 1 chars) |> Seq.exists (fun (a, b) -> a = b)

let has_bad_pair s =
  let chars = String.to_seq s in
  Seq.zip chars (Seq.drop 1 chars)
  |> Seq.exists (fun (a, b) ->
      match (a, b) with
      | 'a', 'b' | 'c', 'd' | 'p', 'q' | 'x', 'y' -> true
      | _ -> false)

let part1 lines =
  lines
  |> List.filter (fun line ->
      count_vowels line >= 3 && has_pair line && not (has_bad_pair line))
  |> List.length

let has_nonoverlapping_pair s =
  let rec occurs a b = function
    | x :: (y :: _ as tl) -> (x = a && y = b) || occurs a b tl
    | _ -> false
  in
  let rec go = function
    | a :: (b :: rest as tl) -> occurs a b rest || go tl
    | _ -> false
  in
  go (s |> String.to_seq |> List.of_seq)

let has_rep s =
  let chars = String.to_seq s in
  Seq.zip chars (Seq.drop 2 chars) |> Seq.exists (fun (a, b) -> a = b)

let part2 lines =
  lines
  |> List.filter (fun line -> has_rep line && has_nonoverlapping_pair line)
  |> List.length

let () =
  let lines = Util.read_lines "./yr2015_d05.input" in
  Printf.printf "part 1: %d\n" (part1 lines);
  Printf.printf "part 2: %d\n" (part2 lines)
