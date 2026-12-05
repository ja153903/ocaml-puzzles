module CharSet = Set.Make (Char)

(** i, i+k, i+2k, ... while < len *)
let positions i k len =
  Seq.iterate (fun j -> j + k) i |> Seq.take_while (fun j -> j < len)

(** Instruction [i] prints positions i, i+k, i+2k, ... so they all need to be
    the same color (ignoring ?s). *)
let consistent line k i =
  positions i k (String.length line)
  |> Seq.map (String.get line)
  |> Seq.filter (fun c -> c <> '?')
  |> CharSet.of_seq |> CharSet.cardinal
  |> fun n -> n <= 1

(** Try k = 1, 2, ... and take the first k where every group is consistent.
    Groups don't overlap so there's nothing to backtrack. k = length always
    works, so this terminates. *)
let min_length_instructions line =
  match
    Seq.ints 1
    |> Seq.find (fun k ->
        List.init k Fun.id |> List.for_all (consistent line k))
  with
  | None -> failwith "Could not find minimum"
  | Some v -> v

let part1 lines =
  List.fold_left (fun acc line -> acc + min_length_instructions line) 0 lines

let part2 lines =
  let s = String.concat "" lines in
  min_length_instructions s

let () =
  let lines = Util.read_lines "./yr2026_d04.input" in
  Printf.printf "part 1: %d\n" (part1 lines);
  Printf.printf "part 2: %d\n" (part2 lines)
