module PosSet = Set.Make (struct
  type t = int * int

  let compare = compare
end)

let update set (x, y) =
  if PosSet.mem (x, y) set = true then set else set |> PosSet.add (x, y)

let step dir (x, y) =
  match dir with
  | '^' -> (x, y - 1)
  | 'v' -> (x, y + 1)
  | '<' -> (x - 1, y)
  | '>' -> (x + 1, y)
  | _ -> (x, y)

let part1 s =
  let _, set =
    String.fold_left
      (fun (point, set) dir ->
        let next_point = step dir point in
        let next_set = update set next_point in
        (next_point, next_set))
      ((0, 0), PosSet.singleton (0, 0))
      s
  in
  PosSet.cardinal set

let part2 s =
  let _, _, _, set =
    String.fold_left
      (fun (point, robo_point, i, set) dir ->
        let next_point = step dir (if i = 0 then point else robo_point) in
        let next_set = update set next_point in
        ( (if i = 0 then next_point else point),
          (if i = 1 then next_point else robo_point),
          (if i = 0 then 1 else 0),
          next_set ))
      ((0, 0), (0, 0), 0, PosSet.singleton (0, 0))
      s
  in
  PosSet.cardinal set

let () =
  let fc = Util.read_all "./yr2015_d03.input" in
  Printf.printf "part 1: %d\n" (part1 fc);
  Printf.printf "part 2: %d\n" (part2 fc)
