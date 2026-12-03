module PosSet = Set.Make (struct
  type t = int * int

  let compare = compare
end)

(* collect the (row, col) of every '#' in the line *)
let parse lst row line =
  let lst_, _ =
    line
    |> String.fold_left
         (fun (lst_, col) ch ->
           match ch with
           | '#' -> ((row, col) :: lst_, col + 1)
           | _ -> (lst_, col + 1))
         (lst, 0)
  in
  (lst_, row + 1)

let get_coords lines =
  lines
  |> List.fold_left (fun (lst, row) line -> parse lst row line) ([], 0)
  |> fst

let rec pairs = function
  | [] -> []
  | x :: rest -> List.map (fun y -> (x, y)) rest @ pairs rest

(* Count squares by treating each pair of points as a side and looking up 
   the other two corners. Every square is found from all 4 sides, so divide by 4 *)
let count_squares ~flat_only points =
  let set = PosSet.of_list points in
  let has p = PosSet.mem p set in
  let n = ref 0 in
  List.iter
    (fun ((r1, c1), (r2, c2)) ->
      let dr = r2 - r1 and dc = c2 - c1 in
      if (not flat_only) || dr = 0 || dc = 0 then begin
        if has (r1 - dc, c1 + dr) && has (r2 - dc, c2 + dr) then incr n;
        if has (r1 + dc, c1 - dr) && has (r2 + dc, c2 - dr) then incr n
      end)
    (pairs points);
  !n / 4

let part1 lines = get_coords lines |> count_squares ~flat_only:true
let part2 lines = get_coords lines |> count_squares ~flat_only:false

let () =
  let lines = Util.read_lines "./yr2026_d03.input" in
  Printf.printf "part 1: %d\n" (part1 lines);
  Printf.printf "part 2: %d\n" (part2 lines)
