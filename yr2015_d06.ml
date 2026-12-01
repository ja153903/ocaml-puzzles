type action = Turn_on | Turn_off | Toggle

let action_of_string = function
  | "turn on" -> Turn_on
  | "turn off" -> Turn_off
  | "toggle" -> Toggle
  | s -> failwith ("unknown action: " ^ s)

let parse line =
  Scanf.sscanf line "%[a-z ]%d,%d through %d,%d%!" (fun a x1 y1 x2 y2 ->
      (action_of_string (String.trim a), (x1, y1), (x2, y2)))

let action_fn action =
 fun grid i ->
  match action with
  | Turn_on -> grid.(i) <- 1
  | Turn_off -> grid.(i) <- 0
  | Toggle -> grid.(i) <- (if grid.(i) = 0 then 1 else 0)

let iter_grid grid (x1, y1) (x2, y2) action fn =
  for x = x1 to x2 do
    for y = y1 to y2 do
      let i = (1000 * y) + x in
      fn action grid i
    done
  done

let part1 lines =
  (* a good thing to know here is that an array in ocaml is passed by value,
   where the value is a reference to the array, not a copy *)
  let grid = Array.make (1000 * 1000) 0 in
  let instructions = List.map parse lines in
  List.iter
    (fun (action, u, v) -> iter_grid grid u v action action_fn)
    instructions;
  Array.fold_left ( + ) 0 grid

let action_fn2 action =
 fun grid i ->
  match action with
  | Turn_on -> grid.(i) <- grid.(i) + 1
  | Turn_off -> grid.(i) <- max (grid.(i) - 1) 0
  | Toggle -> grid.(i) <- grid.(i) + 2

let part2 lines =
  let grid = Array.make (1000 * 1000) 0 in
  let instructions = List.map parse lines in
  List.iter
    (fun (action, u, v) -> iter_grid grid u v action action_fn2)
    instructions;
  Array.fold_left ( + ) 0 grid

let () =
  let lines = Util.read_lines "./yr2015_d06.input" in
  Printf.printf "part 1: %d\n" (part1 lines);
  Printf.printf "part 2: %d\n" (part2 lines)
