let parse_box line =
  match line |> String.split_on_char 'x' |> List.map int_of_string with
  | [ l; w; h ] -> (l, w, h)
  | _ -> failwith ("bad line: " ^ line)

let two_smallest (l, w, h) =
  match List.sort compare [ l; w; h ] with
  | x :: y :: _ -> (x, y)
  | _ -> assert false

let surface_area (l, w, h) = (2 * l * w) + (2 * l * h) + (2 * w * h)

let smallest_area (l, w, h) =
  let x, y = two_smallest (l, w, h) in
  x * y

let volume (l, w, h) = l * w * h

let smallest_perimeter (l, w, h) =
  let x, y = two_smallest (l, w, h) in
  (2 * x) + (2 * y)

let part1 lines =
  List.fold_left (fun acc a -> acc + surface_area a + smallest_area a) 0 lines

let part2 lines =
  List.fold_left (fun acc a -> acc + smallest_perimeter a + volume a) 0 lines

let () =
  let fc = Util.read_lines "./yr2015_d02.input" in
  let lines = fc |> List.map parse_box in
  Printf.printf "part 1: %d\n" (part1 lines);
  Printf.printf "part 2: %d\n" (part2 lines)
