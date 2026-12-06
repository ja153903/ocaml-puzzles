let part1 lines = 0
let part2 lines = 0

let () =
  let lines = Util.read_lines "./yr2026_d06.input" in
  Printf.printf "part 1: %d\n" (part1 lines);
  Printf.printf "part 2: %d\n" (part2 lines)
