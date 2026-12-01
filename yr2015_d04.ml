let mine key prefix =
  let rec go n =
    let hash = key ^ string_of_int n |> Digest.string |> Digest.to_hex in
    if String.starts_with ~prefix hash then n else go (n + 1)
  in
  go 1

let () =
  let input = "iwrupvqb" in
  Printf.printf "part 1: %d\n" (mine input "00000");
  Printf.printf "part 2: %d\n" (mine input "000000")
