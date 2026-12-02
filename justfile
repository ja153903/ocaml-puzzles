run day year="2015":
    dune exec ./yr{{year}}_d{{day}}.exe

# needs AOC_SESSION env var (the `session` cookie from adventofcode.com)
fetch day year="2015":
    test -s yr{{year}}_d{{day}}.input || curl --fail -sS \
        -A "personal ocaml aoc solutions via curl" \
        -b "session=$AOC_SESSION" \
        -o yr{{year}}_d{{day}}.input \
        "https://adventofcode.com/{{year}}/day/$(expr {{day}} + 0)/input"

setup day year="2015":
  cp template.ml yr{{year}}_d{{day}}.ml
