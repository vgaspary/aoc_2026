app [main!] {
  utils: "../utils/main.roc",
}

import utils.Utils

import "sample.txt" as sample : Str
import "input.txt" as input : Str

main! = |_| {
	echo!("Part 1, sample: ${solve_p1(sample)?}\n")
	echo!("Part 1: ${solve_p1(input)?}\n")
	echo!("Part 2, sample: ${solve_p2(sample)?}\n")
	echo!("Part 2: ${solve_p2(input)?}\n")
	Ok({})
}

solve_p1 : Str -> Try(Str, _)
solve_p1 = |inp| inp.count_utf8_bytes().to_str() |> Ok

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp| inp.count_utf8_bytes().to_str() |> Ok
