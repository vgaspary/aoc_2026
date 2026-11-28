# TEMPLATE

import "sample.txt" as sample : Str
import "input.txt" as input : Str

main! = |_| {
	echo!("Part 1, sample: ${sample |> solve_p1}\n")
	echo!("Part 1: ${input |> solve_p1}\n")
	echo!("Part 2, sample: ${sample |> solve_p2}\n")
	echo!("Part 2: ${input |> solve_p2}\n")
	Ok({})
}

solve_p1 : Str -> Str
solve_p1 = |inp| inp |> Str.count_utf8_bytes |> U64.to_str

solve_p2 : Str -> Str
solve_p2 = |inp| inp |> Str.count_utf8_bytes |> U64.to_str
