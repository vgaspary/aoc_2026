app [main!] {
	utils: "../utils/main.roc",
}

import utils.Utils

import "sample.txt" as sample : Str
import "input.txt" as input : Str

main! = |_| {
	echo!("Part 1, sample: ${solve_p1(sample)?}\n")
	echo!("Part 1: ${solve_p1(input)?}\n")
	# echo!("Part 2, sample: ${solve_p2(sample)?}\n")
	# echo!("Part 2: ${solve_p2(input)?}\n")
	Ok({})
}

solve_p1 : Str -> Try(Str, _)
solve_p1 = |inp|
	parse(inp)
		.fold(2026, |acc, op| op(acc))
		.to_str()
		|> Ok

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp| inp.count_utf8_bytes().to_str() |> Ok

Op : I64 -> I64

parse : Str -> List(Op)
parse = |inp|
	inp
		.trim()
		.split_on("\n")
		.map(
			|line| match line {
				"acc = acc + ${x} if acc < ${y}" => |acc| if (acc < p(y)) acc + p(x) else acc
				"acc = acc + ${x} if acc > ${y}" => |acc| if (acc > p(y)) acc + p(x) else acc
				"acc = ${x} - acc if acc < ${y}" => |acc| if (acc < p(y)) p(x) - acc else acc
				"acc = ${x} - acc if acc > ${y}" => |acc| if (acc > p(y)) p(x) - acc else acc
				"acc = acc + ${x}" => |acc| acc + p(x)
				"acc = ${x} - acc" => |acc| p(x) - acc
				_ => crash "Unexpected line"
			},
		)

p : Str -> I64
p = |num_str| I64.from_str(num_str) ?? crash "What was that number? ${num_str}"
