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
solve_p1 = |inp| {
	(seed, start, length) = parse(inp)?
	match Utils.generate((seed, 1), |(str, n)| (str.concat(str.sublist({ start: n - 1, len: n }).rev()), n + 1) |> Ok)
		.drop_if(|(str, _n)| start + length > str.len())
		.take_first(1)
		|> List.from_iter {
		[(str, _n)] => str.sublist({ start: start - 1, len: length }) |> Str.from_utf8
		_ => Err(UnexpectedResult)
	}
}

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp| inp.count_utf8_bytes().to_str() |> Ok

parse : Str -> Try((List(U8), U64, U64), _)
parse = |inp| match inp.trim().split_on("\n") {
	[seed, start, length] => (seed.drop_prefix("Seed: ").to_utf8(), U64.from_str(start.drop_prefix("Password start: "))?, U64.from_str(length.drop_prefix("Password length: "))?) |> Ok
	_ => Err(BadInput)
}
