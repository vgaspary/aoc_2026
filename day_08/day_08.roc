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
solve_p1 = |inp| {
	(seed, start, length) = parse(inp)?
	(0..<length)
		.iter()
		|> List.from_iter
		.map_try(|k| get_ch_rec(seed, start - 1 + k))?
		|> Str.from_utf8
}

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp|{
	(seed, start, length) = parse(inp)?
	(0..<length)
		.iter()
		|> List.from_iter
		.map_try(|k| get_ch_rec(seed, start - 1 + k + 100000000000000))?
		|> Str.from_utf8
} 

parse : Str -> Try((List(U8), U64, U64), _)
parse = |inp| match inp.trim().split_on("\n") {
	[seed, start, length] => (seed.drop_prefix("Seed: ").to_utf8(), U64.from_str(start.drop_prefix("Password start: "))?, U64.from_str(length.drop_prefix("Password length: "))?) |> Ok
	_ => Err(BadInput)
}

get_ch_rec : List(U8), U64 -> Try(U8, _)
get_ch_rec = |str0, idx| {
	# Find smallest N, for which str0.len() + N*(N+1)/2 > idx
	n = Utils.iota
		|> Utils.find_first(|x| str0.len() + x * (x + 1) / 2 > idx)?
	if n == 0 {
		str0.get(idx)
	} else {
		curr_str_len = str0.len() + n * (n + 1) / 2
		k = curr_str_len - 1 - idx
		new_idx = n - 1 + k
		get_ch_rec(str0, new_idx)
	}
}

expect get_ch_rec("abcde".to_utf8(), 0) == Ok('a')
expect get_ch_rec("abcde".to_utf8(), 1) == Ok('b')
expect get_ch_rec("abcde".to_utf8(), 4) == Ok('e')
expect get_ch_rec("abcde".to_utf8(), 5) == Ok('a')
expect get_ch_rec("abcde".to_utf8(), 6) == Ok('c')
expect get_ch_rec("abcde".to_utf8(), 7) == Ok('b')
expect get_ch_rec("abcde".to_utf8(), 59) == Ok('d')
expect get_ch_rec("abcde".to_utf8(), 60) == Ok('c')
