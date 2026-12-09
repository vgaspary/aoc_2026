app [main!] {
	utils: "../utils/main.roc",
}

import utils.Utils

import "sample.txt" as sample : Str
import "input.txt" as input : Str

main! = |_| {
	echo!("Part 1, sample: ${solve_p1!(sample)?}\n")
	echo!("Part 1: ${solve_p1!(input)?}\n")
	# echo!("Part 2, sample: ${solve_p2(sample)?}\n")
	# echo!("Part 2: ${solve_p2(input)?}\n")
	Ok({})
}

solve_p1! : Str => Try(Str, _)
solve_p1! = |inp| {
	mtx = parse(inp)
	var $value = U64.highest
	for curr_mtx in Utils.generate(mtx, fill_up) {
		new_value = evaluate(curr_mtx)
		echo!("====================\n")
		print!(curr_mtx)
		echo!("\n")
		echo!("Value: ${new_value.to_str()}\n")
		echo!("====================\n")
		if ($value == new_value) return Ok(new_value.to_str())
		$value = new_value
	}
	Err(MtxNotFound)
}

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp| inp.count_utf8_bytes().to_str() |> Ok

Dir : [Up, Down, Left, Right]

Trace : [Obstruction, Empty, Connects(Dir, Dir)]

Mtx : List(List(Trace))

get : Mtx, I64, I64 -> Trace
get = |mtx, r, c| (mtx.get(r.to_u64_wrap()) ?? []).get(c.to_u64_wrap()) ?? Obstruction

parse : Str -> Mtx
parse = |inp| inp
	.trim()
	.split_on("\n")
	.map(|row_str| row_str.to_utf8().map(to_trace))

to_trace : U8 -> Trace
to_trace = |ch| match ch {
	'#' => Obstruction
	'.' => Empty
	'|' => Connects(Up, Down)
	'-' => Connects(Left, Right)
	'7' => Connects(Left, Down)
	'J' => Connects(Left, Up)
	'F' => Connects(Right, Down)
	'L' => Connects(Right, Up)
	_ => crash "Unexpected character"
}

to_char : Trace -> U8
to_char = |trace| match trace {
	Obstruction => '#'
	Empty => '.'
	Connects(Up, Down) => '|'
	Connects(Left, Right) => '-'
	Connects(Left, Down) => '7'
	Connects(Left, Up) => 'J'
	Connects(Right, Down) => 'F'
	Connects(Right, Up) => 'L'
	_ => crash "Unexpected trace"
}

attitude_towards : Trace, Dir -> [Obstruction, MustConnect, Unknown]
attitude_towards = |trace, dir| match trace {
	Empty => Unknown
	Connects(a, b) if a == dir or b == dir => MustConnect
	_ => Obstruction
}

evaluate : Mtx -> U64
evaluate = |mtx|
	mtx
		.map_with_index(
			|row, r|
				row
					.map_with_index(|trace, c| evaluate_trace(trace, r, c))
					.iter()
					.sum(),
		)
		.iter()
		.sum()

evaluate_trace : Trace, U64, U64 -> U64
evaluate_trace = |trace, r, c|
	match trace {
		t if t == to_trace('|') => 2 * (1 + r + 1000 * c)
		t if t == to_trace('-') => 3 * (1 + r + 1000 * c)
		t if t == to_trace('F') => 5 * (1 + r + 1000 * c)
		t if t == to_trace('7') => 7 * (1 + r + 1000 * c)
		t if t == to_trace('L') => 11 * (1 + r + 1000 * c)
		t if t == to_trace('J') => 13 * (1 + r + 1000 * c)
		_ => 0
	}

fill_up : Mtx -> Try(Mtx, _)
fill_up = |mtx|
	mtx.map_with_index(
		|row, r_unsigned| row.map_with_index(
			|trace, c_unsigned| {
				if (trace != Empty) return trace

				r = r_unsigned.to_i64_wrap()
				c = c_unsigned.to_i64_wrap()
				up = attitude_towards(get(mtx, r - 1, c), Down)
				down = attitude_towards(get(mtx, r + 1, c), Up)
				left = attitude_towards(get(mtx, r, c - 1), Right)
				right = attitude_towards(get(mtx, r, c + 1), Left)

				match (up, down, left, right) {
					(_, _, Obstruction, Obstruction) | (MustConnect, MustConnect, _, _) => to_trace('|')
					(Obstruction, Obstruction, _, _) | (_, _, MustConnect, MustConnect) => to_trace('-')
					(_, Obstruction, _, Obstruction) | (MustConnect, _, MustConnect, _) => to_trace('J')
					(_, Obstruction, Obstruction, _) | (MustConnect, _, _, MustConnect) => to_trace('L')
					(Obstruction, _, Obstruction, _) | (_, MustConnect, _, MustConnect) => to_trace('F')
					(Obstruction, _, _, Obstruction) | (_, MustConnect, MustConnect, _) => to_trace('7')
					_ => trace
				}
			},
		),
	)
		|> Ok

print! : Mtx => {}
print! = |mtx|
	echo!(mtx.map(|row| row.map(to_char)).intersperse(['\n']).join() |> Str.from_utf8 ?? "")
