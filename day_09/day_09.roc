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
	mtx = parse(inp)
	filled_up_mtx = fill_up(mtx)?
	value = evaluate(filled_up_mtx)
	Ok(value.to_str())
}

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp| {
	mtx = parse(inp)
	new_mtx = fix_loop(mtx)?
	value = evaluate(new_mtx)
	Ok(value.to_str())
}

Dir := [Up, Down, Left, Right].{

	is_eq : _

	negate : Dir -> Dir
	negate = |dir| match dir {
		Up => Down
		Down => Up
		Left => Right
		Right => Left
	}

}

Trace : [Obstruction, Empty, Connects(Dir, Dir)]

Pos : (I64, I64)

Mtx : List(List(Trace))

get : Mtx, Pos -> Trace
get = |mtx, (r, c)| (mtx.get(r.to_u64_wrap()) ?? []).get(c.to_u64_wrap()) ?? Obstruction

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

fill_up_once : Mtx -> Try(Mtx, [Impossible])
fill_up_once = |mtx|
	mtx.map_with_index(
		|row, r_unsigned| row.map_with_index(
			|trace, c_unsigned| {
				r = r_unsigned.to_i64_wrap()
				c = c_unsigned.to_i64_wrap()
				up = attitude_towards(get(mtx, (r - 1, c)), Down)
				down = attitude_towards(get(mtx, (r + 1, c)), Up)
				left = attitude_towards(get(mtx, (r, c - 1)), Right)
				right = attitude_towards(get(mtx, (r, c + 1)), Left)
				match trace {
					Obstruction => Ok(trace)
					Connects(Up, Down) => if (up != Obstruction and down != Obstruction and left != MustConnect and right != MustConnect) Ok(trace) else Err(Impossible)
					Connects(Left, Right) => if (left != Obstruction and right != Obstruction and up != MustConnect and down != MustConnect) Ok(trace) else Err(Impossible)
					Connects(Left, Down) => if (left != Obstruction and down != Obstruction and up != MustConnect and right != MustConnect) Ok(trace) else Err(Impossible)
					Connects(Left, Up) => if (up != Obstruction and left != Obstruction and right != MustConnect and down != MustConnect) Ok(trace) else Err(Impossible)
					Connects(Right, Down) => if (right != Obstruction and down != Obstruction and left != MustConnect and up != MustConnect) Ok(trace) else Err(Impossible)
					Connects(Right, Up) => if (up != Obstruction and right != Obstruction and left != MustConnect and down != MustConnect) Ok(trace) else Err(Impossible)
					Connects(_, _) => crash "No other connects, I know, it's bad design"
					Empty => {
						if ([up, down, left, right].count_if(|t| t == Obstruction) > 2) return Err(Impossible)
						if ([up, down, left, right].count_if(|t| t == MustConnect) > 2) return Err(Impossible)

						match (up, down, left, right) {
							(_, _, Obstruction, Obstruction) | (MustConnect, MustConnect, _, _) => to_trace('|') |> Ok
							(Obstruction, Obstruction, _, _) | (_, _, MustConnect, MustConnect) => to_trace('-') |> Ok
							(_, Obstruction, _, Obstruction) | (MustConnect, _, MustConnect, _) => to_trace('J') |> Ok
							(_, Obstruction, Obstruction, _) | (MustConnect, _, _, MustConnect) => to_trace('L') |> Ok
							(Obstruction, _, Obstruction, _) | (_, MustConnect, _, MustConnect) => to_trace('F') |> Ok
							(Obstruction, _, _, Obstruction) | (_, MustConnect, MustConnect, _) => to_trace('7') |> Ok
							_ => Ok(trace)
						}
					}
				}
			},
		).map_try(|i| i),
	).map_try(|i| i)

fill_up : Mtx -> Try(Mtx, [Impossible])
fill_up = |mtx| {
	var $curr_mtx = mtx
	var $prev_value = U64.highest
	while True {
		value = evaluate($curr_mtx)
		if (value == $prev_value) return Ok($curr_mtx)

		$prev_value = value
		$curr_mtx = fill_up_once($curr_mtx)?
	}
}

to_str : Mtx -> Str
to_str = |mtx|
	mtx.map(|row| row.map(to_char)).intersperse(['\n']).join() |> Str.from_utf8 ?? ""

length_target : Mtx -> U64
length_target = |mtx| mtx.len() * mtx.len() - mtx.map(|row| row.count_if(|t| t == Obstruction)).iter().sum()

fix_loop : Mtx -> Try(Mtx, _)
fix_loop = |mtx| traverse_and_fix_loop(fill_up(mtx)?, (0, 0), Right, 0, length_target(mtx))

traverse_and_fix_loop : Mtx, Pos, Dir, U64, U64 -> Try(Mtx, [Impossible])
traverse_and_fix_loop = |mtx, (r, c), dir, length, target| {
	((new_r, new_c), new_dir, extra_length) = follow_trace(mtx, (r, c), dir, (0, 0), 0)
	if (new_r, new_c, new_dir) == (0, 0, Right) {
		return if (length + extra_length == target) Ok(mtx) else Err(Impossible)
	}
	if (get(mtx, (new_r, new_c)) != Empty) return Err(Impossible)

	explore = |(trace_candidate, next_dir)| {
		mtx_candidate = set(mtx, new_r, new_c, trace_candidate)
		mtx_candidate_filled = fill_up(mtx_candidate)?
		for pos in diff(mtx_candidate, mtx_candidate_filled) {
			loop_len = loop_length_at(mtx_candidate_filled, pos)
			if (loop_len > 0 and loop_len < target) return Err(Impossible)
		}
		traverse_and_fix_loop(mtx_candidate_filled, (new_r, new_c), next_dir, length + extra_length + 1, target)
	}

	for path_forward in valid_traces(mtx, new_r, new_c, new_dir) {
		maybe_loop = explore(path_forward)
		if (maybe_loop.is_ok()) return maybe_loop
	}
	Err(Impossible)
}

set : Mtx, I64, I64, Trace -> Mtx
set = |mtx, r, c, trace|
	mtx.update(
		r.to_u64_wrap(),
		|row| row.update(c.to_u64_wrap(), |_| trace)
			?? crash "set row out of bounds",
	)
		?? crash "set column out of bounds"

follow_trace : Mtx, (I64, I64), Dir, (I64, I64), U64 -> ((I64, I64), Dir, U64)
follow_trace = |mtx, pos, dir, stop, len| {
	if (pos == stop and len > 0) return (pos, dir, len)
	(r, c) = pos
	(next_r, next_c) = match dir {
		Up => (r - 1, c)
		Down => (r + 1, c)
		Left => (r, c - 1)
		Right => (r, c + 1)
	}
	next_dir = match get(mtx, (next_r, next_c)) {
		Connects(a, b) if a == -dir => b
		Connects(a, b) if b == -dir => a
		_ => return ((next_r, next_c), dir, len)
	}
	follow_trace(mtx, (next_r, next_c), next_dir, stop, len + 1)
}

loop_length_at : Mtx, Pos -> U64
loop_length_at = |mtx, pos| {
	dir = match get(mtx, pos) {
		Connects(a, _) => a
		_ => crash "Unexpected trace"
	}
	(end_pos, _, len) = follow_trace(mtx, pos, dir, pos, 0)
	if (end_pos == pos) len else 0
}

diff : Mtx, Mtx -> List(Pos)
diff = |before, after|
	Utils.cartesian_product((0.I64..<before.len().to_i64_wrap()).iter().collect(), (0.I64..<before.len().to_i64_wrap()).iter().collect())
		.keep_if(|pos| get(before, pos) != get(after, pos))

valid_traces : Mtx, I64, I64, Dir -> List((Trace, Dir))
valid_traces = |mtx, r, c, in_dir| match in_dir {
	Up => [
		(get(mtx, (r, c - 1)), to_trace('7'), Left),
		(get(mtx, (r - 1, c)), to_trace('|'), Up),
		(get(mtx, (r, c + 1)), to_trace('F'), Right),
	]
	Down => [
		(get(mtx, (r, c + 1)), to_trace('L'), Right),
		(get(mtx, (r + 1, c)), to_trace('|'), Down),
		(get(mtx, (r, c - 1)), to_trace('J'), Left),
	]
	Left => [
		(get(mtx, (r + 1, c)), to_trace('F'), Down),
		(get(mtx, (r, c - 1)), to_trace('-'), Left),
		(get(mtx, (r - 1, c)), to_trace('L'), Up),
	]
	Right => [
		(get(mtx, (r - 1, c)), to_trace('J'), Up),
		(get(mtx, (r, c + 1)), to_trace('-'), Right),
		(get(mtx, (r + 1, c)), to_trace('7'), Down),
	]
}.keep_if(|(neighbor, _, dir)| could_connect(neighbor, -dir)).map(|(_, trace, dir)| (trace, dir))

could_connect : Trace, Dir -> Bool
could_connect = |trace, dir| match trace {
	Empty => True
	Connects(a, b) if a == dir or b == dir => True
	_ => False
}
