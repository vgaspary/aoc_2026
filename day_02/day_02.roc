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
	waypoints = inp.trim().to_utf8().map(to_waypoint)
	waypoints.prepend(0).map2(waypoints, distance).fold(0, I32.plus).to_str() |> Ok
}

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp|
	inp
		.trim()
		.to_utf8()
		.map(to_waypoint)
		.fold(
			Dict.empty(),
			|dict, wp| dict.update(
				wp,
				|v| match v {
					Ok(count) => Ok(count + 1)
					_ => Ok(1)
				},
			),
		)
		.to_list()
		.sort_by(|(wp, _count)| (6 - wp) % 6)
		.fold((0.I64, 0.U8), |(total, curr_wp), (next_wp, count)| (total + distance(curr_wp, next_wp).to_i64() + (count - 1) * 6, next_wp)).0
		.to_str()
		|> Ok

to_waypoint : U8 -> U8
to_waypoint = |ch| match ch {
	'r' => 0
	'o' => 1
	'y' => 2
	'g' => 3
	'b' => 4
	'v' => 5
	_ => crash "unexpected waypoint"
}

distance : U8, U8 -> I32
distance = |from, to| if from == to {
	6
} else {
	(to.to_i32() - from.to_i32() + 6) % 6
}

expect distance(0, 0) == 6
expect distance(3, 3) == 6
expect distance(1, 2) == 1
expect distance(2, 1) == 5
