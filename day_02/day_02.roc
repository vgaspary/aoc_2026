app [main!] {
	utils: "../utils/main.roc",
}

import utils.Utils

import "sample.txt" as sample : Str
import "input.txt" as input : Str

main! = |_| {
	echo!("Part 1, sample: ${solve_p1(sample)}\n")
	echo!("Part 1: ${solve_p1(input)}\n")
	echo!("Part 2, sample: ${solve_p2(sample)}\n")
	echo!("Part 2: ${solve_p2(input)}\n")
	Ok({})
}

solve_p1 : Str -> Str
solve_p1 = |inp| {
	waypoints = inp
		.trim()
		.to_utf8()
		.map(to_waypoint)
	waypoints
		.prepend(0)
		.map2(waypoints, distance)
		.fold(0, I32.plus)
		.to_str()
}

solve_p2 : Str -> Str
solve_p2 = |inp| {
	waypoints = inp
		.trim()
		.to_utf8()
		.map(to_waypoint)
		.sort_by(|wp| (6 - wp) % 6)
	waypoints
		.prepend(0)
		.map2(waypoints, distance)
		.fold(0, I32.plus)
		.to_str()
}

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
