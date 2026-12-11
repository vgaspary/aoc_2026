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
		.map(
			|mtx|
				find_robots(mtx)
					.map(|pos| distance_to(mtx, pos, 'S'))
					.iter()
					.sum(),
		)
		.iter()
		.product()
		.ok_or(0)
		.to_str()
		|> Ok

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp| inp.count_utf8_bytes().to_str() |> Ok

Mtx : List(List(U8))

Pos : (I64, I64)

up = (-1, 0)

down = (1, 0)

left = (0, -1)

right = (0, 1)

get : Mtx, Pos -> U8
get = |mtx, (r, c)| (mtx.get(r.to_u64_wrap()) ?? []).get(c.to_u64_wrap()) ?? '#'

find_robots : Mtx -> List(Pos)
find_robots = |mtx|
	Utils.cartesian_product(
		(0..<mtx.len().to_i64_wrap()).iter().collect(),
		(0..<mtx.first().ok_or([]).len().to_i64_wrap()).iter().collect(),
	)
		.keep_if(|pos| get(mtx, pos) == '@')

distance_to : Mtx, Pos, U8 -> U64
distance_to = |mtx, start, target| distance_to_rec(mtx, start, target, Set.empty())

distance_to_rec : Mtx, Pos, U8, Set(Pos) -> U64
distance_to_rec = |mtx, pos, target, visited| {
	if get(mtx, pos) == target {
		return 0
	}
	new_visited = visited.insert(pos)
	[up, down, left, right]
		.map(|dir| neighbor(pos, dir))
		.keep_if(|n_pos| !new_visited.contains(n_pos) and get(mtx, n_pos) != '#')
		.map(|next_pos| distance_to_rec(mtx, next_pos, target, new_visited))
		.min().ok_or(10000000) + 1
}

neighbor : Pos, Pos -> Pos
neighbor = |(r, c), (dr, dc)| (r + dr, c + dc)

parse : Str -> List(Mtx)
parse = |inp|
	inp
		.trim()
		.split_on("\n")
		.map(|line| line.to_utf8())
		.split_on([])
