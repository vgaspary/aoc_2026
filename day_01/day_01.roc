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
solve_p1 = |inp|
	inp
		.trim()
		.split_on("\n")
		.map_try(I32.from_str)?
		.fold(
			Dict.empty(),
			|acc, x| match acc.get(x) {
				Ok(count) => acc.insert(x, count + 1)
				Err(KeyNotFound) => acc.insert(x, 1)
			},
		)
		.to_list()
		.sort_by(|(_id, count)| count)
		.take_last(3)
		.map(|(id, _count)| id)
		.fold(1, Utils.product)
		.to_str()
		|> Ok

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp|
	inp
		.trim()
		.split_on("\n")
		.map_try(I32.from_str)?
		.fold(
			Dict.empty(),
			|acc, x| match acc.get(x) {
				Ok(count) => acc.insert(x, count + 1)
				Err(KeyNotFound) => acc.insert(x, 1)
			},
		)
		.to_list()
		.sort_by(|(_id, count)| count)
		.take_first(3)
		.map(|(id, _count)| id)
		.fold(1, Utils.product)
		.to_str()
		|> Ok
