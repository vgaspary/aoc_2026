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
solve_p1 = |inp|
	inp
		.trim()
		.split_on("\n")
		.map(solve_line_p1)
		.iter()
		.sum()
		.to_str()

solve_line_p1 : Str -> U64
solve_line_p1 = |line| {
	indices_by_color = line
		.to_utf8()
		.fold_with_index(
			Dict.empty(),
			|grouped, ch, idx| if ch != '?' {
				grouped.update(ch, |maybe_list| maybe_list.ok_or([]).append(idx) |> Ok)
			} else {
				grouped
			},
		)
	if indices_by_color.len() <= 1 {
		return 1
	}
	(indices_by_color.len()..=line.to_utf8().len())
		.iter()
		|> List.from_iter
		.find_first(
			|pattern_len| indices_by_color
				.to_list()
				.map(|(color, indices)| indices.map(|index| (index % pattern_len, color)))
				.join()
				.fold_try(
					Dict.empty(),
					|acc, (pattern_index, color)| match acc.get(pattern_index) {
						Ok(c) if c == color => Ok(acc)
						Err(KeyNotFound) => Ok(acc.insert(pattern_index, color))
						_ => Err(ThisLengthWontWork)
					},
				)
				.is_ok(),
		)
		?? crash "Line len has t work"
}

solve_p2 : Str -> Str
solve_p2 = |inp|
	inp
		.trim()
		.replace_each("\n", "")
		|> solve_line_p1
		.to_str()
