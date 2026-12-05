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
	buttons =
		inp
			.trim()
			.split_on(" ")
			.map_try(parse_button)?
	Utils.cartesian_product3(buttons, buttons, buttons)
		.map(|(a, b, c)| [[a], [a, b], [a, b, c]])
		.join()
		.map(|btn_sequence| btn_sequence.fold(0, press))
		|> Set.from_list
		.iter()
		.sum()
		.to_str()
		|> Ok
}

Button : [Append(I64), Times(I64), DividedBy(I64), Replace(Str, Str), Octal, Backspace]

parse_button : Str -> Try(Button, _)
parse_button = |button_str| match button_str {
	"[*${a}]" => Times(I64.from_str(a)?) |> Ok
	"[/${a}]" => DividedBy(I64.from_str(a)?) |> Ok
	"[${a}->${b}]" => Replace(a, b) |> Ok
	"[oct]" => Octal |> Ok
	"[bksp]" => Backspace |> Ok
	"[${a}]" => Append(I64.from_str(a)?) |> Ok
	_ => UnexpectedPattern(button_str) |> Err
}

expect parse_button("[9]") == Ok(Append(9))
expect parse_button("[*9]") == Ok(Times(9))
expect parse_button("[/9]") == Ok(DividedBy(9))

press : I64, Button -> I64
press = |state, button| match button {
	Append(x) => state * 10 + x
	Times(x) => state * x
	DividedBy(x) => state / x
	Replace(from, to) => state.to_str().replace_each(from, to) |> I64.from_str ?? crash "Falied on ${from}->${to} for ${state.to_str()}."
	Octal => state |> Utils.to_octal_str |> I64.from_str ?? crash "Falied on Octal for ${state.to_str()}."
	Backspace => state / 10
}

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp| {
	buttons =
		inp
			.trim()
			.split_on(" ")
			.map_try(parse_button)?
	dfs(buttons, 0, Set.single(0))
		.iter()
		.sum()
		.to_str()
		|> Ok
}

dfs : List(Button), I64, Set(I64) -> Set(I64)
dfs = |buttons, state, prev_states|
	buttons
		.fold(
			prev_states,
			|states, button| {
				next_state = press(state, button)
				if next_state > 9999 or states.contains(next_state) {
					states
				} else {
					dfs(buttons, next_state, states.insert(next_state))
				}
			},
		)
