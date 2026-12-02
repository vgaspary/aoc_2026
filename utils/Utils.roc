Utils :: [].{

	inspect : List(a) -> List(a)
	inspect = |list| list.map(
		|item| {
			dbg item
			item
		},
	)

	product : a, a -> a where [a.times : a, a -> a]
	product = |a, b| a * b

	windows : List(a), U64 -> List(List(a))
	windows = |list, len|
		(0..<(list.len() + 1).minus_try(len) ?? 0)
			.iter()
			.map(|start| list.sublist({ start, len }))
			|> List.from_iter

	windows2 : List(a) -> List((a, a))
	windows2 = |list| list
		|> windows(2)
		.keep_oks(
			|window| match window {
				[a, b] => Ok((a, b))
				_ => Err({})
			},
		)

	windows3 : List(a) -> List((a, a, a))
	windows3 = |list| list
		|> windows(3)
		.keep_oks(
			|window| match window {
				[a, b, c] => Ok((a, b, c))
				_ => Err({})
			},
		)

}

expect Utils.windows([1, 2, 3, 4, 5, 6], 4) == [[1, 2, 3, 4], [2, 3, 4, 5], [3, 4, 5, 6]]
expect {
	dbg Utils.windows([1, 2, 3, 4, 5, 6], 44)
	Utils.windows([1, 2, 3, 4, 5, 6], 44) == []
}
