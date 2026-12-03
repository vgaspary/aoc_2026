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

	expect windows([1, 2, 3, 4, 5, 6], 4) == [[1, 2, 3, 4], [2, 3, 4, 5], [3, 4, 5, 6]]
	expect windows([1, 2, 3, 4, 5, 6], 44) == []

	cartesian_product : List(a), List(b) -> List((a, b))
	cartesian_product = |it1, it2| it1.map(|item1| it2.map(|item2| (item1, item2))).join()

	expect cartesian_product([1, 2], ['a', 'b']) == [(1, 'a'), (1, 'b'), (2, 'a'), (2, 'b')]

	generate : a, (a -> Try(a, [..])) -> List(a)
	generate = |init, step| [init].concat(
		match step(init) {
			Err(_) => []
			Ok(next_value) => generate(next_value, step)
		},
	)

	expect {
		iota_until_5 = |x| {
			next = x + 1
			if next >= 5 {
				Err(TooFar)
			} else {
				Ok(next)
			}
		}
		generate(0, iota_until_5) == [0, 1, 2, 3, 4]
	}
}
