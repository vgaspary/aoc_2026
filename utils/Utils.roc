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
	cartesian_product = |list1, list2| list1.map(|item1| list2.map(|item2| (item1, item2))).join()

	expect cartesian_product([1, 2], ['a', 'b']) == [(1, 'a'), (1, 'b'), (2, 'a'), (2, 'b')]

	cartesian_product3 : List(a), List(b), List(c) -> List((a, b, c))
	cartesian_product3 = |list1, list2, list3| list1.map(
		|item1| list2.map(
			|item2| list3.map(|item3| (item1, item2, item3)),
		).join(),
	).join()

	generate : a, (a -> Try(a, [..])) -> Iter(a)
	generate = |init, step|
		Iter.custom(
			Try.Ok(init),
			Err(Unknown),
			|state| state.map_ok(|cur| (cur, step(cur).map_err(|_| NoMore))),
		)

	iota : Iter(U64)
	iota = generate(0, |x| Ok(x + 1))

	expect {
		incr_until_5 = |x| match x + 1 {
			5 => Err(TooFar)
			n => Ok(n)
		}
		generate(0, incr_until_5).collect() == [0, 1, 2, 3, 4]
	}
	expect generate(0, |x| Ok(x + 1)).take_first(5).collect() == [0, 1, 2, 3, 4]

	count : Iter(_) -> U64
	count = |iter| iter.fold(0, |c, _| c + 1)

	expect (0..<10).iter() |> count == 10

	sum : List(a) -> a where [a.plus : a, a -> a, a.default : () -> a]
	sum = |list| {
		Item : a
		list.fold(Item.default(), |acc, item| acc + item)
	}

	expect sum([1, 2, 3]) == 6
	expect sum([]) == 0

	to_octal_str : I64 -> Str
	to_octal_str = |n|
		generate(
			n,
			|x| if x / 8 != 0 {
				Ok(x / 8)
			} else {
				Err(Done)
			},
		)
			.map(|x| x % 8)
			.map(|d| d.to_u8_wrap() + '0')
			|> List.from_iter
			.rev()
			|> Str.from_utf8
			?? crash "Digits are ASCII characters"

	expect to_octal_str(123) == "173"

	find_first : Iter(a), (a -> Bool) -> Try(a, [NotFound])
	find_first = |iter, pred| {
		var $iter = iter
		while True {
			$iter = match $iter.next() {
				One({ item, rest }) => if (pred(item)) return Ok(item) else rest
				Skip({ rest }) => rest
				Done => return Err(NotFound)
			}
		}
	}
}
