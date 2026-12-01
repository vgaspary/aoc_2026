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

}
