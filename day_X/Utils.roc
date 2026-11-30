Utils :: [].{

	inspect : List(a) -> List(a)
	inspect = |list| list.map(
		|item| {
			dbg item
			item
		},
	)

}
