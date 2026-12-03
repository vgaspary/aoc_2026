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
	mtx = inp |> parse
	mtx_size = mtx.len()
	(1..<mtx_size)
		.iter()
		.map(
			|sq_size|
				Utils.cartesian_product((0..<mtx_size - sq_size).iter().collect(), (0..<mtx_size - sq_size).iter().collect())
					.count_if(
						|(row, col)| {
							i0 = { row: row.to_i64_wrap(), col: col.to_i64_wrap() }
							i1 = i0 + { row: 0, col: sq_size.to_i64_wrap() }
							i2 = i0 + { row: sq_size.to_i64_wrap(), col: 0 }
							i3 = i0 + { row: sq_size.to_i64_wrap(), col: sq_size.to_i64_wrap() }
							[i0, i1, i2, i3].all(|idx| get(mtx, idx) == '#')
						},
					),
		)
		.iter()
		.sum()
		.to_str()
}

solve_p2 : Str -> Str
solve_p2 = |inp| {
	mtx = inp |> parse
	mtx_size = mtx.len()
	trees = Utils.cartesian_product((0..<mtx_size).iter().collect(), (0..<mtx_size).iter().collect())
		.map(|(row, col)| { row: row.to_i64_wrap(), col: col.to_i64_wrap() })
		.keep_if(|pos| get(mtx, pos) == '#')
	Utils.cartesian_product(trees, trees)
		.keep_if(|(t1, t2)| t1.row <= t2.row and t1.col < t2.col)
		.keep_oks(diagonal_to_square)
		.count_if(|sq| sq.all(|idx| get(mtx, idx) == '#'))
		.to_str()
}

Pos := { row : I64, col : I64 }.{
	plus : Pos, Pos -> Pos
	plus = |l, r| { row: l.row + r.row, col: l.col + r.col }
}

Mtx : List(List(U8))

Square : List(Pos)

rotate : Square -> Try(Square, [SquareMustHaveFourPoints, CantRotateAnyMore])
rotate = |square| match square {
	[p0, p1, _, _] if p0.col == p1.col - 1 => Err(CantRotateAnyMore)
	[_, p1, p2, _] if p1.row == p2.row - 1 => Err(CantRotateAnyMore)
	[_, _, p2, p3] if p2.col == p3.col + 1 => Err(CantRotateAnyMore)
	[p0, _, _, p3] if p3.row == p0.row + 1 => Err(CantRotateAnyMore)
	[p0, p1, p2, p3] => [
		p0 + { row: 0, col: 1 },
		p1 + { row: 1, col: 0 },
		p2 + { row: 0, col: -1 },
		p3 + { row: -1, col: 0 },
	]
		|> Ok
	_ => Err(SquareMustHaveFourPoints)
}

get : Mtx, Pos -> U8
get = |mtx, { row, col }| {
	if row < 0 or col < 0 {
		'.'
	} else {
		(mtx.get(row.to_u64_wrap()) ?? []).get(col.to_u64_wrap()) ?? '.'
	}
}

parse : Str -> Mtx
parse = |mtx| mtx
	.trim()
	.split_on("\n")
	.map(|line| line.to_utf8())

diagonal_to_square : (Pos, Pos) -> Try(List(Pos), [Impossible])
diagonal_to_square = |(p0, p2)| {
	dx = p2.row - p0.row
	dy = p2.col - p0.col
	if dx % 2 != dy % 2 {
		return Err(Impossible)
	}
	p1 = p0 + { row: (dx - dy) / 2, col: (dx + dy) / 2 }
	p3 = p0 + { row: (dx + dy) / 2, col: (dy - dx) / 2 }
	[p0, p1, p2, p3] |> Ok
}
