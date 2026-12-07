app [main!] {
	utils: "../utils/main.roc",
}

import utils.Utils

import "sample.txt" as sample : Str
import "input.txt" as input : Str

Ident : Str

Val := (I64, I64).{
	to_str : Val -> Str
	to_str = |Val.(x, y)| "${x.to_str()},${y.to_str()}"

	plus : Val, Val -> Val
	plus = |Val.(x0, y0), Val.(x1, y1)| Val.(x0 + x1, y0 + y1)

	between : Val, Val -> Val
	between = |Val.(x0, y0), Val.(x1, y1)| Val.((x0 + x1) / 2, (y0 + y1) / 2)

	negate : Val -> Val
	negate = |Val.(x, y)| Val.(-x, -y)

	minus : Val, Val -> Val
	minus = |a, b| a + (-b)
}

Expr := [At(Val), AwayFrom(Ident, Val), Between(Ident, Ident), Symmetric(Ident, Ident)]

main! = |_| {
	echo!("Part 1, sample: ${solve_p1(sample)?}\n")
	echo!("Part 1: ${solve_p1(input)?}\n")
	# echo!("Part 2, sample: ${solve_p2(sample)?}\n")
	# echo!("Part 2: ${solve_p2(input)?}\n")
	Ok({})
}

solve_p1 : Str -> Try(Str, _)
solve_p1 = |inp| {
	expression_graph = inp
		.trim()
		.split_on("\n")
		.map_try(parse_line)?
		.map(
			|equation| {
				(ident, expr) = equation
				match expr {
					At(_) => [equation]
					AwayFrom(other_ident, dist) => [equation, (other_ident, AwayFrom(ident, -dist))]
					Between(a_ident, b_ident) => [equation, (a_ident, Symmetric(b_ident, ident)), (b_ident, Symmetric(a_ident, ident))]
					Symmetric(_, _) => crash "Unexpected relation in the input"
				}
			},
		)
		.join()
		.fold(
			Dict.empty(),
			|graph, (ident, expr)| graph.update(
				ident,
				|maybe_exprs| match (maybe_exprs, expr) {
					(Err(_), any_expr) => [any_expr]
					(_, At(val)) => [At(val)]
					(Ok(exprs), any_expr) => exprs.append(any_expr)
				}
					|> Ok,
			),
		)
	eval("SHOVEL", expression_graph)?
		.to_str()
		|> Ok
}

parse_line : Str -> Try((Ident, Expr), _)
parse_line = |line| match line {
	"${ident} is at ${x},${y}" => (ident, At(Val.(I64.from_str(x)?, I64.from_str(y)?)))
	"${ident} is ${x},${y} from ${other}" => (ident, AwayFrom(other, Val.(I64.from_str(x)?, I64.from_str(y)?)))
	"${ident} is between ${a} and ${b}" => (ident, Between(a, b))
	_ => return Err(UnexpectedLineFormat(line))
}
	|> Ok

eval : Ident, Dict(Ident, List(Expr)) -> Try(Val, _)
eval = |ident, expression_graph| eval_rec(ident, expression_graph, Set.empty())?.0 |> Ok

eval_rec : Ident, Dict(Ident, List(Expr)), Set(Ident) -> Try((Val, Dict(Ident, List(Expr))), _)
eval_rec = |ident, expression_graph, visited| {
  if (ident == "BDVK")  dbg visited

	if (visited.contains(ident)) return Err(Visited)
	new_visited = visited.insert(ident)

	match expression_graph.get(ident)? {
		[At(val)] => (val, expression_graph) |> Ok
		exprs => exprs
			.keep_oks(
				|expr| match expr {
					At(val) => (val, expression_graph) |> Ok
					AwayFrom(other_ident, dist) => {
						(other_val, expression_graph1) = eval_rec(other_ident, expression_graph, new_visited)?
						new_val = other_val + dist
						new_expression_graph = expression_graph1.insert(ident, [At(new_val)])
						(new_val, new_expression_graph) |> Ok
					}
					Between(a_ident, b_ident) => {
						(a_val, expression_graph1) = eval_rec(a_ident, expression_graph, new_visited)?
						(b_val, expression_graph2) = eval_rec(b_ident, expression_graph1, new_visited)?
						new_val = Val.between(a_val, b_val)
						new_expression_graph = expression_graph2.insert(ident, [At(new_val)])
						(new_val, new_expression_graph) |> Ok
					}
					Symmetric(pair_ident, via_ident) => {
						(pair_val, expression_graph1) = eval_rec(pair_ident, expression_graph, new_visited)?
						(via_val, expression_graph2) = eval_rec(via_ident, expression_graph1, new_visited)?
						new_val = via_val + via_val - pair_val
						new_expression_graph = expression_graph2.insert(ident, [At(new_val)])
						(new_val, new_expression_graph) |> Ok
					}
				},
			)
			.first()
      .map_err(|_| ListWasIndeedEmptyWhenEvaluating(ident, exprs))
	}
}

solve_p2 : Str -> Try(Str, _)
solve_p2 = |inp| {
	expression_graph = inp
		.trim()
		.split_on("\n")
		.map_try(parse_line)?
		.map(
			|equation| {
				(ident, expr) = equation
				match expr {
					At(_) => [equation]
					AwayFrom(other_ident, dist) => [equation, (other_ident, AwayFrom(ident, -dist))]
					Between(a_ident, b_ident) => [equation, (a_ident, Symmetric(b_ident, ident)), (b_ident, Symmetric(a_ident, ident))]
					Symmetric(_, _) => crash "Unexpected relation in the input"
				}
			},
		)
		.join()
		.fold(
			Dict.empty(),
			|graph, (ident, expr)| graph.update(
				ident,
				|maybe_exprs| match (maybe_exprs, expr) {
					(Err(_), any_expr) => [any_expr]
					(_, At(val)) => [At(val)]
					(Ok(exprs), any_expr) => exprs.append(any_expr)
				}
					|> Ok,
			),
		)
	eval("X", expression_graph)?
		.to_str()
		|> Ok
}
