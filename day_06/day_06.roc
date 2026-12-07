app [main!] {
	utils: "../utils/main.roc",
}

import utils.Utils

import "sample.txt" as sample : Str
import "input.txt" as input : Str

Graph : Dict(U64, List(U64))

Coord : (I64, I64)

main! = |_| {
	echo!("Part 1, sample: ${solve_p1(sample)?}\n")
	echo!("Part 1: ${solve_p1(input)?}\n")
	# echo!("Part 2, sample: ${solve_p2(sample)?}\n")
	# echo!("Part 2: ${solve_p2(input)?}\n")
	Ok({})
}

solve_p1 : Str -> Try(Str, _)
solve_p1 = |inp|
	inp
		.trim()
		.split_on("\n")
		.map_try(
			|line| match line.split_on("-") {
				[node, neighbors] => neighbors.split_on(",").map_try(|neighbor| (U64.from_str(node)?, U64.from_str(neighbor)?) |> Ok)
				_ => Err(MalformedLine)
			},
		)?
		.join()
		.fold(Dict.empty(), |graph, (v, u)| add_edge(graph, v, u))
		|> Utils.generate(peel)
		|> List.from_iter
		.last()
		.map_ok(Graph.keys)
		.map_ok(List.first)?
		.map_ok(U64.to_str)

add_edge : Graph, U64, U64 -> Graph
add_edge = |graph, v, u|
	graph
		.update(v, |neighbors| (neighbors ?? []).append(u) |> Ok)
		.update(u, |neighbors| (neighbors ?? []).append(v) |> Ok)

peel : Graph -> Try((Graph, Set(U64)), _)
peel = |graph| {
	if graph.len() == 1 {
		return Err(Done)
	}
	shell = graph
		.iter()
		.keep_if(|(_k, v)| v.len() < 4)
		.map(|(k, _v)| k)
		|> Set.from_iter
	subgraph = graph
		.to_list()
		.drop_if(|(k, _v)| shell.contains(k))
		.map(|(k, v)| (k, v.drop_if(|neighbor| shell.contains(neighbor))))
		|> Dict.from_list
	Ok((subgraph, shell))
}

