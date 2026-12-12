use std::collections::{BTreeMap, BTreeSet, VecDeque};

use aoc_2026::parse_input_file;

fn make(graph: &mut BTreeMap<u64, BTreeSet<u64>>, node: u64, edges: Vec<u64>) {
    for edge in &edges {
        graph.entry(node).or_default().insert(*edge);
        graph.entry(*edge).or_default().insert(node);
    }
}

fn new_shortest(distances: &mut BTreeMap<u64, u64>, node: &u64, cost: u64) {
    match distances.get(node) {
        None => distances.insert(*node, cost),
        Some(existing) => distances.insert(*node, *existing.min(&cost)),
    };
}

fn main() {
    let graph = parse_input_file(BTreeMap::<u64, BTreeSet<u64>>::new(), |mut graph, next| {
        let mut subgraph = next.split("-");
        let node = subgraph.next().unwrap().parse::<u64>().unwrap();
        let edges = subgraph.next().unwrap().split(",").map(|other| other.parse::<u64>().unwrap()).collect::<Vec<u64>>();
        make(&mut graph, node, edges);
        graph
    });
    let mut distances: BTreeMap<u64, u64> = BTreeMap::new();
    let mut queue: VecDeque<(&u64, u64)> = VecDeque::new();
    for (node, edges) in &graph {
        if edges.len() < 4 {
            queue.push_back((node, 0));
        }
    }
    while let Some((node, cost)) = queue.pop_front() {
        let edges = graph.get(node).unwrap();
        if distances.contains_key(node) {
            continue;
        }
        new_shortest(&mut distances, node, cost);
        for edge in edges {
            if !distances.contains_key(edge) {
                queue.push_back((edge, cost + 1));
            }
        }
    }
    let max = distances.iter().max_by_key(|(_, cost)| **cost).unwrap().0;
    println!("part 1: {max}");
}
