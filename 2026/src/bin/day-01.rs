use aoc_2026::parse_input_file;
use std::collections::BTreeMap;

fn main() {
    let xs = parse_input_file(vec![], |mut xs, next| {
        xs.push(next.parse::<u32>().unwrap());
        xs
    });
    let id_occurrences = xs.into_iter().fold(BTreeMap::<u32, usize>::new(), |mut acc, next| {
        acc.insert(next, acc.get(&next).unwrap_or(&0) + 1);
        acc
    });
    let mut id_occurrences = id_occurrences.into_iter().collect::<Vec<(u32, usize)>>();
    id_occurrences.sort_by(|(_, a), (_, b)| a.cmp(b));
    let ids = id_occurrences.into_iter().map(|(x, _)| x).collect::<Vec<u32>>();

    let most: u32 = ids[(ids.len() - 3)..ids.len()].iter().product();
    println!("part 1: {most}");

    let least: u32 = ids[0..3].iter().product();
    println!("part 2: {least}");
}
