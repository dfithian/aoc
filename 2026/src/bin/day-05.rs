use aoc_2026::parse_input_file;

#[derive(Clone, Debug, Copy, PartialEq)]
enum Color {
    R,
    O,
    Y,
    G,
    B,
    V,
}

fn matches(candidate: &Vec<Color>, barcode: &Vec<Option<Color>>) -> bool {
    let mut candidate = candidate.iter().cycle();
    for i in 0..barcode.len() {
        let this = barcode[i];
        let next = candidate.next().unwrap();
        if this.is_some_and(|c| &c != next) {
            return false;
        }
    }
    return true;
}

fn solve_barcode(barcode: &Vec<Option<Color>>) -> u32 {
    let mut candidates = vec![vec![]];
    for i in 0..barcode.len() {
        let new = match &barcode[i] {
            Some(c) => vec![*c],
            None => vec![Color::R, Color::O, Color::Y, Color::G, Color::B, Color::V],
        };
        candidates = candidates.into_iter().flat_map(|candidate| {
            let mut new_candidates = vec![];
            for c in new.clone() {
                let mut new_candidate = candidate.clone();
                new_candidate.push(c);
                new_candidates.push(new_candidate);
            }
            new_candidates
        }).collect::<Vec<Vec<Color>>>();
        let index = (i + 1) as u32;
        for candidate in candidates.iter() {
            if matches(candidate, barcode) {
                return index;
            }
        }
    }
    barcode.len() as u32
}

fn main() {
    let barcodes = parse_input_file(vec![], |mut xs, next| {
        xs.push(next.chars().into_iter().map(|c| match c {
            'r' => Some(Color::R),
            'o' => Some(Color::O),
            'y' => Some(Color::Y),
            'g' => Some(Color::G),
            'b' => Some(Color::B),
            'v' => Some(Color::V),
            '?' => None,
            _ => panic!("unknown character {c}"),
        }).collect::<Vec<Option<Color>>>());
        xs
    });
    let cost = barcodes.iter().map(solve_barcode).sum::<u32>();
    println!("part 1: {cost}");
    let cost = solve_barcode(&barcodes.concat());
    println!("part 2: {cost}");
}
