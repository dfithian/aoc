use std::collections::BTreeMap;

use aoc_2026::parse_input_file;

enum Logic {
    Coord(i64, i64),
    From(i64, i64, String),
    Between(String, String),
}

fn offset<'a>(s: &'a str) -> i64 {
    let mut cs = s.chars();
    if cs.next().unwrap() == '+' {
        cs.collect::<String>().parse::<i64>().unwrap()
    } else {
        cs.collect::<String>().parse::<i64>().unwrap() * -1
    }
}

fn solve(logic: &BTreeMap<String, Logic>, key: String) -> (i64, i64) {
    match logic.get(&key).unwrap() {
        Logic::Coord(x, y) => (*x, *y),
        Logic::From(x, y, key2) => {
            let (x1, y1) = solve(logic, key2.to_string());
            (x1 + x, y1 + y)
        },
        Logic::Between(left, right) => {
            let (xl, yl) = solve(logic, left.to_string());
            let (xr, yr) = solve(logic, right.to_string());
            ((xl + xr) / 2, (yl + yr) / 2)
        }
    }
}

fn main() {
    let logic = parse_input_file(BTreeMap::new(), |mut logic, next| {
        let mut words = next.split(" ");
        let key = words.next().unwrap();
        words.next();
        match words.next().unwrap() {
            "at" => {
                let mut coords = words.next().unwrap().split(",");
                let x = coords.next().unwrap().parse::<i64>().unwrap();
                let y = coords.next().unwrap().parse::<i64>().unwrap();
                logic.insert(key.to_string(), Logic::Coord(x, y));
            },
            "between" => {
                let x = words.next().unwrap().to_string();
                words.next().unwrap();
                let y = words.next().unwrap().to_string();
                logic.insert(key.to_string(), Logic::Between(x, y));
            },
            other => {
                let mut offsets = other.split(",");
                let x = offset(offsets.next().unwrap());
                let y = offset(offsets.next().unwrap());
                words.next().unwrap();
                let from = words.next().unwrap().to_string();
                logic.insert(key.to_string(), Logic::From(x, y, from));
            },
        }
        logic
    });
    let (x, y) = solve(&logic, "SHOVEL".to_string());
    println!("part 1: {x},{y}");
}
