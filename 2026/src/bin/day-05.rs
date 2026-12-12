use std::collections::BTreeSet;

use aoc_2026::parse_input_file_single;

#[derive(Debug, Clone)]
enum Button {
    Bksp,
    Oct,
    Shift(u64),
    Mul(u64),
    Div(u64),
    Replace(char, char),
}

fn press(n: u64, button: &Button) -> u64 {
    match button {
        Button::Bksp => n / 10,
        Button::Oct => format!("{:o}", n).parse::<u64>().unwrap(),
        Button::Shift(c) => n * 10 + c,
        Button::Mul(c) => n * c,
        Button::Div(c) => n / c,
        Button::Replace(x, y) => n.to_string().chars().into_iter().map(|c| { if c == *x { *y } else { c } }).collect::<String>().parse::<u64>().unwrap(),
    }
}

fn walk(buttons: &Vec<Button>) -> u64 {
    let mut unique: BTreeSet<u64> = BTreeSet::new();
    for i in 0..buttons.len() {
        for j in 0..buttons.len() {
            for k in 0..buttons.len() {
                unique.insert(press(press(press(0, &buttons[i]), &buttons[j]), &buttons[k]));
            }
        }
    }
    unique.into_iter().sum()
}

fn combinations(buttons: &Vec<Button>) -> Vec<Vec<usize>> {
    let n = buttons.len();
    let mut xs = Vec::new();
    for mask in 1usize..(1usize << n) {
        let combination = (0..n)
            .filter(|&i| mask & (1 << i) != 0)
            .collect();

        xs.push(combination);
    }
    xs
}

fn mash(buttons: &Vec<Button>, combination: &Vec<usize>) -> BTreeSet<u64> {
    let mut unique: BTreeSet<u64> = BTreeSet::new();
    let mut n: u64 = 0;
    loop {
        n = combination.into_iter().fold(n, |m, i| press(m, &buttons[*i]));
        if unique.contains(&n) {
            break;
        }
        if n >= 10000 {
            break;
        }
        unique.insert(n);
    }
    unique
}

fn walk_2(buttons: &Vec<Button>) -> u64 {
    let mut unique: BTreeSet<u64> = BTreeSet::new();
    for ref combination in combinations(buttons) {
        unique.append(&mut mash(buttons, combination));
    }
    unique.into_iter().sum()
}

fn main() {
    let input = parse_input_file_single();
    let buttons = input.split(" ").into_iter().map(|word| {
        if word == "[bksp]" { Button::Bksp }
        else if word == "[oct]" { Button::Oct }
        else {
            let chars = word.chars().collect::<Vec<char>>();
            if let Ok(c) = chars[1..(word.len() - 1)].into_iter().collect::<String>().parse::<u64>() { Button::Shift(c) }
            else if chars[1] == '*' { Button::Mul(chars[2..(chars.len() - 1)].iter().collect::<String>().parse::<u64>().unwrap()) }
            else if chars[1] == '/' { Button::Div(chars[2..(chars.len() - 1)].iter().collect::<String>().parse::<u64>().unwrap()) }
            else { Button::Replace(chars[1], chars[4]) }
        }
    }).collect::<Vec<Button>>();
    let total = walk(&buttons);
    println!("part 1: {total}");
    let total = walk_2(&buttons);
    println!("part 2: {total}");
}
