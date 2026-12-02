use aoc_2026::parse_input_file_single;

#[derive(Clone, Debug, Copy, PartialEq)]
enum Color {
    R = 0,
    O = 1,
    Y = 2,
    G = 3,
    B = 4,
    V = 5,
}

fn distance(from: &Color, to: &Color) -> u64 {
    let n = *from as u64;
    let m = *to as u64;
    if n >= m { 6 + m - n }
    else { m - n }
}

fn main() {
    let program_str = parse_input_file_single();
    let program = program_str.chars().fold(vec![], |mut acc, c| {
        let next =
            if c == 'r' { Color::R }
            else if c == 'o' { Color::O }
            else if c == 'y' { Color::Y }
            else if c == 'g' { Color::G }
            else if c == 'b' { Color::B }
            else if c == 'v' { Color::V }
            else { panic!("{c} not a color") };
        acc.push(next);
        acc
    });

    let mut current_color: Color = Color::R;
    let mut total_distance: u64 = 0;
    for next_color in program.clone().into_iter() {
        total_distance += distance(&current_color, &next_color);
        current_color = next_color;
    }
    println!("part 1: {total_distance}");

    current_color = Color::R;
    total_distance = 0;
    let mut sorted_program = program;
    sorted_program.sort_by(|x, y| {
        let x = if x == &Color::R { 6 } else { *x as u64 };
        let y = if y == &Color::R { 6 } else { *y as u64 };
        x.cmp(&y)
    });
    sorted_program.reverse();
    for next_color in sorted_program.into_iter() {
        if next_color == current_color {
            total_distance += 6;
        } else {
            total_distance += distance(&current_color, &next_color);
            current_color = next_color;
        }
    }
    println!("part 2: {total_distance}");
}
