use aoc_2026::parse_input_file;

fn main() {
    let forest = parse_input_file(vec![], |mut xs, next| {
        xs.push(next.chars().into_iter().collect::<Vec<char>>());
        xs
    });

    let rows = forest.len();
    let cols = forest[0].len();
    let mut squares = 0;
    for row in 0..(rows - 1) {
        for col in 0..(cols - 1) {
            if forest[row][col] == '#' {
                for i in 1..(rows - row).min(cols - col) {
                    if forest[row][col + i] == '#' &&
                        forest[row + i][col] == '#' &&
                        forest[row + i][col + i] == '#' {
                            squares += 1;
                        }
                }
            }
        }
    }
    println!("part 1: {squares}");

    for row in 0..(rows - 2) {
        for col in 1..(cols - 1) {
            if forest[row][col] == '#' {
                for i in 1..(col + 1).min(rows - row - 1) {
                    for j in 1..(rows - row - i).min(cols - col) {
                        if forest[row + i][col + j] == '#' &&
                            forest[row + j][col - i] == '#' &&
                            forest[row + i + j][col + j - i] == '#' {
                                squares += 1;
                            }
                    }
                }
            }
        }
    }
    println!("part 2: {squares}");
}
