use aoc_2026::parse_input_file_raw;

fn main() {
    let mut seed = Vec::<char>::new();
    let mut start = 0_usize;
    let mut length = 0_usize;
    parse_input_file_raw((), |_, next| {
        let mut words = next.split(":");
        match words.next().unwrap() {
            "Seed" => seed = words.next().unwrap().trim().chars().collect(),
            "Password start" => start = words.next().unwrap().trim().parse::<usize>().unwrap(),
            "Password length" => length = words.next().unwrap().trim().parse::<usize>().unwrap(),
            other => panic!("unknown command {other}"),
        };
    });

    seed.push(seed[0]);
    let mut i = 1;
    while seed.len() < start + length {
        let mut j = i * 2;
        while j >= i {
            seed.push(seed[j % seed.len()]);
            j -= 1;
        }
        i += 1;
    }
    let password = seed[(start-1)..(start-1+length)].iter().collect::<String>();
    println!("part 1: {password}");
}
