use aoc_2026::parse_input_file;

enum Value {
    Acc,
    Const(i64),
}

enum Cond {
    None,
    Gt(i64),
    Lt(i64),
}

struct Op {
    negate: bool,
    lhs: Value,
    rhs: Value,
    cond: Cond,
}

fn run(operation: &Op, acc: i64) -> i64 {
    let cond = match operation.cond {
        Cond::None => true,
        Cond::Gt(value) => acc > value,
        Cond::Lt(value) => acc < value,
    };
    let lhs = match operation.lhs {
        Value::Acc => acc,
        Value::Const(value) => value,
    };
    let rhs = match operation.rhs {
        Value::Acc => acc,
        Value::Const(value) => value,
    };
    if cond {
        if operation.negate {
            lhs - rhs
        } else {
            lhs + rhs
        }
    } else {
        acc
    }
}

fn main() {
    let operations = parse_input_file(vec![], |mut xs, next| {
        let mut words = next.split(" ");
        words.next(); // acc
        words.next(); // =
        let lhs = words.next().unwrap();
        let op = words.next().unwrap();
        let rhs = words.next().unwrap();
        let cond = if let Some("if") = words.next() {
            words.next(); // acc
            let comp = words.next().unwrap();
            let to = words.next().unwrap();
            if comp == ">" {
                Cond::Gt(to.parse().unwrap())
            } else {
                Cond::Lt(to.parse().unwrap())
            }
        } else {
            Cond::None
        };
        xs.push(Op {
            negate: op == "-",
            lhs: if lhs == "acc" { Value::Acc } else { Value::Const(lhs.parse().unwrap()) },
            rhs: if rhs == "acc" { Value::Acc } else { Value::Const(rhs.parse().unwrap()) },
            cond,
        });
        xs
    });

    let mut acc: i64 = 2026;
    for operation in operations.iter() {
        acc = run(operation, acc);
    }
    println!("part 1: {acc}");
}
