use std::collections::HashSet;

// [1->9] [*7] [oct] [0->9] [3] [bksp] [*9] [/2] [6]

fn replace(a: i32, from: char, to: char) -> i32 {
    let v = format!("{}", a);
    let res: String = v
        .chars()
        .map(|digit| if digit == from { to } else { digit })
        .collect();
    res.parse().expect("correct val")
}

fn octal(a: i32) -> i32 {
    format!("{:o}", a).parse().expect("correct val")
}

fn backspace(a: i32) -> i32 {
    a / 10
}

type Operation = fn(i32) -> i32;

fn apply_to_depth(
    val: i32,
    memo: &mut HashSet<i32>,
    depth: Option<usize>,
    max_val: Option<i32>,
    operations: &[Operation],
) {
    if !memo.insert(val) && depth.is_none() {
        return;
    }

    if matches!(depth, Some(0)) {
        return;
    }

    let next_depth = depth.map(|remaining| remaining - 1);
    for operation in operations {
        let next = operation(val);
        if max_val.is_some_and(|max| next > max) {
            continue;
        }
        apply_to_depth(next, memo, next_depth, max_val, operations);
    }
}

fn main() {
    let operations: &[Operation] = &[
        |a| replace(a, '1', '9'),
        |a| a * 7,
        octal,
        |a| replace(a, '0', '9'),
        |a| a * 10 + 3,
        backspace,
        |a| a / 2,
        |a| a * 10 + 6,
        |a| a * 9
    ];

    let mut first_part = HashSet::new();
    apply_to_depth(0, &mut first_part, Some(3), None, operations);
    println!("First result is {}", first_part.iter().sum::<i32>());

    let mut second_part = HashSet::new();
    apply_to_depth(0, &mut second_part, None, Some(9999), operations);
    println!("Second result is {}", second_part.iter().sum::<i32>());
}