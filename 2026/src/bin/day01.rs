use std::{collections::HashMap, fs};

const FNAME: &str = "input/input01.txt";

fn main() {
    let file = fs::read_to_string(FNAME);
    // let input = file.expect(&format!("No such file: {}", FNAME));
    let input = file.unwrap_or_else(|_err| panic!("No such file: {}", FNAME));
    let lines: std::str::Lines<'_> = input.lines();
    let nums: Vec<i64> = lines.map(|s| s.parse::<i64>().unwrap()).collect();
    let mut counts = HashMap::<i64, i64>::new();
    for x in &nums {
        let c = counts.entry(*x).or_insert(0);
        *c += 1;
    }
    let mut by_count = Vec::<(i64, i64)>::new();
    for (x, c) in &counts {
        by_count.push((*c, *x));
    }
    by_count.sort();
    let p2 = by_count[0].1 * by_count[1].1 * by_count[2].1;
    by_count.reverse();
    // println!("nums {:?}", by_count);

    println!("P1\n{}", by_count[0].1 * by_count[1].1 * by_count[2].1);
    println!("P2\n{}", p2);
}
