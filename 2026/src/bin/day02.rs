use std::fs;

const FNAME: &str = "input/input02.txt";

const COLOURS: &str = "roygbv";

const N: i64 = COLOURS.len() as i64;

fn distance(v: &[i64]) -> i64 {
    let mut pos: i64 = 0;
    let mut p1: i64 = 0;
    for x in v {
        let mut d = x - pos;
        if d <= 0 {
            d += N;
        }
        pos = *x;
        p1 += d;
    }
    p1
}

fn solve(s: &str) {
    println!("{}", s);
    let mut coors: Vec<i64> = s
        .chars()
        .map(|c| COLOURS.find(c).expect("badchar") as i64)
        .collect();
    println!("{:?}", coors);
    let p1 = distance(&coors);
    coors.sort_by_key(|x| -((x - 1).rem_euclid(N)));
    println!("{:?}", coors);
    let p2 = distance(&coors);

    println!("P1\n{}", p1);
    println!("P2\n{}", p2);
}

fn main() {
    let f = fs::read_to_string(FNAME).unwrap_or_else(|_err| panic!("No such file: {}", FNAME));

    for line in f.lines() {
        solve(line);
    }
}
