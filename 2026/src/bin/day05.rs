use std::{
    collections::{HashSet, VecDeque},
    fs,
};

const FNAME: &str = "input/input05.txt";

enum Button {
    Append(i64),
    Mul(i64),
    Div(i64),
    Replace(i64, i64),
    Bksp,
    Oct,
}

impl Button {
    fn next_num(&self, x: i64) -> i64 {
        match self {
            Button::Append(d) => x * 10 + d,
            Button::Mul(d) => x * d,
            Button::Div(d) => x / d,
            Button::Replace(d1, d2) => {
                let s = x.to_string().replace(&d1.to_string(), &d2.to_string());
                s.parse().unwrap()
            }
            Button::Bksp => x / 10,
            Button::Oct => {
                let s = format!("{:o}", x);
                s.parse().unwrap()
            }
        }
    }
    fn parse(s: &str) -> Button {
        assert!(s.starts_with('[') && s.ends_with(']'));
        let s2 = &s[1..s.len() - 1];
        if s2 == "oct" {
            return Button::Oct;
        }
        if s2 == "bksp" {
            return Button::Bksp;
        }
        if let Some(arg) = s2.strip_prefix('*') {
            return Button::Mul(arg.parse().unwrap());
        }
        if let Some(arg) = s2.strip_prefix('/') {
            return Button::Div(arg.parse().unwrap());
        }
        if let Some((a, b)) = s2.split_once("->") {
            return Button::Replace(a.parse().unwrap(), b.parse().unwrap());
        }
        Button::Append(s2.parse().unwrap())
    }
}

fn solve(buttons: &[Button], cutoff: i64) -> i64 {
    let mut ret: i64 = 0;
    let mut que: VecDeque<(i64, i64)> = VecDeque::new();
    que.push_back((0, 0));
    let mut seen: HashSet<i64> = HashSet::new();
    seen.insert(0);
    while let Some((v, steps)) = que.pop_front() {
        ret += v;
        if steps < cutoff {
            for b in buttons {
                let next = b.next_num(v);
                if 10000 <= next {
                    continue;
                }
                if seen.insert(next) {
                    que.push_back((next, steps + 1));
                }
            }
        }
    }
    ret
}

fn main() {
    let f = fs::read_to_string(FNAME).unwrap();
    let buttons: Vec<Button> = f.split_whitespace().map(Button::parse).collect();
    println!("P1 {}", solve(&buttons, 3)); // 24342
    println!("P2 {}", solve(&buttons, 100000));
}
