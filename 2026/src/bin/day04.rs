use std::fs;

const FNAME: &str = "input/input04.txt";
// const FNAME: &str = "input/example04.txt";

fn solve(line: &[u8]) -> usize {
    let n = line.len();
    for k in 1..=n {
        let mut ok = true;
        let mut sol = vec![b'?'; k];
        for (i, &c) in line.iter().enumerate() {
            if c != b'?' {
                let cs = sol[i % k];
                if cs == b'?' || cs == c {
                    sol[i % k] = c;
                } else {
                    ok = false;
                    break;
                }
            }
        }
        if ok {
            return k;
        }
    }
    n
}

fn main() {
    let f = fs::read_to_string(FNAME).unwrap_or_else(|_err| panic!("No such file: {}", FNAME));

    let mut part1 = 0;

    for line_s in f.lines() {
        let line = line_s.as_bytes();
        let k = solve(line);
        println!("{} {}", k, line_s);
        part1 += k;
    }
    println!("P1 {}", part1);

    let s2: String = f.chars().filter(|c| !c.is_whitespace()).collect();
    println!("P2 {}", solve(s2.as_bytes()));
}
