use std::fs;

use itertools::Itertools;

const FNAME: &str = "input/input03.txt";
// const FNAME: &str = "input/example03-1.txt";

fn main() {
    let f = fs::read_to_string(FNAME).unwrap_or_else(|_err| panic!("No such file: {}", FNAME));

    let map: Vec<Vec<u8>> = f.lines().map(|s| s.as_bytes().to_vec()).collect();

    let ny = map.len();
    let nx = map[0].len();
    println!("y={} x={}", ny, nx);

    let mut part1: i64 = 0;

    for y0 in 0..ny {
        for x0 in 0..nx {
            if map[y0][x0] != b'#' {
                continue;
            }
            for l in 1..(ny - y0).min(nx - x0) {
                let y1 = y0 + l;
                let x1 = x0 + l;
                if map[y1][x0] != b'#' || map[y0][x1] != b'#' || map[y1][x1] != b'#' {
                    continue;
                }
                part1 += 1;
            }
        }
    }
    println!("P1 = {}", part1);

    #[derive(Clone, Copy)]
    struct Pos {
        y: i64,
        x: i64,
    }

    impl Pos {
        fn add(self, b: Pos) -> Pos {
            Pos {
                y: self.y + b.y,
                x: self.x + b.x,
            }
        }
        fn sub(self, b: Pos) -> Pos {
            Pos {
                y: self.y - b.y,
                x: self.x - b.x,
            }
        }
        fn rotate(self) -> Pos {
            Pos {
                y: self.x,
                x: -self.y,
            }
        }
    }

    let nyi = ny as i64;
    let nxi = nx as i64;
    let ok = |p: Pos| (0..nyi).contains(&p.y) && (0..nxi).contains(&p.x);
    let vp = |p: Pos| {
        if ok(p) {
            map[p.y as usize][p.x as usize]
        } else {
            b'.'
        }
    };

    let mut part2: i64 = 0;
    for (y0, x0) in (0..nyi).cartesian_product(0..nxi) {
        let p0 = Pos { y: y0, x: x0 };
        if vp(&p0) == b'.' {
            continue;
        }
        for (y1, x1) in (y0..nyi).cartesian_product(x0 + 1..nxi) {
            let p1 = Pos { y: y1, x: x1 };
            let pd = p1.sub(p0);
            let p2 = p0.add(pd.rotate());
            let p3 = p2.add(pd);
            if vp(&p1) == b'.' || vp(&p2) == b'.' || vp(&p3) == b'.' {
                continue;
            }
            part2 += 1;
        }
    }

    // 1410 too low
    println!("P2 = {}", part2)
}
