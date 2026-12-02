// Each day has the same two functions. `main.rs` calls them.

pub fn part1(_input: &str) -> String {
    greater(21, double(22)).to_string()
}

pub fn part2(_input: &str) -> String {
    todo!()
}

fn double(n: i32) -> i32 {
    n * 2
}

fn greater(a: i32, b: i32) -> i32 {
    if a > b { a } else { b }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn part1_works() {
        assert_eq!(part1(""), "44");
    }
}
