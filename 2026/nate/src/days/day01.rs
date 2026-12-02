use std::collections::HashMap;

pub fn part1(input: &str) -> String {
    let mut seen: HashMap<i64, usize> = HashMap::new();
    for line in input.lines() {
        // Parse the line to an integer
        let n: i64 = line.trim().parse().unwrap();
        // Add the integer to a hashmap or increment if exists
        *seen.entry(n).or_insert(0) += 1;
    }

    // Dump the dictionary to a list of tuples and sort by count
    let mut pairs: Vec<(i64, usize)> = seen.into_iter().collect();
    pairs.sort_by_key(|p| std::cmp::Reverse(p.1));

    // Take the top three and multiple them together
    let mut output = 1;
    for (key, _count) in pairs.iter().take(3) {
        output *= key
    }
    output.to_string()
}

pub fn part2(input: &str) -> String {
    let mut seen: HashMap<i64, usize> = HashMap::new();
    for line in input.lines() {
        // Parse the line to an integer
        let n: i64 = line.trim().parse().unwrap();
        // Add the integer to a hashmap or increment if exists
        *seen.entry(n).or_insert(0) += 1;
    }

    // Dump the dictionary to a list of tuples and sort by count
    let mut pairs: Vec<(i64, usize)> = seen.into_iter().collect();
    pairs.sort_by_key(|p| p.1);

    // Take the top three and multiple them together
    let mut output = 1;
    for (key, _count) in pairs.iter().take(3) {
        output *= key
    }
    output.to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    const EXAMPLE: &str = include_str!("../../inputs/day01-example.txt");
    const SOLUTION_ONE: i64 = 186276;
    const SOLUTION_TWO: i64 = 193050;

    #[test]
    fn part1_example() {
        assert_eq!(part1(EXAMPLE), SOLUTION_ONE.to_string())
    }

    #[test]
    fn part2_example() {
        assert_eq!(part2(EXAMPLE), SOLUTION_TWO.to_string())
    }
}
