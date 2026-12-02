// Run one day: `cargo run -- 1`. The program reads `inputs/day01.txt`.
// Give a second argument to read a different file: `cargo run -- 1 inputs/day01-example.txt`.

mod days;

use std::env;
use std::fs;

// A `Part` is a function that takes the input text and returns the answer.
type Part = fn(&str) -> String;

fn main() {
    let args: Vec<String> = env::args().collect();
    let day: u8 = args
        .get(1)
        .expect("usage: cargo run -- <day> [input file]")
        .parse()
        .expect("the day must be a number");
    let path = match args.get(2) {
        Some(path) => path.clone(),
        None => format!("inputs/day{day:02}.txt"),
    };
    let input = fs::read_to_string(&path).unwrap_or_else(|err| panic!("cannot read {path}: {err}"));

    // Add one line here for each new day.
    let (part1, part2): (Part, Part) = match day {
        0 => (days::day00::part1, days::day00::part2),
        1 => (days::day01::part1, days::day01::part2),
        _ => panic!("day {day} does not exist yet"),
    };

    println!("Day {day}");
    println!("Part 1: {}", part1(&input));
    println!("Part 2: {}", part2(&input));
}
