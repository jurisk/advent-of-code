use advent_of_code_common::parsing::{Error, parse_lines_to_vec};
use itertools::Itertools;

const DATA: &str = include_str!("../../resources/01.txt");

type N = u64;
type Input = Vec<N>;

fn parse(input: &str) -> Result<Input, Error> {
    parse_lines_to_vec(input)
}

enum Frequency {
    MostCommon,
    LeastCommon,
}

fn calculate(data: &Input, frequency: &Frequency) -> N {
    data.iter()
        .counts()
        .into_iter()
        .sorted_by(|&(value_a, count_a), &(value_b, count_b)| {
            let by_count = match frequency {
                Frequency::MostCommon => count_b.cmp(&count_a),
                Frequency::LeastCommon => count_a.cmp(&count_b),
            };
            let by_value = value_a.cmp(value_b);
            by_count.then(by_value)
        })
        .take(3)
        .map(|(value, _)| value)
        .product()
}

fn solve_1(data: &Input) -> N {
    calculate(data, &Frequency::MostCommon)
}

fn solve_2(data: &Input) -> N {
    calculate(data, &Frequency::LeastCommon)
}

fn main() -> Result<(), Error> {
    let data = parse(DATA)?;

    let result_1 = solve_1(&data);
    println!("Part 1: {result_1}");

    let result_2 = solve_2(&data);
    println!("Part 2: {result_2}");

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    const TEST_DATA: &str = include_str!("../../resources/01-test-00.txt");

    fn test_data() -> Input {
        parse(TEST_DATA).unwrap()
    }

    fn real_data() -> Input {
        parse(DATA).unwrap()
    }

    #[test]
    fn test_solve_1_test() {
        assert_eq!(solve_1(&test_data()), 186_276);
    }

    #[test]
    fn test_solve_1_real() {
        assert_eq!(solve_1(&real_data()), 128_108_430);
    }

    #[test]
    fn test_solve_2_test() {
        assert_eq!(solve_2(&test_data()), 193_050);
    }

    #[test]
    fn test_solve_2_real() {
        assert_eq!(solve_2(&real_data()), 511_511_116);
    }
}
