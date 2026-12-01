use itertools::Itertools;

fn uniq_sorted_by_cnt(list: &[u32]) -> impl Iterator<Item = u32> + DoubleEndedIterator {
    let mut map = std::collections::HashMap::<u32, u32>::new();

    for n in list {
        match map.get_mut(&n) {
            Some(n) => *n += 1,
            None => {
                map.insert(*n, 1);
            }
        };
    }
    map.into_iter().sorted_by_key(|(_k, v)| *v).map(|x| x.0)
}

pub fn main() -> anyhow::Result<()> {
    let input = std::io::stdin()
        .lines()
        .map_ok(|x| x.parse::<u32>())
        .collect::<Result<Result<Vec<_>, _>, _>>()??;

    let part_1_result = uniq_sorted_by_cnt(&input)
        .rev()
        .take(3)
        .reduce(|acc, x| acc * x);

    println!("{part_1_result:?}");

    let part_2_result = uniq_sorted_by_cnt(&input).take(3).reduce(|acc, x| acc * x);

    println!("{part_2_result:?}");

    Ok(())
}
