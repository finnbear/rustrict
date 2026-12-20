//! Measures throughput on test.csv and optionally dumps per-line results for diffing.
//!
//! `cargo run --release --example throughput -- [dump_path]`
use rustrict::{Censor, Type};
use std::io::Write;
use std::time::Instant;

fn main() {
    let dump = std::env::args().nth(1);
    let mut csv = csv::Reader::from_path("test.csv").unwrap();
    let texts: Vec<(bool, String)> = csv
        .records()
        .take(100000)
        .map(|r| {
            let r = r.unwrap();
            (r[0].parse::<i8>().unwrap() == 1, r[1].to_owned())
        })
        .collect();
    let bytes: usize = texts.iter().map(|(_, t)| t.len()).sum();

    let mut results = Vec::with_capacity(texts.len());
    let mut best = f64::MAX;
    for _ in 0..3 {
        results.clear();
        let now = Instant::now();
        for (_, t) in &texts {
            let (censored, typ) = Censor::from_str(t).censor_and_analyze();
            results.push((censored, typ));
        }
        best = best.min(now.elapsed().as_secs_f64());
    }
    let mut worst = (0.0, String::new());
    for (_, t) in &texts {
        let now = Instant::now();
        let _ = std::hint::black_box(Censor::from_str(t).censor_and_analyze());
        let e = now.elapsed().as_secs_f64();
        if e > worst.0 {
            worst = (e, t.clone());
        }
    }
    let correct = texts
        .iter()
        .zip(&results)
        .filter(|((truth, _), (_, typ))| *truth == typ.is(Type::ANY))
        .count();
    println!(
        "{} texts, {} bytes, {:.3}s, {:.2} MB/s, accuracy {:.3}%, slowest single {:.3}ms (len {})",
        texts.len(),
        bytes,
        best,
        bytes as f64 / best / 1e6,
        correct as f64 * 100.0 / texts.len() as f64,
        worst.0 * 1000.0,
        worst.1.len()
    );
    if let Some(path) = dump {
        let mut f = std::io::BufWriter::new(std::fs::File::create(path).unwrap());
        for (censored, typ) in &results {
            writeln!(f, "{:?}\t{:?}", typ, censored).unwrap();
        }
    }
}
