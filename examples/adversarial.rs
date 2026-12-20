//! Searches for inputs that maximize `Censor` latency (random restarts + hill climbing).
//!
//! `cargo run --release --example adversarial -- [iterations] [seed]`
use rand::rngs::StdRng;
use rand::{Rng, SeedableRng};
use rustrict::{Censor, Type};
use std::time::Instant;

const LEN: usize = 512;

fn time(s: &str) -> f64 {
    let mut best = f64::MAX;
    for _ in 0..3 {
        let now = Instant::now();
        let (out, typ) = Censor::from_str(s).censor_and_analyze();
        std::hint::black_box((out, typ.is(Type::ANY)));
        best = best.min(now.elapsed().as_secs_f64());
    }
    best
}

fn alphabet() -> Vec<char> {
    let mut a: Vec<char> = Vec::new();
    a.extend("0123456789".chars());
    a.extend("abcdefghijklmnopqrstuvwxyz".chars());
    a.extend("ABCDEFGHIJKLMNOPQRSTUVWXYZ".chars());
    a.extend(" .,:;-_()'!?@$#&*+/<>[]{}|\\^~\"`=%\n".chars());
    a.extend("¡¢£¤¥¦§©®°µ¶¹²³ºæÆøØßðþ".chars());
    a.extend("абвгдеёжзийклмнопрстуфхцчшщъыьэюя".chars());
    a.extend("█▀▄░▒▓".chars());
    a
}

fn truncate(s: &mut String) {
    while s.len() > LEN {
        s.pop();
    }
}

fn random(rng: &mut StdRng, alpha: &[char]) -> String {
    let mut s = String::new();
    // Choose a sub-alphabet to make interesting structure more likely.
    let k = rng.gen_range(1..12);
    let sub: Vec<char> = (0..k)
        .map(|_| alpha[rng.gen_range(0..alpha.len())])
        .collect();
    let period = rng.gen_range(1..20);
    let pattern: String = (0..period)
        .map(|_| sub[rng.gen_range(0..sub.len())])
        .collect();
    while s.len() < LEN {
        if rng.gen_bool(0.8) {
            s.push_str(&pattern);
        } else {
            s.push(sub[rng.gen_range(0..sub.len())]);
        }
    }
    truncate(&mut s);
    s
}

fn mutate(rng: &mut StdRng, alpha: &[char], s: &str) -> String {
    let mut chars: Vec<char> = s.chars().collect();
    let n = rng.gen_range(1..8);
    for _ in 0..n {
        if chars.is_empty() {
            chars.push(alpha[0]);
        }
        let i = rng.gen_range(0..chars.len());
        match rng.gen_range(0..5) {
            0 => chars[i] = alpha[rng.gen_range(0..alpha.len())],
            1 => chars.insert(i, alpha[rng.gen_range(0..alpha.len())]),
            2 => {
                chars.remove(i);
            }
            3 => {
                // copy a block
                let j = rng.gen_range(0..chars.len());
                let l = rng.gen_range(1..16).min(chars.len() - j);
                let block: Vec<char> = chars[j..j + l].to_vec();
                for (k, c) in block.into_iter().enumerate() {
                    if i + k < chars.len() {
                        chars[i + k] = c;
                    }
                }
            }
            _ => chars[i] = chars[rng.gen_range(0..chars.len())],
        }
    }
    let mut s: String = chars.into_iter().collect();
    while s.len() < LEN {
        s.push(alpha[rng.gen_range(0..alpha.len())]);
    }
    truncate(&mut s);
    s
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let iterations: usize = args.get(1).and_then(|a| a.parse().ok()).unwrap_or(2000);
    let seed: u64 = args.get(2).and_then(|a| a.parse().ok()).unwrap_or(0);
    let mut rng = StdRng::seed_from_u64(seed);
    let alpha = alphabet();

    let mut best = String::new();
    let mut best_t = 0.0;
    for _ in 0..200 {
        let s = random(&mut rng, &alpha);
        let t = time(&s);
        if t > best_t {
            best_t = t;
            best = s;
        }
    }
    eprintln!("initial best {:.3}ms", best_t * 1000.0);
    for i in 0..iterations {
        let s = mutate(&mut rng, &alpha, &best);
        let t = time(&s);
        if t > best_t {
            best_t = t;
            best = s;
            eprintln!("{i}: {:.3}ms", best_t * 1000.0);
        }
    }
    println!("{:.3}ms\t{:?}", best_t * 1000.0, best);
}
