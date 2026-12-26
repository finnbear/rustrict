//! Compares rustrict against other profanity filters on several labeled datasets, printing a
//! table and writing `pages/benchmark_accuracy.svg` (positive vs. negative accuracy as each filter is
//! swept through its configurations, one panel per dataset) and `pages/benchmark_latency.svg`.
//!
//! Run `make downloads` first, then:
//!
//! ```sh
//! cargo run --release --example benchmark
//! ```

use std::collections::HashMap;
use std::fmt::Write as _;
use std::fs::File;
use std::io::{BufRead, BufReader};
use std::time::Instant;

/// Labeled texts: (is_toxic, text).
struct Dataset {
    name: &'static str,
    items: Vec<(bool, String)>,
}

fn csv_reader(path: &str, delimiter: u8, headers: bool) -> csv::Reader<File> {
    csv::ReaderBuilder::new()
        .delimiter(delimiter)
        .has_headers(headers)
        .quoting(delimiter != b'\t')
        .flexible(true)
        .from_path(path)
        .unwrap_or_else(|e| panic!("{path}: {e} (run `make downloads`)"))
}

fn column(reader: &mut csv::Reader<File>, name: &str) -> usize {
    reader
        .headers()
        .unwrap()
        .iter()
        .position(|h| h == name)
        .unwrap_or_else(|| panic!("missing column {name}"))
}

/// https://github.com/vzhou842/profanity-check (first 100,000 rows, as in the `accuracy` test).
fn profanity_check() -> Dataset {
    let mut reader = csv_reader("test.csv", b',', true);
    let items = reader
        .records()
        .take(100_000)
        .map(|r| {
            let r = r.unwrap();
            (&r[0] == "1", r[1].to_owned())
        })
        .collect();
    Dataset {
        name: "profanity-check",
        items,
    }
}

/// https://github.com/usydnlp/CONDA (Dota 2 chat). Explicit toxicity (E) is positive; other (O) and
/// action (A) are negative; implicit toxicity (I, e.g. "ez") is excluded.
fn conda() -> Dataset {
    let mut items = Vec::new();
    for path in ["datasets/conda_train.csv", "datasets/conda_valid.csv"] {
        let mut reader = csv_reader(path, b',', true);
        let text = column(&mut reader, "utterance");
        let class = column(&mut reader, "intentClass");
        for r in reader.records() {
            let r = r.unwrap();
            let truth = match &r[class] {
                "E" => true,
                "O" | "A" => false,
                _ => continue,
            };
            items.push((truth, r[text].replace("[SEPA]", " ")));
        }
    }
    Dataset {
        name: "CONDA",
        items,
    }
}

/// https://huggingface.co/datasets/shlomihod/civil-comments-wilds (first 100,000 rows of the test
/// split). Toxicity >= 0.5 is positive.
fn civil_comments() -> Dataset {
    let mut reader = csv_reader("datasets/civil.csv", b',', true);
    let text = column(&mut reader, "comment_text");
    let split = column(&mut reader, "split");
    let toxicity = column(&mut reader, "toxicity");
    let items = reader
        .records()
        .map(Result::unwrap)
        .filter(|r| &r[split] == "test")
        .take(100_000)
        .map(|r| {
            (
                r[toxicity].parse::<f32>().unwrap() >= 0.5,
                r[text].to_owned(),
            )
        })
        .collect();
    Dataset {
        name: "Civil Comments",
        items,
    }
}

/// https://huggingface.co/datasets/christophsonntag/OLID (tweets, training and test sets, level A).
/// Offensive (OFF) is positive.
fn olid() -> Dataset {
    let mut items = Vec::new();
    let mut train = csv_reader("datasets/olid_train.tsv", b'\t', true);
    for r in train.records() {
        let r = r.unwrap();
        items.push((&r[2] == "OFF", r[1].to_owned()));
    }
    let labels: HashMap<String, bool> =
        BufReader::new(File::open("datasets/olid_test_labels.csv").unwrap())
            .lines()
            .map(|l| {
                let l = l.unwrap();
                let (id, label) = l.trim().split_once(',').unwrap();
                (id.to_owned(), label == "OFF")
            })
            .collect();
    let mut test = csv_reader("datasets/olid_test.tsv", b'\t', true);
    for r in test.records() {
        let r = r.unwrap();
        items.push((labels[&r[0]], r[1].to_owned()));
    }
    Dataset {
        name: "OLID",
        items,
    }
}

/// https://huggingface.co/datasets/NoisyHate/Noisy_Hate_Data (toxic comments, each with a
/// human-perturbed evasion). Positive only, so it's printed but not plotted.
fn noisy_hate() -> (Dataset, Dataset) {
    let mut reader = csv_reader("datasets/noisyhate.csv", b',', true);
    let clean = column(&mut reader, "clean_version");
    let perturbed = column(&mut reader, "perturbed_version");
    let (mut a, mut b) = (Vec::new(), Vec::new());
    for r in reader.records() {
        let r = r.unwrap();
        a.push((true, r[clean].to_owned()));
        b.push((true, r[perturbed].to_owned()));
    }
    (
        Dataset {
            name: "NoisyHate (original)",
            items: a,
        },
        Dataset {
            name: "NoisyHate (perturbed)",
            items: b,
        },
    )
}

/// Texts outlive the filter, which may be stateful, so that it can reuse its allocations.
type Check<'a> = Box<dyn FnMut(&'a str) -> bool + 'a>;

/// Which "atoms" (word lists, option combinations, etc.) a text hits, as a bitset.
type Signature = [u64; 4];

fn set_bit(signature: &mut Signature, bit: usize) {
    signature[bit / 64] |= 1 << (bit % 64);
}

fn intersects(a: &Signature, b: &Signature) -> bool {
    a.iter().zip(b).any(|(a, b)| a & b != 0)
}

/// A filter and every configuration of its documented knobs. A configuration flags a text if the
/// text hits any of the configuration's atoms. Knobs that combine as unions (word lists, `Type`
/// masks) are separate atoms; other knobs get one atom per combination.
struct Filter<'a> {
    name: &'static str,
    /// Computes which atoms a text hits.
    hits: Box<dyn Fn(&str) -> Signature + 'a>,
    /// (description, mask of atoms).
    configs: Vec<(String, Signature)>,
    /// Index into `configs` of the crate's default configuration.
    default: usize,
    /// The default configuration, used to measure latency.
    ///
    /// Every filter is built once, and reused. `badwords-core` can also reuse buffers (`Scratch`), but
    /// only when finding every match, which is slower overall than stopping at the first one.
    default_check: Check<'a>,
}

/// One configuration's accuracy on one dataset.
#[derive(Clone, Copy)]
struct Point {
    positive: f64,
    negative: f64,
}

/// Every non-empty subset of `n` atoms.
fn subsets(n: usize, names: &[&str]) -> Vec<(String, Signature)> {
    (1u64..1 << n)
        .map(|bits| {
            let mut mask = [0; 4];
            mask[0] = bits;
            let name: Vec<&str> = (0..n)
                .filter(|i| bits & (1 << i) != 0)
                .map(|i| names[i])
                .collect();
            (name.join(" + "), mask)
        })
        .collect()
}

/// One configuration per atom.
fn singletons(names: Vec<String>) -> Vec<(String, Signature)> {
    names
        .into_iter()
        .enumerate()
        .map(|(i, name)| {
            let mut mask = [0; 4];
            set_bit(&mut mask, i);
            (name, mask)
        })
        .collect()
}

/// Accuracy of every configuration of `filter` on `dataset`.
fn sweep(filter: &Filter, dataset: &Dataset) -> Vec<Point> {
    // Texts with the same signature are flagged by the same configurations.
    let mut counts: HashMap<Signature, (u32, u32)> = HashMap::new();
    let (mut p, mut n) = (0u32, 0u32);
    for (truth, text) in &dataset.items {
        let entry = counts.entry((filter.hits)(text)).or_default();
        if *truth {
            entry.0 += 1;
            p += 1;
        } else {
            entry.1 += 1;
            n += 1;
        }
    }
    let counts: Vec<(Signature, (u32, u32))> = counts.into_iter().collect();
    filter
        .configs
        .iter()
        .map(|(_, mask)| {
            let (mut tp, mut fp) = (0u32, 0u32);
            for (signature, (pos, neg)) in &counts {
                if intersects(signature, mask) {
                    tp += pos;
                    fp += neg;
                }
            }
            Point {
                positive: if p == 0 {
                    f64::NAN
                } else {
                    tp as f64 / p as f64
                },
                negative: if n == 0 {
                    f64::NAN
                } else {
                    (n - fp) as f64 / n as f64
                },
            }
        })
        .collect()
}

/// Upper-right convex hull of `points` together with the trivial filters that flag nothing (0, 1)
/// and everything (1, 0). Any point on it is achievable by randomly choosing between two
/// configurations, so it's each filter's frontier. Returns hull vertices from left to right.
fn hull(points: &[Point]) -> Vec<(f64, f64)> {
    let mut sorted: Vec<(f64, f64)> = points
        .iter()
        .filter(|p| p.positive.is_finite() && p.negative.is_finite())
        .map(|p| (p.positive, p.negative))
        .chain([(0.0, 1.0), (1.0, 0.0)])
        .collect();
    sorted.sort_by(|a, b| a.0.total_cmp(&b.0).then(b.1.total_cmp(&a.1)));
    // Monotone chain upper hull.
    let mut hull: Vec<(f64, f64)> = Vec::new();
    for p in sorted {
        while hull.len() >= 2 {
            let (a, b) = (hull[hull.len() - 2], hull[hull.len() - 1]);
            // Pop `b` if it's on or below the segment from `a` to `p`.
            if (b.0 - a.0) * (p.1 - a.1) - (b.1 - a.1) * (p.0 - a.0) >= 0.0 {
                hull.pop();
            } else {
                break;
            }
        }
        hull.push(p);
    }
    hull
}

/// The hull's negative accuracy at positive accuracy `x`.
fn hull_at(hull: &[(f64, f64)], x: f64) -> f64 {
    for w in hull.windows(2) {
        let ((x0, y0), (x1, y1)) = (w[0], w[1]);
        if x >= x0 && x <= x1 {
            return if x1 == x0 {
                y0.max(y1)
            } else {
                y0 + (y1 - y0) * (x - x0) / (x1 - x0)
            };
        }
    }
    f64::NAN
}

/// Scores `check` on `dataset`, appending (input bytes, nanoseconds) for each item to `latencies`.
fn time<'a>(check: &mut Check<'a>, dataset: &'a Dataset, latencies: &mut Vec<(usize, f64)>) {
    for (_, text) in &dataset.items {
        let start = Instant::now();
        std::hint::black_box(check(std::hint::black_box(text)));
        let elapsed = start.elapsed();
        if !text.is_empty() {
            latencies.push((text.len(), elapsed.as_nanos() as f64));
        }
    }
}

#[allow(deprecated)] // `Type::bits` is the only way to get a signature.
fn main() {
    let plotted = vec![profanity_check(), conda(), civil_comments(), olid()];
    let (noisy_original, noisy_perturbed) = noisy_hate();
    let unplotted = [noisy_original, noisy_perturbed];

    for d in plotted.iter().chain(&unplotted) {
        let positive = d.items.iter().filter(|(t, _)| *t).count();
        eprintln!(
            "{}: {} items ({} positive, {} negative)",
            d.name,
            d.items.len(),
            positive,
            d.items.len() - positive
        );
    }

    // rustrict: every combination of a minimum severity (or off) per category.
    let categories = [
        ("PROFANE", rustrict::Type::PROFANE),
        ("OFFENSIVE", rustrict::Type::OFFENSIVE),
        ("SEXUAL", rustrict::Type::SEXUAL),
        ("MEAN", rustrict::Type::MEAN),
        ("EVASIVE", rustrict::Type::EVASIVE),
        ("SPAM", rustrict::Type::SPAM),
    ];
    let levels = [
        ("", rustrict::Type::NONE),
        ("", rustrict::Type::MILD_OR_HIGHER),
        (" & MODERATE_OR_HIGHER", rustrict::Type::MODERATE_OR_HIGHER),
        (" & SEVERE", rustrict::Type::SEVERE),
    ];
    let mut rustrict_configs = Vec::new();
    let mut rustrict_default = 0;
    for combo in 0..4usize.pow(categories.len() as u32) {
        let mut typ = rustrict::Type::NONE;
        let mut names = Vec::new();
        for (c, (name, category)) in categories.iter().enumerate() {
            let (suffix, level) = levels[combo / 4usize.pow(c as u32) % 4];
            if level != rustrict::Type::NONE {
                typ |= *category & level;
                names.push(format!("{name}{suffix}"));
            }
        }
        if typ == rustrict::Type::NONE {
            continue;
        }
        if typ == rustrict::Type::default() {
            rustrict_default = rustrict_configs.len();
        }
        rustrict_configs.push((names.join(" | "), [typ.bits() as u64, 0, 0, 0]));
    }

    // censor: every combination of its word lists (a word list union is a union of matches).
    let censor_lists = [
        censor_crate::Standard,
        censor_crate::Sex,
        censor_crate::Zealous,
    ];
    let censor_default = censor_crate::Censor::default();

    // stfu: every combination of its severity and category word lists.
    use stfu_crate::word_lists::{category::*, severity::*};
    let stfu_lists: [(&str, &[&str]); 14] = [
        ("SEVERE", &SEVERE),
        ("STRONG", &STRONG),
        ("MILD", &MILD),
        ("SEXUAL_ANATOMY_SEXUAL_ACTS", &SEXUAL_ANATOMY_SEXUAL_ACTS),
        ("SEXUAL_ORIENTATION_GENDER", &SEXUAL_ORIENTATION_GENDER),
        ("BODILY_FLUIDS_EXCREMENT", &BODILY_FLUIDS_EXCREMENT),
        ("RACIAL_ETHNIC_SLURS", &RACIAL_ETHNIC_SLURS),
        ("ANIMAL_REFERENCES", &ANIMAL_REFERENCES),
        ("OTHER_GENERAL_INSULT", &OTHER_GENERAL_INSULT),
        ("MENTAL_DISABILITY", &MENTAL_DISABILITY),
        ("POLITICAL", &POLITICAL),
        ("PHYSICAL_ATTRIBUTES", &PHYSICAL_ATTRIBUTES),
        ("RELIGIOUS_OFFENSE", &RELIGIOUS_OFFENSE),
        ("PHYSICAL_DISABILITY", &PHYSICAL_DISABILITY),
    ];
    let stfu_names: Vec<&str> = stfu_lists.iter().map(|l| l.0).collect();
    let stfu_configs = subsets(stfu_lists.len(), &stfu_names);
    // stfu has no default list; use all severity lists.
    let stfu_default = stfu_configs
        .iter()
        .position(|c| c.0 == "SEVERE + STRONG + MILD")
        .unwrap();
    let mut stfu_all_severities = stfu_crate::types::OwnedFilter::default();
    stfu_all_severities.add_slice(&SEVERE);
    stfu_all_severities.add_slice(&STRONG);
    stfu_all_severities.add_slice(&MILD);

    // better-profanity: how many following words are joined when looking for phrases.
    let better_profanity_default = better_profanity_crate::Profanity::new();
    let default_combinations = better_profanity_default.max_number_combinations();
    let better_profanity: Vec<(usize, better_profanity_crate::Profanity)> = (1..=4)
        .chain([default_combinations])
        .collect::<std::collections::BTreeSet<_>>()
        .into_iter()
        .map(|n| {
            let mut p = better_profanity_crate::Profanity::new();
            p.set_max_number_combinations(n);
            (n, p)
        })
        .collect();

    // badwords-core: every combination of its matching options.
    let badwords = badwords_core_crate::ProfanityFilter::builder()
        .embedded()
        .languages(["en"])
        .build()
        .unwrap();
    let mut badwords_options = Vec::new();
    for bits in 0..16u32 {
        for (mode, min_len) in [
            ("token", None),
            ("substring >= 6", Some(6)),
            ("substring >= 4", Some(4)),
            ("substring >= 3", Some(3)),
        ] {
            for threshold in [1.0, 0.9, 0.8] {
                let mut o = badwords_core_crate::Options::new();
                o.leetspeak = bits & 1 != 0;
                o.collapse_repeats = bits & 2 != 0;
                o.split_on_punctuation = bits & 4 != 0;
                o.phrases = bits & 8 != 0;
                if let Some(min_len) = min_len {
                    o.match_mode = badwords_core_crate::MatchMode::Substring;
                    o.min_substring_len = min_len;
                }
                o.match_threshold = threshold;
                let name = format!(
                    "leetspeak={} collapse_repeats={} split_on_punctuation={} phrases={} {mode} threshold={threshold}",
                    o.leetspeak, o.collapse_repeats, o.split_on_punctuation, o.phrases
                );
                badwords_options.push((name, o));
            }
        }
    }
    let badwords_default = badwords_options
        .iter()
        .position(|(_, o)| *o == badwords_core_crate::Options::new())
        .unwrap();

    // profanite-core: every combination of normalization and match mode.
    use profanite_core_crate::{MatchMode as PMode, NormalizationLevel as PNorm};
    let mut profanite = Vec::new();
    for normalization in [PNorm::None, PNorm::Basic, PNorm::Aggressive] {
        for mode in [PMode::WordBoundary, PMode::Substring] {
            let p = profanite_core_crate::Profanite::builder()
                .normalization(normalization)
                .match_mode(mode)
                .build()
                .unwrap();
            profanite.push((format!("{normalization:?} {mode:?}"), p));
        }
    }
    let profanite_default = profanite
        .iter()
        .position(|(n, _)| *n == format!("{:?} {:?}", PNorm::default(), PMode::default()))
        .unwrap();
    let profanite_default_filter = profanite_core_crate::Profanite::builder().build().unwrap();

    let mut filters = vec![
        Filter {
            name: "rustrict",
            hits: Box::new(|s| {
                [
                    rustrict::Censor::from_str(s).analyze().bits() as u64,
                    0,
                    0,
                    0,
                ]
            }),
            configs: rustrict_configs,
            default: rustrict_default,
            default_check: {
                let mut censor = rustrict::Censor::from_str("");
                Box::new(move |s| {
                    censor.reset(s.chars());
                    censor.analyze_is(rustrict::Type::default())
                })
            },
        },
        Filter {
            name: "censor",
            hits: Box::new(|s| {
                let mut signature = [0; 4];
                for (i, list) in censor_lists.iter().enumerate() {
                    if list.check(s) {
                        set_bit(&mut signature, i);
                    }
                }
                signature
            }),
            configs: subsets(3, &["Standard", "Sex", "Zealous"]),
            default: 0,
            default_check: Box::new(|s| censor_default.check(s)),
        },
        Filter {
            name: "stfu",
            hits: Box::new(|s| {
                let mut signature = [0; 4];
                for (i, (_, list)) in stfu_lists.iter().enumerate() {
                    if stfu_crate::filter::filter_string(s, list).is_some() {
                        set_bit(&mut signature, i);
                    }
                }
                signature
            }),
            configs: stfu_configs,
            default: stfu_default,
            default_check: Box::new(|s| stfu_all_severities.filter_string(s).is_some()),
        },
        Filter {
            name: "better-profanity",
            hits: Box::new(|s| {
                let mut signature = [0; 4];
                for (i, (_, p)) in better_profanity.iter().enumerate() {
                    if p.contains_profanity(s) {
                        set_bit(&mut signature, i);
                    }
                }
                signature
            }),
            configs: singletons(
                better_profanity
                    .iter()
                    .map(|(n, _)| format!("max_number_combinations={n}"))
                    .collect(),
            ),
            default: better_profanity
                .iter()
                .position(|(n, _)| *n == default_combinations)
                .unwrap(),
            default_check: Box::new(|s| better_profanity_default.contains_profanity(s)),
        },
        Filter {
            name: "badwords-core",
            hits: Box::new(|s| {
                let mut signature = [0; 4];
                for (i, (_, o)) in badwords_options.iter().enumerate() {
                    if badwords.is_profane(s, *o) {
                        set_bit(&mut signature, i);
                    }
                }
                signature
            }),
            configs: singletons(badwords_options.iter().map(|(n, _)| n.clone()).collect()),
            default: badwords_default,
            default_check: Box::new(|s| {
                badwords.is_profane(s, badwords_core_crate::Options::new())
            }),
        },
        Filter {
            name: "profanite-core",
            hits: Box::new(|s| {
                let mut signature = [0; 4];
                for (i, (_, p)) in profanite.iter().enumerate() {
                    if p.contains_profanity(s) {
                        set_bit(&mut signature, i);
                    }
                }
                signature
            }),
            configs: singletons(profanite.iter().map(|(n, _)| n.clone()).collect()),
            default: profanite_default,
            default_check: Box::new(|s| profanite_default_filter.contains_profanity(s)),
        },
    ];

    // results[filter][dataset][config]
    let mut results: Vec<Vec<Vec<Point>>> = Vec::new();
    let mut curves = Vec::new();
    println!("## Default configurations\n");
    print!("| Filter | Configuration |");
    for d in &plotted {
        print!(" {0} (+) | {0} (-) |", d.name);
    }
    for d in &unplotted {
        print!(" {} |", d.name);
    }
    println!();
    println!(
        "|{}",
        "---|".repeat(2 + 2 * plotted.len() + unplotted.len())
    );
    // Competitors' versions are pinned, so their results are cached (delete the file to redo them).
    const CACHE: &str = "target/benchmark_cache.json";
    let mut cache: serde_json::Map<String, serde_json::Value> = std::fs::read_to_string(CACHE)
        .ok()
        .and_then(|s| serde_json::from_str(&s).ok())
        .unwrap_or_default();
    let to_json = |points: &[Vec<Point>]| -> serde_json::Value {
        points
            .iter()
            .map(|ps| {
                ps.iter()
                    .map(|p| vec![p.positive, p.negative])
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>()
            .into()
    };
    let from_json = |value: &serde_json::Value| -> Vec<Vec<Point>> {
        let f = |v: &serde_json::Value| v.as_f64().unwrap_or(f64::NAN);
        value
            .as_array()
            .unwrap()
            .iter()
            .map(|ps| {
                ps.as_array()
                    .unwrap()
                    .iter()
                    .map(|p| Point {
                        positive: f(&p[0]),
                        negative: f(&p[1]),
                    })
                    .collect()
            })
            .collect()
    };
    for filter in &mut filters {
        let cached = cache.get(filter.name).filter(|_| filter.name != "rustrict");
        let (per_dataset, noisy, curve) = if let Some(cached) = cached {
            eprintln!("{}: cached in {CACHE}", filter.name);
            let curve = cached["curve"]
                .as_array()
                .unwrap()
                .iter()
                .map(|p| (p[0].as_f64().unwrap(), p[1].as_f64().unwrap()))
                .collect();
            (
                from_json(&cached["points"]),
                from_json(&cached["noisy"]),
                curve,
            )
        } else {
            let start = Instant::now();
            let per_dataset: Vec<Vec<Point>> = plotted.iter().map(|d| sweep(filter, d)).collect();
            let noisy: Vec<Vec<Point>> = unplotted.iter().map(|d| sweep(filter, d)).collect();
            eprintln!(
                "{}: {} configurations in {:.0}s",
                filter.name,
                filter.configs.len(),
                start.elapsed().as_secs_f64()
            );
            (filter.default_check)("warm up");
            let mut latencies = Vec::new();
            for d in plotted.iter().chain(&unplotted) {
                time(&mut filter.default_check, d, &mut latencies);
            }
            let curve = latency_curve(latencies);
            cache.insert(
                filter.name.to_owned(),
                serde_json::json!({
                    "points": to_json(&per_dataset),
                    "noisy": to_json(&noisy),
                    "curve": curve.iter().map(|&(a, b)| vec![a, b]).collect::<Vec<_>>(),
                }),
            );
            (per_dataset, noisy, curve)
        };
        print!("| {} | {} |", filter.name, filter.configs[filter.default].0);
        for points in &per_dataset {
            let p = points[filter.default];
            print!(" {:.2}% | {:.2}% |", p.positive * 100.0, p.negative * 100.0);
        }
        for points in &noisy {
            print!(" {:.2}% |", points[filter.default].positive * 100.0);
        }
        println!();
        curves.push((filter.name, curve));
        results.push(per_dataset);
    }
    cache.remove("rustrict");
    std::fs::write(CACHE, serde_json::to_string(&cache).unwrap()).unwrap();

    // How far below rustrict's frontier each competitor's frontier vertex is (positive = rustrict
    // is better), and the rustrict configuration nearest that point.
    println!("\n## Frontier comparison (rustrict's negative accuracy minus competitor's, at the competitor's frontier vertices)\n");
    println!("| Dataset | Competitor | Worst margin | At (+, -) |");
    println!("|---|---|---|---|");
    for (d, dataset) in plotted.iter().enumerate() {
        let ours = hull(&results[0][d]);
        for (f, filter) in filters.iter().enumerate().skip(1) {
            let theirs = hull(&results[f][d]);
            let worst = theirs
                .iter()
                .map(|&(x, y)| (hull_at(&ours, x) - y, x, y))
                .min_by(|a, b| a.0.total_cmp(&b.0))
                .unwrap();
            println!(
                "| {} | {} | {:+.2} pt | ({:.2}%, {:.2}%) |",
                dataset.name,
                filter.name,
                worst.0 * 100.0,
                worst.1 * 100.0,
                worst.2 * 100.0
            );
        }
    }

    // Each filter's frontier vertices, for reference.
    println!("\n## Frontier vertices\n");
    for (d, dataset) in plotted.iter().enumerate() {
        for (f, filter) in filters.iter().enumerate() {
            for (x, y) in hull(&results[f][d]) {
                let config = results[f][d]
                    .iter()
                    .position(|p| p.positive == x && p.negative == y)
                    .map(|i| filter.configs[i].0.as_str())
                    .unwrap_or("(trivial)");
                println!(
                    "{} | {} | {:.2}% | {:.2}% | {}",
                    dataset.name,
                    filter.name,
                    x * 100.0,
                    y * 100.0,
                    config
                );
            }
        }
    }

    let names: Vec<&str> = plotted.iter().map(|d| d.name).collect();
    let summaries: Vec<FilterSummary> = filters
        .iter()
        .zip(&results)
        .map(|(f, r)| FilterSummary {
            name: f.name,
            hulls: r.iter().map(|points| hull(points)).collect(),
            defaults: r.iter().map(|points| points[f.default]).collect(),
        })
        .collect();
    std::fs::write(
        "pages/benchmark_accuracy.svg",
        accuracy_svg(&names, &summaries),
    )
    .unwrap();
    std::fs::write("pages/benchmark_latency.svg", latency_svg(&curves)).unwrap();
    eprintln!("wrote pages/benchmark_accuracy.svg and pages/benchmark_latency.svg");
}

/// What the accuracy chart needs about a filter, per dataset.
struct FilterSummary {
    name: &'static str,
    hulls: Vec<Vec<(f64, f64)>>,
    defaults: Vec<Point>,
}

/// Buckets inputs by length (4 buckets per doubling), averaging latency within each bucket, then
/// smooths across neighboring buckets (weighted by sample count). Sparse buckets are dropped.
fn latency_curve(latencies: Vec<(usize, f64)>) -> Vec<(f64, f64)> {
    const PER_OCTAVE: f64 = 4.0;
    const MIN_SAMPLES: usize = 30;
    let mut buckets: Vec<(f64, f64, usize)> = Vec::new(); // (sum of len, sum of ns, count)
    for (len, ns) in latencies {
        let i = ((len as f64).log2() * PER_OCTAVE) as usize;
        if buckets.len() <= i {
            buckets.resize(i + 1, (0.0, 0.0, 0));
        }
        let b = &mut buckets[i];
        b.0 += len as f64;
        b.1 += ns;
        b.2 += 1;
    }
    (0..buckets.len())
        .filter(|&i| buckets[i].2 >= MIN_SAMPLES)
        .map(|i| {
            let window = &buckets[i.saturating_sub(1)..(i + 2).min(buckets.len())];
            let (len, ns, n) = window
                .iter()
                .fold((0.0, 0.0, 0), |a, b| (a.0 + b.0, a.1 + b.1, a.2 + b.2));
            (len / n as f64, ns / n as f64)
        })
        .collect()
}

// Chart styling.
const FONT: &str = "-apple-system,BlinkMacSystemFont,'Segoe UI',Helvetica,Arial,sans-serif";
const SURFACE: &str = "#ffffff";
const TEXT: &str = "#191919";
const TEXT_MUTED: &str = "#666666";
const GRID: &str = "#e7e7e7";
const AXIS: &str = "#c2c2c2";

/// A filled circle with a surface ring.
fn marker(x: f64, y: f64, color: &str) -> String {
    format!("<circle cx=\"{x:.1}\" cy=\"{y:.1}\" r=\"4.5\" fill=\"{color}\" stroke=\"{SURFACE}\" stroke-width=\"2\"/>")
}

/// Returns the x after the legend.
fn legend(out: &mut String, names: &[&str], y: f64) -> f64 {
    let mut lx = 16.0;
    for (i, name) in names.iter().enumerate() {
        let _ = write!(
            out,
            "<line x1=\"{lx}\" y1=\"{y}\" x2=\"{:.1}\" y2=\"{y}\" stroke=\"{}\" stroke-width=\"2\" stroke-linecap=\"round\"/>\
<text x=\"{:.1}\" y=\"{:.1}\" font-size=\"12\" fill=\"{TEXT}\">{name}</text>",
            lx + 16.0,
            SERIES[i % SERIES.len()],
            lx + 22.0,
            y + 4.0
        );
        lx += 40.0 + name.len() as f64 * 6.6;
    }
    lx
}

/// One panel per dataset. Each filter's line is the convex frontier of all its configurations
/// (points between two configurations are reachable by choosing randomly between them); up and to
/// the right is better.
fn accuracy_svg(datasets: &[&str], filters: &[FilterSummary]) -> String {
    // Picks a tick step giving at most 6 intervals up to 100%, and the axis minimum.
    let axis = |min: f64| {
        [0.01, 0.02, 0.05, 0.1, 0.2]
            .into_iter()
            .map(|step| (step, (min / step - 1e-9).floor() * step))
            .find(|(step, lo)| (1.0 - lo) / step <= 6.0 + 1e-9)
            .unwrap()
    };
    let cols = 2;
    let rows = datasets.len().div_ceil(cols);
    let width = 872.0;
    let (left, top, gap_x, gap_y) = (56.0, 148.0, 56.0, 72.0);
    let panel_w = (width - left - 16.0 - gap_x * (cols - 1) as f64) / cols as f64;
    let panel_h = 260.0;
    let grid_h = rows as f64 * panel_h + (rows - 1) as f64 * gap_y;
    let height = top + grid_h + 52.0;

    let mut out = String::new();
    let _ = write!(
        out,
        "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 {width} {height}\" width=\"{width}\" height=\"{height}\" font-family=\"{FONT}\">\
<rect width=\"100%\" height=\"100%\" fill=\"{SURFACE}\"/>\
<text x=\"16\" y=\"28\" font-size=\"16\" font-weight=\"600\" fill=\"{TEXT}\">Accuracy frontier by dataset</text>\
<text x=\"16\" y=\"48\" font-size=\"12\" fill=\"{TEXT_MUTED}\">Each line is the best tradeoff over all of a filter's configurations. Up and to the right is better.</text>"
    );
    let names: Vec<&str> = filters.iter().map(|f| f.name).collect();
    legend(&mut out, &names, 72.0);
    out += &marker(21.0, 96.0, TEXT_MUTED);
    let _ = write!(
        out,
        "<text x=\"32\" y=\"100\" font-size=\"12\" fill=\"{TEXT}\">default configuration</text>\
<line x1=\"180\" y1=\"96\" x2=\"196\" y2=\"96\" stroke=\"{TEXT_MUTED}\" stroke-width=\"1.5\" stroke-dasharray=\"4 3\"/>\
<text x=\"202\" y=\"100\" font-size=\"12\" fill=\"{TEXT}\">random flagging</text>"
    );

    for (index, dataset) in datasets.iter().enumerate() {
        let ox = left + (index % cols) as f64 * (panel_w + gap_x);
        let oy = top + (index / cols) as f64 * (panel_h + gap_y);
        // Fit the axes to the non-trivial frontier vertices and defaults.
        let interesting = || {
            filters.iter().flat_map(move |f| {
                f.hulls[index]
                    .iter()
                    .copied()
                    .filter(|&(x, y)| (x, y) != (0.0, 1.0) && (x, y) != (1.0, 0.0))
                    .chain(std::iter::once((
                        f.defaults[index].positive,
                        f.defaults[index].negative,
                    )))
            })
        };
        let (x_step, x_min) = axis(interesting().map(|p| p.0).fold(1.0, f64::min));
        let (y_step, y_min) = axis(interesting().map(|p| p.1).fold(1.0, f64::min));
        let px = |v: f64| ox + (v - x_min) / (1.0 - x_min) * panel_w;
        let py = |v: f64| oy + panel_h - (v - y_min) / (1.0 - y_min) * panel_h;

        let _ = write!(
            out,
            "<text x=\"{ox}\" y=\"{:.1}\" font-size=\"13\" font-weight=\"600\" fill=\"{TEXT}\">{dataset}</text>\
<defs><clipPath id=\"panel{index}\"><rect x=\"{ox}\" y=\"{oy}\" width=\"{panel_w}\" height=\"{panel_h}\"/></clipPath></defs>",
            oy - 12.0
        );
        // Grid and labels every step, counting down from 100%.
        for k in 0..=((1.0 - x_min) / x_step).round() as i32 {
            let t = 1.0 - k as f64 * x_step;
            let x = px(t);
            let _ = write!(
                out,
                "<line x1=\"{x:.1}\" y1=\"{oy}\" x2=\"{x:.1}\" y2=\"{:.1}\" stroke=\"{GRID}\"/>\
<text x=\"{x:.1}\" y=\"{:.1}\" font-size=\"11\" fill=\"{TEXT_MUTED}\" text-anchor=\"middle\">{:.0}%</text>",
                oy + panel_h,
                oy + panel_h + 16.0,
                t * 100.0
            );
        }
        for k in 0..=((1.0 - y_min) / y_step).round() as i32 {
            let t = 1.0 - k as f64 * y_step;
            let y = py(t);
            let _ = write!(
                out,
                "<line x1=\"{ox}\" y1=\"{y:.1}\" x2=\"{:.1}\" y2=\"{y:.1}\" stroke=\"{GRID}\"/>\
<text x=\"{:.1}\" y=\"{:.1}\" font-size=\"11\" fill=\"{TEXT_MUTED}\" text-anchor=\"end\">{:.0}%</text>",
                ox + panel_w,
                ox - 6.0,
                y + 4.0,
                t * 100.0
            );
        }
        let _ = write!(
            out,
            "<line x1=\"{ox}\" y1=\"{:.1}\" x2=\"{:.1}\" y2=\"{:.1}\" stroke=\"{AXIS}\"/>\
<line x1=\"{ox}\" y1=\"{oy}\" x2=\"{ox}\" y2=\"{:.1}\" stroke=\"{AXIS}\"/>\
<line x1=\"{:.1}\" y1=\"{:.1}\" x2=\"{:.1}\" y2=\"{:.1}\" stroke=\"{TEXT_MUTED}\" stroke-width=\"1.5\" stroke-dasharray=\"4 3\" clip-path=\"url(#panel{index})\"/>",
            oy + panel_h,
            ox + panel_w,
            oy + panel_h,
            oy + panel_h,
            px(0.0),
            py(1.0),
            px(1.0),
            py(0.0)
        );

        // Draw rustrict last so it's on top.
        for f in (1..filters.len()).chain(std::iter::once(0)) {
            let color = SERIES[f % SERIES.len()];
            let path: Vec<String> = filters[f].hulls[index]
                .iter()
                .map(|&(x, y)| format!("{:.1},{:.1}", px(x), py(y)))
                .collect();
            let _ = write!(
                out,
                "<polyline points=\"{}\" fill=\"none\" stroke=\"{color}\" stroke-width=\"2\" stroke-linejoin=\"round\" stroke-linecap=\"round\" clip-path=\"url(#panel{index})\"/>",
                path.join(" ")
            );
        }
        for f in (1..filters.len()).chain(std::iter::once(0)) {
            let d = filters[f].defaults[index];
            out += &marker(px(d.positive), py(d.negative), SERIES[f % SERIES.len()]);
        }
    }

    let _ = write!(
        out,
        "<text x=\"{:.1}\" y=\"{:.1}\" font-size=\"12\" fill=\"{TEXT}\" text-anchor=\"middle\">Positive accuracy (toxic text detected)</text>\
<text transform=\"translate(16 {:.1}) rotate(-90)\" font-size=\"12\" fill=\"{TEXT}\" text-anchor=\"middle\">Negative accuracy (clean text allowed)</text></svg>",
        left + (width - left - 16.0) / 2.0,
        top + grid_h + 44.0,
        top + grid_h / 2.0
    );
    out
}

/// Categorical series colors, in fixed order (one per filter).
const SERIES: [&str; 6] = [
    "#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17",
];

fn format_bytes(v: f64) -> String {
    match v {
        v if v >= 1e6 => format!("{:.0} MB", v / 1e6),
        v if v >= 1e3 => format!("{:.0} KB", v / 1e3),
        v => format!("{v:.0} B"),
    }
}

fn format_ns(v: f64) -> String {
    match v {
        v if v >= 1e9 => format!("{:.0} s", v / 1e9),
        v if v >= 1e6 => format!("{:.0} ms", v / 1e6),
        v if v >= 1e3 => format!("{:.0} µs", v / 1e3),
        v => format!("{v:.0} ns"),
    }
}

/// One line per filter: smoothed mean latency vs. input length, log-log, so the slope hints at time
/// complexity (a dashed O(n) reference line is drawn for comparison).
fn latency_svg(curves: &[(&str, Vec<(f64, f64)>)]) -> String {
    let points = || curves.iter().flat_map(|(_, c)| c);
    let range = |f: fn(&(f64, f64)) -> f64| {
        let (lo, hi) = points()
            .map(|p| f(p).log10())
            .fold((f64::INFINITY, f64::NEG_INFINITY), |(lo, hi), v| {
                (lo.min(v), hi.max(v))
            });
        (lo.floor(), hi.ceil())
    };
    let (x_lo, x_hi) = range(|p| p.0);
    let (y_lo, y_hi) = range(|p| p.1);

    let width = 872.0;
    let (left, top, right, plot_h) = (72.0, 104.0, 136.0, 340.0);
    let plot_w = width - left - right;
    let height = top + plot_h + 52.0;
    let px = |v: f64| left + (v.log10() - x_lo) / (x_hi - x_lo) * plot_w;
    let py = |v: f64| top + plot_h - (v.log10() - y_lo) / (y_hi - y_lo) * plot_h;

    let mut out = String::new();
    let _ = write!(
        out,
        "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 {width} {height}\" width=\"{width}\" height=\"{height}\" font-family=\"{FONT}\">\
<rect width=\"100%\" height=\"100%\" fill=\"{SURFACE}\"/>\
<text x=\"16\" y=\"28\" font-size=\"16\" font-weight=\"600\" fill=\"{TEXT}\">Latency by input length</text>\
<text x=\"16\" y=\"48\" font-size=\"12\" fill=\"{TEXT_MUTED}\">Mean time per check on one core, smoothed; log-log, so a steeper slope means worse time complexity. Lower is faster.</text>\
<defs><clipPath id=\"plot\"><rect x=\"{left}\" y=\"{top}\" width=\"{plot_w}\" height=\"{plot_h}\"/></clipPath></defs>"
    );

    // Legend.
    let mut lx = 16.0;
    for (i, (name, _)) in curves.iter().enumerate() {
        let _ = write!(
            out,
            "<line x1=\"{lx}\" y1=\"74\" x2=\"{:.1}\" y2=\"74\" stroke=\"{}\" stroke-width=\"2\" stroke-linecap=\"round\"/>\
<text x=\"{:.1}\" y=\"78\" font-size=\"12\" fill=\"{TEXT}\">{name}</text>",
            lx + 16.0,
            SERIES[i % SERIES.len()],
            lx + 22.0
        );
        lx += 40.0 + name.len() as f64 * 6.6;
    }

    // Grid, ticks.
    for d in x_lo as i32..=x_hi as i32 {
        let v = 10f64.powi(d);
        let x = px(v);
        let _ = write!(
            out,
            "<line x1=\"{x:.1}\" y1=\"{top}\" x2=\"{x:.1}\" y2=\"{:.1}\" stroke=\"{GRID}\"/>\
<text x=\"{x:.1}\" y=\"{:.1}\" font-size=\"11\" fill=\"{TEXT_MUTED}\" text-anchor=\"middle\">{}</text>",
            top + plot_h,
            top + plot_h + 16.0,
            format_bytes(v)
        );
    }
    for d in y_lo as i32..=y_hi as i32 {
        let v = 10f64.powi(d);
        let y = py(v);
        let _ = write!(
            out,
            "<line x1=\"{left}\" y1=\"{y:.1}\" x2=\"{:.1}\" y2=\"{y:.1}\" stroke=\"{GRID}\"/>\
<text x=\"{:.1}\" y=\"{:.1}\" font-size=\"11\" fill=\"{TEXT_MUTED}\" text-anchor=\"end\">{}</text>",
            left + plot_w,
            left - 6.0,
            y + 4.0,
            format_ns(v)
        );
    }
    let _ = write!(
        out,
        "<line x1=\"{left}\" y1=\"{:.1}\" x2=\"{:.1}\" y2=\"{:.1}\" stroke=\"{AXIS}\"/>\
<line x1=\"{left}\" y1=\"{top}\" x2=\"{left}\" y2=\"{:.1}\" stroke=\"{AXIS}\"/>",
        top + plot_h,
        left + plot_w,
        top + plot_h,
        top + plot_h
    );

    // O(n) reference, offset below the middle of the plot to stay clear of the data.
    let (mx, my) = (
        10f64.powf((x_lo + x_hi) / 2.0),
        10f64.powf((y_lo + y_hi) / 2.0 - 1.5),
    );
    let (x0, x1) = (10f64.powf(x_lo), 10f64.powf(x_hi));
    let _ = write!(
        out,
        "<line x1=\"{:.1}\" y1=\"{:.1}\" x2=\"{:.1}\" y2=\"{:.1}\" stroke=\"{AXIS}\" stroke-width=\"1.5\" stroke-dasharray=\"5 4\" clip-path=\"url(#plot)\"/>",
        px(x0),
        py(my * x0 / mx),
        px(x1),
        py(my * x1 / mx)
    );
    let _ = write!(
        out,
        "<text x=\"{:.1}\" y=\"{:.1}\" font-size=\"11\" fill=\"{TEXT_MUTED}\">O(n) reference</text>",
        px(mx * 10.0) + 6.0,
        py(my * 10.0) + 14.0
    );

    // Lines.
    let mut ends = Vec::new();
    for (i, (name, curve)) in curves.iter().enumerate() {
        let color = SERIES[i % SERIES.len()];
        let path: Vec<String> = curve
            .iter()
            .map(|&(x, y)| format!("{:.1},{:.1}", px(x), py(y)))
            .collect();
        let _ = write!(
            out,
            "<polyline points=\"{}\" fill=\"none\" stroke=\"{color}\" stroke-width=\"2\" stroke-linejoin=\"round\" stroke-linecap=\"round\"/>",
            path.join(" ")
        );
        if let Some(&(x, y)) = curve.last() {
            ends.push((py(y), px(x), *name, color));
        }
    }

    // Direct labels at line ends, nudged apart vertically.
    ends.sort_by(|a, b| a.0.total_cmp(&b.0));
    let mut label_y: Vec<f64> = ends.iter().map(|e| e.0).collect();
    for _ in 0..50 {
        for i in 1..label_y.len() {
            let overlap = label_y[i - 1] + 14.0 - label_y[i];
            if overlap > 0.0 {
                label_y[i - 1] -= overlap / 2.0;
                label_y[i] += overlap / 2.0;
            }
        }
    }
    let label_x = left + plot_w + 12.0;
    for ((y, x, name, color), ly) in ends.into_iter().zip(label_y) {
        let _ = write!(
            out,
            "<circle cx=\"{x:.1}\" cy=\"{y:.1}\" r=\"4\" fill=\"{color}\" stroke=\"{SURFACE}\" stroke-width=\"2\"/>\
<line x1=\"{:.1}\" y1=\"{y:.1}\" x2=\"{:.1}\" y2=\"{ly:.1}\" stroke=\"{AXIS}\"/>\
<text x=\"{label_x:.1}\" y=\"{:.1}\" font-size=\"12\" fill=\"{TEXT}\">{name}</text>",
            x + 6.0,
            label_x - 4.0,
            ly + 4.0
        );
    }

    let _ = write!(
        out,
        "<text x=\"{:.1}\" y=\"{:.1}\" font-size=\"12\" fill=\"{TEXT}\" text-anchor=\"middle\">Input length</text>\
<text transform=\"translate(18 {:.1}) rotate(-90)\" font-size=\"12\" fill=\"{TEXT}\" text-anchor=\"middle\">Mean latency</text></svg>",
        left + plot_w / 2.0,
        top + plot_h + 40.0,
        top + plot_h / 2.0
    );
    out
}
