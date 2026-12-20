.PHONY: fuzz

all: test

downloads:
	wget -O test.csv https://raw.githubusercontent.com/vzhou842/profanity-check/master/profanity_check/data/clean_data.csv
	wget -O src/dictionary.txt https://raw.githubusercontent.com/dwyl/english-words/master/words_alpha.txt
	wget -O src/dictionary_common.txt https://raw.githubusercontent.com/first20hours/google-10000-english/master/google-10000-english.txt
	wget -O src/unicode_confusables.txt https://www.unicode.org/Public/security/14.0.0/confusables.txt
	mkdir -p datasets
	wget -O datasets/conda_train.csv https://raw.githubusercontent.com/usydnlp/CONDA/main/data/CONDA_train.csv
	wget -O datasets/conda_valid.csv https://raw.githubusercontent.com/usydnlp/CONDA/main/data/CONDA_valid.csv
	wget -O datasets/civil.csv https://huggingface.co/datasets/shlomihod/civil-comments-wilds/resolve/main/all_data_with_identities.csv
	wget -O datasets/olid_train.tsv https://huggingface.co/datasets/christophsonntag/OLID/resolve/main/data/olid-training-v1.0.tsv
	wget -O datasets/olid_test.tsv https://huggingface.co/datasets/christophsonntag/OLID/resolve/main/data/testset-levela.tsv
	wget -O datasets/olid_test_labels.csv https://huggingface.co/datasets/christophsonntag/OLID/resolve/main/data/labels-levela.csv
	wget -O datasets/noisyhate.csv "https://huggingface.co/datasets/NoisyHate/Noisy_Hate_Data/resolve/main/toxic%20detection%20model%20test%20set%20with%20perturbations.csv"
	# TODO: ttf fonts

false_positives:
	cargo run --bin false_positive_finder --release --features censor,regex,indicatif,rayon,find_false_positives

replacements:
	cargo run --bin replacement_finder --features find_replacements

add_profanity:
	cargo run --bin add_profanity --features regex

sort_dictionary_extra:
	LC_ALL=C sort -u src/dictionary_extra.txt | grep -v '^$$' > src/dictionary_extra.txt.tmp
	mv src/dictionary_extra.txt.tmp src/dictionary_extra.txt

widths:
	cargo run --bin character_analyzer --release --features imageproc,image,rusttype,walkdir,rayon,unicode-width

benchmark:
	cargo run --release --example benchmark

test:
	cargo test --release --features width,pii,serde -- --nocapture

test_curated:
	cargo test --release --features width,pii,serde -- --nocapture curated

compare:
	COMPARE=1 make test

table:
	cargo test --release -- accuracy --nocapture

# Skips accuracy analysis so finishes faster.
test_debug:
	cargo test --features pii -- --nocapture

fuzz:
	cargo fuzz run fuzz

test_customize:
	cargo test --release --features customize --no-default-features