# When Shortlist Revision Removes Better-Supported Alternatives in TCM Syndrome Review

This repository contains the analysis and plotting code, benchmark outcomes and aggregate physician judgments for the study. It supports verification of the reported comparisons without the clinical text.

| Path | Material |
|---|---|
| preview/ | Five vector figures in the manuscript |
| data/review/ | Aggregate judgments, agreement, adjudication and frequency bands |
| check_review.py | Reconstruct unweighted kappa and audit the denominators and adjudicated counts |
| data/ | Metrics, paired contrasts, frequency-band summaries, frozen settings, figure inputs, text-length summaries and fixed-weight BGE contrasts |
| outcomes/ | De-linked binary correctness indicators. Random IDs support pairing within a file. Class identities are omitted |
| rebuild.R | Rebuild the five figures from the source folders |
| source/schematic/ | Paired rankings and size of edits in six runs |
| source/fig1/ | Synthetic worked example over 148 labels |
| source/fig2/ | Seed 6791 frequency bands, rank counts and paired transitions |
| source/fig3/ | BGE ablations, the fixed-SVC depth experiment and low-frequency transitions |
| source/fig4/ | Architecture and training settings |
| draw_case_label.R | Vector Chinese label for the typeset case example |
| shortlist.py | Archived fusion and high-frequency exchange functions for aligned logit arrays |
| verify_results.py | Recompute counts, gains and losses, formal macro-F1 from band sums and the fixed-weight BGE contrasts |
| recheck_intervals.py | Independently resample paired Top-5 differences for fine-tuned models and 34 full-sample CPU comparisons |
| DATA_DICTIONARY.md, RELEASE_SCOPE.md, SHA256SUMS.txt | Data schema, provenance and integrity checks |

## Verify and render

Use Python 3.10 or later with NumPy and SciPy, plus R with Cairo and Arial. Run these commands in the repository root. The final command creates an optional Chinese case label and requires an installed CJK font.

~~~sh
python -m pip install -r requirements.txt
python verify_results.py
python check_review.py
python check_scope.py
python recheck_intervals.py . rechecked_intervals.json
Rscript --vanilla rebuild.R
python export.py
Rscript --vanilla draw_case_label.R rendered "Microsoft YaHei"
~~~

The verifier runs on Python 3. Interval checks require NumPy and enabled Python assertions. The optional shortlist functions use NumPy and SciPy. The R scripts use base R/grid with Cairo graphics support. The figures use Arial. The case-label script accepts an installed CJK font as its second argument. R writes five vector PDFs to figures/ and 13 panels to figures/panels/. The optional export.py uses PyMuPDF to create editable SVGs, 600 dpi PNGs, a combined PDF and checks.csv. Verify before rebuilding because R can rewrite the synthetic table with platform-dependent line endings. The integrity manifest covers data, outcomes, plotting inputs, preview PDFs and code. Editing README.md has no effect on the numerical checks.

## Exploratory physician review

Two physicians independently compared textual support for 262 pairs, agreeing on 248 (unweighted Cohen's kappa 0.917). The 190 archived transitions alone had 182 agreements (kappa 0.931). The additional 72 low-frequency pairs plus 17 displacements form the low-frequency set of 89. These sets overlap. A third blinded physician reviewed 18 records with a disagreement on at least one item. A majority resolved each disputed item. Standardized excerpts were excluded from agreement. These judgments concern the displayed evidence and cannot establish patient outcomes.

The verifier recomputes point estimates and transitions. The drawing scripts use the archived bootstrap bounds. Full encoder fine-tuning and inference from source records require separate benchmarks, checkpoints and training materials. The shortlist code works on aligned scores over the full class order, with input channels ordered anchor encoder, character SVC and character SGD. The optional exchange accepts source ranks from evidence_ranks and a high-frequency label mask defined on training counts.

## Reading the results

The primary contrasts compare direct lists with revised lists at the same checkpoint. Training support defines low (up to 19), middle (20–139) and high (140 or more) frequency for TCM-SD. In the historical sensitivity check, the archived name legacy_fused_transfer denotes SVC-only rear ranking. Its inherited weights were (1, 0, 0). The ranking differs from the three-source procedure evaluated on the fine-tuned encoders. The historical model's preprocessing equivalence is unverified.

The interval script uses 5,000 fresh draws for 72 formal contrasts and 34 overall CPU contrasts. The paper reports the archived intervals (1,500 or 2,000 draws). Bounds can differ slightly. Binary outcomes support counts of recoveries, displacements and changes in first-position correctness. Identical hit indicators cannot establish that two predicted labels are identical. The ordered-list replay required local score archives excluded from this bundle.

## Data sources

- TCM-SD uses the author release and official 43,180 / 5,486 / 5,486 split. Fields are chief complaint and history of present illness. The project previously examined the official test, and the overlap screens are within-source sensitivity analyses. [Dataset repository and license](https://github.com/Borororo/ZY-BERT#data-info) · [Paper](https://aclanthology.org/2022.ccl-1.80/)
- TREC fine-grained question classification uses the official 500-question test and a text-grouped development split (4,362 training, 1,090 development). [Source](https://cogcomp.seas.upenn.edu/Data/QA/QC/) · [Paper](https://aclanthology.org/C02-1150/)

## Revision depth and reciprocal rank fusion

Run check_scope.py before rendering. It checks aggregate identities, the band partitions and the grouped histograms. It also resamples whole groups using 10,000 new draws. The resulting bounds can differ slightly from the 2,000 ordered draws in the paper. This cross-check cannot independently recover individual labels or audit clinical plausibility.

The separate local replay uses Python 3.10+, NumPy and SciPy. Its four positional arguments are the archived CPU run directory, formal case_ranks.csv.gz, BGE logits.npz and a new output directory. The first three require authorized ordered archives outside this release. The CPU directory contains bge/ and tcmsd/ with prediction_lock.json, locked_predictions.npz, case_decisions.csv.gz and tcmsd/review_scores.npz. Input scores, orders, class names, reference labels and reviewer files are excluded. The figure copy of scope.csv is identical to data/scope.csv.
