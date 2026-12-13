# Fixed Five Candidate Shortlists for TCM Syndrome Review

This artifact accompanies *Recoveries and Displacements of Score Fusion in a Fixed Five-Candidate Shortlist for TCM Syndrome Review*. It reproduces the paper figures and verifies aggregate results against archived outcomes.

| Path | Material |
|---|---|
| data/ | Metrics, paired contrasts, frequency-band summaries, frozen settings, figure inputs, text-length summaries and fixed-weight BGE contrasts |
| outcomes/ | De-linked binary correctness indicators. Random IDs support pairing within a file. Class identities are omitted |
| draw_fig1_cbms.R | Figure 1, scoring channels and the synthetic shortlist example |
| draw_fig2_cbms.R | Figure 2, fine-tuned encoders and paired gains and losses |
| draw_fig3_cbms.R | Figure 3, frozen-BGE ablation and low-frequency case transitions |
| draw_case_label.R | Vector Chinese label for the typeset case example |
| shortlist.py | Archived fusion and high-frequency exchange functions for aligned logit arrays |
| verify_results.py | Recompute counts, gains and losses, formal macro-F1 from band sums and the fixed-weight BGE contrasts |
| recheck_intervals.py | Independently resample paired Top-5 differences for fine-tuned models and 34 full-sample CPU comparisons |
| DATA_DICTIONARY.md, RELEASE_SCOPE.md, SHA256SUMS.txt | Data schema, provenance and integrity checks |

## Verify and render

From this directory, run:

~~~sh
python verify_results.py
python recheck_intervals.py . rechecked_intervals.json
Rscript --vanilla draw_fig1_cbms.R rendered
Rscript --vanilla draw_fig2_cbms.R rendered
Rscript --vanilla draw_fig3_cbms.R rendered
Rscript --vanilla draw_case_label.R rendered "Microsoft YaHei"
~~~

The verifier runs on Python 3. Interval checks require NumPy and enabled Python assertions. The optional shortlist functions use NumPy and SciPy. The R scripts use base R/grid with Cairo graphics support. The figures use Arial. The case-label script accepts an installed CJK font as its second argument. The three main scripts export PDF, EPS, SVG, PNG and TIFF. Fonts and Cairo versions can affect rendering. The manuscript folder supplies the final figure assets.

The verifier recomputes point estimates and transitions. The drawing scripts use the archived bootstrap bounds. Full encoder fine-tuning and inference from source records require separate benchmarks, checkpoints and training materials. The shortlist code works on aligned scores over the full class order, with input channels ordered anchor encoder, character SVC and character SGD. The optional exchange accepts source ranks from evidence_ranks and a high-frequency label mask defined on training counts.

## Reading the results

The primary contrasts compare direct lists with revised lists at the same checkpoint. Training support defines low (up to 19), middle (20–139) and high (140 or more) frequency for TCM-SD. In the historical sensitivity check, the archived name legacy_fused_transfer denotes SVC-only rear ranking. Its inherited weights were (1, 0, 0). The ranking differs from the three-source procedure evaluated on the fine-tuned encoders. The historical model's preprocessing equivalence is unverified.

The interval script uses 5,000 fresh draws for 36 formal contrasts and 34 overall CPU contrasts. The paper reports the archived intervals (1,500 or 2,000 draws). Bounds can differ slightly. Binary outcomes support counts of recoveries, displacements and changes in first-position correctness. Identical hit indicators cannot establish that two predicted labels are identical. The ordered-list replay required local score archives excluded from this bundle.

## Data sources

- TCM-SD uses the author release and official 43,180 / 5,486 / 5,486 split. Fields are chief complaint and history of present illness. The project previously examined the official test, and the overlap screens are within-source sensitivity analyses. [Dataset repository and license](https://github.com/Borororo/ZY-BERT#data-info) · [Paper](https://aclanthology.org/2022.ccl-1.80/)
- TREC fine-grained question classification uses the official 500-question test and a text-grouped development split (4,362 training, 1,090 development). [Source](https://cogcomp.seas.upenn.edu/Data/QA/QC/) · [Paper](https://aclanthology.org/C02-1150/)
