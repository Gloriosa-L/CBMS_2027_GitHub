# Data dictionary

Tables use UTF-8 CSV. Configuration and audit files use JSON. Files ending in `.csv.gz` are gzip-compressed CSV. `data/` contains aggregate materials. `outcomes/` contains one row per evaluated record, model and analysis arm.

| Outcome field | Definition |
|---|---|
| `seed` | Fine-tuning seed for formal encoders. Blank for a single archived CPU configuration. The one local DCKA comparison is stored under seed 6791. |
| `model`, `arm` | Model namespace and candidate strategy. Formal `direct` and `with_rear_policy` are the anchor ranking and complete five-seat strategy. Local DCKA uses `two`. CPU arm names match their aggregate tables. |
| `analysis_id` | Random identifier valid inside one file. May be used to pair two arms or seeds of that file. |
| `cluster` | Random linked-group identifier in the formal file. Blank in CPU files. |
| `frequency_band` | `low`, `mid`, `high`, defined independently from training counts for each benchmark. For TCM-SD the cutoffs are documented in `README.md`. |
| `strict`, `strict_masked` | `1` marks retention in the TCM-SD overlap screen and in its intersection with the result-masked text screen, respectively. `0` marks exclusion. Blank where not applicable. |
| `strict_exact` | TREC exact-overlap-screen membership, encoded as above. |
| `top1_hit`, `top5_hit` | Binary reference match at the first position or anywhere in positions 1–5. |

The official analysis uses every record in an arm. Strict TCM-SD subsets retain 4,786 and 4,704 records. The TREC screen retains 489 of 500. Case-level outcomes do not contain the true or predicted category. The formal_band_f1.csv file gives the number of classes, record and hit counts, and the sum of individual class F1 scores within each training-frequency band. For a subset, seed, model and arm, add the three sums and multiply by 100/148. A class with zero F1 denominator contributes zero. These sums permit the macro-average calculation without disclosing individual confusion counts.

In paired aggregate tables, a gain is a 0→1 transition and a loss is a 1→0 transition when moving from baseline to revised arm. The percent-point difference equals 100 × (gains − losses) / n. Interval columns store the archived 95% percentile bounds. Low/middle/high analyses are descriptive. The formal `group` and CPU `band` columns identify the analysis population.

In `bge_funnel.csv`, `base_missing` counts cases missed by the direct slate. `absent_from_all_source_top5` and `in_any_source_top5` partition these misses at the proposal stage. The two `final_rescued_…` fields report recoveries in those partitions. Sources contribute full-vocabulary scores, so appearing outside all three individual Top-5 lists does not preclude recovery. `lost_at_fusion` and `lost_at_consensus` count displacements. Those are distinct from the original misses.

The cpu_cluster_histograms.csv table contains one histogram for each full-sample Top-5 comparison. The series, baseline and arm identify the matching row in the paired tables. Each cell gives the number of linked groups with a given size and net change in hits. Resample groups uniformly with replacement and divide the summed net changes by the summed group sizes, then multiply by 100. This reproduces the sampling design without disclosing group IDs or the original ordering.

The legacy_policy_audit.json file records a local comparison of the locked historical predictions against the ranking derived directly from SVC scores. The replacement histogram runs from zero to four changed members. The two exchanges in the sensitivity analysis use distinct development settings. No historical input or score arrays are included.
