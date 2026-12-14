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

## Plot inputs

The root data directory contains the results tables for verification. Each source subfolder contains the corresponding plotting inputs. Figure 2 uses filtered tables for seed 6791. The schematic uses all six runs. In rank_counts.csv each rank counts references at that position. The schematic edit counts group records by how many original labels were removed (0 to 4). They require archived ordered lists for derivation. The synthetic scores for Fig. 1 illustrate a calculation and contain no empirical records. The optional exchange code internally orders ranks as SVC, SGD, encoder. The bge_sgd pooling key refers to the last two of those sources, SGD and the anchor encoder.

## Revision-depth audit

* scope.csv contains cumulative hist_svc, hist_sgd, hist_bge and bge_svc against their own starting lists, plus hist_svc_donor (weakest SVC score removed first). The integer cap limits new members. Step contrasts are incremental. Strict uses the overlap-screened subset. Full_minus_cap compares cap four with a partial revision. The suffix vs_svc changes the source at a matched cap. Legacy_gate is the older multi-channel high-frequency exchange. Pool, rrf and weighted_rrf use frozen BGE as the comparator unless indicated by minus_pool. BGE_full includes adjustment and optional exchange.
* baseline and hits count references before and after. g and d count recovered and displaced references, net is g minus d. pp, lo and hi give percentage points and nominal paired 95% limits. edited counts lists with a change of membership. replacements sums new members. unchanged_first counts identical first labels.
* scope_bands.csv partitions each contrast by training frequency. scope_hist.csv counts groups by size and signed net. The id column combines method and cap. Bootstrap draws sample the groups with replacement and divide the sum of signed changes by the sum of group sizes.
* label_overlap.csv uses maximum character-set Jaccard after stripping a terminal 证. zero and positive partition records by any overlap with the four other original labels for displacements or the other four revised labels for recoveries. half counts maxima at least 0.5. shared_only_positive restricts the comparison to retained original labels. No clinical judgments enter these summaries.

## Physician review

The files in data/review/ are group counts. Chinese headers retain the original categories. 全部 denotes all pairs, 置换 displacements, 恢复 recoveries, 低频 the low-frequency set, 低频置换 its displacement subset and 后两步置换 displacements at edits three and four. 步 means step. Text-deduplicated sets are marked 去重. Subsets overlap.

- contingency.csv stores two-reader cross-tabulations before adjudication. 相对比较 means comparative support for the reference (参考), comparator (对照), equal support (两者相当) or insufficient information (无法判断). joint_choices.csv counts identical choices and any disagreement. agreement.csv reports exact comparative agreement and unweighted kappa for three populations.
- adjudication_counts.csv counts disputed items by question. Different questions can refer to the same record. support.csv reports full, partial, contradicted, insufficient and unresolved support after adjudication.
- adjudicated.csv contains the left and right alternatives in the third column. For historical transitions these always mean removed and added. The reference was removed on displacement and added on recovery. For the complete low-frequency set the two columns mean reference and comparator. The interval columns describe the paired left-minus-right percentage point difference. These archived intervals cannot be resampled from marginal counts alone.
- bands.csv partitions the 159 displacements by the training frequency of the displaced reference. The schematic uses the step rows of adjudicated.csv.
