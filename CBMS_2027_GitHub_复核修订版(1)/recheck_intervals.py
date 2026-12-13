"""Audit the released CBMS outcomes without consulting clinical source records."""

import argparse
from collections import Counter, defaultdict
import csv
import gzip
import json
from pathlib import Path

import numpy as np


def rows(path):
    opener = gzip.open if path.suffix == ".gz" else open
    with opener(path, "rt", encoding="utf-8-sig", newline="") as stream:
        yield from csv.DictReader(stream)


def read_outcomes(path):
    result = defaultdict(dict)
    for row in rows(path):
        key = (row["model"], row["seed"], row["arm"])
        assert row["analysis_id"] not in result[key]
        result[key][row["analysis_id"]] = row
    return result


def compare(before, after, *, bootstrap=False):
    assert before.keys() == after.keys()
    counts = Counter()
    effects = defaultdict(lambda: [0, 0])
    first_changes = 0
    for record, old in before.items():
        new = after[record]
        assert (old["frequency_band"], old["cluster"]) == (new["frequency_band"], new["cluster"])
        old_hit, new_hit = int(old["top5_hit"]), int(new["top5_hit"])
        counts[(old_hit, new_hit)] += 1
        first_changes += old["top1_hit"] != new["top1_hit"]
        totals = effects[old["cluster"]]
        totals[0] += new_hit - old_hit
        totals[1] += 1
    n = len(before)
    gains, losses = counts[0, 1], counts[1, 0]
    result = {
        "n": n, "before": counts[1, 1] + losses, "after": counts[1, 1] + gains,
        "gains": gains, "losses": losses, "delta_pp": 100 * (gains - losses) / n,
        "top1_correctness_changes": first_changes,
    }
    if bootstrap:
        assert "" not in effects
        effect, size = np.array([effects[c] for c in sorted(effects)]).T
        rng = np.random.default_rng(61127)
        estimates = []
        for _ in range(5000):
            draw = rng.integers(0, len(effect), size=len(effect))
            estimates.append(100 * effect[draw].sum() / size[draw].sum())
        result["rechecked_95_ci"] = np.quantile(estimates, [.025, .975]).tolist()
        result["clusters"] = len(effects)
        result["records_in_nonsingleton_clusters"] = int(size[size > 1].sum())
    return result


def run(root):
    formal = read_outcomes(root / "outcomes/formal.csv.gz")
    saved = list(rows(root / "data/formal_paired.csv"))
    formal_results = []
    methods = {"zybert": ("ZY_BERT_all_layers", "ZY_BERT_repair"),
               "macbert": ("MacBERT_direct", "MacBERT_repair")}
    for model, (direct, revised) in methods.items():
        for seed in ("6791", "829", "2027"):
            before = formal[model, seed, "direct"]
            after = formal[model, seed, "with_rear_policy"]
            for split in ("official", "strict", "strict_masked"):
                for band in ("all", "low", "mid", "high"):
                    ids = [case for case, row in before.items()
                           if (split == "official" or row[split] == "1")
                           and (band == "all" or row["frequency_band"] == band)]
                    if not ids:
                        continue
                    result = compare({i: before[i] for i in ids}, {i: after[i] for i in ids},
                                     bootstrap=band == "all" or split == "official")
                    saved_row, = [row for row in saved if (row["seed"], row["subset"], row["comparison"],
                                                           row["group"]) == (seed, split, f"{revised} vs {direct}", band)]
                    assert (result["n"], result["gains"], result["losses"]) == tuple(
                        int(saved_row[k]) for k in ("n", "top5_gain", "top5_loss"))
                    assert result["top1_correctness_changes"] == 0
                    result["archive_95_ci"] = [float(saved_row[k]) for k in ("top5_ci_low", "top5_ci_high")]
                    formal_results.append({"model": model, "seed": seed, "split": split, "band": band, **result})

    comparisons = [
        ("bge", "bge", "anchor", "three_ordinary"),
        ("bge", "bge", "three_frequency", "consensus_protected"),
        ("bge", "bge", "weakest_same_settings", "consensus_protected"),
        ("bge", "bge", "ordinary_same_weights", "three_frequency"),
        ("bge", "bge", "three_ordinary", "frequency_same_weights"),
        ("bge", "bge", "legacy_anchor", "legacy_consensus_transfer"),
        ("tcmsd", "tcmsd", "legacy_anchor", "legacy_direct_consensus"),
        ("tcmsd", "tcmsd", "legacy_anchor", "legacy_fused_transfer"),
        ("trec", "trec", "anchor", "frequency_then_consensus"),
    ]
    secondary = []
    for file in ("bge", "tcmsd", "trec"):
        outcomes = read_outcomes(root / "outcomes" / f"{file}.csv.gz")
        for collection, model, before_arm, after_arm in comparisons:
            if collection != file:
                continue
            result = compare(outcomes[model, "", before_arm], outcomes[model, "", after_arm])
            secondary.append({"file": file, "before_arm": before_arm, "after_arm": after_arm, **result})

    hist = defaultdict(list)
    for row in rows(root / 'data/cpu_cluster_histograms.csv'):
        hist[row['series'],row['baseline'],row['arm']].append(tuple(int(row[k]) for k in ('cluster_size','net_hits','clusters')))
    cpu=[]
    for series in ['svc','bge','trec']:
        for row in rows(root / ('data/'+series+'_paired.csv')):
            if (row['subset'],row['k'],row['band'])!=('official','5','all'):
                continue
            key=(series,row['baseline'],row['arm'])
            cells=np.array(hist.pop(key),dtype=int)
            sizes,net,counts=cells.T
            assert np.all(np.abs(net)<=sizes) and np.all(counts>0)
            assert int(counts@sizes)==int(row['n']) and int(counts@net)==int(row['net'])
            rng=np.random.default_rng(61127)
            # Each draw samples the original number of clusters with replacement.
            draws=rng.multinomial(int(counts.sum()),counts/counts.sum(),size=5000)
            vals=100*(draws@net)/(draws@sizes)
            cpu.append(dict(series=series,baseline=key[1],arm=key[2],clusters=int(counts.sum()),
                            delta_pp=float(row['delta_pp']),archive_95_ci=[float(row[c]) for c in ('ci_low_pp','ci_high_pp')],
                            rechecked_95_ci=np.quantile(vals,[.025,.975]).tolist()))
    assert not hist and len(cpu)==34
    return dict(primary=formal_results,secondary=secondary,cpu_full_sample=cpu,
                bootstrap=dict(iterations=5000,seed=61127,formal_unit='linked cluster',cpu_unit='cluster from size/net histogram'))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("release", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    report = run(args.release)
    args.output.write_text(json.dumps(report, indent=2), encoding="utf-8")
    for row in report["primary"]:
        if row["band"] == "all" and (row["split"] == "official" or row["seed"] == "6791"):
            print(row)
    print(*report["secondary"], len(report["cpu_full_sample"]), sep="\n")
