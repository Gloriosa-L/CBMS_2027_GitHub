"""Check bundle integrity and reproduce point estimates from released outcomes."""

import csv
import gzip
import hashlib
import json
from collections import defaultdict
from pathlib import Path


ROOT = Path(__file__).resolve().parent
DATA = ROOT / 'data'
FORMAL = {
    'ZY_BERT_all_layers': ('zybert', 'direct'),
    'ZY_BERT_repair': ('zybert', 'with_rear_policy'),
    'MacBERT_direct': ('macbert', 'direct'),
    'MacBERT_repair': ('macbert', 'with_rear_policy'),
    'DCKA_full_context_two': ('dcka_two', 'two'),
}


def read(path):
    opener = gzip.open if path.suffix == '.gz' else open
    with opener(path, 'rt', newline='', encoding='utf-8-sig') as file:
        yield from csv.DictReader(file)


def verify_hashes():
    for line in (ROOT / 'SHA256SUMS.txt').read_text(encoding='utf-8').splitlines():
        sha256, relative = line.split('  ', 1)
        value = hashlib.sha256((ROOT / relative).read_bytes()).hexdigest()
        check(value, sha256, relative)


def check(actual, expected, key):
    if actual != expected:
        raise ValueError(f'{key}: found {actual!r}, expected {expected!r}')


def load(collection):
    groups = defaultdict(dict)
    for row in read(ROOT / 'outcomes' / f'{collection}.csv.gz'):
        key = (row['seed'], row['model'], row['arm'])
        case = row['analysis_id']
        if case in groups[key]:
            raise ValueError(f'Duplicate analysis ID in {key}')
        groups[key][case] = row
    return groups


def selected(groups, key, subset, band='all'):
    return {case: (int(row['top1_hit']), int(row['top5_hit']))
            for case, row in groups[key].items()
            if (subset == 'official' or row[subset] == '1')
            and (band == 'all' or row['frequency_band'] == band)}


def formal_key(seed, method):
    model, arm = FORMAL[method]
    return ('6791' if model == 'dcka_two' else seed, model, arm)


def totals(predictions):
    return len(predictions), sum(x[0] for x in predictions.values()), sum(x[1] for x in predictions.values())


def paired(new, old, k):
    check(set(new), set(old), 'paired case membership')
    index = {1: 0, 5: 1}[k]
    differences = [new[case][index] - old[case][index] for case in new]
    return differences.count(1), differences.count(-1)


def verify_formal():
    group = load('formal')
    label_rows = defaultdict(list)
    for row in read(DATA / 'formal_band_f1.csv'):
        label_rows[(row['subset'], row['seed'], row['model'], row['arm'])].append(row)
    n_metrics = n_pairs = 0
    for row in read(DATA / 'formal_metrics.csv'):
        key = formal_key(row['seed'], row['method'])
        subset = row['subset']
        active = selected(group, key, subset)
        check(totals(active), tuple(int(row[k]) for k in ('n', 'top1', 'top5')), (key, subset))
        for band in ('low', 'mid', 'high'):
            expected = tuple(int(row[f'{band}_{k}']) for k in ('n', 'top1', 'top5'))
            check(totals(selected(group, key, subset, band)), expected, (key, subset, band))
        classes = label_rows[(subset, *key)]
        check(sorted(d['band'] for d in classes), ['high','low','mid'], 'frequency bands')
        check(sum(int(d['class_count']) for d in classes), 148, (key, subset, 'classes'))
        for d in classes:
            check(tuple(int(d[col]) for col in ('records','top1','top5')),
                  totals(selected(group,key,subset,d['band'])), 'frequency aggregate')
        f1 = 100 * sum(float(r['sum_class_f1']) for r in classes) / 148
        check(round(f1, 9), round(float(row['macro_f1_pct']), 9), (key, subset, 'macro-F1'))
        n_metrics += 1
    for row in read(DATA / 'formal_paired.csv'):
        new, old = row['comparison'].split(' vs ')
        keys = [formal_key(row['seed'], name) for name in (new, old)]
        cases = [selected(group, key, row['subset'], row['group']) for key in keys]
        check(len(cases[0]), int(row['n']), (keys, row['subset'], row['group']))
        for k in (1, 5):
            check(paired(*cases, k), (int(row[f'top{k}_gain']), int(row[f'top{k}_loss'])), keys)
        n_pairs += 1
    return n_metrics, n_pairs


def verify_cpu(collection, filename):
    group = load(collection)
    n_metrics = n_pairs = 0
    for row in read(DATA / f'{filename}_metrics.csv'):
        key = ('', collection, row['arm'])
        subset = row['subset']
        check(totals(selected(group, key, subset)), tuple(int(row[k]) for k in ('n', 'first', 'top5')), key)
        for band in ('low', 'mid', 'high'):
            expected = tuple(int(row[k]) for k in (f'n_{band}', f'first_{band}', f'top5_{band}'))
            check(totals(selected(group, key, subset, band)), expected, (key, band))
        n_metrics += 1
    for row in read(DATA / f'{filename}_paired.csv'):
        cases = [selected(group, ('', collection, row[field]), row['subset'], row['band'])
                 for field in ('arm', 'baseline')]
        check(len(cases[0]), int(row['n']), (filename, row['arm'], row['band']))
        check(paired(*cases, int(row['k'])), (int(row['gains']), int(row['losses'])), row['arm'])
        n_pairs += 1
    return n_metrics, n_pairs


def verify_bge_penalty_and_trajectory():
    group = load("bge")
    settings = json.loads((DATA / "bge_fixed_weight_penalty.json").read_text(encoding="utf-8"))
    for contrast in settings["contrasts"]:
        off, on = contrast["off_arm"], contrast["on_arm"]
        before = settings["source_specs"][off]
        after = settings["source_specs"][on]
        for field in ("weights", "temperatures"):
            check(before[field], contrast[field], f"BGE off {field}")
            check(after[field], contrast[field], f"BGE on {field}")
        check([before["prior"], after["prior"]], contrast["lambda"], "BGE penalty toggle")
        a, b = [selected(group, ("", "bge", arm), "official") for arm in (off, on)]
        check((totals(a)[2], totals(b)[2]), (contrast["base_hits"], contrast["final_hits"]), "BGE coverage")
        check(paired(b, a, 5), (contrast["recovered"], contrast["displaced"]), "BGE changes")

    keys = ("anchor", "three_frequency", "consensus_protected")
    stages = [selected(group, ("", "bge", arm), "official") for arm in keys]
    counts = defaultdict(int)
    for case in stages[0]:
        counts[tuple(stage[case][1] for stage in stages)] += 1
    for row in read(DATA / "bge_stage_transitions.csv"):
        columns = ("direct_hit", "adjusted_fusion_hit", "consensus_exchange_hit")
        pattern = tuple(int(row[column]) for column in columns)
        check(counts[pattern], int(row["records"]), f"BGE trajectory {pattern}")


def main():
    verify_hashes()
    verified = {'formal': verify_formal()}
    for collection, filename in [('tcmsd', 'svc'), ('bge', 'bge'), ('trec', 'trec')]:
        verified[filename] = verify_cpu(collection, filename)
    verify_bge_penalty_and_trajectory()
    print(json.dumps({key: {'metric_rows': v[0], 'paired_rows': v[1]}
                      for key, v in verified.items()}, indent=2))


if __name__ == '__main__':
    main()
