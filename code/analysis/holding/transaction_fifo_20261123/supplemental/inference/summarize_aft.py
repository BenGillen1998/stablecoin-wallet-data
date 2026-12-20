"""P5 simultaneous inference for the corrected paired duration-family draws (claude_tasks.md, P5).

    py -3.12 summarize_aft.py MERGED_DIR OUTPUT_DIR --replicates 2000

Adapted from code/stability_20261104/summarize_holding.py: the family is now 25 quantities -- 10 alternative-minus-baseline
category coefficient differences (log-logistic and Weibull against lognormal, five categories) then 15 coefficient levels
(lognormal, log-logistic, Weibull) -- with error probability 0.05/3 and the point-centred maximum-standardised-deviation band of the
copied stability inference module; Monte Carlo diagnostics by the copied mc_diagnostic.row_resampling_diagnostic with explicit
targets for these 25 columns. The merger's merge_status.txt must say all_draws_valid TRUE, else this refuses (no conditional-success
inference). Decisions: factor 1.2 (working), grid 1.1 and 1.5; levels: longer / shorter / inconclusive against zero.
"""
from pathlib import Path
import argparse, csv, hashlib, json, math, sys
import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
from stability_inference import maximum_standardized_bands, classify, FAMILY_ALPHA  # noqa: E402
from mc_diagnostic import row_resampling_diagnostic  # noqa: E402

ROLES = ['Centralized exchange', 'Market maker', 'DeFi protocol', 'Bridge', 'Other (labeled)']
VARIANTS = ['baseline', 'loglogistic', 'weibull']


def read(path):
    with Path(path).open(newline='', encoding='utf-8-sig') as f:
        return list(csv.DictReader(f))


def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def write(path, rows):
    with Path(path).open('w', newline='', encoding='utf-8') as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0]))
        w.writeheader()
        w.writerows(rows)


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument('merged', type=Path)
    ap.add_argument('output', type=Path)
    ap.add_argument('--replicates', type=int, required=True)
    a = ap.parse_args()
    status = (a.merged / 'merge_status.txt').read_text().split()
    if 'all_draws_valid' not in status or status[status.index('all_draws_valid') + 1] != 'TRUE':
        raise SystemExit('REFUSING: the merge reports failed draws; no conditional-success inference')
    points = read(a.merged / 'point_metrics.csv')
    rows = read(a.merged / 'draw_metrics.csv')
    target = [(v, c) for v in VARIANTS for c in ROLES]
    point = {}
    for r in points:
        k = (r['variant'], r['category'])
        if k in point:
            raise ValueError('Duplicate point target')
        if r['fit_ok'] != 'TRUE':
            raise ValueError('Point fit not validated')
        point[k] = float(r['value'])
    if set(point) != set(target):
        raise ValueError('Incomplete point fits')
    x = np.full((a.replicates, 15), np.nan)
    j_of = {key: j for j, key in enumerate(target)}
    seen = set()
    for r in rows:
        rep = int(r['replicate'])
        if not 1 <= rep <= a.replicates:
            raise ValueError('Unexpected replicate')
        if r['fit_ok'] != 'TRUE' or r['joint_ok'] != 'TRUE':
            raise ValueError(f'Failed prescribed fit in draw {rep}')
        key = (r['variant'], r['category'])
        if (rep, key) in seen:
            raise ValueError('Duplicate bootstrap target')
        seen.add((rep, key))
        x[rep - 1, j_of[key]] = float(r['value'])
    if not np.isfinite(x).all():
        raise ValueError('Missing/nonfinite prescribed bootstrap targets')
    for r in rows:  # stored paired differences reconcile with the matrix
        i = int(r['replicate']) - 1
        d = x[i, j_of[(r['variant'], r['category'])]] - x[i, j_of[('baseline', r['category'])]]
        if abs(d - float(r['difference'])) > 1e-10:
            raise ValueError('Stored paired difference mismatch')
    p = np.array([point[k] for k in target])
    contrast_keys = [(v, c) for v in VARIANTS[1:] for c in ROLES]
    diffs = np.column_stack([x[:, j_of[(v, c)]] - x[:, j_of[('baseline', c)]] for v, c in contrast_keys])
    pdiff = np.array([point[(v, c)] - point[('baseline', c)] for v, c in contrast_keys])
    allpoint = np.concatenate([pdiff, p])
    alldraw = np.column_stack([diffs, x])
    band = maximum_standardized_bands(allpoint, alldraw, alpha=FAMILY_ALPHA)
    targets = ([{'label': f'difference:{v}:{c}', 'kind': 'difference', 'margin': math.log(1.2)} for v, c in contrast_keys] +
               [{'label': f'level:{v}:{c}', 'kind': 'level', 'benchmark': 0.0} for v, c in target])
    mc = row_resampling_diagnostic(allpoint, alldraw, targets=targets, repeats=400)
    out = []
    for j, (v, c) in enumerate(contrast_keys):
        lo, hi = float(band['lower'][j]), float(band['upper'][j])
        margin = math.log(1.2)
        stable = mc['targets'][j]['working_decision_mc_stable']
        r = {'variant': v, 'category': c, 'baseline_beta': point[('baseline', c)], 'variant_beta': point[(v, c)],
             'difference_beta': float(pdiff[j]), 'ratio_of_ratios': math.exp(float(pdiff[j])),
             'lower_difference': lo, 'upper_difference': hi, 'lower_ratio_of_ratios': math.exp(lo), 'upper_ratio_of_ratios': math.exp(hi),
             'sd_difference': float(band['sd'][j]), 'bias_over_sd': float(band['bias_over_sd'][j]), 'skewness': float(band['skewness'][j]),
             'pointwise_percentile95_lower': float(band['pointwise_percentile_95_lower'][j]),
             'pointwise_percentile95_upper': float(band['pointwise_percentile_95_upper'][j]),
             'minimum_factor_must_exceed': math.exp(max(abs(lo), abs(hi))),
             'decision_factor_1.2': classify(lo, hi, margin), 'decision_mc_stable': stable,
             'reported_working_decision': classify(lo, hi, margin) if stable else 'simulation_unresolved',
             'decision_narrow_mc': classify(band['lower_mc_narrow'][j], band['upper_mc_narrow'][j], margin),
             'decision_wide_mc': classify(band['lower_mc_wide'][j], band['upper_mc_wide'][j], margin),
             'replicates': a.replicates, 'family_quantities': 25}
        for f in (1.1, 1.5):
            r[f'decision_factor_{f}'] = classify(lo, hi, math.log(f))
        out.append(r)
    levels = []
    for jj, (v, c) in enumerate(target):
        j = 10 + jj
        lo, hi = float(band['lower'][j]), float(band['upper'][j])
        stable = mc['targets'][j]['working_decision_mc_stable']
        direction = 'longer' if lo > 0 else 'shorter' if hi < 0 else 'inconclusive'
        levels.append({'variant': v, 'category': c, 'coefficient': float(p[jj]), 'lower_coefficient': lo, 'upper_coefficient': hi,
                       'median_ratio': math.exp(float(p[jj])), 'lower_median_ratio': math.exp(lo), 'upper_median_ratio': math.exp(hi),
                       'direction': direction, 'reported_direction': direction if stable else 'simulation_unresolved',
                       'direction_mc_stable': stable, 'sd': float(band['sd'][j]), 'bias_over_sd': float(band['bias_over_sd'][j])})
    ranges = []
    for c in ROLES:
        vals = [point[(v, c)] for v in VARIANTS]
        ranges.append({'category': c, 'minimum_median_ratio': math.exp(min(vals)), 'maximum_median_ratio': math.exp(max(vals)),
                       'lognormal': math.exp(point[('baseline', c)]), 'loglogistic': math.exp(point[('loglogistic', c)]),
                       'weibull': math.exp(point[('weibull', c)]),
                       'point_sign_preserved': all(np.sign(v) == np.sign(point[('baseline', c)]) for v in vals),
                       'all_three_levels_same_direction': len({r['direction'] for r in levels if r['category'] == c}) == 1 and
                       all(r['direction'] != 'inconclusive' and r['direction_mc_stable'] for r in levels if r['category'] == c)})
    a.output.mkdir(parents=True, exist_ok=True)
    write(a.output / 'aft_family_equivalence.csv', out)
    write(a.output / 'aft_family_levels.csv', levels)
    write(a.output / 'aft_family_ranges.csv', ranges)
    labels = [t['label'] for t in targets]
    np.savez_compressed(a.output / 'aft_joint_inference_arrays.npz', point=allpoint, draws=alldraw, labels=np.asarray(labels))
    (a.output / 'aft_monte_carlo_diagnostics.json').write_text(json.dumps(mc, indent=2, default=float), encoding='utf-8')
    summary = {k: band[k] for k in ['q', 'q_mc', 'split_q', 'alpha', 'draws', 'quantities']}
    summary.update({'points_sha256': sha(a.merged / 'point_metrics.csv'), 'draws_sha256': sha(a.merged / 'draw_metrics.csv'),
                    'script_sha256': sha(Path(__file__)), 'inference_sha256': sha(HERE / 'stability_inference.py'),
                    'mc_diagnostic_sha256': sha(HERE / 'mc_diagnostic.py'),
                    'all_target_fits_valid': True, 'unstable_working_decisions': mc['unstable_working_decisions'],
                    'all_working_decisions_mc_stable': mc['all_working_decisions_mc_stable'],
                    'precision_extension_required': a.replicates < 5000 and not mc['all_working_decisions_mc_stable'],
                    'critical_value_mc_quantiles': mc['critical_value_mc_quantiles'],
                    'max_absolute_standardized_bias': float(np.max(np.abs(band['bias_over_sd']))),
                    'max_absolute_skewness': float(np.max(np.abs(band['skewness'])))})
    (a.output / 'aft_inference_diagnostics.json').write_text(json.dumps(summary, indent=2, default=float), encoding='utf-8')
    print(json.dumps(summary, indent=2, default=float))


if __name__ == '__main__':
    main()
