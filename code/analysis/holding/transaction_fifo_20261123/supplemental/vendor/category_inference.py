"""Existing November 21/23 inference protocols, exposed as reusable functions.

This module deliberately keeps the original finite-B critical order and plus-one
p-values. It does not import the old scripts, whose top-level code writes outputs.
The companion tests reproduce all archived pairwise and conjunction results.
"""
import itertools
import math
import numpy as np
from scipy.stats import beta, skew

CATEGORIES = ['Centralized exchange', 'Market maker', 'DeFi/token contracts',
              'Bridge', 'Other identified', 'Unidentified']
METRICS = ['total_flow', 'balanced_probability', 'same_block', 'holding_time']
GROUPS = [x for x in CATEGORIES if x != 'Bridge']
SOURCE_NAMES = dict(zip(CATEGORIES, ['Centralized exchange', 'Market maker', 'DeFi protocol',
                                    'Bridge', 'Other (labeled)', 'Unidentified']))
LOG_METRICS = {'total_flow', 'holding_time'}


def stars(p):
    return '***' if p < .001 else '**' if p < .01 else '*' if p < .05 else ''


def max_t(hat, draws, alpha=.05):
    hat = np.asarray(hat, float)
    draws = np.asarray(draws, float)
    n = len(draws)
    assert draws.shape[1:] == hat.shape and n > 1
    assert np.isfinite(hat).all() and np.isfinite(draws).all()
    sd = draws.std(axis=0, ddof=1)
    assert (sd > 0).all()
    z = (draws - hat) / sd
    maximum = np.abs(z).max(axis=1)
    rank = math.ceil((n + 1) * (1 - alpha))
    critical = np.sort(maximum)[rank - 1]
    lower, upper = hat - critical * sd, hat + critical * sd
    statistic = np.abs(hat / sd)
    counts = np.sum(maximum[:, None] >= statistic[None, :], axis=0)
    p = (1 + counts) / (n + 1)
    raw_p = (1 + np.sum(np.abs(z) >= statistic, axis=0)) / (n + 1)
    significant = (lower > 0) | (upper < 0)
    assert np.array_equal(significant, p <= alpha)
    assert np.all(p >= raw_p)
    return dict(sd=sd, z=z, maximum=maximum, rank=rank, critical=critical,
                lower=lower, upper=upper, counts=counts, p=p, raw_p=raw_p,
                significant=significant)


def mc_interval(count, n, alpha):
    lo = 0. if count == 0 else float(beta.ppf(alpha / 2, count, n - count + 1))
    hi = 1. if count == n else float(beta.ppf(1 - alpha / 2, count + 1, n - count))
    return dict(tail_lower=lo, tail_upper=hi, plus_one_lower=(1 + n * lo) / (n + 1),
                plus_one_upper=(1 + n * hi) / (n + 1))


def pairwise(metric, obj):
    assert obj['categories'] == CATEGORIES
    hat, draws = np.asarray(obj['point'], float), np.asarray(obj['draws'], float)
    ids = obj['ids']; n = len(ids)
    assert n == 500 and draws.shape == (n, 6) and hat.shape == (6,) and len(set(ids)) == n
    if metric in LOG_METRICS:
        assert np.max(np.abs(draws[:, 5])) == 0 and hat[5] == 0
    else:
        assert (hat >= 0).all() and (hat <= 1).all() and (draws >= 0).all() and (draws <= 1).all()
    pairs = list(itertools.combinations(range(6), 2))
    delta = np.array([hat[a] - hat[b] for a, b in pairs])
    D = np.column_stack([draws[:, a] - draws[:, b] for a, b in pairs])
    band = max_t(delta, D)
    rows = []
    for j, (a, b) in enumerate(pairs):
        trans = np.exp if metric in LOG_METRICS else lambda z: 100 * z
        estimate, raw_lower, raw_upper = map(float, trans(np.array([delta[j], band['lower'][j], band['upper'][j]])))
        lower, upper = ((raw_lower, raw_upper) if metric in LOG_METRICS else
                        (max(-100., raw_lower), min(100., raw_upper)))
        mc = mc_interval(int(band['counts'][j]), n, .05)
        sig = bool(band['significant'][j])
        rows.append(dict(metric=metric, category_a=CATEGORIES[a], category_b=CATEGORIES[b],
                         quantity='ratio A/B' if metric in LOG_METRICS else 'difference A-B (percentage points)',
                         estimate=estimate, lower=lower, upper=upper,
                         lower_unclipped=raw_lower, upper_unclipped=raw_upper,
                         adjusted_p=float(band['p'][j]), significant=sig,
                         direction='Higher' if sig and delta[j] > 0 else 'Lower' if sig else 'Not resolved',
                         p_mc_lower=mc['plus_one_lower'], p_mc_upper=mc['plus_one_upper'],
                         monte_carlo_borderline=mc['plus_one_lower'] <= .05 <= mc['plus_one_upper'],
                         bootstrap_minimum=bool(band['counts'][j] == 0), unadjusted_p=float(band['raw_p'][j]),
                         analysis_estimate=float(delta[j]), analysis_lower=float(band['lower'][j]),
                         analysis_upper=float(band['upper'][j]), analysis_boot_sd=float(band['sd'][j]),
                         bootstrap_mean=float(D[:, j].mean()),
                         standardized_bootstrap_bias=float((D[:, j].mean() - delta[j]) / band['sd'][j]),
                         bootstrap_skewness=float(skew(D[:, j], bias=False)), n_draws=n,
                         critical_value=float(band['critical']), family_size=15,
                         stars=stars(float(band['p'][j]))))
    splits = []
    for half in (D[:n // 2], D[n // 2:]):
        z = max_t(delta, half)
        splits.append(dict(critical=float(z['critical']), lower=z['lower'].tolist(), upper=z['upper'].tolist()))
    diag = dict(n_draws=n, critical=float(band['critical']), critical_order_one_based=band['rank'],
                significant_pairs=int(band['significant'].sum()),
                mc_borderline_pairs=[r['category_a'] + ' vs ' + r['category_b'] for r in rows if r['monte_carlo_borderline']],
                max_abs_standardized_bias=max(abs(r['standardized_bootstrap_bias']) for r in rows),
                max_abs_skewness=max(abs(r['bootstrap_skewness']) for r in rows), split_half=splits)
    return rows, diag, D, band['maximum']


def bridge_rows(rows):
    """Reorient existing all-15-pair results; no change in their family or p."""
    out = []
    for metric in METRICS:
        for group in GROUPS:
            source = next(r for r in rows if r['metric'] == metric and
                          {r['category_a'], r['category_b']} == {group, 'Bridge'})
            r = dict(source); reverse = source['category_a'] == 'Bridge'
            if reverse:
                for key in ('analysis_estimate', 'bootstrap_mean', 'standardized_bootstrap_bias', 'bootstrap_skewness'):
                    r[key] = -source[key]
                r['analysis_lower'], r['analysis_upper'] = -source['analysis_upper'], -source['analysis_lower']
                if metric in LOG_METRICS:
                    r['estimate'] = 1 / source['estimate']
                    r['lower'], r['upper'] = 1 / source['upper'], 1 / source['lower']
                    r['lower_unclipped'], r['upper_unclipped'] = 1 / source['upper_unclipped'], 1 / source['lower_unclipped']
                else:
                    r['estimate'] = -source['estimate']
                    r['lower'], r['upper'] = -source['upper'], -source['lower']
                    r['lower_unclipped'], r['upper_unclipped'] = -source['upper_unclipped'], -source['lower_unclipped']
                r['direction'] = 'Higher' if r['significant'] and r['analysis_estimate'] > 0 else 'Lower' if r['significant'] else 'Not resolved'
            r.update(category_a=group, category_b='Bridge', reference='Bridge', source_pair_reversed=reverse,
                     interval_family_id=metric + ':all-15-category-pairs',
                     interval_method='centered bootstrap maximum absolute standardized deviation',
                     confidence_level=.95, displayed_family_size=5, family_scope='separate within each outcome',
                     estimand_status='observed' if metric == 'same_block' else 'model fitted')
            out.append(r)
    return out


def conjunction(inputs, protocol):
    records = []
    for metric in protocol['secondary']['metrics']:
        obj = inputs[metric]; cats = obj['categories']
        hats, draws = np.asarray(obj['point'], float), np.asarray(obj['draws'], float)
        n = len(draws); assert n == 500 and len(set(obj['ids'])) == 500
        br = cats.index('Bridge')
        for group in protocol['categories']:
            g = cats.index(group); estimate = float(hats[g] - hats[br])
            samples = draws[:, g] - draws[:, br]; errors = samples - estimate
            sd = float(samples.std(ddof=1)); assert sd > 0
            two = int(np.sum(np.abs(errors) >= abs(estimate)))
            sides = [('any_difference', 'two-sided', 1, two)]
            if metric in protocol['primary']['metrics']:
                sign = protocol['primary']['signs'][protocol['primary']['metrics'].index(metric)]
                sides.append(('directional_circulation', 'one-sided', sign,
                              int(np.sum(sign * errors >= sign * estimate))))
            for family, sidedness, sign, count in sides:
                split = []
                for half in (errors[:250], errors[250:]):
                    k = int(np.sum(np.abs(half) >= abs(estimate))) if sidedness == 'two-sided' else int(np.sum(sign * half >= sign * estimate))
                    split.append((1 + k) / (len(half) + 1))
                records.append(dict(family=family, category=group, metric=metric,
                                    estimate_analysis_scale=estimate,
                                    estimate_display_scale=math.exp(estimate) if metric in LOG_METRICS else 100 * estimate,
                                    display_units='ratio' if metric in LOG_METRICS else 'percentage points',
                                    sidedness=sidedness, direction_sign=sign, signed_statistic=sign * estimate / sd,
                                    bootstrap_sd=sd, exceedances=count, n_draws=n, raw_p=(1 + count) / (n + 1),
                                    at_simulation_floor=count == 0, split_first_p=split[0], split_second_p=split[1],
                                    **{'mc95_' + k: v for k, v in mc_interval(count, n, .05).items()},
                                    **{'mc95_joint35_' + k: v for k, v in mc_interval(count, n, .05 / 35).items()}))
                # Independent scalar recount with uncentered thresholds.
                scalar = sum((v - estimate) ** 2 >= estimate ** 2 for v in samples.tolist()) if sidedness == 'two-sided' else (
                    sum(v >= 2 * estimate for v in samples.tolist()) if sign == 1 else sum(v <= 2 * estimate for v in samples.tolist()))
                assert count == scalar
    assert len(records) == 35
    results, groups = {}, []
    for spec in (protocol['primary'], protocol['secondary']):
        family, m = spec['name'], len(spec['metrics']); rows = []
        for group in protocol['categories']:
            chosen = [r for r in records if r['family'] == family and r['category'] == group]
            assert len(chosen) == m
            minimum = min(r['raw_p'] for r in chosen)
            row = dict(family=family, category=group, outcome_count=m, p=min(1., m * minimum),
                       minimum_raw_p=minimum, minimizing_metrics='; '.join(r['metric'] for r in chosen if r['raw_p'] == minimum),
                       minimum_at_floor=minimum == 1 / 501,
                       split_first_p=min(1., m * min(r['split_first_p'] for r in chosen)),
                       split_second_p=min(1., m * min(r['split_second_p'] for r in chosen)),
                       mc95_joint35_lower=min(1., m * min(r['mc95_joint35_plus_one_lower'] for r in chosen)),
                       mc95_joint35_upper=min(1., m * min(r['mc95_joint35_plus_one_upper'] for r in chosen)))
            rows.append(row); groups.append(row)
        global_p = max(r['p'] for r in rows)
        results[family] = dict(global_p=global_p, rejects_at_05=global_p < .05, category_results=rows,
                               mc95_joint35_lower=max(r['mc95_joint35_lower'] for r in rows),
                               mc95_joint35_upper=max(r['mc95_joint35_upper'] for r in rows),
                               split_first_p=max(r['split_first_p'] for r in rows), split_second_p=max(r['split_second_p'] for r in rows))
    return records, groups, results
