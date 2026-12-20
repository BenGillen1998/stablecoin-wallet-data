"""Independent deterministic oracle for the existing 15-comparison protocol."""
from pathlib import Path
import itertools
import json
import math
import numpy as np
from scipy.special import expit, logit


def inference(point, draws):
    point, draws = np.asarray(point, float), np.asarray(draws, float)
    assert point.shape == (6,) and draws.shape == (500, 6)
    assert np.isfinite(draws).all() and np.isfinite(point).all()
    assert (draws >= 0).all() and (draws <= 1).all()
    pairs = list(itertools.combinations(range(6), 2))
    estimates, contrasts, deviations, sd = [], [], [], []
    for a, b in pairs:
        estimate = point[a] - point[b]
        contrast = draws[:, a] - draws[:, b]
        spread = np.sqrt(np.sum((contrast - contrast.mean())**2) / 499)
        if spread <= 0:
            raise ValueError('No bootstrap variation in a pairwise contrast')
        estimates.append(estimate); contrasts.append(contrast); sd.append(spread)
        deviations.append(np.abs(contrast-estimate)/spread)
    maxima = np.array([max(x[r] for x in deviations) for r in range(500)])
    cutoff = sorted(maxima)[math.ceil(501 * .95)-1]
    rows = []
    for j, (a, b) in enumerate(pairs):
        threshold = abs(estimates[j])/sd[j]
        exceed = sum(x >= threshold for x in maxima)
        p = (1 + exceed)/501
        lo, hi = estimates[j]-cutoff*sd[j], estimates[j]+cutoff*sd[j]
        rows.append({'a': a, 'b': b, 'estimate': estimates[j],
                     'lower': lo, 'upper': hi, 'adjusted_p': p,
                     'significant': bool(lo > 0 or hi < 0), 'sd': sd[j]})
        assert rows[-1]['significant'] == (p <= .05)
    return {'critical': cutoff, 'rows': rows}


def main():
    rng = np.random.default_rng(20261123)
    point = np.array([.18, .27, .33, .49, .60, .74])
    noise = rng.normal(size=(500, 6))*.18 + rng.normal(size=(500, 1))*.3
    draws = expit(logit(point)[None, :] + noise)
    oracle = inference(point, draws)
    assert len(oracle['rows']) == 15
    assert 0 < sum(x['significant'] for x in oracle['rows']) < 15
    reverse = inference(1-point, 1-draws)
    for a, b in zip(oracle['rows'], reverse['rows']):
        assert abs(a['estimate']+b['estimate']) < 1e-15
        assert abs(a['lower']+b['upper']) < 1e-14
        assert a['adjusted_p'] == b['adjusted_p']
    assert np.allclose(oracle['critical'], inference(point, draws[::-1])['critical'])
    permutation = [2, 5, 0, 4, 1, 3]
    perm = inference(point[permutation], draws[:, permutation])
    lookup = {(r['a'], r['b']): r for r in oracle['rows']}
    for row in perm['rows']:
        a, b = permutation[row['a']], permutation[row['b']]
        ref = lookup[tuple(sorted([a,b]))]
        assert abs(row['adjusted_p']-ref['adjusted_p']) < 1e-15
        assert abs(row['estimate']-ref['estimate']*(1 if a < b else -1)) < 1e-15
    result = {'point': point.tolist(), 'draws': draws.tolist(),
              'ids': list(range(1,501)), 'oracle': oracle}
    Path(__file__).with_name('pairwise_fixture.json').write_text(
        json.dumps(result, indent=2)+'\n', encoding='utf-8')
    print('PASS: 15 contrasts; tail rank/p-value duality, reversal, row/category permutations.')


if __name__ == '__main__':
    main()
