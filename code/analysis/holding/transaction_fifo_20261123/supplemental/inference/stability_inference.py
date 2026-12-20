"""Inference for the explicitly declared paired-bootstrap stability families.

All draws must be complete and ordered by their actual resample IDs. This module
does not match independently sampled baseline and alternative draws.
"""
import math
import numpy as np
from scipy.stats import binom, skew

GLOBAL_ALPHA = 0.05
FAMILY_ALPHA = GLOBAL_ALPHA / 3

def classify(lower, upper, margin):
    if not all(math.isfinite(float(x)) for x in (lower, upper, margin)):
        raise ValueError('Nonfinite bound or margin')
    if lower > upper or margin <= 0:
        raise ValueError('Invalid interval or margin')
    if lower > -margin and upper < margin:
        return 'equivalent'
    if lower > margin:
        return 'material_increase'
    if upper < -margin:
        return 'material_decrease'
    return 'inconclusive'

def quantile_mc_interval(values, p, level=0.95):
    """Binomial order-statistic interval for the bootstrap-distribution quantile."""
    values = np.sort(np.asarray(values, dtype=float))
    if values.ndim != 1 or not np.isfinite(values).all() or len(values) < 2:
        raise ValueError('Need complete finite draws')
    n = len(values)
    tail = (1-level)/2
    lo_rank = int(binom.ppf(tail, n, p))
    hi_rank = int(binom.ppf(1-tail, n, p)) + 1
    lower = float('-inf') if lo_rank < 1 else float(values[min(n, lo_rank)-1])
    upper = float('inf') if hi_rank > n else float(values[max(1, hi_rank)-1])
    return {'lower': lower, 'upper': upper, 'lower_rank': lo_rank,
            'upper_rank': hi_rank, 'p': p, 'draws': n, 'level': level}

def maximum_standardized_bands(point, draws, alpha=FAMILY_ALPHA):
    point = np.asarray(point, dtype=float)
    draws = np.asarray(draws, dtype=float)
    if draws.ndim != 2 or point.shape != (draws.shape[1],):
        raise ValueError('Draw matrix and point vector dimensions disagree')
    if len(draws) < 100 or not np.isfinite(draws).all() or not np.isfinite(point).all():
        raise ValueError('All prescribed rows and quantities must be finite')
    sd = np.std(draws, axis=0, ddof=1)
    if np.any(sd <= 0):
        raise ValueError('Zero variance requires a documented structural identity')
    # Center at the original fit, not the mean of resampled fits.
    maximum = np.max(np.abs((draws-point)/sd), axis=1)
    q = float(np.quantile(maximum, 1-alpha, method='linear'))
    qmc = quantile_mc_interval(maximum, 1-alpha)
    half = len(draws)//2
    split_q = [float(np.quantile(x, 1-alpha, method='linear'))
               for x in (maximum[:half], maximum[half:])]
    return {
        'point': point, 'sd': sd,
        'lower': point-q*sd, 'upper': point+q*sd,
        'lower_mc_wide': point-qmc['upper']*sd,
        'upper_mc_wide': point+qmc['upper']*sd,
        'lower_mc_narrow': point-qmc['lower']*sd,
        'upper_mc_narrow': point+qmc['lower']*sd,
        'bias': draws.mean(axis=0)-point,
        'bias_over_sd': (draws.mean(axis=0)-point)/sd,
        'skewness': skew(draws, axis=0, bias=False),
        'pointwise_percentile_95_lower': np.quantile(draws, .025, axis=0),
        'pointwise_percentile_95_upper': np.quantile(draws, .975, axis=0),
        'q': q, 'q_mc': qmc, 'split_q': split_q,
        'alpha': alpha, 'draws': len(draws), 'quantities': len(point),
    }

def tolerance_results(lower, upper, grid, log_ratio=False):
    results=[]
    for value in grid:
        margin=math.log(value) if log_ratio else float(value)
        results.append({'tolerance':value,'margin':margin,
                        'decision':classify(lower,upper,margin)})
    minimum=max(abs(lower),abs(upper))
    return {'minimum_margin':minimum,
            'minimum_factor':math.exp(minimum) if log_ratio else None,
            'grid':results}

def self_test():
    assert classify(-.01,.01,.02)=='equivalent'
    assert classify(.03,.04,.02)=='material_increase'
    assert classify(-.04,-.03,.02)=='material_decrease'
    assert classify(-.03,.01,.02)=='inconclusive'
    assert classify(-.02,.01,.02)=='inconclusive'  # strict boundary
    x=np.linspace(-1,1,1000)
    point=np.array([0.,.2])
    draws=np.column_stack([x, .2+2*x])
    a=maximum_standardized_bands(point,draws)
    b=maximum_standardized_bands(point*np.array([10.,.1]),draws*np.array([10.,.1]))
    assert abs(a['q']-b['q'])<1e-10
    assert np.allclose(a['lower']*np.array([10.,.1]),b['lower'])
    biased=maximum_standardized_bands(point,draws+1)
    assert biased['q']>a['q']  # bias must not be erased by centering at draw mean
    assert a['q_mc']['lower']<=a['q']<=a['q_mc']['upper']
    t=tolerance_results(-math.log(1.1),math.log(1.15),[1.1,1.2],True)
    assert t['grid'][0]['decision']=='inconclusive'
    assert t['grid'][1]['decision']=='equivalent'
    assert abs(t['minimum_factor']-1.15)<1e-12
    try:
        maximum_standardized_bands([0.],np.zeros((100,1)))
        raise AssertionError('Zero-variance guard did not run')
    except ValueError:
        pass
    bad=draws.copy();bad[0,0]=np.nan
    try:
        maximum_standardized_bands(point,bad)
        raise AssertionError('Missing-data guard did not run')
    except ValueError:
        pass
    print('PASS: classification, boundary, scale invariance, bias centering, Monte Carlo bounds, ratio margins, and failure guards')

if __name__=='__main__':
    self_test()
