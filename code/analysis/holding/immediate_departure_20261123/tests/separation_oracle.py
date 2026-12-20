"""Independent small-fixture LP oracle; never fits the empirical data."""
from pathlib import Path
import json
import numpy as np
from scipy.optimize import linprog


def certificate(x, success, failure):
    x = np.asarray(x, dtype=float)
    s, f = np.asarray(success, float), np.asarray(failure, float)
    assert x.shape[0] == len(s) == len(f)
    assert np.all(s >= 0) and np.all(f >= 0)
    used = s + f > 0
    x, s, f = x[used], s[used], f[used]
    p = x.shape[1]
    if np.linalg.matrix_rank(x) < p:
        return {'status': 'rank_deficient', 'optimum': None}
    mixed = (s > 0) & (f > 0)
    pure = ~mixed
    signed = x[pure] * np.where(s[pure] > 0, 1, -1)[:, None]
    # d=d_plus-d_minus, L1 bound. Mixed cells have both binary outcomes.
    a_eq = np.column_stack([x[mixed], -x[mixed]]) if mixed.any() else None
    a_ub = np.vstack([np.column_stack([-signed, signed]), np.ones((1, 2*p))])
    b_ub = np.r_[np.zeros(signed.shape[0]), 1.]
    objective = np.r_[-signed.sum(axis=0), signed.sum(axis=0)]
    fit = linprog(objective, A_ub=a_ub, b_ub=b_ub,
                  A_eq=a_eq, b_eq=np.zeros(mixed.sum()) if mixed.any() else None,
                  bounds=(0, None), method='highs')
    assert fit.success, fit.message
    optimum = -float(fit.fun)
    direction = fit.x[:p] - fit.x[p:]
    assert not mixed.any() or np.max(np.abs(x[mixed] @ direction)) < 1e-8
    assert not pure.any() or np.min(signed @ direction) > -1e-8
    return {'status': 'separated' if optimum > 1e-8 else 'finite',
            'optimum': optimum, 'direction': direction.tolist()}


CASES = [
    {'name': 'mixed_full_rank', 'x': [[1,-1],[1,0],[1,1]], 's': [2,4,8], 'f': [8,6,2], 'expected': 'finite'},
    {'name': 'finite_without_mixed_rows', 'x': [[1,-1],[1,-1],[1,1],[1,1]], 's': [3,0,9,0], 'f': [0,7,0,1], 'expected': 'finite'},
    {'name': 'complete_separation', 'x': [[1,-1],[1,1]], 's': [0,10], 'f': [10,0], 'expected': 'separated'},
    {'name': 'quasi_separation', 'x': [[1,0],[1,1]], 's': [5,10], 'f': [5,0], 'expected': 'separated'},
    {'name': 'all_success', 'x': [[1,-1],[1,1]], 's': [4,9], 'f': [0,0], 'expected': 'separated'},
    {'name': 'all_failure', 'x': [[1,-1],[1,1]], 's': [0,0], 'f': [4,9], 'expected': 'separated'},
    {'name': 'aliased_columns', 'x': [[1,-1,-1],[1,0,0],[1,1,1]], 's': [2,4,8], 'f': [8,6,2], 'expected': 'rank_deficient'},
    {'name': 'tiny_positive_is_mixed', 'x': [[1,-1],[1,1]], 's': [1e-14,10], 'f': [10,1e-14], 'expected': 'finite'},
]


def main():
    rows = []
    for case in CASES:
        result = certificate(case['x'], case['s'], case['f'])
        assert result['status'] == case['expected'], (case, result)
        # Outcome reversal preserves finite existence and separation.
        assert certificate(case['x'], case['f'], case['s'])['status'] == result['status']
        # Positive dollar-unit changes cannot create/remove separation.
        assert certificate(case['x'], np.array(case['s'])*1e8,
                           np.array(case['f'])*1e8)['status'] == result['status']
        rows.append(dict(case, oracle=result))
    out = Path(__file__).with_name('separation_fixtures.json')
    out.write_text(json.dumps(rows, indent=2)+'\n', encoding='utf-8')
    print(f'PASS: {len(CASES)} independent LP fixtures, reversal and scaling checks.')


if __name__ == '__main__':
    main()
