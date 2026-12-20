"""Independent compact-output audit and fixed-fit CV summaries, run under Slurm."""
from pathlib import Path
import argparse
import hashlib
import itertools
import json
import numpy as np
import pandas as pd
import cv_summary

RULES = ('FIFO_BASE', 'OLDER_TX')
LINKS = ('logit', 'probit', 'cloglog')
CATEGORIES = ('Centralized exchange', 'Market maker', 'DeFi/token contracts',
              'Bridge', 'Other identified', 'Unidentified')
checked = 0
maximum_error = 0.0


def close(actual, expected, label):
    global checked, maximum_error
    actual, expected = np.asarray(actual, float), np.asarray(expected, float)
    assert actual.shape == expected.shape, label + ': shape mismatch'
    assert np.isfinite(actual).all() and np.isfinite(expected).all(), label
    error = float(np.max(np.abs(actual - expected))) if actual.size else 0.0
    assert np.allclose(actual, expected, rtol=1e-10, atol=2e-10), (label, error)
    maximum_error = max(maximum_error, error)
    checked += actual.size


def md5(path):
    return hashlib.md5(Path(path).read_bytes()).hexdigest()


def manifest(root):
    rows = pd.read_csv(root / 'output_manifest.csv', dtype=str)
    assert not rows.file.duplicated().any()
    assert 'manifest_md5=' + md5(root / 'output_manifest.csv') in (root / 'COMPLETE').read_text()
    for row in rows.itertuples(index=False):
        assert Path(row.file).name == row.file and md5(root / row.file) == row.md5
    return md5(root / 'output_manifest.csv')


def independent_pairs(matrix):
    point, draws = matrix[0], matrix[1:]
    indices = list(itertools.combinations(range(6), 2))
    estimates = np.array([point[a] - point[b] for a, b in indices])
    differences = np.column_stack([draws[:, a] - draws[:, b] for a, b in indices])
    sd = differences.std(axis=0, ddof=1)
    centered = (differences - estimates) / sd
    maximum = np.abs(centered).max(axis=1)
    critical = np.sort(maximum)[475]
    t = np.abs(estimates / sd)
    adjusted = (1 + (maximum[:, None] >= t).sum(axis=0)) / 501
    raw = (1 + (np.abs(centered) >= t).sum(axis=0)) / 501
    lo, hi = 100 * (estimates - critical * sd), 100 * (estimates + critical * sd)
    result = pd.DataFrame(dict(category_a=[CATEGORIES[a] for a, b in indices],
        category_b=[CATEGORIES[b] for a, b in indices], estimate=100 * estimates,
        lower=np.maximum(-100, lo), upper=np.minimum(100, hi),
        lower_unclipped=lo, upper_unclipped=hi, bootstrap_sd=100 * sd,
        adjusted_p=adjusted, unadjusted_p=raw, critical_value=critical))
    return result


def independent_band(matrix):
    estimate, draws = matrix[0], matrix[1:]
    sd = draws.std(axis=0, ddof=1)
    maximum = np.abs((draws - estimate) / sd).max(axis=1)
    critical = np.sort(maximum)[475]
    return np.column_stack((100 * estimate, 100 * (estimate-critical*sd),
                            100 * (estimate+critical*sd), 100 * sd,
                            np.repeat(critical, len(estimate))))


def verify(source, baseline, output):
    assert not output.exists(), 'Refusing to overwrite audit output'
    output.mkdir(parents=True)
    manifests, source_counts = {}, {}
    for rule in RULES:
        root = source / rule / 'results'
        manifests[rule] = manifest(root)
        matrices = {}
        levels = pd.read_csv(root / 'standardized_probabilities.csv')
        pairs = pd.read_csv(root / 'all_pairwise.csv')
        bridges = pd.read_csv(root / 'bridge_contrasts.csv')
        assert len(levels) == 18 and len(pairs) == 45 and len(bridges) == 15
        for link in LINKS:
            table = pd.read_csv(root / (link + '_standardized.csv'))
            assert table.r.tolist() == list(range(501))
            assert table.columns.tolist() == ['r', *CATEGORIES]
            matrix = table[list(CATEGORIES)].to_numpy()
            assert matrix.shape == (501, 6) and np.isfinite(matrix).all()
            assert ((matrix >= 0) & (matrix <= 1)).all()
            matrices[link] = matrix
            observed = levels[levels.link == link]
            assert observed.category.tolist() == list(CATEGORIES)
            target = 100 * np.column_stack((matrix[0], np.quantile(matrix[1:], .025, axis=0),
                                             np.quantile(matrix[1:], .975, axis=0)))
            close(observed[['estimate', 'lower', 'upper']], target, rule+'/'+link+'/levels')
            expected = independent_pairs(matrix)
            observed = pairs[pairs.link == link]
            assert observed.category_a.tolist() == expected.category_a.tolist()
            assert observed.category_b.tolist() == expected.category_b.tolist()
            columns = list(expected.columns[2:])
            close(observed[columns], expected[columns], rule+'/'+link+'/pairwise')
            assert observed.family_size.eq(15).all() and observed.n_draws.eq(500).all()
            assert observed.critical_order.eq(476).all()
            assert np.array_equal(observed.significant.to_numpy(), expected.adjusted_p.le(.05).to_numpy())
            for row in bridges[bridges.link == link].itertuples(index=False):
                assert row.category_b == 'Bridge'
                pair = expected[((expected.category_a == row.category_a) & (expected.category_b == 'Bridge')) |
                                ((expected.category_b == row.category_a) & (expected.category_a == 'Bridge'))].iloc[0]
                if pair.category_a == 'Bridge':
                    target = [-pair.estimate, -pair.upper, -pair.lower, pair.adjusted_p]
                else:
                    target = [pair.estimate, pair.lower, pair.upper, pair.adjusted_p]
                close([row.estimate, row.lower, row.upper, row.adjusted_p], target, rule+'/'+link+'/bridge')
        base = baseline / rule / 'results'
        expected_pin = {'FIFO_BASE': 'c8faa3bd84677c4f13e50c3cd3be9535',
                        'OLDER_TX': 'a7d0373dd3a246c2089f5a3f33c809e2'}[rule]
        assert manifest(base) == expected_pin
        bdraw = pd.read_csv(base / 'standardized_draws.csv')
        bpoint = pd.read_csv(base / 'standardized_probabilities.csv')
        close(matrices['logit'][1:], bdraw[list(CATEGORIES)], rule+'/unchanged_logit_draws')
        close(100*matrices['logit'][0], bpoint.estimate, rule+'/unchanged_logit_point')
        changes = np.concatenate([matrices[link]-matrices['logit'] for link in LINKS[1:]], axis=1)
        contrast_changes = np.concatenate([(matrices[link]-matrices['logit'])[:, [0, 1, 2, 4, 5]] -
                                           (matrices[link]-matrices['logit'])[:, [3]] for link in LINKS[1:]], axis=1)
        for filename, matrix, size in [('paired_level_changes.csv', changes, 12),
                                       ('paired_bridge_changes.csv', contrast_changes, 10)]:
            actual = pd.read_csv(root / filename)
            assert actual.family_size.eq(size).all() and actual.draws.eq(500).all()
            close(actual[['estimate', 'lower', 'upper', 'bootstrap_sd', 'critical']],
                  independent_band(matrix), rule+'/'+filename)
        diagnostics = pd.read_csv(root / 'fit_diagnostics.csv')
        sources = pd.read_csv(root / 'source_fit_manifest.csv')
        assert len(diagnostics) == len(sources) == 1503
        for link in LINKS:
            assert diagnostics[diagnostics.link == link].r.tolist() == list(range(501))
            assert sources[sources.link == link].r.tolist() == list(range(501))
        for row in sources.itertuples(index=False):
            assert md5(row.path) == row.md5
        for name, limit in [('gradient', 1e-8), ('scaled_gradient', 1e-7),
                            ('newton_correction', 1e-5), ('independent_coefficient_gap', 1e-5),
                            ('independent_objective_gap', 1e-10)]:
            assert np.isfinite(diagnostics[name]).all() and (diagnostics[name].abs() < limit).all(), (rule, name)
        if rule == 'OLDER_TX':
            for link in LINKS:
                assert matrices[link][110, 3] == 0
        source_counts[rule] = {link: int(sources.link.eq(link).sum()) for link in LINKS}
    manifests['cv'] = manifest(source / 'cv_results')
    cv_summary.summarize(source / 'cv_results', output / 'cv')
    cv_roster = pd.read_csv(source / 'cv_results/wallet_roster.csv', dtype=str)
    folds = pd.read_csv(source / 'folds.csv', dtype=str)
    assert cv_roster.equals(folds) and len(folds) == 642
    scores = pd.read_csv(source / 'cv_results/wallet_scores.csv', dtype={'wallet': str})
    pooled = pd.read_csv(output / 'cv/pooled_scores.csv')
    fold_scores = pd.read_csv(source / 'cv_results/fold_scores.csv')
    assert len(fold_scores) == 30
    for rule in RULES:
        for link in LINKS:
            subset = scores[(scores.rule == rule) & (scores.link == link)]
            row = pooled[(pooled.rule == rule) & (pooled.link == link)].iloc[0]
            close([row.brier, row.scorable_fraction],
                  [subset.brier.sum()/subset.dollars.sum(), subset.dollars.sum()/subset.total_test_dollars.sum()],
                  rule+'/'+link+'/cv')
            expected = subset.log_loss.sum()/subset.dollars.sum()
            if np.isinf(expected):
                assert np.isinf(row.log_loss)
            else:
                close([row.log_loss], [expected], rule+'/'+link+'/log_loss')
    failures = sorted(str(p.relative_to(source)) for p in source.rglob('*.failure-*.rds'))
    report = dict(status='accepted', scalar_checks=int(checked), maximum_absolute_error=maximum_error,
                  source_counts=source_counts, manifests=manifests, preserved_failure_records=failures,
                  total_accepted_bootstrap_fits=3000, new_bootstrap_fits=2000, reused_logit_bootstrap_fits=1000,
                  cv_fits=30, original_wallets=642, bootstrap_ids=list(range(1, 501)),
                  script_sha256=hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
                  caveat='Each simultaneous family is separate; fixed-fit CV intervals are pointwise.')
    (output / 'verification.json').write_text(json.dumps(report, indent=2)+'\n')
    paths = sorted(p for p in output.rglob('*') if p.is_file())
    pd.DataFrame([dict(file=p.relative_to(output).as_posix(), md5=md5(p)) for p in paths]).to_csv(output/'output_manifest.csv', index=False)
    (output/'COMPLETE').write_text('COMPLETE\nmanifest_md5='+md5(output/'output_manifest.csv')+'\n')
    print(json.dumps({k: v for k, v in report.items() if k != 'bootstrap_ids'}, indent=2))


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('source', type=Path)
    parser.add_argument('baseline', type=Path)
    parser.add_argument('output', type=Path)
    args = parser.parse_args()
    verify(args.source, args.baseline, args.output)
