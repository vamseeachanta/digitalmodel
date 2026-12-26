"""Verified trace input and honest forecast-report output contracts."""
import hashlib
import json

import numpy as np
import pytest

from digitalmodel.workflows.installation_forecast_report import generate_report


def fixture_run(tmp_path, duration=620):
    directory = tmp_path / 'installation_traces'
    directory.mkdir()
    times = np.arange(0., duration + .5, .5)
    path = directory / 'traces.npz'
    np.savez(path, time=times, wave_elevation=np.sin(times / 7),
             **{'Sling#5_end_B': 100 + np.sin(times / 7),
                'JumperLine_midpoint_bend': np.cos(times / 9),
                'JumperLine_Bend moment': np.cos(times / 8)})
    metadata = {'trace_sha256': hashlib.sha256(path.read_bytes()).hexdigest(),
                'simulation_sha256': 'a' * 64, 'channels': {
                    'wave_elevation': {'units': 'm'}, 'Sling#5_end_B': {'units': 'kN'},
                    'JumperLine_midpoint_bend': {'units': 'kN.m', 'selection': 'fixed geometric midpoint'},
                    'JumperLine_Bend moment': {'units': 'kN.m',
                        'selection': 'whole-record governing arc; diagnostic only'}}}
    (directory / 'metadata.json').write_text(json.dumps(metadata))
    return directory


def test_report_labels_selection_origins_and_all_baselines(tmp_path):
    fixture_run(tmp_path)
    output = tmp_path / 'forecast.html'
    generate_report(tmp_path, output)
    html = output.read_text(encoding='utf-8')
    for token in ['SIMULATED', 'NOT EVALUATED', 'whole-record selection',
                  'persistence', 'history_mean', '360', '<svg', 'No advantage']:
        assert token in html
    assert 'No independent forecast evidence' in html
    assert html.count('JumperLine_Bend moment') == 1
    assert html.count('JumperLine_midpoint_bend') > 1
    assert 'cdn.plot.ly' not in html


def test_digest_mismatch_fails_before_output(tmp_path):
    directory = fixture_run(tmp_path)
    with (directory / 'traces.npz').open('ab') as stream:
        stream.write(b'changed')
    with pytest.raises(ValueError, match='digest'):
        generate_report(tmp_path, tmp_path / 'forecast.html')
    assert not (tmp_path / 'forecast.html').exists()


def test_short_run_reports_no_eligible_origins(tmp_path):
    fixture_run(tmp_path, duration=200)
    output = tmp_path / 'forecast.html'
    generate_report(tmp_path, output)
    assert 'No eligible fixed origins' in output.read_text(encoding='utf-8')


def test_nonuniform_trace_is_rejected(tmp_path):
    directory = fixture_run(tmp_path)
    path = directory / 'traces.npz'
    with np.load(path) as data:
        arrays = {key: data[key] for key in data.files}
    arrays['time'][3] += .1
    np.savez(path, **arrays)
    metadata = json.loads((directory / 'metadata.json').read_text())
    metadata['trace_sha256'] = hashlib.sha256(path.read_bytes()).hexdigest()
    (directory / 'metadata.json').write_text(json.dumps(metadata))
    with pytest.raises(ValueError, match='uniform'):
        generate_report(tmp_path, tmp_path / 'forecast.html')


# --- what the reader sees for a missing, non-finite or tied metric (#5438) ---

from digitalmodel.workflows.installation_forecast_report import _metrics_table  # noqa: E402


def _table(ar, persistence, history, **cells):
    methods = {}
    for name, rmse in (('autoregression', ar), ('persistence', persistence),
                       ('history_mean', history)):
        methods[name] = {'rmse': rmse, 'bias': cells.get('bias', 0.1),
                         'correlation': cells.get('correlation', 0.5),
                         'sample_count': cells.get('sample_count', 60)}
    results = {'Sling#5_end_B': {'metrics': {'30': methods}, 'origin_metrics': {}}}
    return _metrics_table(results, {'channels': {'Sling#5_end_B': {'units': 'kN'}}})


def _rows(table):
    return [row for row in table.split('<tr>')[2:]]


@pytest.mark.parametrize('bad', [float('inf'), float('-inf'), True,
                                 np.bool_(False), 'x', 1j])
def test_non_finite_bool_or_text_baseline_reads_not_evaluated(bad):
    table = _table(1.0, bad, 2.0)
    persistence = next(row for row in _rows(table) if '<td>persistence</td>' in row)
    assert 'not evaluated' in persistence
    assert 'inf' not in table and 'nan' not in table and 'True' not in table
    autoregression = next(row for row in _rows(table) if '<td>autoregression</td>' in row)
    assert 'Lower observed RMSE' not in autoregression
    assert autoregression.endswith('<td>not evaluated</td></tr>')


@pytest.mark.parametrize('bad', [None, True, 'many', -1, 2.5, float('nan')])
def test_missing_or_invalid_sample_count_reads_not_evaluated(bad):
    table = _table(1.0, 2.0, 3.0, sample_count=bad)
    assert all('<td>not evaluated</td><td>' in row for row in _rows(table))
    assert 'None' not in table and 'True' not in table


def test_rmse_on_the_best_baseline_is_no_advantage():
    """0.3 against 0.1 + 0.2 is a tie, not a lower error."""
    table = _table(0.3, 0.1 + 0.2, 1.0)
    assert 'No advantage over best naive baseline' in table
    assert 'Lower observed RMSE' not in table


def test_baseline_rows_have_no_empty_comparison_cell():
    table = _table(np.float32(1.5), np.float64(2.0), np.int32(3), sample_count=np.int32(60))
    assert '<td></td>' not in table
    autoregression = next(row for row in _rows(table) if '<td>autoregression</td>' in row)
    assert '<td>1.5</td>' in autoregression and '<td>60</td>' in autoregression
    assert 'Lower observed RMSE' in autoregression
    assert table.count('<td>naive baseline</td>') == 2
