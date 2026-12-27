import json

import pytest
from pypdf import PdfReader

from digitalmodel.workflows.installation_replay_diagnostic import render_diagnostic
import digitalmodel.workflows.installation_replay_diagnostic as diagnostic


def evidence(tmp_path, count=3):
    root = tmp_path / 'pilot'
    root.mkdir()
    lineage = dict(status='failed', error='Fresh metrics exceed explicit comparison tolerances',
                   simulation_disposition='retained_if_created_for_diagnosis',
                   manifest=dict(case_index=97, code={'git_revision': 'a' * 40},
                                 inputs={'reference_summary': {'path': '../reports/reference.json', 'sha256': 'b' * 64}},
                                 runtime={'solver_version': '11.6c'},
                                 comparison={'absolute_tolerance': 1e-6, 'relative_tolerance': 1e-5}),
                   stages=[{'stage': 'fresh_solve_and_extraction_completed'}])
    summary = dict(engineering_acceptance='NOT EVALUATED', cases=[dict(
        index=97, hs_m=2, tp_s=10, seed=123, heading_degrees=180, status='VERIFIED', run_dir='studies/pilot-097/run',
        channels={'sling': dict(units='kN', variable='Effective tension')})])
    rows = [dict(channel='sling', metric='maximum', actual=12, reference=10,
                 absolute_difference=2, tolerance=.000101, passed=False) for _ in range(count)]
    for i, row in enumerate(rows): row['metric'] = f'events.duration_{i}_s'
    comparison = dict(passed=False, settings=lineage['manifest']['comparison'], metrics=rows)
    for name, value in [('lineage', lineage), ('summary', summary), ('comparison', comparison)]:
        (root / f'{name}.json').write_text(json.dumps(value))
    return [root / f'{name}.json' for name in ['lineage', 'summary', 'comparison']]


def test_failed_diagnostic_lists_every_failure_but_pdf_is_bounded(tmp_path):
    paths = evidence(tmp_path, 121)
    before = [p.read_bytes() for p in paths]
    result = render_diagnostic(*paths, tmp_path / 'diagnostic')
    html = result['html'].read_text(encoding='utf-8')
    assert '121 of 121' in html and 'FAILED numerical reproduction' in html
    assert all(f'events.duration_{i}_s' in html for i in range(121))
    reader = PdfReader(result['pdf'])
    assert 1 <= len(reader.pages) <= 4
    text = '\n'.join(page.extract_text() for page in reader.pages)
    assert 'NOT EVALUATED' in text and '121 of 121' in text
    # The PDF states the same method as the HTML: rows are checked, not rewritten.
    flat = ' '.join(text.split())
    assert 'no comparison recomputed' not in flat
    assert 'Each saved row was checked against the pinned rule before rendering' in flat
    assert 'retained_if_created_for_diagnosis' in html
    assert 'href="../pilot/comparison.json"' in html
    assert [p.read_bytes() for p in paths] == before
    assert 'reference.json' in text and 'b' * 64 in text
    assert 'pilot-097' in text
    receipt = json.loads((result['html'].parent / 'render-receipt.json').read_bytes())
    assert receipt['status'] == 'COMPLETED'
    assert not (result['html'].parent / '.incomplete').exists()


def test_mixed_verdicts_include_only_failed_rows(tmp_path):
    paths = evidence(tmp_path, 313)
    data = json.loads(paths[2].read_bytes())
    for row in data['metrics'][121:]: row.update(actual=10, absolute_difference=0, passed=True)
    paths[2].write_text(json.dumps(data))
    result = render_diagnostic(*paths, tmp_path / 'diagnostic')
    text = result['html'].read_text(encoding='utf-8')
    assert '121 of 313' in text
    assert text.count('<td>events.duration_') == 121
    assert 'events.duration_121_s' not in text


def test_pdf_ranking_selects_exact_largest_normalized_twelve(tmp_path):
    paths = evidence(tmp_path, 15)
    data = json.loads(paths[2].read_bytes())
    for i, row in enumerate(data['metrics']):
        # A smaller reference gives a smaller pinned tolerance, so a larger normalized exceedance.
        reference = 1000 * (15 - i)
        row.update(reference=reference, actual=reference + 2, absolute_difference=2,
                   tolerance=1e-6 + 1e-5 * reference)
    paths[2].write_text(json.dumps(data))
    result = render_diagnostic(*paths, tmp_path / 'diagnostic')
    text = '\n'.join(p.extract_text() for p in PdfReader(result['pdf']).pages)
    expected = [f'events.duration_{i}_s' for i in range(14, 2, -1)]
    assert all(name in text for name in expected)
    assert [text.index(name) for name in expected] == sorted(text.index(name) for name in expected)
    assert 'events.duration_2_s' not in text


@pytest.mark.parametrize('failure', ['pdf', 'source_changed'])
def test_failed_render_retains_incomplete_marker_without_completed_receipt(tmp_path, monkeypatch, failure):
    paths = evidence(tmp_path)
    original = diagnostic._pdf
    def broken(*args):
        if failure == 'pdf': raise RuntimeError('PDF failed')
        original(*args)
        paths[2].write_text(paths[2].read_text() + ' ')
    monkeypatch.setattr(diagnostic, '_pdf', broken)
    out = tmp_path / 'diagnostic'
    with pytest.raises((ValueError, RuntimeError)):
        render_diagnostic(*paths, out)
    assert (out / '.incomplete').exists()
    assert not (out / 'render-receipt.json').exists()


@pytest.mark.parametrize('defect', ['success', 'empty', 'nonfinite', 'case', 'settings', 'passed', 'acceptance', 'channel', 'negative'])
def test_inconsistent_evidence_fails_before_creating_outputs(tmp_path, defect):
    paths = evidence(tmp_path)
    which = 0 if defect == 'success' else 1 if defect in {'case', 'acceptance'} else 2
    data = json.loads(paths[which].read_bytes())
    if defect == 'success': data['status'] = 'completed'
    if defect == 'case': data['cases'][0]['index'] = 98
    if defect == 'empty': data['metrics'] = []
    if defect == 'nonfinite': data['metrics'][0]['actual'] = float('nan')
    if defect == 'settings': data['settings']['relative_tolerance'] = .1
    if defect == 'passed': data['passed'] = True
    if defect == 'acceptance': data['engineering_acceptance'] = 'ACCEPTED'
    if defect == 'channel': data['metrics'][0]['channel'] = 'unknown'
    if defect == 'negative': data['metrics'][0]['tolerance'] = -1
    paths[which].write_text(json.dumps(data))
    with pytest.raises(ValueError): render_diagnostic(*paths, tmp_path / 'diagnostic')
    assert not (tmp_path / 'diagnostic').exists()


def test_output_inside_pilot_is_rejected(tmp_path):
    paths = evidence(tmp_path)
    with pytest.raises(ValueError): render_diagnostic(*paths, paths[0].parent / 'diagnostic')
    assert not (paths[0].parent / 'diagnostic').exists()


def _set_settings(paths, settings):
    for which in (0, 2):
        data = json.loads(paths[which].read_bytes())
        target = data['manifest'] if which == 0 else data
        target['comparison' if which == 0 else 'settings'] = settings
        paths[which].write_text(json.dumps(data))


@pytest.mark.parametrize('defect', ['passed_over_tolerance', 'failed_within_tolerance', 'difference', 'tolerance'])
def test_row_verdict_must_match_its_saved_numbers_and_pinned_rule(tmp_path, defect):
    paths = evidence(tmp_path)
    data = json.loads(paths[2].read_bytes())
    row = data['metrics'][0]
    changes = {'passed_over_tolerance': dict(passed=True),
               'failed_within_tolerance': dict(actual=10, absolute_difference=0),
               'difference': dict(absolute_difference=3), 'tolerance': dict(tolerance=.5)}
    row.update(changes[defect])
    paths[2].write_text(json.dumps(data))
    with pytest.raises(ValueError, match='row 0'):
        render_diagnostic(*paths, tmp_path / 'diagnostic')
    assert not (tmp_path / 'diagnostic').exists()


@pytest.mark.parametrize('bad', [True, None, '0.1', float('nan'), -1e-6, [1e-6]])
@pytest.mark.parametrize('key', ['absolute_tolerance', 'relative_tolerance'])
def test_pinned_tolerance_settings_must_be_finite_nonnegative_numbers(tmp_path, key, bad):
    paths = evidence(tmp_path)
    settings = {'absolute_tolerance': 1e-6, 'relative_tolerance': 1e-5}
    settings[key] = bad
    _set_settings(paths, settings)
    with pytest.raises((TypeError, ValueError)):
        render_diagnostic(*paths, tmp_path / 'diagnostic')
    assert not (tmp_path / 'diagnostic').exists()


def test_missing_pinned_settings_are_refused(tmp_path):
    paths = evidence(tmp_path)
    _set_settings(paths, None)
    with pytest.raises(ValueError, match='Pinned tolerance settings'):
        render_diagnostic(*paths, tmp_path / 'diagnostic')
    assert not (tmp_path / 'diagnostic').exists()


def test_difference_on_the_tolerance_edge_counts_as_passed(tmp_path):
    # 0.1 + 0.2 - 0.2 is 0.10000000000000003 in binary; on the 0.1 edge it is within tolerance.
    paths = evidence(tmp_path, 2)
    _set_settings(paths, {'absolute_tolerance': 0.1, 'relative_tolerance': 0})
    data = json.loads(paths[2].read_bytes())
    edge = dict(actual=0.1 + 0.2, reference=0.2, absolute_difference=abs(0.1 + 0.2 - 0.2), tolerance=0.1)
    data['metrics'][0].update(edge, passed=False)
    data['metrics'][1].update(tolerance=0.1)
    paths[2].write_text(json.dumps(data))
    with pytest.raises(ValueError, match='row 0'):
        render_diagnostic(*paths, tmp_path / 'diagnostic')
    data['metrics'][0]['passed'] = True
    paths[2].write_text(json.dumps(data))
    html = render_diagnostic(*paths, tmp_path / 'diagnostic')['html'].read_text(encoding='utf-8')
    assert '1 of 2' in html


def _failed_row_cells(html, metric):
    row = html.split(f'<td>{metric}</td>')[1].split('</tr>')[0]
    return [cell.split('</td>')[0] for cell in row.split('<td>')[1:]]


def test_failed_difference_just_over_tolerance_shows_more_digits_5438(tmp_path):
    # Difference 1.000000002 against tolerance 1.0 fails (outside rel_tol 1e-9); at 9
    # significant digits both read "1" beside FAILED.
    paths = evidence(tmp_path, 1)
    _set_settings(paths, {'absolute_tolerance': 1.0, 'relative_tolerance': 0})
    data = json.loads(paths[2].read_bytes())
    actual = 11.000000002
    data['metrics'][0].update(actual=actual, reference=10, absolute_difference=abs(actual - 10),
                              tolerance=1.0, passed=False)
    paths[2].write_text(json.dumps(data))
    result = render_diagnostic(*paths, tmp_path / 'diagnostic')
    unit, reference, fresh, difference, tolerance = _failed_row_cells(
        result['html'].read_text(encoding='utf-8'), 'events.duration_0_s')
    assert difference != tolerance and tolerance == '1'
    assert float(difference) > float(tolerance)
    pdf = ' '.join('\n'.join(p.extract_text() for p in PdfReader(result['pdf']).pages).split())
    assert difference in pdf


def test_fresh_and_reference_that_differ_never_print_equal_5438(tmp_path):
    paths = evidence(tmp_path, 1)
    _set_settings(paths, {'absolute_tolerance': 1e-9, 'relative_tolerance': 0})
    data = json.loads(paths[2].read_bytes())
    actual = 1e6 + 2e-6
    data['metrics'][0].update(actual=actual, reference=1e6, absolute_difference=abs(actual - 1e6),
                              tolerance=1e-9, passed=False)
    paths[2].write_text(json.dumps(data))
    html = render_diagnostic(*paths, tmp_path / 'diagnostic')['html'].read_text(encoding='utf-8')
    unit, reference, fresh, difference, tolerance = _failed_row_cells(html, 'events.duration_0_s')
    assert reference == '1000000' and fresh != reference and float(fresh) == actual


@pytest.mark.parametrize('bad', [None, float('nan'), float('inf'), True, '', [2]])
def test_missing_context_value_reads_not_recorded_5438(tmp_path, bad):
    paths = evidence(tmp_path, 1)
    data = json.loads(paths[1].read_bytes())
    case = data['cases'][0]
    case.update(hs_m=bad, tp_s=bad, seed=bad, heading_degrees=bad, settings={'buildup_s': bad})
    paths[1].write_text(json.dumps(data))
    result = render_diagnostic(*paths, tmp_path / 'diagnostic')
    html = result['html'].read_text(encoding='utf-8')
    context = html.split('<h2>1.')[1].split('</table>')[0]
    for label in ('Hs (m)', 'Tp (s)', 'Random seed', 'Heading (deg)', 'buildup_s'):
        assert f'<th>{label}</th><td>Not recorded</td>' in context, label
    for word in ('None', 'nan', 'inf', 'True', '[2]', '<td></td>'):
        assert word not in context
    pdf = '\n'.join(p.extract_text() for p in PdfReader(result['pdf']).pages)
    assert 'Hs (m) Not recorded' in ' '.join(pdf.split())


def test_numpy_and_integer_context_values_print_as_numbers_5438(tmp_path):
    paths = evidence(tmp_path, 1)
    html = render_diagnostic(*paths, tmp_path / 'diagnostic')['html'].read_text(encoding='utf-8')
    assert '<th>Hs (m)</th><td>2</td>' in html and '<th>Random seed</th><td>123</td>' in html
    import numpy as np
    assert diagnostic._shown(np.int32(7)) == '7' and diagnostic._shown(np.float64(2.5)) == '2.5'
    assert diagnostic._shown(np.bool_(True)) == 'Not recorded'


WAVE_REFERENCE = {'WaveDirection': 180, 'WaveOrigin': [2, -3], 'WaveTimeOrigin': 4}
WAVE_LABELS = ('Wave direction (deg)', 'Wave origin x (m)', 'Wave origin y (m)', 'Wave time origin (s)')


def _with_case_settings(paths, settings):
    data = json.loads(paths[1].read_bytes())
    data['cases'][0]['settings'] = settings
    paths[1].write_text(json.dumps(data))


def test_saved_wave_reference_fields_show_in_html_and_pdf_8464(tmp_path):
    # installation_seastates saves a validated wave_reference dict; each field is shown.
    paths = evidence(tmp_path, 1)
    _with_case_settings(paths, {'wave_reference': WAVE_REFERENCE})
    result = render_diagnostic(*paths, tmp_path / 'diagnostic')
    context = result['html'].read_text(encoding='utf-8').split('<h2>1.')[1].split('</table>')[0]
    for label, value in zip(WAVE_LABELS, ('180', '2', '-3', '4')):
        assert f'<th>{label}</th><td>{value}</td>' in context, label
    assert 'Not recorded' not in context.split('<th>Wave direction')[1]
    assert '<th>wave_reference</th>' not in context
    pdf = ' '.join('\n'.join(p.extract_text() for p in PdfReader(result['pdf']).pages).split())
    for label, value in zip(WAVE_LABELS, ('180', '2', '-3', '4')):
        assert f'{label} {value}' in pdf, label


@pytest.mark.parametrize('bad', [None, float('nan'), True, '180', '', [1], {'x': 1}])
def test_unusable_wave_reference_field_reads_not_recorded_8464(tmp_path, bad):
    paths = evidence(tmp_path, 1)
    _with_case_settings(paths, {'wave_reference': {'WaveDirection': bad, 'WaveOrigin': [bad, 5], 'WaveTimeOrigin': 4}})
    context = render_diagnostic(*paths, tmp_path / 'diagnostic')['html'].read_text(
        encoding='utf-8').split('<h2>1.')[1].split('</table>')[0]
    assert '<th>Wave direction (deg)</th><td>Not recorded</td>' in context
    assert '<th>Wave origin x (m)</th><td>Not recorded</td>' in context
    assert '<th>Wave origin y (m)</th><td>5</td>' in context
    assert '<th>Wave time origin (s)</th><td>4</td>' in context


@pytest.mark.parametrize('reference', [None, 'east', [180], {}, {'WaveOrigin': [1]}, {'WaveOrigin': 'qz'}])
def test_malformed_or_missing_wave_reference_reads_not_recorded_8464(tmp_path, reference):
    paths = evidence(tmp_path, 1)
    _with_case_settings(paths, {'wave_reference': reference})
    context = render_diagnostic(*paths, tmp_path / 'diagnostic')['html'].read_text(
        encoding='utf-8').split('<h2>1.')[1].split('</table>')[0]
    for label in WAVE_LABELS:
        assert f'<th>{label}</th><td>Not recorded</td>' in context, label
    for word in ('east', 'None', '[180]', '{', 'qz'):
        assert word not in context


def test_wave_reference_numpy_values_are_numbers_8464():
    import numpy as np
    rows = dict(diagnostic._wave_reference_rows({'WaveDirection': np.int64(90), 'WaveOrigin': np.array([np.float32(1.5), np.nan]),
                                                 'WaveTimeOrigin': np.timedelta64(4)}))
    assert rows == {'Wave direction (deg)': '90', 'Wave origin x (m)': '1.5', 'Wave origin y (m)': 'Not recorded',
                    'Wave time origin (s)': 'Not recorded'}


def test_unequal_saved_integers_beyond_float_precision_print_unequal_8464(tmp_path):
    # 2**53 + 1 = 9007199254740993 has no float; float() of it is 2**53 = 9007199254740992.
    from digitalmodel.workflows.installation_replay import compare_metrics
    fresh = {'channels': {'sling': dict(units='kN', minimum=0, maximum=9007199254740993)}}
    saved = {'channels': {'sling': dict(units='kN', minimum=0, maximum=9007199254740992)}}
    settings = {'absolute_tolerance': 0, 'relative_tolerance': 0}
    comparison = compare_metrics(fresh, saved, settings)
    row = [r for r in comparison['metrics'] if r['metric'] == 'maximum'][0]
    assert row['absolute_difference'] == 1 and row['passed'] is False
    paths = evidence(tmp_path, 1)
    _set_settings(paths, settings)
    data = json.loads(paths[2].read_bytes())
    data['metrics'] = comparison['metrics']
    paths[2].write_text(json.dumps(data))
    result = render_diagnostic(*paths, tmp_path / 'diagnostic')
    unit, reference, fresh_cell, difference, tolerance = _failed_row_cells(
        result['html'].read_text(encoding='utf-8'), 'maximum')
    assert (reference, fresh_cell, difference, tolerance) == ('9007199254740992', '9007199254740993', '1', '0')
    # The narrow PDF column wraps a 16-digit cell, so compare without whitespace: reference then fresh.
    pdf = ''.join(''.join(p.extract_text() for p in PdfReader(result['pdf']).pages).split())
    assert 'kN9007199254740992900719925474099310' in pdf


def test_distinct_domain_and_exact_fallback_8464():
    import datetime
    import numpy as np
    assert diagnostic._distinct(np.int64(2**53 + 1), np.int64(2**53)) == ('9007199254740993', '9007199254740992')
    assert diagnostic._distinct(2**53 + 1, float(2**53)) == ('9007199254740993', '9007199254740992.0')
    assert diagnostic._distinct(0.1, 0.1) == ('0.1', '0.1')
    for bad in (True, np.bool_(False), None, float('nan'), float('inf'), '1', np.timedelta64(1),
                datetime.timedelta(1), datetime.datetime(2026, 1, 1), 1j, np.ma.masked):
        with pytest.raises((TypeError, ValueError)):
            diagnostic._distinct(bad, 1)
        with pytest.raises((TypeError, ValueError)):
            diagnostic._distinct(1, bad)
