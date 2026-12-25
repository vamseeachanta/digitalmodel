"""Equivalent-representation inventory for the last two resource contracts (#2129).

Synthetic observations only; no licence checkout, process query or native run.

cylinder_diagnostic_resources: licence query bytes may use LF, CRLF and a UTF-8
BOM (same record); lone CR separators are ambiguous and refuse by name.
cylinder_parent_identities: initial rows may be a list, tuple or one-pass
iterator (same record); two rows for one PID are ambiguous and are never
resolved by order; malformed row containers refuse before any sampling.
"""
from copy import deepcopy

import numpy as np
import pytest

from digitalmodel.ansys.analysis_records import canonical_bytes
from digitalmodel.ansys.cylinder_diagnostic_resources import parse_compatible_license
from tests.ansys.test_cylinder_diagnostic_resources import increment
from tests.ansys.test_cylinder_parent_identity_capture import capture, initial_row

LICENCE = increment('2027.0114') + increment('2017.1031')  # compatible record first
MINIMUM = '2026.0202'


@pytest.mark.parametrize('raw', [
    LICENCE.encode(), LICENCE.replace('\n', '\r\n').encode(),
    b'\xef\xbb\xbf' + LICENCE.replace('\n', '\r\n').encode(),
], ids=['lf', 'crlf', 'bom_crlf'])
def test_licence_line_ending_spellings_give_one_canonical_record(raw):
    result = parse_compatible_license(raw, feature='ansys', minimum_version=MINIMUM)
    expected = {'compatible_available': 1, 'candidate_versions': ['2027.0114'],
                'checkout_performed': False}
    assert canonical_bytes(result) == canonical_bytes(expected)


@pytest.mark.parametrize('raw', [
    LICENCE.replace('\n', '\r').encode(),
    LICENCE.replace('\n', '\r\n', 1).replace('\r\n', '\r', 1).encode(),
    (increment('2027.0114') + '\r').encode(),
], ids=['all_cr', 'one_cr', 'trailing_cr'])
def test_lone_carriage_return_layout_refuses_by_name(raw):
    with pytest.raises(ValueError, match='line separator'):
        parse_compatible_license(raw, feature='ansys', minimum_version=MINIMUM)


@pytest.mark.parametrize('spelling', [list, tuple, iter], ids=['list', 'tuple', 'iterator'])
def test_row_container_spellings_give_one_canonical_record(monkeypatch, spelling):
    rows = [initial_row(1), initial_row(3)]
    tables = dict(initial={1: 0, 3: 0}, final={1: 0, 3: 0, 2: 1, 4: 3}, triggers=[2, 4])
    result, _ = capture(monkeypatch, rows=spelling(deepcopy(rows)), **tables)
    expected, _ = capture(monkeypatch, rows=rows, **tables)
    for record in (result, expected):
        record.pop('started_monotonic_ns')
        record.pop('ended_monotonic_ns')
    assert canonical_bytes(result) == canonical_bytes(expected)
    assert result['selected_pids'] == [2, 4, 1, 3]
    assert [row.get('initial_identity') for row in result['records'][2:]] == rows


@pytest.mark.parametrize('second', [
    dict(initial_row(1), name='other.exe', creation_time='2.0'),
    initial_row(1),
    dict(initial_row(1), pid=True),
    dict(initial_row(1), pid=np.int32(1)),
], ids=['different', 'repeated', 'bool_alias', 'int32_alias'])
@pytest.mark.parametrize('order', ['first', 'last'])
def test_two_rows_for_one_pid_are_ambiguous_in_either_order(monkeypatch, second, order):
    rows = [initial_row(1), second] if order == 'first' else [second, initial_row(1)]
    result, calls = capture(monkeypatch, rows=rows)
    original = result['records'][1]
    assert original['original_row_status'] == 'AMBIGUOUS_INITIAL'
    assert 'initial_identity' not in original
    assert original['post_table']['status'] == 'OBSERVED_AFTER_TABLE'
    assert calls == [2, 2, 1, 1]
    canonical_bytes(result)


@pytest.mark.parametrize('rows', [
    0, 'rows', b'rows', {1: initial_row(1)}, [None], [{}], [[1]],
    [dict(initial_row(1), pid=[1])],
], ids=['int', 'text', 'bytes', 'mapping', 'none_row', 'no_pid', 'list_row', 'list_pid'])
def test_malformed_rows_refuse_before_any_sampling(monkeypatch, rows):
    with pytest.raises(ValueError, match='Invalid identity rows'):
        capture(monkeypatch, rows=rows)


@pytest.mark.parametrize('pid', [True, np.int32(1), np.int64(1), 1.0])
def test_single_non_int_pid_row_stays_explicitly_invalid(monkeypatch, pid):
    result, _ = capture(monkeypatch, rows=[dict(initial_row(1), pid=pid)])
    assert result['records'][1]['original_row_status'] == 'INVALID_FIELDS'
    canonical_bytes(result)


@pytest.mark.parametrize('pid', [float('nan'), None, 'one'])
def test_unmatched_pid_row_leaves_pid_unobserved(monkeypatch, pid):
    result, _ = capture(monkeypatch, rows=[dict(initial_row(1), pid=pid)])
    assert result['records'][1]['original_row_status'] == 'UNOBSERVED_INITIAL'
