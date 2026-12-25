"""Equivalent input spellings for the diagnostic-resource and parent-identity contracts.

Synthetic observations only: no licence checkout, host query or native run.
Permitted equivalences: licence bytes with LF, CRLF or a UTF-8 BOM; decimal
text with or without trailing zeros; any mapping as the inherited environment;
parent-identity triggers as list, tuple, set or with repeats.  Process
identifiers must be exact Python int; aliases such as True for PID 1, NumPy
integers and floats are refused before any process is sampled.
"""
import copy
from types import MappingProxyType, SimpleNamespace

import numpy as np
import pytest

from digitalmodel.ansys import cylinder_parent_identities as identities
from digitalmodel.ansys.analysis_records import canonical_bytes
from digitalmodel.ansys.cylinder_diagnostic_resources import (
    parse_compatible_license, validate_capacity, validate_environment,
)

ENVIRONMENT = {'ANSYS261_PRODUCT': 'ansys', 'ANS_CONSEC': 'YES'}


def increment(version, used=0):
    return (f'Feature "ansys" v{version}, vendor: ansyslmd, expiry: permanent(no expiration date) '
            f'(Total of 1 license issued;  Total of {used} floating non-reserved licenses in use)\n'
            f'    (Total of 0 users queued;  Total of 0 licenses reserved)\n')


@pytest.mark.parametrize('spell', [
    lambda text: text.replace('\n', '\r\n').encode(),
    lambda text: b'\xef\xbb\xbf' + text.encode(),
    lambda text: b'\xef\xbb\xbf' + text.replace('\n', '\r\n').encode(),
])
def test_licence_line_ending_and_bom_spellings_are_equivalent(spell):
    text = increment('2027.0114') + increment('2027.0114', used=1) + increment('2017.1031')
    plain = parse_compatible_license(text.encode(), feature='ansys', minimum_version='2026.0202')
    assert plain == {'compatible_available': 1, 'candidate_versions': ['2027.0114'],
                     'checkout_performed': False}
    assert parse_compatible_license(spell(text), feature='ansys',
                                    minimum_version='2026.0202') == plain


def samples(interval='1', cpu='90'):
    return {'samples': [dict(observed_at=str(1001 + index), interval_seconds=interval,
                             logical_processors=64, cpu_percent=cpu,
                             available_memory_bytes=8 * 1024 ** 3) for index in range(5)]}


@pytest.mark.parametrize('interval,cpu', [('1.0', '90.00'), ('1.000', '90.0')])
def test_capacity_trailing_zero_spellings_are_equivalent(interval, cpu):
    plain = validate_capacity(samples(), now='1006')
    assert plain['minimum_idle_core_equivalents'] == '6.4'
    assert validate_capacity(samples(interval, cpu), now='1006') == plain


@pytest.mark.parametrize('field,value', [
    ('cpu_percent', 90), ('cpu_percent', np.float64(90)), ('cpu_percent', '9e1'),
    ('cpu_percent', '+90'), ('cpu_percent', ' 90'), ('cpu_percent', None),
    ('logical_processors', np.int32(64)), ('logical_processors', 64.0),
    ('available_memory_bytes', np.int64(8 * 1024 ** 3)),
])
def test_capacity_refuses_non_text_or_non_int_spellings(field, value):
    observation = samples()
    observation['samples'][0][field] = value
    with pytest.raises(ValueError):
        validate_capacity(observation, now='1006')


def test_environment_accepts_any_mapping_without_copying_unrelated_values():
    inherited = MappingProxyType({**ENVIRONMENT, 'UNRELATED': 'kept'})
    assert validate_environment({'launch_environment': dict(ENVIRONMENT)}, inherited) == ENVIRONMENT


def _process(pid):
    return SimpleNamespace(pid=pid, create_time=lambda: 1.0, name=lambda: 'worker.exe',
                           _proc=SimpleNamespace(exe=lambda: 'C:/worker.exe'))


def _capture(monkeypatch, triggers, initial=None, final=None):
    calls = []
    monkeypatch.setattr(identities.psutil, 'Process', lambda pid: calls.append(pid) or _process(pid))
    monkeypatch.setattr(identities.time, 'monotonic_ns', lambda: 7)
    rows = [dict(pid=1, parent_pid=0, creation_time='1.0', name='parent.exe',
                 executable_path='C:/parent.exe')]
    record = identities.capture_parent_identities(
        {1: 0} if initial is None else initial, {1: 0, 2: 1} if final is None else final,
        rows, triggers)
    return record, calls


@pytest.mark.parametrize('triggers', [(2,), {2}, [2, 2], iter([2])])
def test_trigger_container_spellings_give_identical_canonical_record(monkeypatch, triggers):
    plain, _ = _capture(monkeypatch, [2])
    assert plain['selected_pids'] == [2, 1]
    record, _ = _capture(monkeypatch, triggers)
    assert canonical_bytes(record) == canonical_bytes(plain)


@pytest.mark.parametrize('triggers,initial,final', [
    ([True], None, None), ([2, True], None, None), ([np.int64(2)], None, None),
    ([np.int32(2)], None, None), ([2.0], None, None), ([-1], None, None),
    ([2 ** 32], None, None), ([None], None, None), ('2', None, None),
    ([2], {True: 0}, None), ([2], None, {1: 0, 2: True}),
    ([2], None, {1: 0, np.int64(2): 1}), ([2], [(1, 0)], None),
])
def test_ambiguous_or_aliased_identifiers_refuse_before_sampling(
        monkeypatch, triggers, initial, final):
    calls = []
    monkeypatch.setattr(identities.psutil, 'Process', lambda pid: calls.append(pid))
    with pytest.raises(ValueError, match='identifier'):
        identities.capture_parent_identities(
            {1: 0} if initial is None else initial, {1: 0, 2: 1} if final is None else final,
            [], copy.copy(triggers))
    assert calls == []


def test_identifier_range_edges_are_accepted(monkeypatch):
    top = 2 ** 32 - 1
    record, calls = _capture(monkeypatch, [top], final={1: 0, top: 1})
    assert record['selected_pids'] == [top, 1] and calls == [top, top, 1, 1]
