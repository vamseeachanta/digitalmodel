# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Equivalent forwarded-child spellings in the forwarder resource contract.

Contract (cylinder_forwarder_resources.observe_forwarder, unchanged here):
* the declared alias must equal the PE target after PureWindowsPath spelling,
  so "/" and "\\" separators are one relation; letter case is not normalized;
* the child image may be observed as the alias or as the resolved target, in
  either separator spelling, and nothing else;
* the child must name the launcher as its parent, carry the launcher argv tail
  unchanged, and match the resolved path and image digest read for the alias.

Immediate consumer: cylinder_diagnostic_snapshot_v2._forwarders turns a refusal
into reason code invalid_forwarder and drops the launcher row. The emitted
record must pass analysis_records.canonical_bytes. Paths, PIDs, creation times
and digests are synthetic identifiers, not measurements or acceptance limits.
"""
from copy import deepcopy

import pytest

from digitalmodel.ansys import cylinder_diagnostic_snapshot_v2 as snapshot
from digitalmodel.ansys.analysis_records import canonical_bytes
from digitalmodel.ansys.cylinder_forwarder_resources import observe_forwarder
from tests.ansys.test_cylinder_forwarder_resources import pe

LAUNCHER = 'C:\\synthetic\\launcher.exe'
LITERAL = 'C:/synthetic/alias/python.exe'
ALIAS = 'C:\\synthetic\\alias\\python.exe'
RESOLVED = 'C:\\synthetic\\version\\python.exe'
IMAGE = 'b' * 64


class Cache:
    """Declared reads keyed by exact path; an unlisted path is not readable."""

    def __init__(self, resolved_sha=IMAGE, junction=True):
        alias = dict(alias_identity={'junction_path': 'C:\\synthetic\\alias'}
                     if junction else None, resolved_path=RESOLVED, sha256=IMAGE)
        self.rows = {LAUNCHER: (pe(target=LITERAL.encode()), {}), ALIAS: (b'image', alias),
                     RESOLVED: (b'image', dict(alias, sha256=resolved_sha))}

    def read(self, path, **kwargs):
        if path not in self.rows:
            raise ValueError('undeclared path')
        return deepcopy(self.rows[path])


def launch(child_path=ALIAS, declared=ALIAS):
    parent = dict(pid=1, creation_time='1', executable_path=LAUNCHER,
                  executable_sha256='a' * 64, argv=[LAUNCHER, 'run.py', '--case', 'x'])
    child = dict(pid=2, parent_pid=1, creation_time='2', executable_path=child_path,
                 executable_resolved_path=RESOLVED, executable_sha256=IMAGE,
                 argv=[child_path, 'run.py', '--case', 'x'])
    return dict(parent_pid=1, child_pid=2, declared_target_alias=declared), {1: parent, 2: child}


CHILD_FORMS = [ALIAS, ALIAS.replace('\\', '/'), RESOLVED, RESOLVED.replace('\\', '/')]


@pytest.mark.parametrize('child_path', CHILD_FORMS,
                         ids=['alias', 'alias-slash', 'resolved', 'resolved-slash'])
@pytest.mark.parametrize('declared', [ALIAS, LITERAL], ids=['declared-back', 'declared-slash'])
def test_valid_spellings_clear_and_keep_raw_observations(child_path, declared):
    """Each of 4 child spellings x 2 declared spellings gives one record.

    The record keeps the PE literal byte-for-byte (forward slashes), states the
    alias in backslash form and leaves the input rows untouched.
    """
    candidate, rows = launch(child_path, declared)
    before = deepcopy((candidate, rows))
    record = observe_forwarder(candidate, rows, Cache())
    assert (candidate, rows) == before
    assert record['embedded_target_literal'] == LITERAL
    assert record['target_alias_path'] == ALIAS
    assert record['resolved_target_path'] == RESOLVED
    assert (record['parent_pid'], record['child_pid']) == (1, 2)
    assert rows[2]['executable_path'] == child_path
    canonical_bytes(record)


def mutate(fault):
    candidate, rows = launch()
    child = rows[2]
    if fault == 'cross-root image':
        child['executable_path'] = 'C:\\elsewhere\\alias\\python.exe'
    elif fault == 'sibling image':
        child['executable_path'] = 'C:\\synthetic\\other\\python.exe'
    elif fault == 'case spelling':
        child['executable_path'] = ALIAS.upper()
    elif fault == 'declared case':
        candidate['declared_target_alias'] = ALIAS.lower()
    elif fault == 'declared other':
        candidate['declared_target_alias'] = RESOLVED
    elif fault == 'unpaired parent':
        child['parent_pid'] = 3
    elif fault == 'argv tail':
        child['argv'] = [ALIAS, 'run.py', '--case', 'y']
    elif fault == 'argv order':
        child['argv'] = [ALIAS, '--case', 'x', 'run.py']
    elif fault == 'resolved path':
        child['executable_resolved_path'] = ALIAS
    elif fault == 'image digest':
        child['executable_sha256'] = 'c' * 64
    return candidate, rows


FAULTS = ['cross-root image', 'sibling image', 'case spelling', 'declared case',
          'declared other', 'unpaired parent', 'argv tail', 'argv order',
          'resolved path', 'image digest']


@pytest.mark.parametrize('fault', FAULTS)
def test_unlisted_or_unpaired_identity_refuses(fault):
    """Only the listed spellings are equivalent; case is an unobserved identity."""
    candidate, rows = mutate(fault)
    with pytest.raises(ValueError):
        observe_forwarder(candidate, rows, Cache())


@pytest.mark.parametrize('cache', [Cache(resolved_sha='c' * 64), Cache(junction=False)],
                         ids=['alias-resolved-bytes-differ', 'no-junction'])
def test_valid_spelling_cannot_cover_an_incomplete_alias_relation(cache):
    candidate, rows = launch(RESOLVED.replace('\\', '/'))
    with pytest.raises(ValueError):
        observe_forwarder(candidate, rows, cache)


@pytest.mark.parametrize('fault', [None] + FAULTS)
def test_snapshot_consumer_records_or_refuses_each_variant(fault):
    """Collector-to-consumer path: a record on success, invalid_forwarder on refusal."""
    candidate, rows = mutate(fault) if fault else launch(RESOLVED)
    errors = {}
    records = snapshot._forwarders([candidate], rows, Cache(), errors)
    if fault is None:
        assert len(records) == 1 and errors == {} and set(rows) == {1, 2}
        canonical_bytes(records)
    else:
        assert records == [] and set(rows) == {2}
        assert errors == {1: dict(pid=1, reason_code='invalid_forwarder')}
        canonical_bytes(errors[1])
