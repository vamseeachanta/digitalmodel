"""Equivalent storage-declaration spellings for cumulative_storage (issue 2129).

Contract inventory (repository contract, not an engineering limit):
cylinder_pressure_resources._checked_path accepts one declared path in any
spelling that names the same directory entry without a redirect: absolute or
relative to the current directory, ``str`` or ``Path``, with ``.`` segments, a
trailing separator, or a ``..`` segment that does not follow a redirect. The
derived accounting uses declaration labels only, so every equivalent spelling
gives identical canonical bytes; the caller retains its raw spellings.
Refused: overlapping or case-colliding declarations under any spelling, a
``..`` segment whose physical target differs from its lexical one, and
non-path or empty values. The byte counts come from the shared fixture.
"""
from datetime import datetime, timedelta
import os

import numpy as np
import pytest

from digitalmodel.ansys.analysis_records import canonical_bytes
from tests.ansys.test_cylinder_pressure_resources import module, storage

FREE = 4 * 1024 ** 3


def account(args, **extra):
    return module().cumulative_storage(*args, free_bytes=FREE, **extra)


@pytest.mark.parametrize('spelling', ['relative', 'dot', 'parent', 'trailing', 'text'])
def test_equivalent_spellings_give_identical_canonical_accounting(tmp_path, monkeypatch, spelling):
    args = list(storage(tmp_path))
    expected = canonical_bytes(account(args))
    monkeypatch.chdir(tmp_path)
    original, claim, output = args[0], args[1], args[2]
    if spelling == 'relative':
        args[:3] = ['original', 'claim', os.path.join('.', 'output')]
    elif spelling == 'dot':
        args[0] = os.path.join(str(original), '.', '')
    elif spelling == 'parent':
        args[2] = os.path.join(str(original), '..', 'output')
    elif spelling == 'trailing':
        args[2] = str(output) + os.sep
    else:
        args[1], args[3] = str(claim), [str(path) for path in args[3]]
    result = account(args)
    assert result['status'] == 'PASS' and result['total_bytes'] == 10174192 + 10
    assert canonical_bytes(result) == expected


def test_sibling_prefix_is_not_an_overlap(tmp_path):
    args = list(storage(tmp_path))
    sibling = tmp_path / 'original2'
    sibling.mkdir()
    (sibling / 'x').write_bytes(b'1')
    args[2] = sibling
    assert account(args)['total_bytes'] == 10174192 + 1 + 1 + 2 + 4


@pytest.mark.parametrize('alias', ['self_dot', 'parent_back', 'nested', 'case'])
def test_overlapping_aliases_refuse(tmp_path, alias):
    args = list(storage(tmp_path))
    original, output = args[0], args[2]
    extra = {}
    if alias == 'self_dot':
        args[2] = os.path.join(str(original), '.')
    elif alias == 'parent_back':
        args[2] = os.path.join(str(output), '..', 'original')
    elif alias == 'nested':
        (output / 'ledger').write_bytes(b'1')
        args[3] = [os.path.join(str(tmp_path), '.', 'output', 'ledger')]
    else:
        twin = tmp_path / 'OUTPUT'
        try:
            twin.mkdir()
        except FileExistsError:
            pytest.skip('case-insensitive filesystem already aliases the twin')
        extra = dict(prior_capture_roots=[twin])
    with pytest.raises(ValueError, match='overlapping'):
        account(args, **extra)


@pytest.mark.parametrize('target', ['missing', 'different'])
def test_parent_segment_after_redirect_refuses(tmp_path, target):
    args = list(storage(tmp_path))
    deep = tmp_path / 'elsewhere' / 'deep'
    deep.mkdir(parents=True)
    if target == 'different':
        (tmp_path / 'elsewhere' / 'output').mkdir()
    link = tmp_path / 'redirect'
    try:
        link.symlink_to(deep, target_is_directory=True)
    except OSError:
        pytest.skip('OS does not grant synthetic symlink creation')
    args[2] = os.path.join(str(link), '..', 'output')
    with pytest.raises(ValueError):
        account(args)


BAD = ['', None, True, np.bool_(True), 3, np.int32(3), float('nan'), 1 + 2j,
       b'output', datetime(2026, 1, 1), timedelta(1), 'out\0put']


@pytest.mark.parametrize('position', [0, 1, 2, 3, 4])
@pytest.mark.parametrize('value', BAD, ids=repr)
def test_malformed_declarations_refuse_for_every_input(tmp_path, monkeypatch, position, value):
    args = list(storage(tmp_path))
    monkeypatch.chdir(tmp_path / 'output')
    args[position] = [value] if position == 3 else value
    with pytest.raises(ValueError):
        account(args)
