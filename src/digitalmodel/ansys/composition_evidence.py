"""ANSYS MAPDL extraction for verification composition (issue 5281).

Two extractors turn native evidence into the inputs a separate composition
check compares: the complete mesh domain and the ordered shape-checking
settings snapshots bound to the shape summary. Neither judges readiness:
each output carries ``readiness: NOT_EVALUATED``. A pass of either one is a
sub-check, not whole-model qualification. ``shape_settings_from_file`` adds
the original log's digest so the result names the bytes it came from.
"""
import os
import re
from pathlib import Path

import numpy as np

from digitalmodel.common import validate
from digitalmodel.common.source_digest import text_sha256

_SUMMARY = 'SHAPE TESTING SUMMARY'
_STATUS = re.compile(r'ELEMENT SHAPE CHECKING IS ([^\r\n]+)')
# Any line naming shape checking or SHPP, in any case or spacing (for example
# the "Element shape checking is currently inactive" warning).
_MENTION = re.compile(r'shape[\s_-]*check|shpp', re.IGNORECASE)
# Only the statuses in the v261 format fixture (classed format_reproduction in
# tests/ansys/fixtures/pressure-coarse-v261-provenance.json); a line before the
# summary that mentions shape checking in any other form fails closed.
_UPDATES = {
    'ON WITH DEFAULT LIMITS': {'shape_check': 'on', 'limits': 'default'},
    'ALREADY USING DEFAULT LIMITS': {'limits': 'default'},
    'ALREADY ON': {'shape_check': 'on'},
}


def shape_settings_history(log_text):
    """Return complete shape-checking snapshots and the one governing the summary.

    Accepted input: a ``str`` log with exactly one ``SHAPE TESTING SUMMARY``.
    The log is text, so no ``validate`` check applies; every non-``str`` value
    (None, bytes, numbers, NaN, NumPy scalars and arrays, booleans, masked,
    datetime, timedelta, complex) is refused. Every line before the summary
    that mentions shape checking or ``SHPP`` (any case, any spacing) shall be
    an ``ELEMENT SHAPE CHECKING IS`` line with a known status, so a warning
    such as "shape checking is currently inactive" refuses rather than being
    skipped. Partial statuses update the running state, and an event is
    recorded once both ``shape_check`` and ``limits`` are known. The summary
    is governed by the last status line before it, which shall yield a
    complete snapshot. Status lines after the summary do not govern it.
    Events are 1-based log line numbers. Raises ValueError otherwise.
    """
    if not isinstance(log_text, str):
        raise ValueError('MAPDL log must be text')
    lines = log_text.splitlines()
    marks = [i for i, line in enumerate(lines, 1) if _SUMMARY in line]
    if len(marks) != 1 or log_text.count(_SUMMARY) != 1:
        raise ValueError('missing or duplicate shape summary')
    state, history, last = {}, [], None
    for number, line in enumerate(lines[:marks[0]-1], 1):
        match = _STATUS.fullmatch(line.strip())
        if not match:
            if _MENTION.search(line):
                raise ValueError(f'unrecognised shape-checking text at line {number}')
            continue
        update = _UPDATES.get(match.group(1).strip())
        if update is None:
            raise ValueError(f'unrecognised shape-checking status at line {number}')
        state.update(update)
        last = number
        if len(state) == 2:
            history.append({'event': number, 'source': f'MAPDL log line {number}',
                            'values': dict(state)})
    if last is None or not history or history[-1]['event'] != last:
        raise ValueError('settings governing the shape summary are not complete')
    return {'settings_history': history,
            'result': {'event': marks[0], 'settings_event': last},
            'readiness': 'NOT_EVALUATED'}


def shape_settings_from_file(path):
    """Run ``shape_settings_history`` on a log file and bind it to its bytes.

    Accepted input: a nonempty ``str`` or ``os.PathLike`` naming a readable
    regular file of UTF-8 text that ``shape_settings_history`` accepts. The
    file is read once; the same bytes give the result and the ``artifact``
    record (``path``, byte count and SHA-256 with CRLF read as LF, from
    ``common.source_digest.text_sha256``). The digest names the original
    artifact; it does not prove the log came from the governing run.
    Raises ValueError otherwise.
    """
    if isinstance(path, (bytes, bytearray)) or not isinstance(path, (str, os.PathLike)):
        raise ValueError('MAPDL log path must be str or os.PathLike')
    path = os.fsdecode(os.fspath(path))
    if not path:
        raise ValueError('MAPDL log path is empty')
    try:
        raw = Path(path).read_bytes()
        text = raw.decode('utf-8')
    except (OSError, UnicodeDecodeError) as error:
        raise ValueError('MAPDL log is unreadable or not UTF-8 text') from error
    result = shape_settings_history(text)
    result['artifact'] = {'path': path, 'bytes': len(raw),
                          'sha256': text_sha256(raw)}
    return result


def _node_id(name, value):
    validate.positive(name, value)
    if not isinstance(value, (int, np.integer)):
        raise ValueError(f'{name} must be an integer')
    return int(value)


def pressure_mesh_domain(mesh):
    """Return every node and element of a padeye pressure mesh as a domain map.

    Accepted input: a mapping with nonempty ``nodes`` (``id`` a positive
    integer, ``x_mm``/``y_mm`` finite real, checked by
    ``validate.finite_values``) and nonempty ``elements`` whose ``nodes``
    name at least three distinct existing node ids. Output nodes follow id
    order; cells are zero-based indices into them, in element order. No
    node or element is dropped, so a moved edge stays visible to the
    domain comparison. Raises ValueError for any other input.
    """
    try:
        nodes = sorted(mesh['nodes'], key=lambda n: _node_id('node id', n['id']))
        ids = [_node_id('node id', n['id']) for n in nodes]
        if not ids or len(set(ids)) != len(ids):
            raise ValueError('node ids must be nonempty and unique')
        xy = validate.finite_values('node coordinates',
                                    [[n['x_mm'], n['y_mm']] for n in nodes])
        index = {node_id: i for i, node_id in enumerate(ids)}
        cells = []
        for element in mesh['elements']:
            refs = [_node_id('element node', ref) for ref in element['nodes']]
            if len(refs) < 3 or len(set(refs)) != len(refs):
                raise ValueError('element needs three or more distinct nodes')
            cells.append([index[ref] for ref in refs])
        if not cells:
            raise ValueError('mesh has no elements')
    except (KeyError, TypeError, AttributeError) as error:
        raise ValueError('malformed pressure mesh') from error
    return {'unit': 'mm', 'nodes': xy.tolist(), 'cells': cells,
            'readiness': 'NOT_EVALUATED'}
