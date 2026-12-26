"""OrcaFlex extraction for verification composition (issue 5281).

``orcaflex_line_domain`` binds one OrcaFlex line's sections to the line types
and units the model defines and returns the node arc lengths the solver
meshes. OrcaFlex sets each section's segment count to section length /
target segment length rounded to the nearest integer (OrcaFlex help, "Line
data: Structure"). The help does not say how a ratio of exactly k + 0.5 is
rounded, so such a section is refused unless the caller supplies the count the
solver reported. The output carries ``readiness: NOT_EVALUATED``: it is a
sub-check input, not whole-model qualification.
"""
import math
from numbers import Integral

import yaml

from digitalmodel.common import validate

_KEYS = ('LineType, Length, TargetSegmentLength',
         'LineType, Length, TargetSegmentLength, ClashCheck')


def _load(text):
    if not isinstance(text, str):
        raise ValueError(f'each OrcaFlex YAML must be text, got {type(text).__name__}')
    try:
        data = yaml.safe_load(text.lstrip('\ufeff'))
    except yaml.YAMLError as error:
        raise ValueError('OrcaFlex YAML does not parse') from error
    if not isinstance(data, dict):
        raise ValueError('OrcaFlex YAML must be a mapping')
    return data


def _length(name, value):
    if isinstance(value, str):
        raise ValueError(f'{name} must be a number, got {value!r}')
    try:
        return validate.positive(name, value)
    except TypeError as error:
        raise ValueError(f'{name} must be a number, got {value!r}') from error


def _whole(name, value):
    if isinstance(value, bool) or not isinstance(value, Integral):
        raise ValueError(f'{name} must be a whole number, got {value!r}')
    return int(value)


def orcaflex_line_domain(yml_texts, line_name, half_counts=None):
    """Return the section segmentation and node arc lengths of one OrcaFlex line.

    Accepted input: ``yml_texts`` a list or tuple of ``str`` OrcaFlex YAML
    texts (one model file, or its include files) that together hold exactly
    one ``General`` with ``UnitsSystem: SI``, a ``LineTypes`` list naming each
    type once, and exactly one line named ``line_name`` (a ``str``) with
    ``Representation: Finite element`` and a non-empty ``LineType, Length,
    TargetSegmentLength`` table (a ``ClashCheck`` column is allowed). Each
    section names a defined line type; length and target are finite positive
    numbers (``~`` targets are refused). ``half_counts`` maps a 1-based
    section number (whole number, NumPy integers allowed) to the segment count
    the solver reported, only for sections whose ratio is k + 0.5 within
    rel_tol 1e-9, and only k or k + 1 (at least 1). A ratio that rounds to no
    segment is refused. Booleans, NaN, infinity, text numbers, bytes and
    malformed YAML are refused with ValueError.

    Output nodes are arc lengths from End A in metres; each section boundary
    is one shared node at the running sum of the section lengths.
    """
    if not isinstance(yml_texts, (list, tuple)):
        raise ValueError('yml_texts must be a list of YAML texts')
    if not isinstance(line_name, str):
        raise ValueError(f'line_name must be text, got {line_name!r}')
    if half_counts is None:
        half_counts = {}
    if not isinstance(half_counts, dict):
        raise ValueError('half_counts must map section numbers to counts')
    half = {_whole('section number', k): _whole('reported count', v)
            for k, v in half_counts.items()}
    general, types, lines = [], [], []
    for data in map(_load, yml_texts):
        if 'General' in data:
            general.append(data['General'])
        types += data.get('LineTypes') or []
        lines += [ln for ln in data.get('Lines') or []
                  if isinstance(ln, dict) and ln.get('Name') == line_name]
    if len(general) != 1 or not isinstance(general[0], dict) \
            or general[0].get('UnitsSystem') != 'SI':
        raise ValueError('the model must state General UnitsSystem: SI exactly once')
    names = [t.get('Name') if isinstance(t, dict) else None for t in types]
    if len(names) != len(set(names)) or None in names:
        raise ValueError('each line type must be named exactly once')
    if len(lines) != 1:
        raise ValueError(f'the model must hold exactly one line named {line_name!r}')
    line = lines[0]
    if line.get('Representation') != 'Finite element':
        raise ValueError('only a finite element line has a segmented domain')
    keys = [k for k in _KEYS if k in line]
    rows = line.get(keys[0]) if len(keys) == 1 else None
    if not isinstance(rows, list) or not rows:
        raise ValueError(f'line needs one non-empty {_KEYS[0]} table')
    sections, nodes, start = [], [0.0], 0.0
    for number, row in enumerate(rows, 1):
        if not isinstance(row, list) or len(row) not in (3, 4):
            raise ValueError(f'section {number} must list line type, length and target')
        if not isinstance(row[0], str) or row[0] not in names:
            raise ValueError(f'section {number} line type {row[0]!r} is not defined')
        length = _length(f'section {number} length', row[1])
        target = _length(f'section {number} target segment length', row[2])
        ratio = length / target
        low = math.floor(ratio + 0.5) if not math.isclose(
            ratio, math.floor(ratio) + 0.5, rel_tol=1e-9) else None
        if low is None:
            k = math.floor(ratio)
            if number not in half or half[number] not in (k, k + 1) or half[number] < 1:
                raise ValueError(f'section {number} ratio {ratio:g} is on a half step; '
                                 f'give the reported count {k} or {k + 1} in half_counts')
            count, source = half.pop(number), 'half_counts'
        else:
            count, source = low, 'rounded'
        if count < 1:
            raise ValueError(f'section {number} ratio {ratio:g} rounds to no segment')
        sections.append({'line_type': row[0], 'length': length, 'target': target,
                         'segments': count, 'count_source': source})
        nodes += [start + length * i / count for i in range(1, count)]
        start += length
        nodes.append(start)
    if half:
        raise ValueError(f'half_counts names sections {sorted(half)} that are not on a half step')
    return {'unit': 'm', 'line': line_name, 'sections': sections, 'nodes': nodes,
            'readiness': 'NOT_EVALUATED'}
