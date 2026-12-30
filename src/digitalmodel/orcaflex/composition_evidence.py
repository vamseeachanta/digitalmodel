"""OrcaFlex extraction for verification composition (issue 5281).

``orcaflex_line_domain`` binds one OrcaFlex line's sections to the line types
and units the model defines and returns the node arc lengths the solver
meshes. OrcaFlex sets each section's segment count to section length /
target segment length rounded to the nearest integer (OrcaFlex help, "Line
data: Structure"). The help does not say how a ratio of exactly k + 0.5 is
rounded, so such a section is refused unless the caller supplies the count the
solver reported. The output carries ``readiness: NOT_EVALUATED``: it is a
sub-check input, not whole-model qualification. ``orcaflex_line_domain_from_files``
reads each file once and adds their ``artifacts`` digests.
"""
import math
import re
from numbers import Integral

import yaml

from digitalmodel.common import validate
from digitalmodel.common.source_digest import read_text_artifact

_KEYS = ('LineType, Length, TargetSegmentLength',
         'LineType, Length, TargetSegmentLength, ClashCheck')
_MODEL_KEYS = {name.casefold(): name for name in (
    'General', 'UnitsSystem', 'LineTypes', 'Lines', 'Name', 'Representation',
    'LengthAndEndOrientations', *_KEYS)}
_SECTION_FIELDS = {field.strip().casefold() for key in _KEYS for field in key.split(',')}
_SECTION_FIELDS.update({'numberofsections', 'numberofsegments'})


_INT, _FLOAT = 'tag:yaml.org,2002:int', 'tag:yaml.org,2002:float'
# PyYAML follows YAML 1.1, whose int and float forms include base 60: plain
# ``12:30`` loads as 750 and ``1:30.5`` as 90.5. These copies of PyYAML's
# patterns drop that branch, so such a scalar stays text and is refused.
_PLAIN = {
    _INT: re.compile(r'''^(?:[-+]?0b[0-1_]+
                |[-+]?0[0-7_]+
                |[-+]?(?:0|[1-9][0-9_]*)
                |[-+]?0x[0-9a-fA-F_]+)$''', re.X),
    _FLOAT: re.compile(r'''^(?:[-+]?(?:[0-9][0-9_]*)\.[0-9_]*(?:[eE][-+][0-9]+)?
                |\.[0-9_]+(?:[eE][-+][0-9]+)?
                |[-+]?\.(?:inf|Inf|INF)
                |\.(?:nan|NaN|NAN))$''', re.X)}


class _Loader(yaml.SafeLoader):
    """SafeLoader that never reads a base-60 (``H:MM``) scalar as a number."""

    def construct_mapping(self, node, deep=False):
        """Load a YAML mapping node with case-insensitive OrcaFlex data names."""
        self.flatten_mapping(node)
        seen = set()
        for key, _ in node.value:
            if not isinstance(key, yaml.ScalarNode):
                continue
            name = key.value.casefold()
            if name in seen:
                raise ValueError(f'duplicate OrcaFlex key {key.value!r}')
            if name in _MODEL_KEYS:
                seen.add(name)
        # Normalize keys only. A YAML alias can also use the same scalar as a value.
        data = super().construct_mapping(node, deep=deep)
        return {(_MODEL_KEYS.get(k.casefold(), k) if isinstance(k, str) else k): v
                for k, v in data.items()}

    def construct_yaml_int(self, node):
        if ':' in str(node.value):
            raise yaml.constructor.ConstructorError(
                None, None, f'base-60 number {node.value!r} is refused', node.start_mark)
        return super().construct_yaml_int(node)

    def construct_yaml_float(self, node):
        if ':' in str(node.value):
            raise yaml.constructor.ConstructorError(
                None, None, f'base-60 number {node.value!r} is refused', node.start_mark)
        return super().construct_yaml_float(node)


_Loader.yaml_implicit_resolvers = {
    first: [(tag, _PLAIN.get(tag, regexp)) for tag, regexp in resolvers]
    for first, resolvers in yaml.SafeLoader.yaml_implicit_resolvers.items()}
_Loader.add_constructor(_INT, _Loader.construct_yaml_int)
_Loader.add_constructor(_FLOAT, _Loader.construct_yaml_float)


def _load(text):
    if not isinstance(text, str):
        raise ValueError(f'each OrcaFlex YAML must be text, got {type(text).__name__}')
    try:
        data = yaml.load(text.lstrip('\ufeff'), Loader=_Loader)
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
    # validate refuses bool, np.bool_, np.timedelta64, datetime, complex, None,
    # masked and NaN; the Integral test then refuses floats such as 2.0.
    try:
        validate.positive(name, value)
    except TypeError as error:
        raise ValueError(f'{name} must be a whole number, got {value!r}') from error
    if not isinstance(value, Integral):
        raise ValueError(f'{name} must be a whole number, got {value!r}')
    return int(value)


def orcaflex_line_domain(yml_texts, line_name, half_counts=None):
    """Return the section segmentation and node arc lengths of one OrcaFlex line.

    Accepted input: ``yml_texts`` a list or tuple of ``str`` OrcaFlex YAML
    texts (one model or separate top-level blocks) that together hold exactly
    one ``General`` with ``UnitsSystem: SI``, a ``LineTypes`` list naming each
    type once, and exactly one line named ``line_name`` (a ``str``) with
    ``Representation: Finite element`` and a non-empty ``LineType, Length,
    TargetSegmentLength`` table (``ClashCheck`` is allowed only as its fourth column).
    ``LengthAndEndOrientations`` must be omitted or set to ``Explicit`` (any case).
    Each section names a defined line type. Data names and object names are
    case insensitive (OrcaFlex help, "The model"); ``line`` in the output is
    the name as the deck spells it. ``LineTypes`` and ``Lines`` each appear
    in at most one text, because a later object sequence replaces the
    collection. A top-level block named after the line (any case) is an edit
    to it and is refused. Duplicate model keys and section edits are refused. The selected line must have a standalone section
    table. An ``IncludeFile`` on that line is refused because it can edit the
    table at the insertion point and the texts carry no filenames to resolve it.
    Length and target are finite positive numbers (``~`` targets are refused).
    ``half_counts`` maps a 1-based section number (NumPy integers allowed)
    to the reported segment count for sections whose ratio is k + 0.5 within
    rel_tol 1e-9, and only k or k + 1 (at least 1). A ratio that rounds to no
    segment is refused. Each row has exactly as many cells as its table key
    names (3, or 4 with ``ClashCheck``). Booleans, NaN, infinity, text
    numbers, bytes and malformed YAML are refused with ValueError. A number in
    a table cell is a plain YAML int or decimal: YAML 1.1 base-60 forms
    (``12:30``, ``1:30.5``) and dates stay text and are refused, and so is an
    exponent written without a dot (``1e-3``), which PyYAML reads as text.
    Section numbers and reported counts are whole numbers of at least 1,
    checked with ``validate.positive``; NumPy booleans, ``np.timedelta64``,
    datetimes, complex, None, masked and NaN values are refused.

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
    seen = set()
    for data in map(_load, yml_texts):
        # A top-level block named after an object edits it; it is not resolved here.
        if any(isinstance(key, str) and key.casefold() == line_name.casefold()
               for key in data):
            raise ValueError(f'unsupported top-level edit to line {line_name!r}')
        if 'General' in data:
            general.append(data['General'])
        for key, collection in (('LineTypes', types), ('Lines', lines)):
            if key not in data:
                continue
            # A second object sequence replaces the first; that is not modelled.
            if key in seen:
                raise ValueError(f'{key} is given in more than one text')
            seen.add(key)
            items = data[key]
            if not isinstance(items, list):
                raise ValueError(f'{key} must be a list')
            for item in items:
                if not isinstance(item, dict) or not isinstance(item.get('Name'), str):
                    raise ValueError(f'{key} entries need a text Name')
                collection.append(item)
    if len(general) != 1 or not isinstance(general[0], dict) \
            or general[0].get('UnitsSystem') != 'SI':
        raise ValueError('the model must state General UnitsSystem: SI exactly once')
    # OrcaFlex object names are case insensitive.
    names = {t['Name'].casefold() for t in types}
    if len(names) != len(types):
        raise ValueError('each line type must be named exactly once')
    lines = [line for line in lines if line['Name'].casefold() == line_name.casefold()]
    if len(lines) != 1:
        raise ValueError(f'the model must hold exactly one line named {line_name!r}')
    line = lines[0]
    if any(isinstance(key, str) and key.casefold() == 'includefile' for key in line):
        raise ValueError(f'line {line_name!r} has an unresolved IncludeFile that may edit sections')
    if line.get('Representation') != 'Finite element':
        raise ValueError('only a finite element line has a segmented domain')
    # Calculated lengths override the table with the distance between the ends.
    mode = line.get('LengthAndEndOrientations', 'Explicit')
    if not isinstance(mode, str) or mode.casefold() != 'explicit':
        raise ValueError('LengthAndEndOrientations must be Explicit to use section lengths')
    # OrcaFlex processes row edits in order. Only a standalone table is supported.
    for key in line:
        if not isinstance(key, str) or key in _KEYS:
            continue
        if any(field.partition('[')[0].strip().casefold() in _SECTION_FIELDS
               for field in key.split(',')):
            raise ValueError(f'unsupported section edit {key!r}')
    keys = [k for k in _KEYS if k in line]
    rows = line.get(keys[0]) if len(keys) == 1 else None
    if not isinstance(rows, list) or not rows:
        raise ValueError(f'line needs one non-empty {_KEYS[0]} table')
    width = 4 if keys[0] == _KEYS[1] else 3
    sections, nodes, start = [], [0.0], 0.0
    for number, row in enumerate(rows, 1):
        if not isinstance(row, list) or len(row) != width:
            raise ValueError(f'section {number} must list line type, length and target')
        if not isinstance(row[0], str) or row[0].casefold() not in names:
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
    return {'unit': 'm', 'line': line['Name'], 'sections': sections, 'nodes': nodes,
            'readiness': 'NOT_EVALUATED'}


def orcaflex_line_domain_from_files(paths, line_name, half_counts=None):
    """Run ``orcaflex_line_domain`` on YAML files and bind it to their bytes.

    Accepted input: ``paths`` a non-empty list or tuple of nonempty ``str``
    or ``os.PathLike`` values, each naming a readable UTF-8 OrcaFlex YAML
    (one model file or its include files); ``line_name`` and ``half_counts``
    as for ``orcaflex_line_domain``. Each file is read once. ``artifacts``
    lists one record per path, in the given order, with path, byte count and
    SHA-256 with CRLF read as LF (``common.source_digest.read_text_artifact``).
    The digests name the inputs; they do not prove these are the files the
    governing run solved. Raises ValueError otherwise.
    """
    if not isinstance(paths, (list, tuple)) or not paths:
        raise ValueError('paths must be a non-empty list of OrcaFlex YAML files')
    read = [read_text_artifact(p, 'OrcaFlex YAML') for p in paths]
    result = orcaflex_line_domain([text for text, _ in read], line_name, half_counts)
    result['artifacts'] = [artifact for _, artifact in read]
    return result
