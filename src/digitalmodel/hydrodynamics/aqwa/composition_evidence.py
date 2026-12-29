"""AQWA extraction for verification composition (issue 5281).

``aqwa_panel_domain`` lists every node and panel a DAT deck states;
``aqwa_generated_lids`` reads the lid meshes the solver adds, as reported
in the LIS. A DAT with an ``ILID AUTO`` card is therefore not the solved
domain on its own. Both outputs carry ``readiness: NOT_EVALUATED``: each is
a sub-check input, not whole-model qualification. The ``*_from_file``
forms read the file once and add its ``artifact`` digest, so the result
names the bytes it came from.
"""
import re

from digitalmodel.common import validate
from digitalmodel.common.source_digest import read_text_artifact

_DECK = re.compile(r'^\*+ DECK\s+(\d+) \*+$')
_UNIT = '* Hydrodynamic Solver Unit System : Metric: kg, m [N]'
_PANEL = re.compile(r'^     1(QPPL|TPPL) (?:DIFF|    ) +\d+\(\d+\)((?:\( *\d+\))+)(?:\s.*)?$')
_SIZE = {'QPPL': 4, 'TPPL': 3}
_SKIP = ('COOR', 'NOD5', 'STRC        1', 'END', 'ELM1', 'SEAG', 'ZLWL', 'FINI')
_LID = 'AUTO-GENERATEDLIDMESHFORSTRUCTURE#'
_LID_FIELDS = ('ELEMENT GROUP NUMBER', 'STARTING NODE SEQUENCE NUMBER',
               'FINISHING NODE SEQUENCE NUMBER', 'STARTING PANEL SEQUENCE NUMBER',
               'FINISHING PANEL SEQUENCE NUMBER')


def _whole(name, text):
    if not re.fullmatch(r'\d+', text):
        raise ValueError(f'{name} must be a whole number, got {text!r}')
    return int(validate.positive(name, int(text)))


def aqwa_panel_domain(dat_text):
    """Return every node and QPPL/TPPL panel of a one-structure AQWA DAT deck.

    Accepted input: a ``str`` DAT whose header states the metric (kg, m)
    unit system, with one ``STRC 1`` in deck 1. Deck 1 node lines use the
    recorded 50-column layout: leading field ``1`` (meaning assumed: single
    card), node id in columns 7-11, X/Y/Z in 10-column fields from column 21,
    each finite (``validate.finite_values``). Deck 2 may hold only QPPL (four
    distinct nodes), TPPL (three), PMAS (counted, not a panel), ``ILID``
    (recorded verbatim under ``generated``), SEAG, ZLWL and comments; any
    other card refuses. Output nodes follow id order; cells are zero-based
    indices into them in panel order. Raises ValueError otherwise.
    """
    if not isinstance(dat_text, str):
        raise ValueError('AQWA DAT must be text')
    if _UNIT not in dat_text.splitlines():
        raise ValueError('DAT unit system is not stated as metric kg, m')
    deck, coords, panels, generated, masses, structures = None, {}, [], [], 0, 0
    for number, line in enumerate(dat_text.splitlines(), 1):
        banner = _DECK.match(line)
        if banner:
            deck = int(banner.group(1))
            continue
        if deck == 2 and line[1:4] == 'END':
            line = line[:1] + '   ' + line[4:]
        body = line.strip()
        if deck not in (1, 2) or not body or body.startswith('*'):
            continue
        structures += body == 'STRC        1'
        if body.startswith(_SKIP):
            continue
        if deck == 1:
            if len(line) != 50 or line[:6] != '     1' or line[11:20].strip():
                raise ValueError(f'unrecognised deck 1 line {number}')
            node_id = _whole('node id', line[6:11].strip())
            if node_id in coords:
                raise ValueError(f'duplicate node {node_id} at line {number}')
            coords[node_id] = [line[20:30], line[30:40], line[40:50]]
        elif line[6:10] == 'ILID':
            generated.append(' '.join(body[1:].split()))
        elif line[6:10] == 'PMAS':
            masses += 1
        else:
            match = _PANEL.match(line)
            if not match:
                raise ValueError(f'unsupported deck 2 card at line {number}')
            refs = [int(r) for r in re.findall(r'\d+', match.group(2))]
            if len(refs) != _SIZE[match.group(1)] or len(set(refs)) != len(refs):
                raise ValueError(f'panel at line {number} needs distinct nodes')
            panels.append(refs)
    if structures != 1 or not coords or not panels:
        raise ValueError('DAT needs one structure with nodes and panels')
    ids = sorted(coords)
    try:
        xy = [[float(v) for v in coords[i]] for i in ids]
    except ValueError as error:
        raise ValueError('node coordinates must be numbers') from error
    xyz = validate.finite_values('node coordinates', xy)
    index = {node_id: i for i, node_id in enumerate(ids)}
    try:
        cells = [[index[ref] for ref in refs] for refs in panels]
    except KeyError as error:
        raise ValueError(f'panel names missing node {error.args[0]}') from error
    return {'unit': 'm', 'nodes': xyz.tolist(), 'cells': cells,
            'point_masses': masses, 'generated': generated,
            'readiness': 'NOT_EVALUATED'}


def aqwa_generated_lids(lis_text):
    """Return each auto-generated lid block of an AQWA LIS.

    Accepted input: a ``str`` LIS. Each block after the spaced heading
    ``AUTO-GENERATED LID MESH FOR STRUCTURE # n`` shall state, in order, the
    five fields of ``_LID_FIELDS`` as positive whole numbers, with each
    finishing number not below its starting one. ``nodes`` and ``panels``
    are inclusive [start, finish] sequence numbers. Returns [] when no lid
    block is present. Raises ValueError otherwise.
    """
    if not isinstance(lis_text, str):
        raise ValueError('AQWA LIS must be text')
    lines, lids = lis_text.splitlines(), []
    for i, line in enumerate(lines):
        squeezed = line.replace(' ', '')
        if _LID not in squeezed:
            continue
        structure = _whole('structure', squeezed.split(_LID)[1].strip('*-'))
        values, rest = [], iter(lines[i + 1:])
        for field in _LID_FIELDS:
            text = next((x for x in rest if x.strip(' -')), '')   # skip the underline
            if not text.strip().startswith(field) or '=' not in text:
                raise ValueError(f'lid block for structure {structure} lacks {field}')
            values.append(_whole(field, text.split('=')[1].strip()))
        group, n0, n1, p0, p1 = values
        if n1 < n0 or p1 < p0:
            raise ValueError(f'lid block for structure {structure} is inverted')
        lids.append({'structure': structure, 'group': group, 'nodes': [n0, n1],
                     'panels': [p0, p1], 'readiness': 'NOT_EVALUATED'})
    return lids


def aqwa_panel_domain_from_file(path):
    """Run ``aqwa_panel_domain`` on a DAT file and bind it to its bytes.

    Accepted input: a nonempty ``str`` or ``os.PathLike`` naming a readable
    UTF-8 DAT that ``aqwa_panel_domain`` accepts. The file is read once; the
    ``artifact`` record holds its path, byte count and SHA-256 with CRLF read
    as LF (``common.source_digest.read_text_artifact``). The digest names the
    deck; it does not prove the deck is the one the governing run solved.
    Raises ValueError otherwise.
    """
    text, artifact = read_text_artifact(path, 'AQWA DAT')
    result = aqwa_panel_domain(text)
    result['artifact'] = artifact
    return result


def aqwa_generated_lids_from_file(path):
    """Run ``aqwa_generated_lids`` on a LIS file and bind it to its bytes.

    Accepted input as for ``aqwa_panel_domain_from_file``, for a UTF-8 LIS.
    Returns ``{'lids': [...], 'artifact': {...}, 'readiness':
    'NOT_EVALUATED'}``; ``lids`` is the list ``aqwa_generated_lids`` returns,
    empty when the LIS reports no generated lid. Raises ValueError otherwise.
    """
    text, artifact = read_text_artifact(path, 'AQWA LIS')
    return {'lids': aqwa_generated_lids(text), 'artifact': artifact,
            'readiness': 'NOT_EVALUATED'}
