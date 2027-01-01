"""OrcaWave extraction for verification composition (issue 5281).

``orcawave_body_domain`` binds one OrcaWave body's settings to the WAMIT GDF
mesh they name and returns the body surface the solver works on: the GDF
panels mirrored by the stated symmetry planes and moved by the mesh
position. Panels the solver adds itself (interior surface panels, the
resonance damping lid) cannot be listed from the inputs, so they are named
under ``generated``. The output carries ``readiness: NOT_EVALUATED``: it is a
sub-check input, not whole-model qualification. ``orcawave_body_domain_from_files``
reads both files once and adds their ``artifacts`` digests.
"""
import re

import numpy as np
import yaml

from digitalmodel.common import validate
from digitalmodel.common.source_digest import read_text_artifact

# OrcaWave symmetry setting -> GDF (ISX, ISY). WAMIT: ISX = 1 when x = 0
# (the yz plane) is a symmetry plane, ISY = 1 when y = 0 (the xz plane) is.
_SYMMETRY = {'None': (0, 0), 'yz plane': (1, 0), 'xz plane': (0, 1),
             'xz and yz planes': (1, 1)}
_WHOLE = re.compile(r'[0-9]+')


def _setting(body, key, allowed):
    value = body.get(key)
    if not isinstance(value, str) or value not in allowed:
        raise ValueError(f'{key} must be one of {sorted(map(str, allowed))}, got {value!r}')
    return value


def _flag(owner, key):
    value = owner.get(key)
    if type(value) is not bool:
        raise ValueError(f'{key} must be Yes or No, got {value!r}')
    return value


def _vector(name, value):
    if not isinstance(value, list) or len(value) != 3:
        raise ValueError(f'{name} must list three numbers, got {value!r}')
    if any(isinstance(v, str) for v in value):
        raise ValueError(f'{name} must list numbers, got {value!r}')
    try:
        return validate.finite_values(name, value)
    except TypeError as error:
        raise ValueError(f'{name} must list numbers, got {value!r}') from error


def _numbers(name, fields):
    try:
        values = [float(f) for f in fields]
    except ValueError as error:
        raise ValueError(f'{name} must be numbers, got {fields!r}') from error
    return validate.finite_values(name, values)


def orcawave_body_domain(yml_text, gdf_text, gdf_name):
    """Return the mirrored, positioned body surface of a one-body OrcaWave model.

    Accepted input: ``yml_text`` a ``str`` OrcaWave YAML with
    ``UnitsSystem: SI``, a ``HasResonanceDampingLid`` Yes/No and exactly one
    body that is included in the analysis, names ``gdf_name`` (a ``str``) as
    its ``BodyMeshFileName``, uses ``Wamit gdf`` in ``m``, has no dipole
    panels, a zero ``BodyMeshAttitude``, a finite three-number
    ``BodyMeshPosition`` and a ``BodyMeshSymmetry`` of ``None``, ``xz plane``,
    ``yz plane`` or ``xz and yz planes``. ``gdf_text`` a ``str`` GDF: title;
    ULEN and GRAV, both present on line 2, each finite and positive; ISX and ISY, each 0 or 1 and
    equal to the setting's planes; NEQN a positive whole number; then exactly
    4 * NEQN vertex lines of three finite numbers. Every text setting is a
    ``str``. Booleans, None, NaN, infinity, complex values, bytes, YAML lists
    or maps where text is expected, and malformed text are refused with
    ValueError.

    The positioned panels must be planar and at or below the waterline.
    Clipping, solver subdivision and projection are unsupported.

    Output nodes are the GDF vertices in file order, then each mirror copy
    (yz plane negates x, then xz plane negates y), all moved by the position.
    Cells index four nodes each; a copy made by an odd number of mirrors has
    its vertex order reversed so its normal still points out of the body.
    """
    if not all(isinstance(t, str) for t in (yml_text, gdf_text, gdf_name)):
        raise ValueError('OrcaWave YAML, GDF text and GDF name must be text')
    try:
        model = yaml.safe_load(yml_text.lstrip('\ufeff'))
    except yaml.YAMLError as error:
        raise ValueError('OrcaWave YAML does not parse') from error
    if not isinstance(model, dict) or model.get('UnitsSystem') != 'SI':
        raise ValueError('OrcaWave YAML must state UnitsSystem: SI')
    bodies = model.get('Bodies')
    if not isinstance(bodies, list) or len(bodies) != 1 or not isinstance(bodies[0], dict):
        raise ValueError('OrcaWave YAML must hold exactly one body')
    body = bodies[0]
    lid = _flag(model, 'HasResonanceDampingLid')
    if not _flag(body, 'BodyIncludedInAnalysis'):
        raise ValueError('body is not included in the analysis')
    _setting(body, 'BodyMeshFileName', {gdf_name})
    _setting(body, 'BodyMeshFormat', {'Wamit gdf'})
    _setting(body, 'BodyMeshLengthUnits', {'m'})
    if body.get('BodyMeshDipolePanels') not in (None, '', []):
        raise ValueError('dipole panels are not handled')
    if np.any(_vector('BodyMeshAttitude', body.get('BodyMeshAttitude')) != 0.0):
        raise ValueError('a rotated mesh is not handled')
    position = _vector('BodyMeshPosition', body.get('BodyMeshPosition'))
    planes = _SYMMETRY[_setting(body, 'BodyMeshSymmetry', set(_SYMMETRY))]
    interior = _flag(body, 'BodyAddInteriorSurfacePanels')

    lines = gdf_text.splitlines()
    while lines and not lines[-1].strip():
        lines.pop()
    if len(lines) < 4:
        raise ValueError('GDF needs a title, ULEN/GRAV, ISX/ISY and NEQN line')
    head = lines[1].split()[:2]
    if len(head) != 2:   # WAMIT v7.6 manual, section 6.1: line 2 is ULEN GRAV
        raise ValueError(f'GDF line 2 must hold ULEN and GRAV, got {lines[1]!r}')
    for name, value in zip(('ULEN', 'GRAV'), _numbers('ULEN, GRAV', head)):
        validate.positive(name, value)
    flags = lines[2].split()[:2]
    if len(flags) != 2 or any(f not in ('0', '1') for f in flags):
        raise ValueError(f'GDF ISX, ISY must each be 0 or 1, got {flags!r}')
    if tuple(map(int, flags)) != planes:
        raise ValueError(f'GDF ISX, ISY {flags} do not match BodyMeshSymmetry')
    count = (lines[3].split() or [''])[0]
    if not _WHOLE.fullmatch(count) or int(count) < 1:
        raise ValueError(f'GDF NEQN must be a positive whole number, got {count!r}')
    neqn, rows = int(count), lines[4:]
    if len(rows) != 4 * neqn or any(len(r.split()) != 3 for r in rows):
        raise ValueError(f'GDF must hold {4 * neqn} vertex lines of three numbers')
    xyz = _numbers('GDF vertices', [f for r in rows for f in r.split()]).reshape(-1, 3)

    # The evidence describes wetted, planar panels. Solver clipping and
    # projection would change these nodes (OrcaWave, Mesh details).
    if np.any(xyz[:, 2] + position[2] > 0):
        raise ValueError('Positioned mesh requires waterline clipping')
    panels = xyz.reshape(-1, 4, 3)
    edges = panels[:, 1:] - panels[:, :1]
    scale = np.max(np.linalg.norm(edges, axis=2), axis=1)
    if np.any(np.abs(np.linalg.det(edges)) > 1e-10 * scale**3):
        raise ValueError('Nonplanar panel requires solver projection or subdivision')

    copies, generated = [(xyz, False)], []
    for axis, plane in ((0, 'yz'), (1, 'xz')):
        if planes[axis]:
            mirrored = []
            for points, flipped in copies:
                image = points.copy()
                image[:, axis] *= -1.0
                mirrored.append((image, not flipped))
            copies += mirrored
            generated.append(f'mirror about {plane} plane')
    if interior:
        method = body.get('BodyInteriorSurfacePanelMethod')
        if not isinstance(method, str):
            raise ValueError('BodyInteriorSurfacePanelMethod must be text')
        generated.append(f'interior surface panels ({method})')
    if lid:
        generated.append('resonance damping lid')
    nodes, cells = [], []
    for points, flipped in copies:
        base = len(nodes) * 4 * neqn
        for i in range(neqn):
            cell = [base + 4 * i + k for k in range(4)]
            cells.append(cell[::-1] if flipped else cell)
        nodes.append(points + position)
    return {'unit': 'm', 'nodes': np.vstack(nodes).tolist(), 'cells': cells,
            'stated_panels': neqn, 'generated': generated,
            'readiness': 'NOT_EVALUATED'}


def orcawave_body_domain_from_files(yml_path, gdf_path, gdf_name):
    """Run ``orcawave_body_domain`` on a YAML and a GDF file and bind it to their bytes.

    Accepted input: ``yml_path`` and ``gdf_path`` each a nonempty ``str`` or
    ``os.PathLike`` naming a readable UTF-8 file, and ``gdf_name`` the
    ``BodyMeshFileName`` the YAML shall state (a ``str``; it is not derived
    from ``gdf_path``, because the setting may hold a relative folder). Each
    file is read once. ``artifacts`` lists the YAML then the GDF record, each
    with ``role``, path, byte count and SHA-256 with CRLF read as LF
    (``common.source_digest.read_text_artifact``). The digests name the
    inputs; they do not prove these are the files the governing run solved.
    Raises ValueError otherwise.
    """
    yml_text, yml = read_text_artifact(yml_path, 'OrcaWave YAML')
    gdf_text, gdf = read_text_artifact(gdf_path, 'OrcaWave GDF')
    result = orcawave_body_domain(yml_text, gdf_text, gdf_name)
    result['artifacts'] = [{'role': 'yml', **yml}, {'role': 'gdf', **gdf}]
    return result
