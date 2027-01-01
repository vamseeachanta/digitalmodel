"""ANSYS extraction for verification composition (#5281). Every fixture is
synthetic or a format reproduction: the v261 shape fixture is classed
``format_reproduction`` in fixtures/pressure-coarse-v261-provenance.json (the
full native log is not published). Nothing here establishes readiness."""
import copy
import math
import os
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.ansys.composition_evidence import (
    pressure_mesh_domain, shape_settings_history,
)
from digitalmodel.ansys.padeye_pressure import build_pressure_mesh, pressure_geometry

FIXTURE = Path(__file__).parent / 'fixtures' / 'pressure-coarse-shape-v261.txt'
ON = 'ELEMENT SHAPE CHECKING IS ON WITH DEFAULT LIMITS\n'
SUMMARY = 'SHAPE TESTING SUMMARY\n'


def test_v261_format_fixture_binds_summary_to_latest_complete_snapshot():
    result = shape_settings_history(FIXTURE.read_text())
    # In the format reproduction, line 1 sets limits only, line 2 completes the
    # state and line 3 restates it; the order is reproduced, not native.
    assert [e['event'] for e in result['settings_history']] == [2, 3]
    assert result['result'] == {'event': 4, 'settings_event': 3}
    assert result['settings_history'][-1]['values'] == {
        'shape_check': 'on', 'limits': 'default'}
    assert result['readiness'] == 'NOT_EVALUATED'


def test_status_after_summary_does_not_govern_it():
    text = ON + SUMMARY + 'ELEMENT SHAPE CHECKING IS ON WITH MODIFIED LIMITS\n'
    assert shape_settings_history(text)['result'] == {'event': 2, 'settings_event': 1}


@pytest.mark.parametrize('text', [
    ON + 'ELEMENT SHAPE CHECKING IS ON WITH MODIFIED LIMITS\n' + SUMMARY,  # issue case 2
    ON + 'ELEMENT SHAPE CHECKING IS OFF\n' + SUMMARY,
    'ELEMENT SHAPE CHECKING IS ALREADY ON\n' + SUMMARY,   # limits never stated
    'SHPP FAILED - EXPECTED ' + ON + SUMMARY,
    SUMMARY, ON, ON + SUMMARY + SUMMARY, '',
])
def test_superseding_unknown_or_incomplete_settings_refuse(text):
    with pytest.raises(ValueError):
        shape_settings_history(text)


# Generic MAPDL wording of the warning printed while shape checking is off.
INACTIVE = (' *** WARNING ***\n'
            ' Element shape checking is currently inactive.  Issue SHPP,ON or\n'
            ' SHPP,WARN to reactivate, if desired.\n')


@pytest.mark.parametrize('middle', [
    INACTIVE,                                    # after-merge read, point 1
    'element shape checking is off\n',           # lower-case status
    'Element Shape Checking Is On With Modified Limits\n',
    '  ELEMENT  SHAPE CHECKING IS OFF\n',         # doubled inner space
    'SHPP,OFF\n',                                # command echo, no status
    ' shape-checking deactivated\n',
])
def test_other_shape_checking_wording_before_summary_refuses(middle):
    with pytest.raises(ValueError, match='shape-checking'):
        shape_settings_history(ON + middle + SUMMARY)


def test_unrelated_lines_and_wording_after_summary_are_ignored():
    text = ON + ' *** NOTE ***\n Element shape testing is done.\n' + SUMMARY + INACTIVE
    assert shape_settings_history(text)['result'] == {'event': 4, 'settings_event': 1}


def test_file_extraction_refuses_inactive_warning(tmp_path):
    path = tmp_path / 'log.txt'
    path.write_text(ON + INACTIVE + SUMMARY)
    with pytest.raises(ValueError):
        _artifact_module().shape_settings_from_file(path)


@pytest.mark.parametrize('bad', [None, b'text', 1, True, ['x'], float('nan'),
                                 np.int64(1), np.bool_(True), np.timedelta64(1, 's'),
                                 np.datetime64('2026-01-01'), 1+2j, np.array('x'),
                                 np.ma.masked])
def test_nontext_log_refuses(bad):
    with pytest.raises(ValueError):
        shape_settings_history(bad)


def _shoelace(domain):
    total = 0.0
    for cell in domain['cells']:
        xy = [domain['nodes'][i] for i in cell]
        total += sum(a[0]*b[1]-b[0]*a[1] for a, b in zip(xy, xy[1:]+xy[:1]))/2
    return total


def test_domain_holds_every_node_and_element_of_the_mesh():
    mesh = build_pressure_mesh(pressure_geometry(10))
    domain = pressure_mesh_domain(mesh)
    assert domain['unit'] == 'mm'
    assert len(domain['nodes']) == len(mesh['nodes'])
    assert len(domain['cells']) == len(mesh['elements'])
    # Plate 400 x 300 = 120000 mm2 less the inscribed 2n-gon of the r=40 hole,
    # n = upper_edges (16 at 10 mm): 120000 - 16*40**2*sin(pi/16) = 115005.688 (sin(pi/16) = 0.195090)
    n = mesh['upper_edges']
    assert _shoelace(domain) == pytest.approx(120000-n*40**2*math.sin(math.pi/n), abs=1e-6)


def test_moved_plate_edge_is_carried_into_domain_not_hidden():
    mesh = copy.deepcopy(build_pressure_mesh(pressure_geometry(10)))
    for node in mesh['nodes']:
        if node['x_mm'] == 0:
            node['x_mm'] = -10   # issue case 1
    assert min(x for x, _ in pressure_mesh_domain(mesh)['nodes']) == -10


def test_numpy_integer_ids_and_coordinates_are_accepted():
    mesh = {'nodes': [{'id': np.int32(i+1), 'x_mm': np.float32(x), 'y_mm': y}
                      for i, (x, y) in enumerate([(0, 0), (1, 0), (0, 1)])],
            'elements': [{'id': np.int64(1), 'nodes': [np.int32(1), 2, 3]}]}
    assert pressure_mesh_domain(mesh)['cells'] == [[0, 1, 2]]


def _tri(**change):
    nodes = [{'id': 1, 'x_mm': 0.0, 'y_mm': 0.0}, {'id': 2, 'x_mm': 1.0, 'y_mm': 0.0},
             {'id': 3, 'x_mm': 0.0, 'y_mm': 1.0}]
    mesh = {'nodes': nodes, 'elements': [{'id': 1, 'nodes': [1, 2, 3]}]}
    for key, value in change.items():
        if key in ('id', 'x_mm', 'y_mm'):
            nodes[0][key] = value
        elif key == 'element_nodes':
            mesh['elements'][0]['nodes'] = value
        elif value is None:
            del mesh[key]
    return mesh


@pytest.mark.parametrize('change', [
    {'x_mm': float('nan')}, {'y_mm': float('inf')}, {'x_mm': None}, {'x_mm': True},
    {'x_mm': np.bool_(True)}, {'x_mm': 1+2j}, {'x_mm': '0'},
    {'x_mm': np.timedelta64(1, 's')}, {'x_mm': np.datetime64('2026-01-01')},
    {'x_mm': np.ma.masked_array(1.0, mask=True)},
    {'id': True}, {'id': 1.0}, {'id': 2}, {'id': 0}, {'id': None},
    {'element_nodes': [1, 2, 9]}, {'element_nodes': [1, 2]}, {'element_nodes': [1, 1, 2]},
    {'element_nodes': [1, 2, True]}, {'element_nodes': None},
    {'nodes': None}, {'elements': None},
])
def test_malformed_mesh_refuses(change):
    with pytest.raises(ValueError):
        pressure_mesh_domain(_tri(**change))


@pytest.mark.parametrize('bad', [None, [], {'nodes': [], 'elements': []}])
def test_nonmapping_or_empty_mesh_refuses(bad):
    with pytest.raises(ValueError):
        pressure_mesh_domain(bad)


def _artifact_module():
    from digitalmodel.ansys import composition_evidence
    return composition_evidence


def test_file_extraction_binds_result_to_original_artifact_bytes():
    import hashlib
    result = _artifact_module().shape_settings_from_file(FIXTURE)
    raw = FIXTURE.read_bytes()
    assert result['artifact'] == {
        'path': str(FIXTURE), 'bytes': len(raw),
        'sha256': hashlib.sha256(raw.replace(b'\r\n', b'\n')).hexdigest()}
    assert result['result'] == {'event': 4, 'settings_event': 3}
    assert result['readiness'] == 'NOT_EVALUATED'


def test_artifact_digest_follows_content_not_line_endings(tmp_path):
    lf, crlf, edited = (tmp_path / name for name in ('lf.txt', 'crlf.txt', 'edit.txt'))
    lf.write_bytes((ON + SUMMARY).encode())
    crlf.write_bytes((ON + SUMMARY).replace('\n', '\r\n').encode())
    edited.write_bytes((ON + ' ' + SUMMARY).encode())
    digest = {p: _artifact_module().shape_settings_from_file(p)['artifact']['sha256']
              for p in (lf, crlf, edited)}
    assert digest[lf] == digest[crlf] != digest[edited]


@pytest.mark.parametrize('bad', [None, True, np.bool_(True), 1, np.int32(1), 1.5,
                                 float('nan'), b'log.txt', ['log.txt'], 1+2j, ''])
def test_nonpath_artifact_refuses(bad):
    with pytest.raises(ValueError):
        _artifact_module().shape_settings_from_file(bad)


@pytest.mark.parametrize('content', [b'\xff\xfe' + SUMMARY.encode(), b'', SUMMARY.encode()])
def test_undecodable_empty_or_unbound_artifact_refuses(tmp_path, content):
    path = tmp_path / 'log.txt'
    path.write_bytes(content)
    with pytest.raises(ValueError):
        _artifact_module().shape_settings_from_file(path)


def test_missing_or_directory_artifact_refuses(tmp_path):
    for path in (tmp_path / 'absent.txt', tmp_path):
        with pytest.raises(ValueError):
            _artifact_module().shape_settings_from_file(path)


@pytest.mark.parametrize('directory', [str(FIXTURE.parent), os.fsencode(FIXTURE.parent)],
                         ids=['text', 'bytes'])
def test_direntry_preserves_the_fixture_path(directory):
    with os.scandir(directory) as entries:
        entry = next(e for e in entries if os.fsdecode(e.name) == FIXTURE.name)
        artifact = _artifact_module().shape_settings_from_file(entry)['artifact']
    assert artifact == _artifact_module().shape_settings_from_file(FIXTURE)['artifact']
