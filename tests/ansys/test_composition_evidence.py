"""ANSYS extraction for verification composition (#5281); fixtures are synthetic
except the recorded v261 shape log, and nothing here establishes readiness."""
import copy
import math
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


def test_native_log_binds_summary_to_latest_complete_snapshot():
    result = shape_settings_history(FIXTURE.read_text())
    # Line 1 sets limits only; line 2 completes the state; line 3 restates it.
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
    SUMMARY, ON, ON + SUMMARY + SUMMARY, '',
])
def test_superseding_unknown_or_incomplete_settings_refuse(text):
    with pytest.raises(ValueError):
        shape_settings_history(text)


@pytest.mark.parametrize('bad', [None, b'text', 1, True, ['x']])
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
