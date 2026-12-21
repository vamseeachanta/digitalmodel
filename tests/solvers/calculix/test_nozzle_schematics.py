"""Schematic provenance and saved quadratic topology checks; no solver required."""
from xml.etree import ElementTree as ET

import pytest

from examples.calculix import nozzle_schematics as schematics


def cube(h=2.5):
    corners = [(50,0,510), (50+h,0,510), (50+h,h,510), (50,h,510),
               (50,0,510+h), (50+h,0,510+h), (50+h,h,510+h), (50,h,510+h)]
    pairs = [(0,1),(1,2),(2,3),(3,0),(4,5),(5,6),(6,7),(7,4),
             (0,4),(1,5),(2,6),(3,7)]
    xyz = corners + [tuple((corners[a][k]+corners[b][k])/2 for k in range(3)) for a,b in pairs]
    return {i:p for i,p in enumerate(xyz,1)}, {1:tuple(range(1,21))}


def write_deck(path, h=2.5):
    nodes, cells = cube(h)
    text = '*NODE,NSET=ALL\n'
    text += ''.join(f'{i},{x},{y},{z}\n' for i,(x,y,z) in nodes.items())
    text += '*ELEMENT,TYPE=C3D20R,ELSET=WALL\n1,'
    text += ','.join(map(str,range(1,16))) + ',\n'
    text += ','.join(map(str,range(16,21))) + '\n*MATERIAL,NAME=ELASTIC\n'
    path.write_text(text, encoding='utf-8')
    return nodes,cells


def test_component_matches_model_and_saved_artifact():
    values = schematics.model_inputs()
    assert values['diameter'] == 1000
    assert values['torque'] == 1e6
    svg = schematics.component_svg()
    ET.fromstring(svg)
    assert 'Shell length 2400 mm' in svg
    assert 'Bore Ø1000 mm' in svg
    assert (schematics.DOCS/'nozzle-component.svg').read_text(encoding='utf-8') == svg
    changed = schematics.component_svg({**values, 'half_length': 1500, 'pressure': 3})
    assert 'Shell length 3000 mm' in changed and 'p = 3 MPa' in changed
    assert changed != svg


def test_continued_deck_and_quadratic_edges(tmp_path):
    path = tmp_path/'mesh.inp'
    expected = write_deck(path)
    assert schematics.read_deck(path) == expected
    edges = schematics.boundary_edges(expected[1])
    assert len(edges) == 12
    assert (1,9,2) in edges
    assert (1,17,5) in edges


@pytest.mark.parametrize('replacement', ['*ELEMENT,TYPE=C3D8', '*ELEMENT,TYPE=C3D20'])
def test_reject_wrong_element_type(tmp_path, replacement):
    path = tmp_path/'mesh.inp'
    write_deck(path)
    path.write_text(path.read_text().replace('*ELEMENT,TYPE=C3D20R,ELSET=WALL',replacement))
    with pytest.raises(ValueError, match='Expected C3D20R'):
        schematics.read_deck(path)


def test_reject_missing_node(tmp_path):
    path = tmp_path/'mesh.inp'
    write_deck(path)
    path.write_text('\n'.join(line for line in path.read_text().splitlines() if not line.startswith('20,')))
    with pytest.raises(ValueError, match='connectivity'):
        schematics.read_deck(path)


def test_mesh_plot_from_saved_coordinates_and_spacing_guard(tmp_path, monkeypatch):
    # Manufactured decks exercise the renderer; they are not report study meshes.
    sizes = [2.5,1.25,.625,.3125]
    paths = [tmp_path/f'level-{i}.inp' for i in range(4)]
    for path,h in zip(paths,sizes,strict=True):
        write_deck(path,h)
    (tmp_path/'calculix-nozzle-vessel.md').write_text(
        '| h (mm) | Bricks | Nodes | Edge maximum |\n|---|---|---|---|\n' +
        ''.join(f'| {h} | 1 | 20 | 0 |\n' for h in sizes))
    monkeypatch.setattr(schematics, 'DOCS', tmp_path)
    svg = schematics.mesh_svg(paths)
    ET.fromstring(svg)
    assert 'h = 0.3125 mm' in svg
    # First panel starts at (420, 6). The corner is 10 mm right and down
    # at 9 units/mm. The 2.5 mm edge has a node halfway along it.
    assert '510.000,96.000 521.250,96.000 532.500,96.000' in svg
    path = paths[-1]
    path.write_text(path.read_text().replace('*ELEMENT', '21,0,0,0\n*ELEMENT'))
    with pytest.raises(ValueError, match='node count'):
        schematics.mesh_svg(paths)
    write_deck(paths[-1], .5)
    with pytest.raises(ValueError, match='junction spacing'):
        schematics.mesh_svg(paths)


def test_appendix_mesh_matches_quarter_block_counts():
    report = (schematics.DOCS / "calculix-nozzle-report.html").read_text(encoding="utf-8")
    assert report.index('id="appendix"') < report.index('src="nozzle-mesh.svg"')
    svg = ET.parse(schematics.DOCS / "nozzle-mesh.svg")
    labels = [t.text for t in svg.iter("{http://www.w3.org/2000/svg}text")]
    overview, *sections = svg.findall(".//{*}g[@stroke]")
    assert len(overview) > 0
    assert len(sections) == 4
    for split, section in enumerate(sections):
        k = 4 + split
        # Three k by k grids share two interfaces, each k edges long.
        lines = section.findall("{*}polyline")
        assert len(lines) == 3 * 2 * k * (k + 1) - 2 * k
        assert all(len(line.attrib["points"].split()) == 3 for line in lines)
        # Count the plan quads and boundary edges in nozzle_vessel.geo.
        faces = 16 * (2 * k + 12) + 28 * 8 + 28 * 40 + 8 * 40
        perimeter = 16 + 2 * (2 * k + 12) + 28 + 48 + 36 + 40
        edges = 2 * faces + perimeter // 2
        corners = edges - faces + 1  # Euler, simply connected quarter
        # Each plane has corners and edge midsides. Each extrusion adds
        # vertical midsides. The 16 by k neck shares its base with the shell.
        shell = (k + 1) * (corners + edges) + k * corners
        neck = (k + 12) * (2 * 17 * (k + 1) + 16 * (k + 1) + 17 * k)
        assert f"{shell + neck:,} nodes" in labels
        assert f"{k * faces + 16 * k * (k + 12):,} bricks" in labels
        assert f"h = {2.5 / 2**split:g} mm" in labels
