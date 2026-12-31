"""OrcaWave extraction for verification composition (#5281). The WAMIT test01
cylinder YAML/GDF pair is native; the small decks are synthetic. Nothing here
sets readiness."""
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.orcawave_composition_evidence import (
    orcawave_body_domain,
)

ROOT = Path(__file__).resolve().parents[3] / 'docs/domains/orcawave/L00_validation_wamit'
BASE = ROOT / '2.2/OrcaWave v11.0 files/test02 with base mesh.yml'
EXTENDED = ROOT / '2.2/OrcaWave v11.0 files/test02 with extended mesh.yml'
GDF = ROOT / '2.2/OrcaWave v11.0 files/test01.gdf'

PANEL = ['1. 0. -1.', '1. 1. -1.', '2. 1. -1.', '2. 0. -1.']


def _gdf(isx=0, isy=0, rows=PANEL, neqn=1, ulen='1.0'):
    return (f'synthetic\n {ulen} 9.80665 ULEN, GRAV\n {isx} {isy} ISX, ISY\n {neqn} NEQN\n'
            + ''.join(r + '\n' for r in rows))


def _yml(symmetry='None', position='[0, 0, 0]', attitude='[0, 0, 0]', interior='No',
         lid='No', units='SI', fmt='Wamit gdf', included='Yes', dipole=''):
    return (f'UnitsSystem: {units}\nHasResonanceDampingLid: {lid}\nBodies:\n'
            f'  - BodyName: box\n    BodyMeshPosition: {position}\n'
            f'    BodyMeshAttitude: {attitude}\n    BodyIncludedInAnalysis: {included}\n'
            f'    BodyMeshFileName: box.gdf\n    BodyMeshFormat: {fmt}\n'
            f'    BodyMeshLengthUnits: m\n    BodyMeshSymmetry: {symmetry}\n'
            f'    BodyMeshDipolePanels: {dipole}\n'
            f'    BodyAddInteriorSurfacePanels: {interior}\n'
            '    BodyInteriorSurfacePanelMethod: Radial method\n')


def test_native_quarter_mesh_is_mirrored_to_the_solved_body():
    base = orcawave_body_domain(BASE.read_text(encoding='utf-8'), GDF.read_text(), 'test01.gdf')
    # The GDF states 256 panels (1024 vertex lines) with ISX = ISY = 1.
    assert base['stated_panels'] == 256 and base['readiness'] == 'NOT_EVALUATED'
    assert len(base['cells']) == 1024 and len(base['nodes']) == 4096
    assert base['generated'] == ['mirror about yz plane', 'mirror about xz plane']
    xyz = np.array(base['nodes'])
    assert xyz[:, 0].min() == -1.0 and xyz[:, 1].min() == -1.0   # R = 1 both sides
    assert base['nodes'][2] == [0.1243981, 0.012252143, -0.5]   # third GDF vertex line


def test_same_gdf_with_interior_panels_is_a_different_solved_domain():
    base = orcawave_body_domain(BASE.read_text(encoding='utf-8'), GDF.read_text(), 'test01.gdf')
    ext = orcawave_body_domain(EXTENDED.read_text(encoding='utf-8'), GDF.read_text(), 'test01.gdf')
    assert ext['nodes'] == base['nodes']
    assert ext['generated'] == base['generated'] + ['interior surface panels (Radial method)']


def test_position_moves_every_node_and_mirror_reverses_order():
    out = orcawave_body_domain(_yml('xz plane', position='[0.1, 0.2, 0.3]'),
                               _gdf(isy=1), 'box.gdf')
    assert out['generated'] == ['mirror about xz plane']
    assert out['nodes'][0] == [1.1, 0.2, -0.7]
    assert out['nodes'][5] == [1.1, -0.8, -0.7]        # y = -1 + 0.2 after the mirror
    assert out['cells'] == [[0, 1, 2, 3], [7, 6, 5, 4]]


def test_yz_mirror_negates_x_and_lid_is_recorded():
    out = orcawave_body_domain(_yml('yz plane', lid='Yes'), _gdf(isx=1), 'box.gdf')
    assert out['nodes'][4] == [-1.0, 0.0, -1.0]
    assert out['generated'] == ['mirror about yz plane', 'resonance damping lid']


@pytest.mark.parametrize('yml, gdf, name', [
    (_yml('xz plane'), _gdf(), 'box.gdf'),                 # settings say mirror, GDF does not
    (_yml(), _gdf(isx=1), 'box.gdf'),                      # GDF mirrors, settings do not
    (_yml(), _gdf(), 'other.gdf'),                         # mesh not the one named
    (_yml(attitude='[0, 0, 90]'), _gdf(), 'box.gdf'),      # rotation not handled
    (_yml(position='[nan, 0, 0]'), _gdf(), 'box.gdf'),     # YAML text, not a number
    (_yml(position='[.nan, 0, 0]'), _gdf(), 'box.gdf'),
    (_yml(position='[0, .inf, 0]'), _gdf(), 'box.gdf'),
    (_yml(position='[Yes, 0, 0]'), _gdf(), 'box.gdf'),     # YAML boolean
    (_yml(position='[0, 0]'), _gdf(), 'box.gdf'),
    (_yml(units='Inch'), _gdf(), 'box.gdf'),
    (_yml(fmt='Wamit pnl'), _gdf(), 'box.gdf'),
    (_yml(included='No'), _gdf(), 'box.gdf'),
    (_yml(dipole='[1]'), _gdf(), 'box.gdf'),
    (_yml(interior='Maybe'), _gdf(), 'box.gdf'),
    (_yml(lid='1'), _gdf(), 'box.gdf'),
    (_yml(symmetry='Circular'), _gdf(), 'box.gdf'),
    (_yml() + '  - BodyName: second\n', _gdf(), 'box.gdf'),
    ('Bodies: [', _gdf(), 'box.gdf'),
    (_yml(), _gdf(rows=PANEL[:3]), 'box.gdf'),             # one vertex short
    (_yml(), _gdf(rows=PANEL + PANEL[:1]), 'box.gdf'),     # one vertex over
    (_yml(), _gdf(rows=['nan 0. -1.'] + PANEL[1:]), 'box.gdf'),
    (_yml(), _gdf(rows=['1. 0.'] + PANEL[1:]), 'box.gdf'),
    (_yml(), _gdf(rows=['1. 0. True'] + PANEL[1:]), 'box.gdf'),
    (_yml(), _gdf(neqn=0, rows=[]), 'box.gdf'),
    (_yml(), _gdf(neqn='1.5'), 'box.gdf'),
    (_yml(), _gdf(isx=2), 'box.gdf'),
    (_yml(), _gdf(ulen='0'), 'box.gdf'),
    (_yml(), _gdf(ulen='inf'), 'box.gdf'),
    # After-merge read of #7256: WAMIT §6.1 requires both ULEN and GRAV.
    (_yml(), _gdf().replace(' 1.0 9.80665 ULEN, GRAV', ''), 'box.gdf'),      # blank line 2
    (_yml(), _gdf().replace(' 1.0 9.80665 ULEN, GRAV', ' 1.0'), 'box.gdf'),  # ULEN only
    (_yml(), _gdf().replace('9.80665', 'nan'), 'box.gdf'),
    (_yml(), _gdf().replace('9.80665', '0'), 'box.gdf'),
    (_yml(), _gdf().replace('9.80665', '-9.80665'), 'box.gdf'),
    (_yml(), _gdf().replace('9.80665', 'True'), 'box.gdf'),
    (_yml(), _gdf().replace('9.80665', '1+2j'), 'box.gdf'),
    (_yml(symmetry='[a]'), _gdf(), 'box.gdf'),             # unhashable YAML list
    (_yml(symmetry='{a: 1}'), _gdf(), 'box.gdf'),          # unhashable YAML map
    (None, _gdf(), 'box.gdf'),
    (True, _gdf(), 'box.gdf'),
    (_yml(), b'bytes', 'box.gdf'),
    (_yml(), _gdf(), np.int32(1)),
])
def test_refuses_unbound_or_malformed_input(yml, gdf, name):
    with pytest.raises(ValueError):
        orcawave_body_domain(yml, gdf, name)


def test_one_panel_on_the_edge_counts():
    out = orcawave_body_domain(_yml(), _gdf(), 'box.gdf')
    assert out['stated_panels'] == 1 and out['cells'] == [[0, 1, 2, 3]]
    assert out['generated'] == [] and out['unit'] == 'm'


def test_position_requires_clipping():
    rows = ["1 0 -1", "1 1 -1", "1 1 0", "1 0 0"]
    with pytest.raises(ValueError, match="clipping"):
        orcawave_body_domain(_yml(position="[0, 0, 0.5]"), _gdf(rows=rows), "box.gdf")


def test_warp_requires_solver_projection():
    with pytest.raises(ValueError, match="Nonplanar"):
        orcawave_body_domain(_yml(), _gdf(rows=[*PANEL[:3], "2 0 -0.8"]), "box.gdf")


def test_file_extraction_binds_native_pair_to_original_bytes():
    import hashlib
    from digitalmodel.hydrodynamics.diffraction.orcawave_composition_evidence import (
        orcawave_body_domain_from_files,
    )
    out = orcawave_body_domain_from_files(BASE, GDF, 'test01.gdf')
    expected = orcawave_body_domain(BASE.read_text(encoding='utf-8'), GDF.read_text(), 'test01.gdf')
    assert {k: v for k, v in out.items() if k != 'artifacts'} == expected
    records = []
    for role, path in (('yml', BASE), ('gdf', GDF)):
        raw = path.read_bytes()
        records.append({'role': role, 'path': str(path), 'bytes': len(raw),
                        'sha256': hashlib.sha256(raw.replace(b'\r\n', b'\n')).hexdigest()})
    assert out['artifacts'] == records


def test_file_extraction_digest_ignores_line_endings_and_refuses_bad_input(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.orcawave_composition_evidence import (
        orcawave_body_domain_from_files,
    )
    yml, gdf, crlf = tmp_path / 'box.yml', tmp_path / 'box.gdf', tmp_path / 'crlf.gdf'
    yml.write_text(_yml())
    gdf.write_bytes(_gdf().encode())
    crlf.write_bytes(_gdf().replace('\n', '\r\n').encode())
    lf_out = orcawave_body_domain_from_files(yml, gdf, 'box.gdf')
    crlf_out = orcawave_body_domain_from_files(yml, crlf, 'box.gdf')
    assert lf_out['artifacts'][1]['sha256'] == crlf_out['artifacts'][1]['sha256']
    assert lf_out['nodes'] == crlf_out['nodes']
    bad = tmp_path / 'bad.gdf'
    bad.write_bytes(b'\xff' + _gdf().encode())
    for args in ((yml, tmp_path / 'absent.gdf', 'box.gdf'), (yml, bad, 'box.gdf'),
                 (b'box.yml', gdf, 'box.gdf'), (yml, gdf, 'other.gdf'), ('', gdf, 'box.gdf')):
        with pytest.raises(ValueError):
            orcawave_body_domain_from_files(*args)
