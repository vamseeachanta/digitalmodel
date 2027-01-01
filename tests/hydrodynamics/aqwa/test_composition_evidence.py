"""AQWA extraction for verification composition (#5281). The recorded ship DAT
and LIS are native; the small decks are synthetic. Nothing here sets readiness."""
from pathlib import Path

import pytest

from digitalmodel.hydrodynamics.aqwa.composition_evidence import (
    aqwa_generated_lids, aqwa_panel_domain,
)

ROOT = Path(__file__).resolve().parents[3] / 'docs/domains/aqwa/examples/03_dat/001_ship_raos'
HEAD = '* Hydrodynamic Solver Unit System : Metric: kg, m [N]\n'
BANNER = '*********************************** DECK  {} ************************************\n'


def _node(node_id, x, y, z):
    """One deck-1 line in the recorded layout: id cols 7-11, X/Y/Z 10 wide from col 21."""
    return f'     1{node_id:>5}{"":9}{x:>10}{y:>10}{z:>10}'


NODES = [_node(1, '0.', '0.', '-1.'), _node(2, '1.', '0.', '-1.'), _node(3, '0.', '1.', '-1.')]
PANEL = '     1TPPL DIFF   15(1)(    1)(    2)(    3)'


def _deck(nodes=NODES, panels=(PANEL,), head=HEAD, strc='      STRC        1'):
    return (head + BANNER.format(1) + '          COOR\n      NOD5\n' + strc + '\n'
            + ''.join(n + '\n' for n in nodes) + ' END\n' + BANNER.format(2)
            + '          ELM1      body\n' + ''.join(p + '\n' for p in panels)
            + ' END\n          FINI\n' + BANNER.format(3))


@pytest.fixture(scope='module')
def ship():
    return aqwa_panel_domain((ROOT / '001_ship_raos.dat').read_text())


def test_ship_dat_lists_every_node_and_panel(ship):
    assert ship['unit'] == 'm' and ship['readiness'] == 'NOT_EVALUATED'
    # Deck 1: 6105 node lines; deck 2: 5931 QPPL + 52 TPPL + 1 PMAS.
    assert len(ship['nodes']) == 6105 and len(ship['cells']) == 5983
    assert sum(len(c) == 4 for c in ship['cells']) == 5931
    assert ship['point_masses'] == 1
    assert ship['generated'] == ['ILID AUTO 21']
    assert ship['nodes'][0] == [149.10987, -18.016252, 0.0]   # node 10, first line


def test_lis_lid_is_solver_generated_and_follows_the_dat_listing(ship):
    lids = aqwa_generated_lids((ROOT / '001_SHIP_RAOS.LIS').read_text(errors='replace'))
    assert lids == [{'structure': 1, 'group': 21, 'nodes': [6106, 8895],
                     'panels': [5985, 8615], 'readiness': 'NOT_EVALUATED'}]
    # The 2631 lid panels sit after the 5984 listed elements, so the DAT
    # listing alone is not the solved domain.
    assert lids[0]['nodes'][0] == len(ship['nodes']) + 1
    assert lids[0]['panels'][0] == len(ship['cells']) + ship['point_masses'] + 1


def test_moved_node_is_carried_into_domain_not_hidden():
    moved = [_node(1, '0.', '-10.', '-1.')] + NODES[1:]
    domain = aqwa_panel_domain(_deck(nodes=moved))
    assert domain['nodes'][0] == [0.0, -10.0, -1.0] and domain['generated'] == []


@pytest.mark.parametrize('change', [
    {'nodes': [_node(1, 'nan', '0.', '-1.'), *NODES[1:]]},
    {'nodes': [_node(1, '1e400', '0.', '-1.'), *NODES[1:]]},
    {'nodes': [_node(1, '0j', '0.', '-1.'), *NODES[1:]]},
    {'nodes': [_node(1, 'True', '0.', '-1.'), *NODES[1:]]},
    {'nodes': [_node(1, '', '0.', '-1.'), *NODES[1:]]},
    {'nodes': [_node(1, '0.', '0.', '-1.') + '9', *NODES[1:]]},     # overlong line
    {'nodes': [NODES[0], NODES[0], NODES[2]]},                # duplicate id
    {'nodes': [_node(0, '0.', '0.', '-1.'), *NODES[1:]]},
    {'nodes': [_node('1.5', '0.', '0.', '-1.'), *NODES[1:]]},
    {'nodes': ['     2' + NODES[0][6:], *NODES[1:]]},          # other line kind
    {'panels': ['     1TPPL DIFF   15(1)(    1)(    2)(    9)']},   # missing node
    {'panels': ['     1TPPL DIFF   15(1)(    1)(    2)(    2)']},   # repeated node
    {'panels': ['     1QPPL DIFF   15(1)(    1)(    2)(    3)']},   # quad of three
    {'panels': ['     1TUBE        15(1)(    1)(    2)']},           # unsupported
    {'panels': []},
    {'strc': '      STRC        2'},
    {'head': '* Hydrodynamic Solver Unit System : Imperial\n'},
])
def test_malformed_deck_refuses(change):
    with pytest.raises(ValueError):
        aqwa_panel_domain(_deck(**change))


@pytest.mark.parametrize('fn', [aqwa_panel_domain, aqwa_generated_lids])
@pytest.mark.parametrize('bad', [None, b'text', 1, True, ['x']])
def test_nontext_refuses(fn, bad):
    with pytest.raises(ValueError):
        fn(bad)


LID = ('A U T O - G E N E R A T E D   L I D   M E S H   F O R   S T R U C T U R E   #   1\n'
       'ELEMENT GROUP NUMBER . . =  21\nSTARTING NODE SEQUENCE NUMBER . =  6106\n'
       'FINISHING NODE SEQUENCE NUMBER . =  8895\nSTARTING PANEL SEQUENCE NUMBER . = 5985\n'
       'FINISHING PANEL SEQUENCE NUMBER . = 8615\n')


@pytest.mark.parametrize('text', [
    LID.replace('8615', ''), LID.replace('= 5985', '= 9000'), LID.replace('6106', '0'),
    LID.replace('FINISHING PANEL', 'LAST PANEL'),
])
def test_incomplete_or_inverted_lid_block_refuses(text):
    with pytest.raises(ValueError):
        aqwa_generated_lids(text)


def test_lis_without_lid_returns_empty_list():
    assert aqwa_generated_lids('NO LID HERE\n') == []


def test_end_field_keeps_second_triangle():
    nodes = NODES + [_node(4, '1.', '1.', '-1.')]
    final = ' END 1TPPL DIFF   16(1)(    2)(    4)(    3)'
    domain = aqwa_panel_domain(_deck(nodes, (PANEL, final)))
    assert domain['cells'] == [[0, 1, 2], [1, 3, 2]]  # two half-square-metre panels


def _sha(raw):
    import hashlib
    return hashlib.sha256(raw.replace(b'\r\n', b'\n')).hexdigest()


def test_dat_file_extraction_binds_domain_to_original_bytes(ship):
    from digitalmodel.hydrodynamics.aqwa.composition_evidence import aqwa_panel_domain_from_file
    path = ROOT / '001_ship_raos.dat'
    raw = path.read_bytes()
    out = aqwa_panel_domain_from_file(path)
    assert out['artifact'] == {'path': str(path), 'bytes': len(raw), 'sha256': _sha(raw)}
    assert {k: v for k, v in out.items() if k != 'artifact'} == ship


def test_lis_file_extraction_binds_lids_to_original_bytes():
    from digitalmodel.hydrodynamics.aqwa.composition_evidence import aqwa_generated_lids_from_file
    path = ROOT / '001_SHIP_RAOS.LIS'
    raw = path.read_bytes()
    out = aqwa_generated_lids_from_file(path)
    assert out['lids'] == aqwa_generated_lids(raw.decode('utf-8'))
    assert out['lids'][0]['nodes'] == [6106, 8895] and out['readiness'] == 'NOT_EVALUATED'
    assert out['artifact'] == {'path': str(path), 'bytes': len(raw), 'sha256': _sha(raw)}


def test_dat_digest_follows_content_not_line_endings(tmp_path):
    from digitalmodel.hydrodynamics.aqwa.composition_evidence import aqwa_panel_domain_from_file
    lf, crlf = tmp_path / 'lf.dat', tmp_path / 'crlf.dat'
    lf.write_bytes(_deck().encode())
    crlf.write_bytes(_deck().replace('\n', '\r\n').encode())
    a, b = aqwa_panel_domain_from_file(lf), aqwa_panel_domain_from_file(crlf)
    assert a['artifact']['sha256'] == b['artifact']['sha256']
    assert a['artifact']['bytes'] < b['artifact']['bytes'] and a['nodes'] == b['nodes']


@pytest.mark.parametrize('bad', [None, True, 1, b'deck.dat', ['deck.dat'], ''])
def test_dat_file_nonpath_refuses(bad):
    from digitalmodel.hydrodynamics.aqwa.composition_evidence import aqwa_panel_domain_from_file
    with pytest.raises(ValueError):
        aqwa_panel_domain_from_file(bad)


def test_missing_undecodable_or_unaccepted_files_refuse(tmp_path):
    from digitalmodel.hydrodynamics.aqwa import composition_evidence as ce
    bad = tmp_path / 'bad.dat'
    bad.write_bytes(b'\xff\xfe' + _deck().encode())
    wrong = tmp_path / 'wrong.dat'
    wrong.write_text(_deck(head=''))
    for path in (tmp_path / 'absent.dat', tmp_path, bad, wrong):
        with pytest.raises(ValueError):
            ce.aqwa_panel_domain_from_file(path)
    with pytest.raises(ValueError):
        ce.aqwa_generated_lids_from_file(bad)
