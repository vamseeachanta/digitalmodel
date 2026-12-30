"""OrcaFlex extraction for verification composition (#5281). The A01 and
catenary decks are native; the small decks are synthetic. Nothing here sets
readiness."""
from pathlib import Path

import datetime

import numpy as np
import pytest

from digitalmodel.orcaflex.composition_evidence import orcaflex_line_domain

DOCS = Path(__file__).resolve().parents[2] / 'docs'
A01 = DOCS / 'domains/orcaflex/examples/modular/A01'
PARTS = ('01_general.yml', '05_line_types.yml', '07_lines.yml')
C1 = DOCS / 'benchmarks/catenary_closed_form/inputs/catenary_c1_plain.yml'


def _deck(model):
    return [(A01 / model / 'includes' / p).read_text(encoding='utf-8') for p in PARTS]


CLASH = 'LineType, Length, TargetSegmentLength, ClashCheck'


def _yml(sections='[[pipe, 10, 1]]', rep='Finite element', units='SI', types='[{Name: pipe}]',
         key='LineType, Length, TargetSegmentLength'):
    return (f'General: {{UnitsSystem: {units}}}\nLineTypes: {types}\n'
            f'Lines:\n- Name: L1\n  Representation: {rep}\n  {key}: {sections}\n')


def test_native_catenary_riser_rounds_each_section_to_nearest():
    out = orcaflex_line_domain(_deck('A01 Catenary riser'), 'Catenary Hose')
    # 90/3 = 30, 20/0.5 = 40, 20/3 = 6.67 -> 7 segments.
    assert [s['segments'] for s in out['sections']] == [30, 40, 7]
    assert len(out['nodes']) == 78 and out['nodes'][70] == 110.0 and out['nodes'][-1] == 130.0
    assert out['readiness'] == 'NOT_EVALUATED' and out['unit'] == 'm'
    assert np.isclose(out['nodes'][71] - out['nodes'][70], 20 / 7, rtol=1e-12)


def test_native_benchmark_single_file_deck():
    out = orcaflex_line_domain([C1.read_text(encoding='utf-8')], 'catenary_c1')
    assert out['sections'][0]['segments'] == 600 and out['nodes'][-1] == 600.0


@pytest.mark.parametrize('lowercase', [False, True], ids=['canonical', 'lowercase'])
def test_c1_refuses_length_calculated_after_section_table(lowercase):
    deck = C1.read_text(encoding='utf-8').replace('  LengthAndEndOrientations: Explicit\n', '')
    header = 'LineType, Length, TargetSegmentLength'
    mode = 'LengthAndEndOrientations'
    if lowercase:
        deck = deck.replace(header, header.lower())
        mode = mode.lower()
    # The fixed ends are hypot(520, 150) m apart, so the 600 m table is stale.
    deck += f'  {mode}: Calculated from end positions\n'
    with pytest.raises(ValueError, match='LengthAndEndOrientations'):
        orcaflex_line_domain([deck], 'catenary_c1')


@pytest.mark.parametrize('mode', ['.nan', 'null', 'false', '[]', '2026-01-01', 'Explicitly'])
def test_refuses_invalid_length_mode(mode):
    with pytest.raises(ValueError, match='LengthAndEndOrientations'):
        orcaflex_line_domain([_yml() + f'  lengthandendorientations: {mode}\n'], 'L1')


def test_native_half_ratio_is_not_settled_by_the_deck():
    deck = _deck('A01 Lazy wave riser')
    with pytest.raises(ValueError, match='section 1'):         # 50 / 4 = 12.5
        orcaflex_line_domain(deck, '10" Lazy Wave Distributed')
    out = orcaflex_line_domain(deck, '10" Lazy Wave Distributed', half_counts={1: 13})
    assert [s['segments'] for s in out['sections']] == [13, 30, 50, 40, 5]
    assert len(out['nodes']) == 139 and out['nodes'][-1] == 190.0
    assert out['sections'][0]['count_source'] == 'half_counts'
    low = orcaflex_line_domain(deck, '10" Lazy Wave Distributed',
                               half_counts={np.int32(1): np.int64(12)})
    assert low['sections'][0]['segments'] == 12 and len(low['nodes']) == 138


@pytest.mark.parametrize('length, target, count', [
    ('1.1', '0.1', 11),     # 11.000000000000002 must not become 12
    ('0.3', '0.1', 3),      # 2.9999999999999996
    ('0.7', '0.1', 7),
    ('10', '4', 2),         # 2.5 - half, resolved below
    ('10', '3', 3),         # 3.33
    ('11', '3', 4),         # 3.67
    ('1', '1', 1),
    ('0.6', '1', 1),
])
def test_edges_built_from_decimal_inputs(length, target, count):
    half = {1: count} if length == '10' and target == '4' else None
    out = orcaflex_line_domain([_yml(f'[[pipe, {length}, {target}]]')], 'L1', half_counts=half)
    assert out['sections'][0]['segments'] == count
    assert out['nodes'][0] == 0.0 and out['nodes'][-1] == float(length)


def test_half_ratio_from_decimal_steps_counts_as_half():
    deck = [_yml('[[pipe, 0.35, 0.1]]')]                  # 3.4999999999999996
    with pytest.raises(ValueError, match='half'):
        orcaflex_line_domain(deck, 'L1')
    assert orcaflex_line_domain(deck, 'L1', half_counts={1: 3})['sections'][0]['segments'] == 3


@pytest.mark.parametrize('texts, name, half', [
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: 4}),         # not floor or ceil of 2.5
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: True}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: 2.0}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: np.int32(2), 2: 1}),   # no section 2
    ([_yml('[[pipe, 10, 4]]')], 'L1', {'1': 2}),                  # text key
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: np.timedelta64(2)}),    # a NumPy integer
    ([_yml('[[pipe, 10, 4]]')], 'L1', {np.timedelta64(1): 2}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: np.bool_(True)}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {np.bool_(True): 2}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: np.ma.masked}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: np.ma.masked_array(2, mask=True)}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: 2 + 0j}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: float('nan')}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: None}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: datetime.timedelta(2)}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {1: np.datetime64(2, 'D')}),
    ([_yml('[[pipe, 10, 4]]')], 'L1', {0: 2}),                    # sections start at 1
    ([_yml()], 'L1', {1: 10}),                         # not a half section
    ([_yml()], 'L1', [10]),
    ([_yml('[[pipe, 1, 4]]')], 'L1', None),             # 0.25 rounds to no segment
    ([_yml('[[pipe, 2, 4]]')], 'L1', {1: 0}),           # 0.5: only 1 can resolve
    ([_yml('[[other, 10, 1]]')], 'L1', None),            # line type not defined
    ([_yml(types='[{Name: pipe}, {Name: pipe}]')], 'L1', None),
    ([_yml(rep='Analytic catenary')], 'L1', None),
    ([_yml(units='Inch')], 'L1', None),
    ([_yml().replace('General: {UnitsSystem: SI}\n', '')], 'L1', None),
    ([_yml(), 'General: {UnitsSystem: SI}\n'], 'L1', None),   # General twice
    ([_yml(), _yml()], 'L1', None),                          # line listed twice
    ([_yml()], 'L2', None),
    ([_yml(key='LineType, Length, NumberOfSegments')], 'L1', None),
    ([_yml('[[pipe, 10, ~]]')], 'L1', None),
    ([_yml('[[pipe, .nan, 1]]')], 'L1', None),
    ([_yml('[[pipe, 10, .inf]]')], 'L1', None),
    ([_yml('[[pipe, -10, 1]]')], 'L1', None),
    ([_yml('[[pipe, 0, 1]]')], 'L1', None),
    ([_yml('[[pipe, Yes, 1]]')], 'L1', None),
    ([_yml('[[pipe, "10", 1]]')], 'L1', None),
    ([_yml('[[pipe, 2001-12-14, 1]]')], 'L1', None),          # YAML date
    ([_yml('[[pipe, 12:30, 1]]')], 'L1', None),               # YAML 1.1 base 60: 750
    ([_yml('[[pipe, 10, 1:30.5]]')], 'L1', None),             # YAML 1.1 base 60: 90.5
    ([_yml('[[pipe, 1000, 1:30.5]]')], 'L1', None),           # main: 1000/90.5 -> 11
    ([_yml('[[pipe, !!int 12:30, 1]]')], 'L1', None),         # explicit tag, base 60
    ([_yml('[[pipe, 1000, !!float 1:30.5]]')], 'L1', None),
    ([_yml('[[pipe, 10, 1, Yes]]')], 'L1', None),             # 4 cells, 3-column key
    ([_yml('[[pipe, 10, 1]]', key=CLASH)], 'L1', None),       # 3 cells, 4-column key
    ([_yml('[[pipe, 10]]')], 'L1', None),
    ([_yml('[]')], 'L1', None),
    (['Lines: ['], 'L1', None),
    ([None], 'L1', None),
    (_yml(), 'L1', None),                                  # a bare str, not a list
    ([b'bytes'], 'L1', None),
    ([_yml()], np.int32(1), None),
    ([_yml()], True, None),
])
def test_refuses_unbound_or_malformed_input(texts, name, half):
    with pytest.raises(ValueError):
        orcaflex_line_domain(texts, name, half_counts=half)


def test_half_step_at_one_half_resolves_only_to_one_segment():
    out = orcaflex_line_domain([_yml('[[pipe, 2, 4]]')], 'L1', half_counts={1: 1})
    assert out['nodes'] == [0.0, 2.0]


def test_first_last_and_shared_boundary_nodes():
    out = orcaflex_line_domain([_yml('[[pipe, 2, 1], [pipe, 3, 1.5]]')], 'L1')
    assert out['nodes'] == [0.0, 1.0, 2.0, 3.5, 5.0]
    assert out['sections'][1] == {'line_type': 'pipe', 'length': 3.0, 'target': 1.5,
                                  'segments': 2, 'count_source': 'rounded'}


def test_base60_text_elsewhere_in_the_deck_is_harmless():
    # Outside the table a base-60 scalar stays text and changes nothing.
    text = _yml().replace('- Name: L1\n', '- Name: L1\n  Note: 12:30\n')
    assert orcaflex_line_domain([text], 'L1')['nodes'][-1] == 10.0


def test_clash_check_row_and_numpy_integer_half_count():
    out = orcaflex_line_domain([_yml('[[pipe, 10, 4, Yes]]', key=CLASH)], 'L1',
                               half_counts={np.int64(1): np.int64(3)})
    # 10/4 = 2.5 (half step); 3 segments of 10/3 each.
    assert out['sections'][0]['segments'] == 3
    assert out['nodes'][-1] == 10.0 and len(out['nodes']) == 4


@pytest.mark.parametrize('edit', [
    'Length[1]: 20', 'TargetSegmentLength[1]: 2', 'NumberOfSections: 1',
    'LineType[1]: other', 'NumberOfSegments[1]: 5', 'Length, TargetSegmentLength: [[20, 1]]',
    'length[1]: 20', 'targetsegmentlength[1]: 2', 'NUMBEROFSECTIONS: 1',
    'lInEtYpE[1]: other', 'numberOfSegments[1]: 5', 'length, TARGETsegmentLength: [[20, 1]]',
    'ClashCheck, leNGth[1]: [[Yes, 20]]',
])
def test_refuses_section_edits_instead_of_reporting_the_original_mesh(edit):
    deck = _yml('[[pipe, 10, 1], [pipe, 20, 1]]') + f'  {edit}\n'
    with pytest.raises(ValueError, match='section'):
        orcaflex_line_domain([deck], 'L1')


@pytest.mark.parametrize('header, column', [
    ('linetype, length, targetsegmentlength', 'ClashCheck'),
    ('LineType, Length, TargetSegmentLength', 'cLASHcheck'),
])
def test_refuses_one_row_clash_column_after_two_sections(header, column):
    deck = _yml('[[pipe, 10, 1], [pipe, 20, 1]]', key=header) + f'  {column}: [Yes]\n'
    with pytest.raises(ValueError, match='unsupported section edit'):
        orcaflex_line_domain([deck], 'L1')


@pytest.mark.parametrize('directive', ['IncludeFile', 'includefile', 'INCLUDEfile'])
@pytest.mark.parametrize('fragments', [[], ['Length[1]: 20\n']], ids=['missing', 'supplied'])
def test_refuses_unresolved_line_include(fragments, directive):
    # The edit continues inside L1. At a 1 m target it changes 10 segments to 20.
    deck = _yml() + f'  {directive}: edit.yml\n'
    with pytest.raises(ValueError, match='IncludeFile'):
        orcaflex_line_domain([deck, *fragments], 'L1')


@pytest.mark.parametrize('deck', [
    'General: {UnitsSystem: SI}\n' + _yml(),
    _yml() + '  LineType, Length, TargetSegmentLength: [[pipe, 20, 1]]\n',
    _yml().replace('UnitsSystem: SI', 'UnitsSystem: Inch, UnitsSystem: SI'),
    _yml() + 'gENERAL: {UnitsSystem: Inch}\n',
    _yml().replace('UnitsSystem: SI', 'UnitsSystem: SI, unitssystem: Inch'),
    _yml() + 'linetypes: []\n',
    _yml() + 'LINES: []\n',
    _yml() + '  name: L2\n',
    _yml() + '  rEPRESENTATION: Analytic catenary\n',
    _yml() + '  LengthAndEndOrientations: Calculated from end positions\n'
             '  lengthandendorientations: Explicit\n',
    _yml() + '  lineTYPE, Length, TARGETSEGMENTLENGTH: [[pipe, 20, 1]]\n',
    _yml('[[pipe, 10, 1, Yes]]', key=CLASH) + f'  {CLASH.lower()}: [[pipe, 20, 1, Yes]]\n',
])
def test_refuses_duplicate_model_keys(deck):
    with pytest.raises(ValueError, match='duplicate'):
        orcaflex_line_domain([deck], 'L1')


def test_data_names_ignore_case_but_object_names_are_preserved():
    deck = _yml('[[Pipe, 10, 4]]', types='[{NAME: Pipe}]',
                key='linetype, LENGTH, TargetSegmentLength').replace('Lines:', 'lines:')
    out = orcaflex_line_domain([deck], 'L1', half_counts={np.int32(1): np.int32(2)})
    assert out['line'] == 'L1' and out['sections'][0]['line_type'] == 'Pipe'
    assert out['nodes'] == [0.0, 5.0, 10.0]


@pytest.mark.parametrize('deck', [
    _yml(types='.nan'), _yml().replace('Lines:\n', 'Lines: .nan\nOther:\n'),
    _yml(types='[{Name: [pipe]}]'),
])
def test_invalid_collections_and_names_raise_value_error(deck):
    with pytest.raises(ValueError):
        orcaflex_line_domain([deck], 'L1')


def test_file_extraction_binds_include_files_in_order():
    import hashlib
    from digitalmodel.orcaflex.composition_evidence import orcaflex_line_domain_from_files
    paths = [A01 / 'A01 Catenary riser' / 'includes' / p for p in PARTS]
    out = orcaflex_line_domain_from_files(paths, 'Catenary Hose')
    expected = orcaflex_line_domain(_deck('A01 Catenary riser'), 'Catenary Hose')
    assert {k: v for k, v in out.items() if k != 'artifacts'} == expected
    assert [a['path'] for a in out['artifacts']] == [str(p) for p in paths]
    for artifact, path in zip(out['artifacts'], paths):
        raw = path.read_bytes()
        assert artifact == {'path': str(path), 'bytes': len(raw),
                            'sha256': hashlib.sha256(raw.replace(b'\r\n', b'\n')).hexdigest()}


def test_file_extraction_passes_half_counts_and_refuses_bad_paths(tmp_path):
    from digitalmodel.orcaflex.composition_evidence import orcaflex_line_domain_from_files
    deck = tmp_path / 'half.yml'
    deck.write_text(_yml(sections='[[pipe, 10, 4]]'))        # 10 / 4 = 2.5
    with pytest.raises(ValueError, match='section 1'):
        orcaflex_line_domain_from_files([deck], 'L1')
    out = orcaflex_line_domain_from_files((deck,), 'L1', half_counts={1: 3})
    assert out['sections'][0]['segments'] == 3 and len(out['artifacts']) == 1
    bad = tmp_path / 'bad.yml'
    bad.write_bytes(b'\xff' + _yml().encode())
    for paths in ([], str(deck), [tmp_path / 'absent.yml'], [bad], [b'half.yml'], None):
        with pytest.raises(ValueError):
            orcaflex_line_domain_from_files(paths, 'L1')


@pytest.mark.parametrize('address', ['catenary_c1', 'CATENARY_C1', 'Catenary_C1'])
def test_refuses_top_level_edit_addressed_to_the_line(address):
    # The edit sets a 2 m target, so the line would mesh as 600 / 2 = 300 segments.
    deck = C1.read_text(encoding='utf-8').replace(
        'LineType, Length, TargetSegmentLength', 'linetype, length, targetsegmentlength')
    edit = f'{address}:\n  TargetSegmentLength[1]: 2\n'
    for texts in ([deck + edit], [deck, edit]):
        with pytest.raises(ValueError, match='top-level'):
            orcaflex_line_domain(texts, 'catenary_c1')


def test_refuses_repeated_object_sequences_across_texts():
    # A new Lines sequence replaces the collection, so catenary_c1 is no longer in it.
    first = C1.read_text(encoding='utf-8').replace('Lines:', 'lines:')
    second = ('Lines:\n- Name: NewLine\n  Representation: Finite element\n'
              '  LineType, Length, TargetSegmentLength: [[catenary_c1_type, 100, 1]]\n')
    with pytest.raises(ValueError, match='Lines'):
        orcaflex_line_domain([first, second], 'catenary_c1')
    types = 'LineTypes:\n- Name: catenary_c1_type\n'
    with pytest.raises(ValueError, match='LineTypes'):
        orcaflex_line_domain([first, types], 'catenary_c1')


def test_line_names_match_without_case_but_only_once():
    deck = _yml().replace('- Name: L1', '- Name: l1')
    assert orcaflex_line_domain([deck], 'L1')['line'] == 'l1'
    two = _yml() + (
        '- Name: l1\n  Representation: Finite element\n'
        '  LineType, Length, TargetSegmentLength: [[pipe, 10, 2]]\n')
    with pytest.raises(ValueError, match='exactly one line'):
        orcaflex_line_domain([two], 'L1')
    with pytest.raises(ValueError, match='line type'):
        orcaflex_line_domain([_yml(types='[{Name: pipe}, {Name: PIPE}]')], 'L1')
