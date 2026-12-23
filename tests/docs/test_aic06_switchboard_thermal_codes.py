"""Offline checks of the AIC-06 switchboard thermal-codes research note.

Covers the review points of PR 5866. Round 2: the lower-of terminal rule,
the IEC 61439-2 edition and combined-route conditions, UL 891 scope and
joint-limit attribution, the A08 cross-section basis, the plating copper
comparison and the attribution of validation evidence. Round 3: the P08
position, circuit-type and two air-temperature checks (BEAMA W2 6.9.4.1.3),
the single-lamination derivation (W2 6.9.5), the calculation-route
prerequisites (ABB W1 7.2) and the P12, P17 and P36 attributions.
"""

import math
import re
from pathlib import Path

import yaml

DOC_DIR = Path(__file__).resolve().parents[2] / 'docs/research/ai-compute-infrastructure'
STEM = 'aic-06-switchboard-thermal-codes'
MD = (DOC_DIR / f'{STEM}.md').read_text(encoding='utf-8')
RECORDS = yaml.safe_load((DOC_DIR / f'{STEM}.records.yaml').read_text(encoding='utf-8'))
SOURCES = yaml.safe_load((DOC_DIR / f'{STEM}.sources.yaml').read_text(encoding='utf-8'))
MM2_PER_IN2 = 25.4 ** 2


def _record(rid):
    for key in ('provisions', 'ampacity_records', 'loss_records'):
        for rec in RECORDS.get(key, []):
            if rec['id'] == rid:
                return rec
    raise KeyError(rid)


def _text(rec):
    return ' '.join(str(v) for v in rec.values())


def test_every_cited_source_exists():
    ids = {s['id'] for s in SOURCES['sources']}
    cited = set(re.findall(r'\bW\d+\b', MD))
    for key in ('provisions', 'ampacity_records', 'loss_records'):
        for rec in RECORDS[key]:
            cited.update(rec['sources'])
    assert cited <= ids, sorted(cited - ids)


def terminal_ceiling(ambient_c, component_limit_k=None, product_standard_k=None):
    """Lower-of rule, ABB W1 Table 7.1 note b (IEC 61439-1:2011 Table 6).

    The Table 6 rises are on a 35 degC basis. Above 35 degC the rise is cut by
    the excess ambient (P18), so the total stays at 35 + rise. Below 35 degC the
    adjustment needs agreement (W1), so it is not modelled here.
    """
    if ambient_c < 35.0:
        raise ValueError('below 35 degC the adjustment needs agreement (P18)')
    if component_limit_k is not None:
        rise = min(component_limit_k, 70.0)
    elif product_standard_k is not None:
        rise = min(product_standard_k, 70.0)
    else:
        rise = 70.0
    rise -= ambient_c - 35.0
    return ambient_c + rise


def test_point1_lower_of_terminal_rule():
    # Component limited to 60 K, measured rise 65 K at 35 degC.
    assert terminal_ceiling(35.0, component_limit_k=60.0) == 95.0
    assert 35.0 + 65.0 > terminal_ceiling(35.0, component_limit_k=60.0)
    assert terminal_ceiling(35.0, product_standard_k=80.0) == 105.0
    p13 = _text(_record('P13'))
    assert 'lower' in p13 and 'product standard' in p13 and '70 K' in p13
    assert 'lower of' in MD and '95 °C' in MD
    p16 = _text(_record('P16'))
    for phrase in ('mechanical strength', 'adjacent equipment', 'insulating material'):
        assert phrase in p16
        assert phrase in MD


def test_point2_edition_and_combined_route_conditions():
    assert 'IEC 61439-2:2021' not in MD.replace('BS EN IEC 61439-2:2021', '')
    assert 'IEC 61439-2:2020' in MD
    p08 = _text(_record('P08'))
    assert 'IEC 61439-2:2020' in p08 and 'BS EN IEC 61439-2:2021' in p08
    for phrase in ('natural cooling', 'same manufacturer', 'not higher', 'busbars'):
        assert phrase in p08, phrase
    # Repro: a 2500 A variant cannot use a 2000 A tested reference.
    assert 'uprating' in MD


def test_point3_ul891_scope_and_joint_attribution():
    p29 = _text(_record('P29'))
    assert '1000 V' in p29 and 'up to 600 V' not in p29
    assert 'up to 600 V and 6000 A' not in MD
    assert 'W41' in p29
    summary = MD.split('## 1.')[0]
    # The unplated 30 K limit must not be attributed to UL 891.
    line = next(l for l in summary.splitlines() if '**North American limits.**' in l)
    assert 'UL 891 unplated' in line and 'not established' in line


def test_point4_a08_single_cross_section_basis():
    area_in2 = 299.0 / MM2_PER_IN2
    assert math.isclose(area_in2, 0.46345, abs_tol=5e-6)
    density = 573.0 / area_in2
    assert math.isclose(density, 1236.38, abs_tol=0.01)
    assert round(density, -1) == 1240
    assert math.isclose(573 * 1.29 * 1.08, 798.30, abs_tol=0.01)
    a08 = _text(_record('A08'))
    assert '299 mm2' in a08 and 'uncoated' in a08 and '676 A' in a08
    assert 'painted' not in a08
    assert '0.465 in²' not in MD and '299 mm²' in MD
    assert 'painted bar' not in MD


def test_point5_plating_copper_comparison_bound_to_rise():
    assert math.isclose(65 / 30, 2.1667, abs_tol=1e-4)
    assert 'Plating halves the copper needed for a given rise limit' not in MD
    assert '30 K' in MD.split('**Copper use.**')[1].split('\n')[0]


def test_point6_validation_evidence_attribution():
    row = next(l for l in MD.splitlines() if l.startswith('| Thermal network'))
    assert 'W34' not in row and '+4.4 K / −3.5 K' in row
    assert 'one-dimensional' in MD and 'W42' in MD
    assert 'give no error statistics' not in MD
    assert 'RMSE' in MD


def test_p18_terminal_ceiling_above_35c():
    # 40 degC ambient: 70 K is cut to 65 K, total stays 105 degC.
    assert terminal_ceiling(40.0) == 105.0
    assert terminal_ceiling(40.0, component_limit_k=60.0) == 95.0
    try:
        terminal_ceiling(30.0)
    except ValueError:
        pass
    else:
        raise AssertionError('below 35 degC must not be silently accepted')


def p08_combined_route_verified(position_verified, same_type, variant_air_c,
                                reference_air_c, device_permissible_c):
    """BEAMA W2 6.9.4.1.3 conditions (c) and (e) and the two air checks."""
    return (position_verified and same_type
            and variant_air_c <= reference_air_c
            and variant_air_c <= device_permissible_c)


def test_round3_point1_p08_position_type_and_two_air_checks():
    # Circuit verified only at the bottom, moved to the top: fails (c).
    assert not p08_combined_route_verified(False, True, 50.0, 50.0, 55.0)
    # 52 degC variant, 50 degC reference, 55 degC device: 3 K device margin,
    # but 2 K hotter than the reference, so it fails.
    assert 55.0 - 52.0 == 3.0 and 52.0 - 50.0 == 2.0
    assert not p08_combined_route_verified(True, True, 52.0, 50.0, 55.0)
    assert p08_combined_route_verified(True, True, 50.0, 50.0, 55.0)
    p08 = _text(_record('P08'))
    for text in (MD, p08):
        for phrase in ('position and configuration', 'same general type',
                       'corresponding height of the reference design',
                       'permissible ambient air temperature'):
            assert phrase in text, phrase


def test_round3_point2_single_lamination_keeps_width_and_thickness():
    # Two 100 x 10 mm laminations tested at 2000 A.
    assert 2000 / (2 * 100 * 10) == 1.0
    # One 100 x 10 mm lamination at 50 %: same density.
    assert (0.5 * 2000) / (100 * 10) == 1.0
    # One 50 x 10 mm bar at 1000 A would double it, so it is not covered.
    assert 1000 / (50 * 10) == 2.0
    line = next(l for l in MD.splitlines() if '**Derivation by scaling.**' in l)
    assert 'same width and thickness' in line and 'all other' in line


def calc_route_applicable(even_losses, air_unimpeded, eddy_minimised_above_200a,
                          partition_open_share_of_compartment=None,
                          naturally_ventilated=True):
    """ABB W1 7.2 point 3 prerequisites, checked before any loss comparison."""
    ok = even_losses and air_unimpeded and eddy_minimised_above_200a
    if partition_open_share_of_compartment is not None and naturally_ventilated:
        ok = ok and partition_open_share_of_compartment >= 0.5
    return ok


def test_round3_point3_prerequisites_before_loss_comparison():
    # 500 A single compartment, 90 W loss, 100 W enclosure capacity.
    assert 100 - 90 == 10
    # 90 W concentrated behind a barrier that blocks circulation.
    assert not calc_route_applicable(False, False, True)
    assert not calc_route_applicable(True, True, True, 0.4)
    assert calc_route_applicable(True, True, True, 0.5)
    for phrase in ('approximately even distribution', 'not significantly impeded',
                   'above 200 A', 'horizontal cross-section of the compartment'):
        assert phrase in MD, phrase
    p02 = _text(_record('P02'))
    assert 'approximately even' in p02 and 'not significantly impeded' in p02
    p07 = _text(_record('P07'))
    assert 'horizontal cross-section of the compartment' in p07
    assert 'natural ventilation' in p07
    row = next(l for l in MD.splitlines() if l.startswith('| P07'))
    assert 'compartment' in row


def test_round3_point4_attributions():
    p12 = _record('P12')
    assert 'W1' not in p12['sources'] and 'W48' in p12['sources']
    assert 'W1 figure' not in str(p12['confirmation'])
    p17 = _record('P17')
    assert 'Annex O' not in str(p17['clause']) and '7.1' in str(p17['clause'])
    p36 = _record('P36')
    assert 'W45' in p36['sources']
    assert 'both vendor summaries' not in str(p36['confirmation'])
    assert '6 months' in str(p36['value'])
    # Condition 3 at month 12 is six months late.
    assert 12 - 6 == 6
    line = next(l for l in MD.splitlines() if '**NFPA 70B-2023.**' in l)
    assert 'Table 9.2.2' in line and '6 months' in line


def test_round3_notes_dc_ripple_carried_through():
    last = [l for l in MD.splitlines() if '800 VDC distribution' in l][-1]
    assert 'ripple' in last
