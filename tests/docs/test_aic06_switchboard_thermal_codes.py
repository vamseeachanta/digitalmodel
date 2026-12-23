"""Offline checks of the AIC-06 switchboard thermal-codes research note.

Covers the review points of PR 5866. Round 2: the lower-of terminal rule,
the IEC 61439-2 edition and combined-route conditions, UL 891 scope and
joint-limit attribution, the A08 cross-section basis, the plating copper
comparison and the attribution of validation evidence. Round 3: the P08
position, circuit-type and two air-temperature checks (BEAMA W2 6.9.4.1.3),
the single-lamination derivation (W2 6.9.5), the calculation-route
prerequisites (ABB W1 7.2) and the P12, P17 and P36 attributions. Round 4:
the device maker's conductor size in P05 (W1 7.2 point 3, printed p. 21),
NaN and NumPy inputs to the helpers, and the P08 loss scopes (W2 p. 26).
Round 5: the enclosure capacity set by the lowest device air temperature
(W2 6.9.4.1.1), P08 item iii as printed, P30 breaker mounting and the W25
Rac/Rdc range.
"""

import math
import re
from pathlib import Path

import pytest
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
    ambient_c = _finite(ambient_c, 'ambient_c')
    if ambient_c < 35.0:
        raise ValueError('below 35 degC the adjustment needs agreement (P18)')
    if component_limit_k is not None:
        rise = min(_finite(component_limit_k, 'component_limit_k'), 70.0)
    elif product_standard_k is not None:
        rise = min(_finite(product_standard_k, 'product_standard_k'), 70.0)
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
    variant = _finite(variant_air_c, 'variant_air_c')
    return bool(position_verified and same_type
                and variant <= _finite(reference_air_c, 'reference_air_c')
                and variant <= _finite(device_permissible_c, 'device_permissible_c'))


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


def _finite(value, name):
    """Reject NaN and infinities; accept NumPy scalars such as int32."""
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f'{name} must be finite, got {value}')
    return value


def required_conductor_mm2(size_for_125_mm2, maker_min_mm2=None):
    """ABB W1 7.2 point 3 (a) and (b): the larger of the 125 % size and the maker's size.

    max(400.0, nan) returns 400.0, so a NaN maker minimum would be silently
    dropped; it is rejected instead. None means the maker specifies no size.
    """
    required = _finite(size_for_125_mm2, 'size_for_125_mm2')
    if maker_min_mm2 is not None:
        required = max(required, _finite(maker_min_mm2, 'maker_min_mm2'))
    return required


def power_loss_method_verified(prerequisites_ok, inc_a, device_in_a, fitted_mm2,
                               size_for_125_mm2, maker_min_mm2, loss_w, enclosure_w):
    """Single-compartment route (P02): prerequisites, P04 and P05 before the watts."""
    if not prerequisites_ok:
        return False
    if _finite(inc_a, 'inc_a') > 0.8 * _finite(device_in_a, 'device_in_a'):
        return False
    if _finite(fitted_mm2, 'fitted_mm2') < required_conductor_mm2(size_for_125_mm2, maker_min_mm2):
        return False
    return _finite(loss_w, 'loss_w') <= _finite(enclosure_w, 'enclosure_w')


def test_round4_point1_device_maker_conductor_size_before_watts():
    # 500 A circuit on a 630 A device: 0.80 x 630 = 504 A, so P04 passes.
    assert math.isclose(0.8 * 630, 504.0) and 500 <= 0.8 * 630
    # Sizing target 1.25 x 500 = 625 A. Hypothetical areas: table 400 mm2,
    # device instructions 500 mm2. 400 mm2 fitted is 100 mm2 short.
    assert 1.25 * 500 == 625.0 and 500 - 400 == 100
    assert required_conductor_mm2(400, 500) == 500.0
    assert required_conductor_mm2(400) == 400.0
    # 10 W margin (100 - 90), but the conductor is too small: not verified.
    assert not power_loss_method_verified(True, 500, 630, 400, 400, 500, 90, 100)
    # Equality at 500 mm2 passes (losses then taken for the 500 mm2 fitted).
    assert power_loss_method_verified(True, 500, 630, 500, 400, 500, 90, 100)
    # No maker size: the 125 % size governs.
    assert power_loss_method_verified(True, 500, 630, 400, 400, None, 90, 100)
    # P04 still fails on its own: 510 A > 504 A.
    assert not power_loss_method_verified(True, 510, 630, 500, 400, 500, 90, 100)
    for text in (MD, _text(_record('P05')), _text(_record('P02')), _text(_record('P03'))):
        assert 'device manufacturer' in text or "device maker's" in text
    assert 'larger of' in _text(_record('P05')) and 'larger of' in MD
    assert 'before comparing watts' in MD
    assert 'before the loss comparison' in _text(_record('P02'))
    row = next(l for l in MD.splitlines() if l.startswith('| P05'))
    assert "maker's specified size" in row


def test_round4_unusual_inputs():
    np = pytest.importorskip('numpy')
    # NumPy integer types behave like plain numbers.
    assert required_conductor_mm2(np.int32(400), np.int32(500)) == 500.0
    assert not power_loss_method_verified(
        np.bool_(True), np.int32(500), np.int32(630), np.int32(400),
        np.int32(400), np.int32(500), np.int32(90), np.int32(100))
    assert power_loss_method_verified(
        np.bool_(True), np.int64(500), np.int64(630), np.int32(500),
        np.int32(400), np.int32(500), np.float32(90), np.float32(100))
    # NaN or infinity anywhere is rejected, not passed or silently dropped.
    assert max(400.0, float('nan')) == 400.0  # the trap the helper avoids
    for bad in (float('nan'), np.float64('nan'), float('inf')):
        with pytest.raises(ValueError):
            required_conductor_mm2(400, bad)
        with pytest.raises(ValueError):
            power_loss_method_verified(True, 500, 630, 500, 400, 500, bad, 100)
        with pytest.raises(ValueError):
            terminal_ceiling(bad)
    # NaN or infinite air temperatures are rejected by the P08 checks.
    for args in ((float('nan'), 50.0, 55.0), (50.0, float('nan'), 55.0),
                 (-float('inf'), 50.0, 55.0), (50.0, 50.0, float('inf'))):
        with pytest.raises(ValueError):
            p08_combined_route_verified(True, True, *args)
    with pytest.raises(ValueError):
        terminal_ceiling(35.0, float('inf'))
    assert p08_combined_route_verified(True, True, np.int32(50), np.int32(50), np.int32(55))


def test_round4_notes_p08_loss_scopes_and_p14_wording():
    p08 = _text(_record('P08'))
    assert 'exceeds neither' in p08
    assert 'not above 1600 A only' in p08 and 'counted twice' in p08
    assert 'circuits not above 1600 A only' in MD and 'counted once' in MD
    row = next(l for l in MD.splitlines() if l.startswith('| P14'))
    assert 'if inside' not in row and 'only reachable with the assembly opened' in row


def test_round3_notes_dc_ripple_carried_through():
    last = [l for l in MD.splitlines() if '800 VDC distribution' in l][-1]
    assert 'ripple' in last


def enclosure_capacity_w(device_air_c, published_w_by_rise_k):
    """BEAMA W2 6.9.4.1.1 (a) and (b): the enclosure capacity to compare with.

    Simple assessment when every device is suitable for 55 degC: the capacity
    at a rise not exceeding 20 K. Otherwise KM1 = lowest device temperature
    minus 35 degC, and the highest published rise below KM1. Returns None
    when no published rise qualifies (the method cannot verify the design).
    """
    temps = [_finite(v, 'device_air_c') for v in device_air_c]
    if not temps:
        raise ValueError('device_air_c is empty')
    points = {_finite(k, 'rise_k'): _finite(w, 'capacity_w')
              for k, w in published_w_by_rise_k.items()}
    if min(temps) >= 55.0:
        usable = [k for k in points if k <= 20.0]  # simple: not exceeding 20 K
    else:
        km1 = min(temps) - 35.0
        usable = [k for k in points if k < km1]  # detailed: below KM1
    return points[max(usable)] if usable else None


def test_round5_point1_enclosure_capacity_from_lowest_device_temperature():
    points = {20: 100.0, 15: 75.0}
    # All devices 55 degC: 55 - 35 = 20 K, 100 - 90 = +10 W.
    assert enclosure_capacity_w([55, 55], points) == 100.0
    assert enclosure_capacity_w([55, 55], points) - 90 == 10
    # Mixed 55 and 51 degC: 51 - 35 = 16 K, so 15 K applies; 75 - 90 = -15 W.
    assert 51 - 35 == 16
    cap = enclosure_capacity_w([55, 51], points)
    assert cap == 75.0 and cap - 90 == -15
    assert not power_loss_method_verified(True, 500, 630, 500, 400, 500, 90, cap)
    # Devices above 55 degC give no credit beyond the 20 K simple point.
    assert enclosure_capacity_w([70], {20: 100.0, 30: 140.0}) == 100.0
    # Round 6: W2 step 2(ii) takes the highest rise strictly below KM1.
    # 50 and 55 degC: KM1 = 50 - 35 = 15 K, so 10 K applies, not 15 K.
    three = {10: 50, 15: 75, 20: 100}
    w = enclosure_capacity_w([50, 55], three)
    assert w == 50 and w - 70 == -20 and 35 + 10 == 45
    assert not power_loss_method_verified(True, 500, 630, 500, 400, 500, 70, w)
    # With only the 15 K and 20 K points nothing is below 15 K.
    assert enclosure_capacity_w([50, 55], points) is None
    # The simple branch keeps the inclusive 20 K limit.
    assert enclosure_capacity_w([55], {20: 100}) == 100
    # Text: P02, the Markdown note and Table 8 all say below KM1.
    assert 'not above KM1' not in MD and 'below KM1' in MD
    assert 'strictly below KM1' in _text(_record('P02'))
    assert 'highest published rise below lowest' in MD
    # No published rise low enough: cannot verify.
    assert enclosure_capacity_w([45], points) is None
    np = pytest.importorskip('numpy')
    assert enclosure_capacity_w(np.array([55, 51], dtype=np.int32),
                                {np.int32(20): np.int32(100), np.int32(15): np.int32(75)}) == 75.0
    assert enclosure_capacity_w(np.array([50, 55], dtype=np.int32),
                                {np.int32(k): np.int32(v) for k, v in three.items()}) == 50
    for bad in ([55, float('nan')], [55, np.float64('nan')], []):
        with pytest.raises(ValueError):
            enclosure_capacity_w(bad, points)
    with pytest.raises(ValueError):
        enclosure_capacity_w([55], {float('nan'): 100.0})
    line = next(l for l in MD.splitlines() if '**Power-loss method (10.10.4.2).**' in l)
    assert 'before comparing watts' in line
    block = MD.split('**Power-loss method (10.10.4.2).**')[1].split('- **IEC TR 60890 (10.10.4.3).**')[0]
    for phrase in ('every device is suitable', 'lowest permissible surrounding air temperature',
                   'busbar supports', '75 − 90 = −15 W', '51 − 35 = 16 K'):
        assert phrase in block, phrase
    p02 = _text(_record('P02'))
    assert 'lowest permissible surrounding air temperature' in p02 and 'busbar supports' in p02
    assert '20 K top-of-enclosure rise [W2]' not in MD


def test_round5_point2_p08_item_iii_as_printed():
    assert 1600 - 1250 == 350
    p08 = _text(_record('P08'))
    for text in (MD, p08):
        assert 'not less than 1600 A' in text
        assert 'editorial error' in text
        assert 'open' in text and '40 W' in text
    assert "declared losses for other devices; and" not in MD


def test_round5_point3_p30_breaker_mounting():
    p30 = _record('P30')
    assert 'stationary' in _text(p30) and 'W50' in p30['sources'] and 'W51' in p30['sources']
    assert 'draw-out UL 1066 power breakers only' not in MD
    line = next(l for l in MD.splitlines() if 'UL 1066 power circuit breakers only' in l)
    assert 'stationary or draw-out' in line and 'common' in line


def test_round5_point4_w25_rac_rdc_range():
    line = next(l for l in MD.splitlines() if '**Skin and proximity factors.**' in l)
    assert '1.020' in line and '1.420' in line and 'from 1.035' not in line
    assert '1.035' in _text(_record('A06')) and '1.110' in _text(_record('A07'))
