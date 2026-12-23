"""Offline checks of the AIC-06 switchboard thermal-codes research note.

Covers the review points of PR 5866 (round 2): the lower-of terminal rule,
the IEC 61439-2 edition and combined-route conditions, UL 891 scope and
joint-limit attribution, the A08 cross-section basis, the plating copper
comparison and the attribution of validation evidence.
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
    """Lower-of rule, ABB W1 Table 7.1 note b (IEC 61439-1:2011 Table 6)."""
    if component_limit_k is not None:
        rise = min(component_limit_k, 70.0)
    elif product_standard_k is not None:
        rise = min(product_standard_k, 70.0)
    else:
        rise = 70.0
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
