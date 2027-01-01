"""code_sensitivity: vertical acceleration at a tank point, ABS 5C-1-3/5.7 (2014) against IACS CSR Pt 1 Ch 4 Sec 3.

Worked point of #5693: generic 320 m tanker, full load, x = 272 m, 20 m to starboard.
The height of the point is not an input: neither ABS a_v nor CSR a_Z uses it. Hand working:
- ABS: tests/naval_architecture/test_abs_tank_accelerations.py
  head  LC1: 9.7964 + 2.1732 = 11.9696 m/s2 (LC1 to LC4; LC1 governs)
  oblique LC7: 9.7662 + 1.5245 = 11.2907 m/s2 (LC7, LC8)
- CSR: tests/naval_architecture/test_csr_tank_accelerations.py
  head  HSA-1: 9.81 + 2.67474 = 12.48474 m/s2
  oblique OSA-2P: 9.81 + 2.93834 = 12.74834 m/s2
Ratios CSR/ABS: head 12.48474/11.9696 = 1.0430; oblique 12.74834/11.2907 = 1.1291.
The largest differing factor is the a_0 constant, 1.58 against 1.3 (ratio 1.2154).
"""

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.tank_acceleration import ABS, CSR

CASE = dict(length_m=320.0, beam_m=58.0, block_coefficient=0.82, scantling_draft_m=21.0, draft_m=21.0,
            design_speed_kn=15.5, x_m=272.0, offset_starboard_m=20.0)
MODULE = "tank_vertical_acceleration"


@pytest.mark.parametrize("sea,abs_total,abs_case,csr_total,csr_case", [
    ("head", 11.9696, "LC1", 12.48474, "HSA-1"),
    ("oblique", 11.2907, "LC7", 12.74834, "OSA-2P"),
])
def test_worked_point(sea, abs_total, abs_case, csr_total, csr_case):
    r = code_sensitivity(MODULE, {**CASE, "sea": sea}, ABS)
    a, c = r["codes"]
    assert (a["code"], c["code"]) == (ABS, CSR)
    assert a["value"] == pytest.approx(abs_total, abs=5e-4)
    assert c["value"] == pytest.approx(csr_total, abs=5e-5)
    assert c["ratio_to_chosen"] == pytest.approx(csr_total / abs_total, rel=1e-4)
    assert a["notes"][0].startswith(f"governing case {abs_case} ")
    assert c["notes"][0].startswith(f"governing case {csr_case} ")
    assert c["main_cause"] == "a0 constant" and c["main_cause_kind"] == "resistance formula"
    diff = {d["step"]: d for d in c["differences"]}
    assert diff["a0 constant"]["ratio"] == pytest.approx(1.58 / 1.3)
    assert diff["g"]["ratio"] == pytest.approx(9.81 / 9.8)
    assert diff["roll period constant"]["this_code"] == pytest.approx(2.30698, abs=5e-6)
    assert c["steps"]["gravity component"]["value"] == 9.81
    assert r["highest"]["code"] == CSR and r["most_onerous_code"] == CSR
    assert a["verdict"] is None and not r["verdict_changes"]
    assert r["not_comparable"][0]["code"].startswith("DNV-RU-SHIP")


def test_ratios_from_the_hand_working():
    head = code_sensitivity(MODULE, {**CASE, "sea": "head"}, ABS)
    oblique = code_sensitivity(MODULE, {**CASE, "sea": "oblique"}, ABS)
    assert head["spread_ratio"] == pytest.approx(1.0430, abs=5e-4)
    assert oblique["spread_ratio"] == pytest.approx(1.1291, abs=5e-4)


def test_port_point_maps_to_positive_csr_y():
    # A port point (offset -20 m) is y = +20 m in CSR: OSA-2S then governs with the same total
    # as OSA-2P at the starboard point (mirror cases).
    r = code_sensitivity(MODULE, {**CASE, "sea": "oblique", "offset_starboard_m": -20.0}, CSR)
    csr = r["codes"][1]
    assert csr["notes"][0].startswith("governing case OSA-2S ")
    assert csr["value"] == pytest.approx(12.74834, abs=5e-5)


def test_ballast_and_untabulated_draft():
    ballast = {**CASE, "sea": "head", "condition": "ballast", "draft_m": 10.5}
    r = code_sensitivity(MODULE, ballast, CSR)
    assert all(row["available"] for row in r["codes"])
    assert "k_r = 26.100 m, GM = 19.140 m" in r["codes"][1]["notes"][1]
    # 0.75 T_SC is not in the ABS GM table: the ABS row cannot run unless gm_m is given.
    partial = {**CASE, "sea": "head", "draft_m": 0.75 * 21.0}
    r = code_sensitivity(MODULE, partial, CSR)
    assert r["codes"][0]["available"] is False and "gm_m" in r["codes"][0]["reason"]
    with pytest.raises(ValueError, match="cannot run this case"):
        code_sensitivity(MODULE, partial, ABS)
    r = code_sensitivity(MODULE, {**partial, "gm_m": 10.0}, ABS)
    assert all(row["available"] for row in r["codes"])


def test_inputs_are_checked():
    with pytest.raises(ValueError, match="sea must be"):
        code_sensitivity(MODULE, {**CASE, "sea": "beam"}, ABS)
    with pytest.raises(ValueError, match="missing inputs"):
        code_sensitivity(MODULE, {k: v for k, v in CASE.items() if k != "x_m"} | {"sea": "head"}, ABS)
    with pytest.raises(ValueError, match="bilge_keel"):
        code_sensitivity(MODULE, {**CASE, "sea": "head", "bilge_keel": 1}, ABS)
    with pytest.raises(ValueError, match="unknown inputs"):
        code_sensitivity(MODULE, {**CASE, "sea": "head", "height_above_waterline_m": 9.0}, ABS)
    entry = REGISTRY[MODULE]
    assert entry.source_modules == ("digitalmodel.naval_architecture.abs_tank_accelerations",
                                    "digitalmodel.naval_architecture.csr_tank_accelerations")


@pytest.mark.parametrize("change", [dict(x_m=-1), dict(x_m=321), dict(offset_starboard_m=30),
                                    dict(offset_starboard_m=-30)])
def test_point_outside_hull(change):
    with pytest.raises(ValueError):
        code_sensitivity(MODULE, {**CASE, "sea": "oblique", **change}, ABS)


def test_abs_oblique_takes_both_weather_sides_like_csr():
    # Table 1A is written for waves from starboard. A port point with waves from port is the
    # mirror of the starboard point with waves from starboard (the hull is symmetric about the
    # centreline), so the ABS envelope at offset -20 m must equal the one at +20 m, as the CSR
    # row already does with its P and S cases. Before the fix: 10.4349 at -20 m, 11.2907 at +20 m.
    port = code_sensitivity(MODULE, {**CASE, "sea": "oblique", "offset_starboard_m": -20.0}, ABS)
    stbd = code_sensitivity(MODULE, {**CASE, "sea": "oblique", "offset_starboard_m": 20.0}, ABS)
    assert port["codes"][0]["value"] == pytest.approx(stbd["codes"][0]["value"], rel=1e-12)
    assert port["codes"][0]["value"] == pytest.approx(11.2907, abs=5e-4)
    assert port["codes"][0]["notes"][0].startswith("governing case LC7 with waves from port ")
    assert port["spread_ratio"] == pytest.approx(stbd["spread_ratio"], rel=1e-12)
    # On the centreline both sides give the same total; the starboard-written case is reported.
    centre = code_sensitivity(MODULE, {**CASE, "sea": "oblique", "offset_starboard_m": 0.0}, ABS)
    assert centre["codes"][0]["notes"][0].startswith("governing case LC7 (of ")
