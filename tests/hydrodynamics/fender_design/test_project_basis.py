"""Guide revision 7, Sections 3, 8 and 9: the project-basis examples of the
generic case (:mod:`fender_practice`), each against a hand value, and the
rendered guide's structure (tables numbered in order, Section 9 checklist,
no project identifiers).

Hand values use the generic case: ship 60,000 t, L_BP 180 m; base fender
GEN-PN-4 (D 2.6 m, L 4.5 m, 700 kNm, 1,450 kN, 210 kPa, 60 % rated
deflection); the illustrative pneumatic curve; design energy 680.84 kNm
(PIANC 2002, curve b, factor 1.75); reaction factor 1.10; practice block:
spacing 20 m, angle 5 deg, floating berth 15,000 t with C_m 1.5.
"""

from __future__ import annotations

import math
import re
import sys
from pathlib import Path

import pytest

from digitalmodel.hydrodynamics import fender_design as fd

ROOT = Path(__file__).resolve().parents[3]
EXAMPLE = ROOT / "examples" / "hydrodynamics" / "fender_design"
sys.path.insert(0, str(EXAMPLE))

pytest.importorskip("yaml")

import fender_practice as fp  # noqa: E402
from fender_case import compute, load_case  # noqa: E402


@pytest.fixture(scope="module")
def res():
    return compute(load_case(EXAMPLE / "generic_case.yaml"), citations="record")


def test_one_fender_or_two_by_hand(res):
    o = fp.one_or_two(res, 20.0)
    # gap = 20 tan 5 deg
    assert o.gap_m == pytest.approx(20.0 * math.tan(math.radians(5.0)), rel=1e-12)
    # energy fraction 680.84 / 700 = 97.263 %: deflection 50 + (97.263 - 60) / 40 x 10 = 59.316 % of 2.6 m
    frac = res.selected.design_energy_knm / 700.0 * 100.0
    d_hand = (50.0 + (frac - 60.0) / 40.0 * 10.0) / 100.0 * 2.6
    assert o.deflection_at_design_m == pytest.approx(d_hand, rel=1e-9)
    assert o.deflection_at_design_m == pytest.approx(1.5422, abs=1e-4)
    assert o.one_fender and o.margin_m == pytest.approx(o.gap_m - d_hand, rel=1e-9)
    assert o.angle_two_at_design_deg == pytest.approx(math.degrees(math.atan(d_hand / 20.0)), rel=1e-9)
    assert o.angle_two_at_rated_deg == pytest.approx(math.degrees(math.atan(1.56 / 20.0)), rel=1e-9)
    # two fenders: E/2 = 340.42 kNm, 48.63 % energy: reaction 44 + (48.63 - 33) / 27 x 24 % of 1,450, x 1.10
    half = frac / 2.0
    r_hand = (44.0 + (half - 33.0) / 27.0 * 24.0) / 100.0 * 1450.0 * 1.10
    assert o.reaction_two_each_kn == pytest.approx(r_hand, rel=1e-9)
    assert o.reaction_two_sum_kn == pytest.approx(2.0 * r_hand, rel=1e-9)
    # the hull pressure of a pneumatic fender does not halve: 210 x 1.10 in both cases
    assert o.hull_pressure_kpa == pytest.approx(231.0)
    assert o.utilisation_two == pytest.approx(o.utilisation_one / 2.0)


def test_one_fender_or_two_switches_at_the_threshold_angle(res):
    from dataclasses import replace
    o = fp.one_or_two(res, 20.0)
    small = replace(res, berth=replace(res.berth, berthing_angle_deg=o.angle_two_at_design_deg - 0.01))
    assert not fp.one_or_two(small, 20.0).one_fender
    with pytest.raises(ValueError):
        fp.one_or_two(res, 0.0)


def test_second_fender_takes_only_what_its_compression_gives(res):
    # gap 17.6 tan 5 deg = 1.5398 m against 1.5422 m at the design energy:
    # the second fender is barely touched, so the first still takes nearly all.
    o = fp.one_or_two(res, 17.6)
    first, second = o.energy_two_knm
    assert not o.one_fender and first + second == pytest.approx(o.design_energy_knm)
    assert 0.0 < second < 1.0
    assert o.utilisation_two == pytest.approx(first / res.capacity_knm)
    # square to the berth both compress alike
    from dataclasses import replace
    flat = fp.one_or_two(replace(res, berth=replace(res.berth, berthing_angle_deg=0.0)), 17.6)
    assert flat.energy_two_knm == pytest.approx((o.design_energy_knm / 2.0,) * 2, rel=1e-6)


def test_stern_first_angle_gives_the_same_gap(res):
    from dataclasses import replace
    stern = replace(res, berth=replace(res.berth, berthing_angle_deg=-5.0))
    assert fp.one_or_two(stern, 20.0).gap_m == pytest.approx(fp.one_or_two(res, 20.0).gap_m)
    assert fp.one_or_two(stern, 20.0).one_fender


def test_derating_uses_the_selected_methods_capacity_divisor(res):
    from dataclasses import replace
    wg = fd.energy_by_method(res.fcase, method="wg211", citations="off")
    case = replace(res, selected=wg)
    d = fp.derating(case, {"temperature_range_c": [0.0, 40.0]})
    assert wg.capacity_divisor > 1.0
    assert d.utilisation_case == pytest.approx(case.method_utilisation(wg))


def test_equivalent_mass_of_a_floating_berth_by_hand(res):
    # (60,000 x 1.75 x 15,000 x 1.5) / (105,000 + 22,500) = 18,529.4 t; ratio 18,529.4 / 105,000
    f = fp.floating_berth(res, 15000.0, 1.5)
    assert f.equivalent_mass_t == pytest.approx(105000.0 * 22500.0 / 127500.0, rel=1e-12)
    assert f.energy_ratio == pytest.approx(22500.0 / 127500.0, rel=1e-12)
    assert f.design_energy_floating_knm == pytest.approx(res.selected.design_energy_knm * f.energy_ratio)
    with pytest.raises(ValueError):
        fp.ship_to_ship_mass_t(1.0, 1.0, 0.0, 1.5)


def test_sts_closing_velocity_bands():
    assert fp.sts_closing_velocity(60000.0)[:2] == (0.20, 0.30)
    assert fp.sts_closing_velocity(400000.0)[:2] == (0.15, 0.25)
    assert fp.sts_closing_velocity(90000.0) is None        # between printed bands: not interpolated


def test_curve_consistency_by_hand(res):
    # trapezoid of reaction (% of 1,450 kN) over 10 % steps of 2.6 m up to 60 %:
    # 0.26 m x (43.5 + 152.25 + 304.5 + 514.75 + 812 + 1,218) kN = 791.7 kNm
    c = fp.curve_consistency(res)
    assert c.integral_knm == pytest.approx(0.26 * 3045.0, rel=1e-12)
    assert c.difference_pct == pytest.approx((0.26 * 3045.0 / 700.0 - 1.0) * 100.0)


def test_pressure_pairs_by_hand(res):
    # Public examples use only the fictional catalogue, without standard tables.
    assert not hasattr(fp, "PNEUMATIC_PRESSURE_PAIRS")
    assert not hasattr(fp, "pressure_pairs")
    rows = {r.fender_id: r for r in fp.pneumatic_rows(res)}
    assert set(rows) == {f"GEN-PN-{i}" for i in range(1, 6)}
    low, high = rows["GEN-PN-2"], rows["GEN-PN-4"]
    assert (low.internal_pressure_kpa, high.internal_pressure_kpa) == (50, 80)
    assert (low.rated_energy_knm, low.reaction_kn, low.hull_pressure_kpa) == (250, 800, 130)
    assert (high.rated_energy_knm, high.reaction_kn, high.hull_pressure_kpa) == (700, 1450, 210)
    assert low.energy_per_volume == pytest.approx(250 / (math.pi / 4 * 2.0**2 * 3.5))
    assert high.energy_per_volume == pytest.approx(700 / (math.pi / 4 * 2.6**2 * 4.5))
    assert high.is_base and not low.is_base


def test_angular_compression_by_hand(res):
    a = fp.angular(res)
    assert a.end_difference_m == pytest.approx(4.5 * math.tan(math.radians(5.0)), rel=1e-12)
    assert a.end_difference_pct_of_rated == pytest.approx(a.end_difference_m / 1.56 * 100.0)
    assert a.min_angular_factor == pytest.approx(res.energy_per_fender_knm / res.capacity_knm)


def test_derating_by_hand(res):
    d = fp.derating(res, {"compound": "blend", "rubber_tolerance": 0.10, "temperature_range_c": [0.0, 40.0]})
    # slowest: 1,560 / (0.74 x 0.0537 x 1000) = 39.3 s > 20 s -> VF 1.00 for energy
    assert d.t_slow_s == pytest.approx(1560.0 / (0.74 * 0.0537 * 1000.0))
    assert d.vf_energy == 1.0
    # design velocity: t = 18.9 s -> next lower tabulated 18 s, blend 1.04 for reaction
    assert 18.0 < d.t_fast_s < 19.0 and d.vf_reaction == pytest.approx(1.04)
    assert d.tf_energy == pytest.approx(0.947) and d.tf_reaction == pytest.approx(1.075)
    assert d.rubber_capacity_knm == pytest.approx(700.0 * 0.9 * 1.0 * 1.0 * 0.947)
    assert d.rubber_reaction_kn == pytest.approx(1450.0 * 1.1 * 1.04 * 1.075)
    assert d.capacity_knm == pytest.approx(630.0)


def test_velocity_bases_keep_each_method_on_its_own_basis(res):
    rows = fp.velocity_bases(res)
    sel = [r for r in rows if r.selected]
    assert len(sel) == 1 and sel[0].condition == "b"
    assert sel[0].design_energy_knm == pytest.approx(res.selected.design_energy_knm)
    for r in rows:
        if r.basis.startswith("PIANC WG211"):
            from dataclasses import replace
            ref = fd.energy_by_method(replace(res.fcase, condition=r.condition), method="wg211", citations="off")
            assert r.design_energy_knm == pytest.approx(ref.design_energy_knm)
            assert r.utilisation == pytest.approx(ref.design_energy_knm / (res.design.energy_knm / ref.capacity_divisor))
    brolsma = [r.velocity_m_s for r in rows if r.basis.startswith("PIANC WG33")]
    assert brolsma == sorted(brolsma)                      # a to e rises
    assert fp.velocity_reading_effect(res) == pytest.approx(
        ((res.selected.velocity_m_s.value + 0.005) ** 2 / res.selected.velocity_m_s.value ** 2 - 1) * 100)


def test_contact_points_include_the_base_and_rise_towards_midships(res):
    pts = fp.contact_points(res, [0.20, 0.30, 0.40])
    base = [p for p in pts if p.is_base]
    assert len(base) == 1 and base[0].change_pct == pytest.approx(0.0, abs=1e-12)
    ces = [p.ce for p in pts]
    assert ces == sorted(ces)


def test_factor_readings_span_table_4_2_5(res):
    f = {r.position: r for r in fp.factor_readings(res)}
    assert (f["largest"].factor, f["smallest"].factor) == (1.25, 1.75)
    assert f["smallest"].design_energy_knm / f["largest"].design_energy_knm == pytest.approx(1.4)


def test_case_without_practice_block_is_refused(res):
    from dataclasses import replace
    bare = replace(res, case={k: v for k, v in res.case.items() if k != "practice"})
    with pytest.raises(KeyError):
        fp.practice_block(bare)


def test_rendered_guide_tables_in_order_and_no_project_identifiers(tmp_path):
    pytest.importorskip("matplotlib")
    pytest.importorskip("openpyxl")
    pytest.importorskip("markdown")
    import fender_study
    out = tmp_path / "out"
    assert fender_study.main(["--case", str(EXAMPLE / "generic_case.yaml"), "--out", str(out),
                              "--template", str(EXAMPLE / "report_template.md"), "--stem", "r",
                              "--allow-unresolved-citations"]) == 0
    md = (out / "r.md").read_text(encoding="utf-8")
    assert (out / "r.html").read_bytes().endswith(b"\n")
    numbers = [int(n) for n in re.findall(r"^Table (\d+) –", md, flags=re.M)]
    assert numbers == list(range(1, 24))
    for cap in ("Table 11 – The generic ship and berth under each navigation condition",
                "Table 14 – One fender against two fenders", "Table 18 – Inputs to fix with the client.",
                "Table 19 – Inputs to fix with the vendor.", "Table 23 – Assumed values",
                "Table 16 – Illustrative pneumatic rows grouped by initial pressure."):
        assert cap in md, cap
    assert "these rows do not isolate a pressure-only effect" in " ".join(md.split())
    assert "Pneumatic Fenders BC-PNE-V6-EN" not in md
    # checklist entries C1 to C12 and V1 to V7
    for tag in [f"C{i}" for i in range(1, 13)] + [f"V{i}" for i in range(1, 8)]:
        assert f"| {tag} |" in md, tag
    # every Section 8 number comes from the build: no unfilled field, the one-fender check stated
    assert "{{" not in md and "so one fender takes the design energy" in " ".join(md.split())
    # public guide: no job numbers (a letter and four digits), no em dash, no first person plural
    assert not re.search(r"\bB\d{4}\b", md)
    assert "—" not in md
    assert not re.search(r"\b[Ww]e\b", md)
