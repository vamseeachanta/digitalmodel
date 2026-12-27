"""W4 step 4 workflow report (#6735). Expected values worked by hand.

Sample: 100 m box barge, lightship 20 t/m, ballast 3000 t in each 30 m group
(centres 15 m and 85 m), displacement 8000 t so buoyancy 80 t/m. Stage 2:
750 t cargo on [0, 10]; ballast aft 15000/7 t, fore 21750/7 t (step 1). Net
load 605/7 t/m on [0, 10], 80/7 on [10, 30], -60 on [30, 70]; shear 7650/7 t
at 30, zero at 30 + 127.5/7 m; M = 30250/7 + 137000/7 + 0.5 * 7650/7 * 127.5/7
= 33845.7 t m hogging. ABS (#4668 basis, 3-2-1/3.1): C1 = 10.75 - 2.04^1.5 =
7.8363, SMb = C1 * 0.01 * 96^2 * 30 * 1.65 = 35748 cm2 m, K = 0.629 +
33845.7 * 9.81 / (17.5 * SMb) = 1.160, SM = 4.146 m3, I = 0.03 * SM * 96 =
11.940 m4. Section: I = 2 * 0.72 * 3^2 + 2 * 0.012 * 6^3 / 12 = 13.392 m4,
SM = 13.392 / 3 = 4.464 m3, ratios 0.929 and 0.892.
"""

import dataclasses
import datetime as dt
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.marine_ops.installation import loadout_workflow as w

SAMPLE = Path(__file__).parents[3] / "docs/domains/marine_ops/w4-loadout-sample-report.md"


def _report(**kw):
    args = dict(w.SAMPLE_INPUTS, title="t")
    args.update(kw)
    return w.loadout_report(w.SAMPLE_BARGE, w.SAMPLE_SECTION, **args)


def test_sample_hand_values():
    text = w.sample_report()
    assert text.splitlines()[2].startswith("**PASS**")
    assert "| 2 | 10.0 | 750.0 | 5.00 | 2142.9 | 3107.1 | yes |" in text
    assert "Governing stage 2: still-water moment 33846 t m" in text
    assert "| deck section modulus | 3-2-1/3.1 | 4.1459 | 4.4640 | m3 | 0.929 | PASS |" in text
    assert "| moment of inertia | 3-2-1/5 | 11.9401 | 13.3920 | m4 | 0.892 | PASS |" in text
    assert text.rstrip().endswith(w.NOTICE)


def test_committed_sample_matches():
    assert SAMPLE.read_text(encoding="utf-8") == w.sample_report()


def test_over_capacity_fails():
    # Capacity 3050 t: stage 2 needs 3107.1 t fore, so FAIL while the girder runs.
    text = _report(capacity_t=[3050.0, 3050.0], initial_ballast_t=[3000.0, 3000.0])
    assert text.splitlines()[2].startswith("**FAIL**")
    assert "| 3107.1 | NO |" in text and "| PASS |" in text


def test_negative_ballast_not_established():
    # 7000 t of cargo exceeds the 6000 t of ballast it must replace.
    text = _report(cargo_mass_t=7000.0)
    assert "**FAIL**" in text and "Not established: a stage needs negative ballast" in text


def test_numpy_integer_inputs():
    text = _report(cargo_mass_t=np.int32(1500), front_m=np.array([5, 10, 20, 40, 60], np.int32))
    assert text == _report()


@pytest.mark.parametrize("key, value", [
    ("cargo_mass_t", float("nan")), ("cargo_mass_t", True), ("cargo_mass_t", None),
    ("cargo_length_m", np.bool_(True)), ("cargo_length_m", 1 + 2j),
    ("front_m", [5.0, float("nan")]), ("front_m", "5"), ("hull_length_m", float("inf")),
    ("lightship_t", True), ("tank_lcg_m", [15.0, None]), ("capacity_t", [4000.0]),
    ("initial_ballast_t", np.ma.masked_array([3000.0, 3000.0], [1, 0])),
])
def test_refuses_bad_inputs(key, value):
    with pytest.raises((TypeError, ValueError)):
        _report(**{key: value})


def test_refuses_bad_barge():
    with pytest.raises(TypeError):
        w.loadout_report(object(), w.SAMPLE_SECTION, title="t", **w.SAMPLE_INPUTS)
    bad = w.BargeDimensions(96.0, 30.0, True, 0.95)
    with pytest.raises(TypeError):
        w.loadout_report(bad, w.SAMPLE_SECTION, title="t", **w.SAMPLE_INPUTS)


# After-merge read of #6979: ABS 3-2-1/1 and /7 are not covered by Table 2.
# Sample B/D = 30 / 6 = 5.00 > 4 with no longitudinal bulkheads; shear is not
# modelled. Hand shear (stage 2, x = 70 m): F = 43.57 t/m * 30 m = 1307.1 t
# = 12823 kN, m = 0.72 * 3 + 0.012 * 3^2 = 2.268 m3, fs = F m / (2 t I)
# = 12.823e6 * 2.268 / (2 * 0.012 * 13.392) = 90.5 N/mm2, so a PASS on
# 3-2-1/3.1 and /5 alone must not read as a full hull girder pass.

def _barge(breadth, depth):
    return w.BargeDimensions(96.0, breadth, depth, 0.95)


def _report_for(barge, **kw):
    args = dict(w.SAMPLE_INPUTS, title="t")
    args.update(kw)
    return w.loadout_report(barge, w.SAMPLE_SECTION, **args)


def test_verdict_names_the_clauses_checked():
    verdict = w.sample_report().splitlines()[2]
    assert verdict.startswith("**PASS**")
    assert "section modulus and inertia, ABS 3-2-1/3.1 and /5" in verdict


def test_sample_states_breadth_depth_not_established():
    text = w.sample_report()
    assert "Not established: breadth / depth is 5.00, above about 4. ABS 3-2-1/1" in text


def test_shear_stated_not_checked():
    assert "Not established: still-water shear stress, ABS 3-2-1/7" in w.sample_report()


@pytest.mark.parametrize("breadth, depth, flagged", [
    (30.0, 7.5, False),                # B/D = 4.00 exactly: checker flags only > 4
    (30.0, 7.4, True),                 # B/D = 4.05
    (np.float64(24.0), np.float64(6.0), False),  # NumPy floats, B/D = 4.00
    (np.int64(30), np.int64(6), True),           # NumPy integers, B/D = 5.00
])
def test_breadth_depth_line_follows_checker(breadth, depth, flagged):
    barge = _barge(breadth, depth)
    text = _report_for(barge)
    assert ("ABS 3-2-1/1" in text) is flagged
    assert "still-water shear stress, ABS 3-2-1/7" in text


def test_nan_depth_refused():
    with pytest.raises(ValueError):
        _barge(30.0, float("nan"))


def test_negative_ballast_path_keeps_scoped_verdict():
    text = _report(cargo_mass_t=7000.0)
    assert "3-2-1/3.1 and /5" in text.splitlines()[2]
    assert "Not established: a stage needs negative ballast" in text


# After-merge read of #7407. Clause wording read in ABS Rules for Building and
# Classing Steel Barges, January 2024: 3-2-1/1 "General" (p. 24) accepts B/D
# up to approximately 4 with longitudinal bulkheads and trusses at suitable
# intervals, and a greater ratio "can be specially considered"; 3-2-1/7
# "Still-water Bending Moment and Shear Force Calculations" (p. 26) lists the
# loading conditions and the still-water shear stress limits, so the #4668
# docstring (conditions per 3-2-1/7) and the W4 line (shear, 3-2-1/7) agree.

def test_shear_line_names_clause_heading():
    from digitalmodel.naval_architecture import barge_longitudinal_strength as b
    assert ("ABS 3-2-1/7 (still-water bending moment and shear force calculations)"
            in w.sample_report())
    assert '3-2-1/7, "Still-water Bending Moment and Shear Force' in b.__doc__


def test_breadth_depth_line_follows_rule_wording():
    text = w.sample_report()
    assert ("accepts a ratio up to about 4 with longitudinal bulkheads and trusses "
            "arranged at suitable intervals, and a greater ratio can be specially "
            "considered") in text
    assert "calls for special consideration" not in text


@pytest.mark.parametrize("breadth, depth, flagged", [
    (30.0, 6.0, True),     # B/D = 5.00
    (24.0, 6.0, False),    # B/D = 4.00, not above 4
])
def test_negative_ballast_lists_what_the_verdict_claims(breadth, depth, flagged):
    text = _report_for(_barge(breadth, depth), cargo_mass_t=7000.0)
    head = text.splitlines()[2]
    assert head.startswith("**FAIL**")
    assert "ABS 3-2-1/3.1 and /5, not run because a stage needs negative ballast" in head
    assert "listed in section 2 as not established" in head
    section2 = text.split("## 2.")[1]
    assert "Not established: still-water shear stress, ABS 3-2-1/7" in section2
    assert ("Not established: breadth / depth is 5.00, above about 4. ABS 3-2-1/1"
            in section2) is flagged
    assert "| Check |" not in section2


@pytest.mark.parametrize("breadth, depth", [
    (np.nextafter(30.0, 31.0), 7.5),   # B/D = 4 + 1 ulp
    (30.03, 7.5),                      # B/D = 4.004
])
def test_breadth_depth_never_reads_four_beside_above_four(breadth, depth):
    text = _report_for(_barge(breadth, depth))
    line = next(x for x in text.splitlines() if x.startswith("Not established: breadth"))
    shown = line.split(" is ")[1].split(",")[0]
    assert shown != "4.00" and float(shown) > 4


def test_numpy_integer_section_and_barge():
    section = tuple(w.SectionElement(e.name, np.int64(round(e.z_m)), e.area_m2, e.i_self_m4)
                    for e in w.SAMPLE_SECTION)
    barge = w.BargeDimensions(np.int64(96), np.int32(30), np.int16(6), 0.95)
    assert _report_for(barge) == _report()
    assert w.loadout_report(w.SAMPLE_BARGE, section, title="t", **w.SAMPLE_INPUTS) == _report()


_BAD = [float("nan"), True, np.bool_(True), None, np.timedelta64(5), np.datetime64(5, "D"),
        dt.timedelta(1), dt.datetime(2020, 1, 1), 1 + 0j, "5", np.ma.masked]


def _with(obj, **fields):
    # Bypass __post_init__, which accepts some of these values (#7407 read).
    new = object.__new__(type(obj))
    for f in dataclasses.fields(obj):
        object.__setattr__(new, f.name, fields.get(f.name, getattr(obj, f.name)))
    return new


@pytest.mark.parametrize("value", _BAD, ids=repr)
@pytest.mark.parametrize("field", ["z_m", "area_m2", "i_self_m4"])
def test_refuses_bad_section_field(field, value):
    section = w.SAMPLE_SECTION[:2] + (_with(w.SAMPLE_SECTION[2], **{field: value}),)
    with pytest.raises((TypeError, ValueError)):
        w.loadout_report(w.SAMPLE_BARGE, section, title="t", **w.SAMPLE_INPUTS)


@pytest.mark.parametrize("value", _BAD, ids=repr)
@pytest.mark.parametrize("field", ["rule_length_m", "breadth_m", "depth_m", "block_coefficient"])
def test_refuses_bad_barge_field(field, value):
    with pytest.raises((TypeError, ValueError)):
        _report_for(_with(w.SAMPLE_BARGE, **{field: value}))


@pytest.mark.parametrize("section", [(), [], "deck", None, (object(),), 5])
def test_refuses_bad_section(section):
    with pytest.raises((TypeError, ValueError)):
        w.loadout_report(w.SAMPLE_BARGE, section, title="t", **w.SAMPLE_INPUTS)


@pytest.mark.parametrize("title", [None, 5, True, b"t", "", "  ", "a\nb"])
def test_refuses_bad_title(title):
    with pytest.raises((TypeError, ValueError)):
        _report(title=title)


@pytest.mark.parametrize("key", ["front_m", "tank_lcg_m", "tank_length_m",
                                 "initial_ballast_t", "capacity_t"])
def test_refuses_missing_column(key):
    with pytest.raises((TypeError, ValueError)):
        _report(**{key: []})
