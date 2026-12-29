"""Synthetic fatigue regressions for the S-N API, spectral methods and weld checks."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.fatigue import sn_library_api as sn, spectral_fatigue as spectral
from digitalmodel.fatigue import weld_classification as weld, weld_fatigue_quickcheck as quick
from digitalmodel.fatigue import workflow

D = "DNV-RP-C203:D:air"


@pytest.mark.parametrize("field,value", [
    ("knee_point", np.nan), ("knee_point", 0), ("m1", -3), ("m2", 0),
    ("log_a1", np.inf), ("log_a2", np.nan),
])
def test_invalid_curve(field, value):
    curve = sn.get_curve(D)
    assert sn.calculate_endurance(curve, 100) == pytest.approx(10**12.164 / 100**3)
    with pytest.raises(ValueError, match=field):
        sn.calculate_endurance(curve.model_copy(update={field: value}), 100)


@pytest.mark.parametrize("description,joint,full,expected", [
    ("partial-penetration butt weld", "butt", True, "W3"),
    ("partial   penetration butt weld", "butt", True, "W3"),
    ("load-carrying bracket attachment fillet weld root failure", "fillet", False, "W3"),
    ("rolled plate with machine gas-cut edges", "", True, "B2"),
    ("rolled plate with sheared edges", "", True, "B2"),
    ("rolled plate without sheared edges", "", True, "B1"),
    ("rolled plate with no flame-cut edges", "", True, "B1"),
])
def test_governing_detail(description, joint, full, expected):
    detail = weld.WeldDetail(description=description, joint_type=joint, full_penetration=full)
    category = weld.classify_weld_detail(detail).dnv_class
    assert category == expected
    # C203 air, first segment.
    stress, log_a, m = {"W3": (100, 10.970, 3), "B2": (200, 14.885, 4),
                        "B1": (200, 15.117, 4)}[expected]
    curve = sn.get_curve(f"DNV-RP-C203:{category}:air")
    assert sn.calculate_endurance(curve, stress) == pytest.approx(10**log_a / stress**m)


@pytest.mark.parametrize("description,joint", [
    ("load\ncarrying bracket, partial penetration tee-butt joint, root cracking", ""),
    ("load carrying bracket attachment, partial-penetration tee-butt joint, root\ncracking", " butt "),
    ("load carrying bracket, partial penetration tee-butt joint, root cracking", " fillet "),
    ("load\ncarrying bracket, partial penetration tee-butt joint, cracking at the weld root", ""),
    ("bracket, partial penetration tee-butt joint, cracking at the weld root", " attachment "),
    ("load-carrying bracket, partial-penetration tee-butt joint, root-cracking", ""),
    ("load carrying bracket, partial penetration tee-butt joint, weld root failures", ""),
    ("load\ncarrying bracket, partial penetration tee-butt joint, check weld root for fatigue cracking", ""),
])
def test_tee_root_cracking_governs_attachment(description, joint):
    from digitalmodel.structural.structural_analysis.connection_scf import assess_connection

    # DNV-RP-C203 (2011), Table A-8 detail 2 (root) and Table 2-1 (air).
    connection = assess_connection(description, 100, 1, joint_type=joint)
    assert connection.sn_class == "W3"
    result = quick.weld_fatigue_quickcheck(
        [quick.StressBin(np.int32(100), np.int32(100_000))],
        connection.sn_class, design_life_years=1,
    )
    life = 10**10.970 / 100**3
    assert result.bins["allowable_cycles"].item() == pytest.approx(life)
    assert result.total_damage == pytest.approx(100_000 / life)
    assert result.pass_fail == "FAIL"


def test_root_check_withholds_unverified_cross_standard_classes():
    detail = weld.WeldDetail(
        description="load carrying bracket, partial penetration tee-butt joint, root cracking"
    )
    result = weld.classify_weld_detail(detail)
    assert result.dnv_class == "W3"
    assert (result.aws_category, result.bs_class) == ("", "")


def test_root_check_validates_supplied_length_before_returning():
    detail = weld.WeldDetail(description="partial penetration tee-butt joint, root cracking")
    detail.attachment_length_mm = np.int32(50)
    assert weld.classify_weld_detail(detail).dnv_class == "W3"
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, 0, -1,
                np.timedelta64(1, "s"), np.datetime64("2020-01-01"), 1j, "bad"):
        detail.attachment_length_mm = bad
        with pytest.raises((TypeError, ValueError), match="attachment_length_mm"):
            weld.classify_weld_detail(detail)


@pytest.mark.parametrize("location", ["", ", root gap unspecified", ", check root and toe"])
def test_partial_attachment_needs_a_separate_root_check(location):
    from digitalmodel.structural.structural_analysis.connection_scf import assess_connection

    detail = "load carrying bracket, partial penetration tee-butt joint" + location
    with pytest.raises(ValueError, match="Manual review required"):
        assess_connection(detail, 100, 1)


def test_aws_source():
    # AWS D1.1/D1.1M:2020 preview, contents p. 13.
    citations = [s for s in weld.__doc__.splitlines() if "AWS" in s]
    assert len(citations) == 2 and all("Table 4.5" in s for s in citations)


def test_compare_rejects_boolean():
    with pytest.raises(TypeError):
        sn.compare_curves([D], np.array([100, False], dtype=object))


@pytest.mark.parametrize("f,psd", [
    ([0, 2, 1, 3, 4], [0, 0, 100, 10, 0]), ([0, 1, 1], [0, 1, 0]),
    ([0, 1, 2], [0, -1, 0]), ([0, np.inf], [1, 2]), ([0, 1], [np.nan, 2]),
])
def test_spectral_samples(f, psd):
    with pytest.raises(ValueError):
        spectral.compute_spectral_moments(f, psd)
    ordered = spectral.compute_spectral_moments(range(5), [0, 100, 0, 10, 0])
    assert ordered.m0 == 110
    assert spectral.dirlik_damage(ordered, 3, 12).damage_rate == pytest.approx(4.21285e-8, rel=1e-5)


@pytest.mark.parametrize("method", [spectral.narrow_band_damage, spectral.wirsching_light_damage,
                                    spectral.benasciutti_tovo_damage])
@pytest.mark.parametrize("slope,intercept", [(True, 12), (3, np.inf), (3, False)])
def test_spectral_parameters(method, slope, intercept):
    line = spectral.compute_spectral_moments([0, 1, 2], [0, 100, 0])
    with pytest.raises(ValueError):
        method(line, slope, intercept)
    # Rayleigh stress range moment at one cycle per second.
    assert method(line, 3, 12).damage_rate == pytest.approx(3.00795e-8, rel=1e-5)


@pytest.mark.parametrize("stress,count", [(True, 60000), (100, False)])
def test_boolean_bin(stress, count):
    rows = [dict(stress_range=stress, cycles=count)]
    with pytest.raises(ValueError):
        quick.run_from_config(dict(weld_class="D", histogram=rows))
    with pytest.raises(ValueError):
        quick.weld_fatigue_quickcheck(pd.DataFrame(rows), weld_class="D")


@pytest.mark.parametrize("field", ["stress_range", "cycles"])
@pytest.mark.parametrize("interface", ["config", "dataframe", "bins"])
def test_histogram_requires_one_scalar_per_measurement(field, interface):
    def check(value):
        row = dict(stress_range=np.int32(100), cycles=np.int32(1_000_000))
        row[field] = value
        if interface == "config":
            return quick.run_from_config(dict(weld_class="D", histogram=[row]))
        if interface == "dataframe":
            return quick.weld_fatigue_quickcheck(pd.DataFrame([row]), "D")
        return quick.weld_fatigue_quickcheck([quick.StressBin(**row)], "D")

    # DNV-RP-C203 (2011) Table 2-1, D in air, one million cycles per year.
    result = check(np.int32(100) if field == "stress_range" else "1.0e6")
    assert result.total_damage == pytest.approx(25 * 1_000_000 * 100**3 / 10**12.164)
    assert result.pass_fail == "FAIL"
    for bad in ([0, 1_000_000] if field == "cycles" else [100, 200],
                [], [1], (1,), np.array([1]), [[1]], True, np.bool_(True),
                np.ma.masked, np.ma.array(1, mask=True), np.nan, np.inf, None,
                np.timedelta64(1, "s"), np.datetime64("2020-01-01"), 1j,
                "1_000", "1.0e", "NaN"):
        with pytest.raises(ValueError, match=field):
            check(bad)


@pytest.mark.parametrize("field", ["stress_range", "cycles"])
def test_histogram_requires_both_measurements(field):
    row = {"stress_range": 100, "cycles": 1}
    del row[field]
    with pytest.raises(ValueError, match=field):
        quick.run_from_config(dict(weld_class="D", histogram=[row]))
    with pytest.raises(ValueError, match=field):
        quick.weld_fatigue_quickcheck(pd.DataFrame([row]), "D")
    with pytest.raises(ValueError, match=field):
        quick.weld_fatigue_quickcheck(pd.DataFrame([row, row]).assign(**{field: np.nan}), "D")


@pytest.mark.parametrize("grid", [[False, 100], [True, 100], dict(start=True, stop=100, num=2)])
def test_boolean_grid(grid):
    with pytest.raises(TypeError):
        workflow._stress_ranges(dict(stress_ranges=grid))


@pytest.mark.parametrize("env,table", [("air", 1), ("seawater_cp", 2), ("free_corrosion", 3)])
def test_report_source(env, table):
    result = quick.weld_fatigue_quickcheck([quick.StressBin(100, 1)], weld_class="D", environment=env)
    assert f"DNV-RP-C203 (2011) Table 2-{table}" in quick.result_to_html(result)
    if table == 3:
        assert result.total_damage == pytest.approx(25 / (10**11.687 / 100**3))


def test_explicit_joint_governs_cut_stock():
    detail = weld.WeldDetail(description="rolled plate with machine gas-cut edges",
                             joint_type="butt", full_penetration=False)
    category = weld.classify_weld_detail(detail).dnv_class
    assert category == "W3"
    life = sn.calculate_endurance(sn.get_curve(f"DNV-RP-C203:{category}:air"), 100)
    assert 100_000 / life == pytest.approx(100_000 * 100**3 / 10**10.970)


@pytest.mark.parametrize("description,category", [
    ("manually gas-cut edges, dressed smooth", "C"),
    ("machine gas-cut edges with shallow regular draglines, dressed smooth", "C"),
    ("rolled plate with machine gas cut edges, shallow and regular drag lines, dressed", "C"),
    ("machine gas-cut edges without drag lines", "B2"),
    ("sheared edges", "B2"),
])
def test_cut_edge_condition(description, category):
    # DNV-RP-C203 (2011), Table A-1 details 3 and 4 and Table 2-1, air.
    result = weld.classify_weld_detail(weld.WeldDetail(description=description))
    assert result.dnv_class == category
    assert "assumed" in result.notes.lower()
    if category == "C":
        life = sn.calculate_endurance(sn.get_curve("DNV-RP-C203:C:air"), 100)
        assert 5_000_000 / life == pytest.approx(5_000_000 * 100**3 / 10**12.592)
        assert not result.aws_category and not result.bs_class
    else:
        # Pin the assumed outputs separately from the edge finish assumption.
        assert (result.aws_category, result.bs_class) == ("A", "B")
        assert "AWS A and BS B assumed" in result.notes


@pytest.mark.parametrize("edge", [
    "gas-cut edges", "manual gas-cut edges", "manually gas cut edges, not dressed",
    "machine gas-cut edges with deep draglines, dressed",
    "machine gas-cut edges with shallow regular drag lines, not fully dressed",
    "manually gas-cut edges, dressing required, not yet dressed",
    "machine gas-cut edges with shallow regular drag lines",
])
def test_uncertain_cut_edges_need_review(edge):
    result = weld.classify_weld_detail(weld.WeldDetail(description="rolled plate with " + edge))
    assert (result.confidence, result.dnv_table) == ("low", "")


@pytest.mark.parametrize("description", [
    "machine gas-cut edges with visible edge discontinuities",
    "machine gas-cut edges with shallow regular drag marks, dressed smooth",
    "sheared edges with nicks",
    "rolled plate with machine gas-cut edges without drag lines, finish unknown",
    "manually gas-cut edges, dressed smooth but visible defects remain",
    "machine gas-cut edges with shallow regular drag lines, dressed, cracks remain",
    "visible discontinuities on machine gas-cut edges",
])
def test_unresolved_edge_finish_requires_manual_review(description):
    from digitalmodel.structural.structural_analysis.connection_scf import assess_connection

    result = weld.classify_weld_detail(weld.WeldDetail(description=description))
    assert (result.dnv_class, result.confidence) == ("D", "low")
    assert not (result.dnv_table or result.aws_category or result.bs_class)
    connection = assess_connection(description, 100, 1)
    assert (connection.sn_class, connection.sn_table) == ("D", "")
    assert "Manual review required" in connection.notes


def test_attachment_length_checked_before_conversion():
    for bad in (True, np.bool_(True), np.timedelta64(1, "s"), np.ma.masked, "1", 1j):
        with pytest.raises((TypeError, ValueError)):
            weld.WeldDetail(attachment_length_mm=bad)
    assert weld.WeldDetail(attachment_length_mm=np.int32(50)).attachment_length_mm == 50


def test_direct_gusset_class_requires_a_positive_finite_length():
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, 0, -1,
                np.timedelta64(50, "s"), np.datetime64("2020-01-01"), 50+0j, "50", "bad"):
        with pytest.raises((TypeError, ValueError), match="length_mm"):
            weld.c203_class_for_gusset_length(bad)
    assert weld.c203_class_for_gusset_length(np.int32(300)) == "F1"
    assert weld.c203_class_for_gusset_length(np.array(120.0)) == "F"
