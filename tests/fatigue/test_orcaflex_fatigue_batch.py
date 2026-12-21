"""Sea-state fatigue from stress histories, with hand-worked damage sums.

All data are synthetic. OrcFxAPI is replaced by a fake module; no model is opened.
"""
import sys
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.fatigue.fatigue_reporting import report_to_markdown
from digitalmodel.fatigue.orcaflex_fatigue_batch import (
    HOURS_PER_YEAR,
    SeaState,
    StressPoint,
    ThicknessBasis,
    batch_fatigue,
    batch_report,
    extract_stress_histories,
    load_stress_histories_csv,
)


class CubicCurve:
    """N = 1e12 / S**3, so damage can be summed by hand."""

    def cycles(self, stress_ranges):
        return 1e12 / np.asarray(stress_ranges, dtype=float) ** 3


def write_csv(path, rows, header="time_s,toe,root"):
    path.write_text("\n".join([header, *(",".join(map(str, row)) for row in rows)]) + "\n",
                    encoding="utf-8")
    return path


def history(path, ranges, duration_s=3600.0, cycles=10):
    """Triangular histories with ``cycles`` equal cycles at each location.

    Starting and ending at the low value leaves residual half cycles that add up
    to the same total, so each location has exactly ``cycles`` cycles of its range.
    """
    count = 2 * cycles + 1
    times = np.linspace(0.0, duration_s, count)
    rows = [(t, *(r * (i % 2) for r in ranges)) for i, t in enumerate(times)]
    return load_stress_histories_csv(write_csv(path, rows))


@pytest.fixture
def sea_states(tmp_path):
    return [
        SeaState("mild", 6000.0, history(tmp_path / "a.csv", (20.0, 40.0))),
        SeaState("storm", 100.0, history(tmp_path / "b.csv", (100.0, 50.0), duration_s=1800.0)),
    ]


def assess(sea_states, **changes):
    options = {"curve_description": "synthetic cubic", "design_life_years": 20.0,
               "design_fatigue_factor": 3.0, **changes}
    return batch_fatigue(sea_states, CubicCurve(), **options)


def test_annual_damage_matches_the_hand_sum(sea_states):
    """Ten cycles per simulation; the storm simulation lasts half an hour.

    toe:  10*6000*20**3/1e12 + 10*200*100**3/1e12 = 4.8e-4 + 2.0e-3
    root: 10*6000*40**3/1e12 + 10*200*50**3/1e12  = 3.84e-3 + 2.5e-4
    """
    result = assess(sea_states).set_index("location")
    assert result.loc["toe", "annual_damage"] == pytest.approx(2.48e-3, rel=1e-12)
    assert result.loc["root", "annual_damage"] == pytest.approx(4.09e-3, rel=1e-12)
    assert result.loc["toe", "governing_sea_state"] == "storm"
    assert result.loc["root", "governing_sea_state"] == "mild"
    assert result.loc["toe", "life_years"] == pytest.approx(1 / 2.48e-3, rel=1e-12)
    assert result.loc["toe", "utilisation"] == pytest.approx(2.48e-3 * 60.0, rel=1e-12)
    assert result.loc["root", "max_stress_range_mpa"] == pytest.approx(50.0)
    assert result["passed"].all()


def test_design_fatigue_factor_can_fail_the_check(sea_states):
    # root: 4.09e-3 * 20 * 10 = 0.818 passes; a factor of 13 gives 1.0634.
    assert assess(sea_states, design_fatigue_factor=10.0)["passed"].all()
    failed = assess(sea_states, design_fatigue_factor=13.0).set_index("location")
    assert not failed.loc["root", "passed"] and failed.loc["toe", "passed"]
    assert failed.loc["root", "utilisation"] == pytest.approx(1.0634, rel=1e-12)


def test_thickness_factor_scales_damage_by_its_cube(sea_states):
    # (50 / 25)**0.25 cubed = 2**0.75 on every stress range.
    plain = assess(sea_states)
    thick = assess(sea_states, thickness=ThicknessBasis(50.0, 25.0, 0.25))
    ratio = thick["annual_damage"] / plain["annual_damage"]
    assert ratio.to_numpy() == pytest.approx([2**0.75] * 2, rel=1e-9)
    thin = assess(sea_states, thickness=ThicknessBasis(20.0, 25.0, 0.25))
    assert thin["annual_damage"].tolist() == plain["annual_damage"].tolist()


def test_constant_stress_has_no_damage(tmp_path):
    states = [SeaState("calm", 8000.0, history(tmp_path / "c.csv", (0.0, 0.0)))]
    result = assess(states)
    assert result["annual_damage"].tolist() == [0.0, 0.0]
    assert np.isinf(result["life_years"]).all()
    assert result["governing_sea_state"].isna().all()


def test_uncovered_hours_are_reported(sea_states):
    assert assess(sea_states).attrs["unassigned_hours"] == pytest.approx(8766.0 - 6100.0)
    report = batch_report(assess(sea_states), standard="synthetic curve", project="Example")
    text = report_to_markdown(report)
    assert report.summary["overall_status"] == "PASS"
    assert report.standard == "synthetic curve"
    assert {item.location_id for item in report.locations} == {"toe", "root"}
    assert "2666" in report.locations[0].notes
    assert "toe" in text and "Example" in text


@pytest.mark.parametrize("change,message", [
    (lambda s: [], "at least one"),
    (lambda s: [s[0], s[0]], "unique"),
    (lambda s: [SeaState("x", HOURS_PER_YEAR + 1.0, s[0].record)], "more than one year"),
    (lambda s: [SeaState("x", 0.0, s[0].record)], "positive"),
    (lambda s: [SeaState("x", float("nan"), s[0].record)], "positive"),
])
def test_invalid_sea_states(sea_states, change, message):
    with pytest.raises(ValueError, match=message):
        assess(change(sea_states))


def test_sea_states_must_share_locations(sea_states, tmp_path):
    other = load_stress_histories_csv(
        write_csv(tmp_path / "d.csv", [(0, 1), (1, 2)], header="time_s,toe"))
    with pytest.raises(ValueError, match="same locations"):
        assess([*sea_states, SeaState("other", 1.0, other)])


@pytest.mark.parametrize("changes", [
    {"design_life_years": 0.0}, {"design_life_years": float("inf")},
    {"design_fatigue_factor": 0.9}, {"design_fatigue_factor": True},
])
def test_invalid_design_basis(sea_states, changes):
    with pytest.raises(ValueError, match=next(iter(changes))):
        assess(sea_states, **changes)


@pytest.mark.parametrize("header,rows,message", [
    ("toe,time_s", [(0, 1), (1, 2)], "first column"),
    ("time_s,toe,toe", [(0, 1, 1), (1, 2, 2)], "unique"),
    ("time_s", [(0,), (1,)], "no stress locations"),
    ("time_s,toe", [(0, 1), (0, 2)], "increase"),
    ("time_s,toe", [(0, 1)], "two finite"),
    ("time_s,toe", [(0, 1), (1, "nan")], "finite stress"),
    ("time_s,toe", [(0, 1), (1, "")], "finite stress"),
    ("time_s,toe", [(0, 1), (1, "high")], "must be a number"),
])
def test_invalid_csv(tmp_path, header, rows, message):
    with pytest.raises(ValueError, match=message):
        load_stress_histories_csv(write_csv(tmp_path / "bad.csv", rows, header))


class FakeOrcaFlex:
    """The few OrcFxAPI names the reader uses, with stress in kPa."""

    def __init__(self, units="SI"):
        self.calls = []
        fake = self

        class Model:
            simulationStopTime = 20.0

            def __init__(self, path):
                fake.calls.append(("open", path))
                self.general = SimpleNamespace(
                    UnitsSystem=units, TimeHistory=lambda name, period: [0.0, 10.0, 20.0])

            def __getitem__(self, line):
                def read(variable, period, where):
                    fake.calls.append((line, variable, period, where))
                    return [0.0, 30000.0, 0.0]
                return SimpleNamespace(TimeHistory=read)

        self.Model = Model
        self.SpecifiedPeriod = lambda start, stop: ("period", start, stop)
        self.oeArcLength = lambda arc: ("arc", arc)


def test_extraction_skips_the_build_up_and_converts_kpa(monkeypatch):
    fake = FakeOrcaFlex()
    monkeypatch.setitem(sys.modules, "OrcFxAPI", fake)
    record = extract_stress_histories(
        "case.sim", [StressPoint("toe", "Riser", 12.5, "Max von Mises stress")])
    assert record.duration_s == 20.0
    assert record.histories["toe"].samples.tolist() == [0.0, 30.0, 0.0]
    assert record.histories["toe"].stress_unit == "MPa"
    assert fake.calls == [
        ("open", "case.sim"),
        ("Riser", "Max von Mises stress", ("period", 0.0, 20.0), ("arc", 12.5)),
    ]


def test_extraction_rejects_other_units_and_repeated_names(monkeypatch):
    monkeypatch.setitem(sys.modules, "OrcFxAPI", FakeOrcaFlex(units="US"))
    point = StressPoint("toe", "Riser", 0.0, "Max von Mises stress")
    with pytest.raises(ValueError, match="SI unit system"):
        extract_stress_histories("case.sim", [point])
    with pytest.raises(ValueError, match="unique names"):
        extract_stress_histories("case.sim", [point, point])


def test_missing_api_points_to_the_csv_route(monkeypatch):
    monkeypatch.setitem(sys.modules, "OrcFxAPI", None)
    with pytest.raises(ImportError, match="load_stress_histories_csv"):
        extract_stress_histories("case.sim", [StressPoint("toe", "Riser", 0.0, "x")])
