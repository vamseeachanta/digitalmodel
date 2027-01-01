"""Tests for the LNG terminal cost method and the liquefaction train physics layer."""

from __future__ import annotations

import csv
import json
import math
from pathlib import Path

import pytest

from digitalmodel.economics import lng_terminal_cost as lc
from digitalmodel.field_development.lng_train_energy import (
    Cited,
    cargoes_per_year,
    storage_hours,
    train_balance,
)

DATA = Path(__file__).parent / "data"
COMMITTED = DATA / "lng_cost_reference_class.csv"

TRUE = {
    "intercept": math.log(1100.0),
    "brownfield": math.log(0.8),
    "floating": math.log(1.3),
    "integrated_upstream": math.log(1.5),
    "scope_unknown": math.log(0.9),
    "australia": math.log(2.5),
    "other_region": math.log(1.6),
    "log_capacity": -0.2,
}


def _project(i, *, region="north_america", dev="greenfield", concept="onshore", scope="liquefaction_plant",
             capacity=10.0, noise=0.0, growth=None, status="operating", escalation=1.0):
    x = {
        "intercept": 1.0,
        "brownfield": float(dev == "brownfield"),
        "floating": float(concept == "floating"),
        "integrated_upstream": float(scope == "integrated_upstream"),
        "scope_unknown": float(scope == "unknown"),
        "australia": float(region == "australia"),
        "other_region": float(region == "other"),
        "log_capacity": math.log(capacity / 10.0),
    }
    unit = math.exp(sum(TRUE[k] * v for k, v in x.items()) + noise)
    cost_2026 = unit * capacity
    return lc.ReferenceProject(
        project_id=f"p{i}", name=f"Project {i}", country="X", region=region, status=status,
        fid_year=2015, capacity_mtpa=capacity, development_type=dev, concept=concept, scope=scope,
        fid_cost_usd_mm=cost_2026 / escalation, latest_cost_usd_mm=None, escalation_to_2026=escalation,
        cost_growth_pct=growth, cost_growth_basis="latest_vs_announced" if growth is not None else "",
        schedule_slip_months=None,
    )


def synthetic(noise_scale=0.0):
    combos = []
    i = 0
    for region in lc.REGIONS:
        for dev in ("greenfield", "brownfield"):
            for concept in ("onshore", "floating"):
                for scope in ("liquefaction_plant", "integrated_upstream", "unknown"):
                    for capacity in (3.0, 12.0):
                        noise = noise_scale * math.sin(7.3 * i)
                        combos.append(_project(i, region=region, dev=dev, concept=concept, scope=scope,
                                               capacity=capacity, noise=noise, escalation=1.0 + 0.01 * (i % 5)))
                        i += 1
    return combos


def test_fit_recovers_known_coefficients_exactly():
    model = lc.fit_unit_cost_model(synthetic())
    for name, value in TRUE.items():
        assert model.coefficients[name] == pytest.approx(value, abs=1e-9)
    assert model.residual_sd == pytest.approx(0.0, abs=1e-9)
    assert model.base_usd_per_tpa == pytest.approx(1100.0)
    assert model.scale_exponent() == pytest.approx(0.8)
    assert model.multipliers()["australia"] == pytest.approx(2.5)


def test_escalation_is_applied_before_fitting():
    projects = synthetic()
    model = lc.fit_unit_cost_model(projects, escalate=True)
    nominal = lc.fit_unit_cost_model(projects, escalate=False)
    assert model.coefficients["intercept"] == pytest.approx(TRUE["intercept"])
    assert nominal.coefficients["intercept"] < model.coefficients["intercept"]


def test_exclusions_are_recorded_with_reasons():
    projects = synthetic() + [
        _project(900, scope="epc_only"),
        _project(901, dev=""),
        lc.ReferenceProject("p902", "No cost", "X", "north_america", "operating", 2015, 5.0, "greenfield",
                            "onshore", "liquefaction_plant", None, 5000.0, None, None, "", None),
    ]
    model = lc.fit_unit_cost_model(projects)
    assert model.excluded == {
        "p900": "EPC contract only, not comparable with plant cost",
        "p901": "development type not stated",
        "p902": "no USD cost at FID",
    }
    assert len(model.used) == len(synthetic())


def test_fit_refuses_too_few_projects_or_missing_factor():
    with pytest.raises(ValueError, match="usable projects"):
        lc.fit_unit_cost_model(synthetic()[:5])
    no_floating = [p for p in synthetic() if p.concept != "floating"]
    with pytest.raises(ValueError, match="floating"):
        lc.fit_unit_cost_model(no_floating)


def test_estimate_point_and_interval():
    model = lc.fit_unit_cost_model(synthetic(noise_scale=0.1))
    spec = lc.ProjectSpec(name="t", capacity_mtpa=10.0)
    e80 = lc.estimate(model, spec, 0.8)
    e95 = lc.estimate(model, spec, 0.95)
    assert e80.low_usd_per_tpa < e80.usd_per_tpa < e80.high_usd_per_tpa
    assert e95.low_usd_bn < e80.low_usd_bn and e95.high_usd_bn > e80.high_usd_bn
    assert e80.total_usd_bn == pytest.approx(e80.usd_per_tpa * 10.0 / 1000.0)
    # log-symmetric interval
    assert math.log(e80.high_usd_per_tpa / e80.usd_per_tpa) == pytest.approx(
        math.log(e80.usd_per_tpa / e80.low_usd_per_tpa))
    exact = lc.fit_unit_cost_model(synthetic())
    aus = lc.estimate(exact, lc.ProjectSpec(name="a", capacity_mtpa=20.0, region="australia", brownfield=True))
    assert aus.usd_per_tpa == pytest.approx(1100 * 2.5 * 0.8 * 2.0 ** -0.2)
    assert set(aus.factor_multipliers) == {"brownfield", "australia", "log_capacity"}


@pytest.mark.parametrize("kwargs", [
    {"capacity_mtpa": 0.0}, {"capacity_mtpa": float("nan")}, {"capacity_mtpa": 5.0, "region": "europe"},
    {"capacity_mtpa": 5.0, "scope": "epc_only"},
])
def test_project_spec_validation(kwargs):
    with pytest.raises(ValueError):
        lc.ProjectSpec(name="bad", **kwargs)


def test_overrun_reference_and_at_completion():
    projects = [_project(i, growth=g) for i, g in enumerate((0.0, 10.0, 20.0, 30.0, 40.0))]
    projects.append(_project(99, growth=90.0, status="under_construction"))
    ref = lc.overrun_reference(projects, label="test")
    assert ref.n == 5
    assert ref.quantiles["P50"] == pytest.approx(20.0)
    assert ref.quantiles["P80"] == pytest.approx(32.0)
    assert ref.share_over_budget == pytest.approx(0.8)
    done = lc.at_completion(10.0, ref)
    assert done.outcomes_usd_bn["P50"] == pytest.approx(12.0)
    with pytest.raises(ValueError, match="at least 3"):
        lc.overrun_reference(projects[:2], label="few")


def test_sensitivity_bars_bracket_the_base_and_are_ranked():
    model = lc.fit_unit_cost_model(synthetic(noise_scale=0.1))
    spec = lc.ProjectSpec(name="t", capacity_mtpa=10.0)
    ref = lc.overrun_reference([_project(i, growth=g) for i, g in enumerate((0.0, 5.0, 25.0, 50.0))])
    bars = lc.sensitivity(model, spec, overrun=ref, adders_usd_bn={"Feed pipeline": 0.7})
    base = lc.estimate(model, spec).total_usd_bn
    swings = [b.high_usd_bn - b.low_usd_bn for b in bars]
    assert swings == sorted(swings, reverse=True)
    for bar in bars:
        assert bar.low_usd_bn <= bar.high_usd_bn
        if bar.factor not in ("Capacity", "Overrun after FID"):
            assert bar.low_usd_bn - 1e-9 <= base <= bar.high_usd_bn + 1e-9
    pipeline = next(b for b in bars if b.factor == "Feed pipeline")
    assert pipeline.high_usd_bn - pipeline.low_usd_bn == pytest.approx(0.7)


def test_committed_reference_class_worked_example(tmp_path):
    projects = lc.load_reference_class(COMMITTED)
    result = lc.worked_example(projects, pipeline_share=1.1 / 15.9)
    model = result["model"]
    assert model["n"] >= 30
    assert 0.6 < model["r_squared"] < 1.0
    assert 800 < model["base_usd_per_tpa"] < 1600
    typical = result["typical"]
    assert typical["low_usd_bn"] < typical["total_usd_bn"] < typical["high_usd_bn"]
    assert result["at_completion"]["all"]["outcomes_usd_bn"]["P80"] >= typical["total_usd_bn"]
    # JSON round trip, as the website reads it
    text = json.dumps(result)
    assert json.loads(text)["typical"]["spec"]["capacity_mtpa"] == 10.0
    out = tmp_path / "model.json"
    assert lc.main(["--reference-class", str(COMMITTED), "--pipeline-share", str(1.1 / 15.9), "--out", str(out)]) == 0
    assert json.loads(out.read_text())["typical"]["total_usd_bn"] == pytest.approx(typical["total_usd_bn"])


def test_committed_reference_class_rows_are_well_formed():
    with COMMITTED.open(newline="", encoding="utf-8") as handle:
        rows = list(csv.DictReader(handle))
    ids = [r["LNG_PROJECT_ID"] for r in rows]
    assert len(ids) == len(set(ids))
    for r in rows:
        assert r["REGION"] in lc.REGIONS
        assert float(r["CAPACITY_MTPA"]) > 0


# --- physics layer ----------------------------------------------------------------


def test_train_balance_hand_calculation():
    r = train_balance(
        capacity_mtpa=Cited(8.76, "s"), stream_days=Cited(365, "s"),
        specific_power_kwh_per_t=Cited(250, "s"), driver_efficiency=Cited(0.4, "s"),
        lng_lhv_mj_per_kg=Cited(50, "s"),
    )
    assert r.lng_t_per_h == pytest.approx(1000.0)
    assert r.shaft_power_mw == pytest.approx(250.0)
    assert r.fuel_heat_mw == pytest.approx(625.0)
    assert r.fuel_t_per_h == pytest.approx(45.0)
    assert r.fuel_share_of_feed == pytest.approx(45.0 / 1045.0)
    assert set(r.citations) == {"capacity_mtpa", "stream_days", "specific_power_kwh_per_t",
                                "driver_efficiency", "lng_lhv_mj_per_kg"}


def test_storage_and_cargoes():
    assert storage_hours(working_volume_m3=Cited(100_000, "s"), lng_density_kg_m3=Cited(450, "s"),
                         lng_t_per_h=1000.0) == pytest.approx(45.0)
    assert cargoes_per_year(capacity_mtpa=Cited(9.0, "s"), cargo_m3=Cited(200_000, "s"),
                            lng_density_kg_m3=Cited(450, "s")) == pytest.approx(100.0)


@pytest.mark.parametrize("bad", [
    {"stream_days": Cited(400, "s")}, {"driver_efficiency": Cited(1.2, "s")},
])
def test_train_balance_rejects_impossible_inputs(bad):
    kwargs = dict(capacity_mtpa=Cited(5, "s"), stream_days=Cited(340, "s"),
                  specific_power_kwh_per_t=Cited(250, "s"), driver_efficiency=Cited(0.4, "s"),
                  lng_lhv_mj_per_kg=Cited(50, "s"))
    kwargs.update(bad)
    with pytest.raises(ValueError):
        train_balance(**kwargs)


def test_cited_requires_positive_value_and_source():
    with pytest.raises(ValueError):
        Cited(0, "s")
    with pytest.raises(ValueError):
        Cited(1.0, "  ")


def test_cited_typical_train_inputs_reproduce_the_rule_of_thumb(tmp_path):
    from digitalmodel.field_development import lng_train_energy as te

    inputs = json.loads((DATA / "lng_typical_train_inputs.json").read_text())
    for item in inputs.values():
        assert item["source"].strip()
    result = te.run_inputs(inputs)
    # 35 MW per Mt/a at 5 Mt/a per train
    assert result["per_train"]["shaft_power_mw"] == pytest.approx(175.0, rel=1e-3)
    # Driver fuel alone sits below the 7 to 15% of feed that EIA gives for whole plants
    assert 0.03 < result["per_train"]["fuel_share_of_feed"] < 0.07
    lng_t_h = 10e6 / 8760
    assert result["storage_hours"] == pytest.approx(2 * 160000 * 450 / 1000 / lng_t_h)
    assert result["cargoes_per_year"] == pytest.approx(10e9 / (173000 * 450))
    out = tmp_path / "train.json"
    assert te.main([str(DATA / "lng_typical_train_inputs.json"), "--out", str(out)]) == 0
    assert json.loads(out.read_text())["trains"] == 2


def test_factor_table_ranges_and_support():
    projects = synthetic(noise_scale=0.1)
    model = lc.fit_unit_cost_model(projects)
    rows = {r["factor"]: r for r in lc.factor_table(model, projects)}
    assert set(rows) == set(lc.FACTORS)
    for r in rows.values():
        assert r["low"] < r["multiplier"] < r["high"]
    assert rows["australia"]["projects"] == sum(1 for p in projects if p.region == "australia")
    assert rows["australia"]["range_excludes_one"] is True
    assert rows["log_capacity"]["multiplier"] == pytest.approx(2 ** model.coefficients["log_capacity"])


def test_sensitivity_drops_thin_factors_and_compares_regions_on_their_reported_scope():
    model = lc.fit_unit_cost_model(synthetic())
    spec = lc.ProjectSpec(name="t", capacity_mtpa=10.0)
    bars = {b.factor: b for b in lc.sensitivity(
        model, spec, support={"brownfield": 10, "floating": 1}, region_scope=lc.REGION_SCOPE)}
    assert "Floating" not in bars and "Brownfield" in bars
    aus = bars["Region: australia"]
    expected = lc.estimate(model, lc.ProjectSpec(name="a", capacity_mtpa=10.0, region="australia",
                                                 scope="integrated_upstream")).total_usd_bn
    assert aus.high_usd_bn == pytest.approx(expected)
    assert "upstream" in aus.note


def _committed_with(tmp_path, column, value):
    with COMMITTED.open(newline="", encoding="utf-8") as handle:
        rows = list(csv.DictReader(handle))
    rows[0][column] = value
    path = tmp_path / "edited.csv"
    with path.open("w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)
    return path


@pytest.mark.parametrize(
    ("column", "value"),
    [
        ("CAPACITY_MTPA", "nan"),
        ("CAPACITY_MTPA", "inf"),
        ("FID_COST_USD_MM", "nan"),
        ("FID_COST_USD_MM", "-12000"),
        ("FID_COST_USD_MM", "0"),
        ("LATEST_COST_USD_MM", "nan"),
        ("ESCALATION_TO_2026", "nan"),
        ("ESCALATION_TO_2026", "0"),
        ("COST_GROWTH_PCT", "nan"),
        ("COST_GROWTH_PCT", "inf"),
    ],
)
def test_load_reference_class_refuses_non_finite_or_non_positive_numbers(tmp_path, column, value):
    """#8241 F5: a NaN capacity passed ``capacity <= 0`` and a NaN or negative
    cost was read as given, so the fit returned NaN coefficients (or a log
    domain error) instead of naming the row."""
    with pytest.raises(ValueError, match=column):
        lc.load_reference_class(_committed_with(tmp_path, column, value))


def test_collinear_region_and_scope_refused():
    # Integrated upstream is exactly the sum of two region indicators.
    rows = [p for p in lc.load_reference_class(COMMITTED)
            if (p.region, p.scope) != ("other", "unknown")]
    with pytest.raises(ValueError, match="rank"):
        lc.fit_unit_cost_model(rows)


def test_uncertainty_bar_at_95_percent():
    result = lc.worked_example(lc.load_reference_class(COMMITTED), confidence=0.95)
    bar = next(b for b in result["sensitivity"] if b["factor"] == "Estimate uncertainty")
    # Reference-class prediction: 11.776 * exp(+/- t(26, .975) * .239701).
    assert (bar["low_usd_bn"], bar["high_usd_bn"]) == pytest.approx((7.195, 19.274), abs=0.001)


def test_nonfinite_growth_is_missing():
    from dataclasses import replace

    rows = lc.load_reference_class(COMMITTED)
    rows = [replace(p, cost_growth_pct=math.nan) if p.project_id == "sabine_pass_t1_4" else p
            for p in rows]
    ref = lc.overrun_reference(rows)
    assert ref.n == 12
    assert ref.share_over_budget == pytest.approx(10 / 12)
    assert ref.quantiles["P50"] == pytest.approx(16.4)
