"""Decision boundaries for B401 family, component and remaining-life assessments."""

from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.cathodic_protection import b401_tables, cli
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection

TESTS = Path(__file__).resolve().parents[1]


def _config(name):
    path = TESTS / "fixtures/cathodic_protection/workflow_inputs" / f"{name}.yml"
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def _run(cfg):
    return run_cathodic_protection(cfg)["results"]


def _sea(**fields):
    cfg = _config("mixed_family")
    inputs = cfg["inputs"]
    inputs["design_data"]["design_life"] = 1
    inputs["structure"]["zones"] = inputs["structure"]["zones"][:1]
    inputs["anode_families"] = inputs["anode_families"][:1]
    inputs["anode_families"][0].update(count=1, **fields)
    return cfg


def test_family_clearance():
    # DNV-RP-B401 (2005, amended April 2008), p. 24, Table 10-7 note 1.
    # https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2008-04/Rp-B401.pdf#page=24
    # The factor multiplies resistance, so both outputs divide by it.
    cfg = _sea()
    cfg["inputs"]["design_data"]["edition"] = "2005"
    family = cfg["inputs"]["anode_families"][0]
    for distance, factor, status in (
        (0.15, 1.3, "FAIL"), (0.20, 1.3, "FAIL"), (0.30, 1.0, "PASS")
    ):
        family["stand_off_clearance_m"] = distance
        result = _run(cfg)
        row = result["anode_families"]["sea"]
        assert row["current_output_initial_A"] == pytest.approx(2.616655 / factor)
        assert row["current_output_final_A"] == pytest.approx(1.966541 / factor)
        assert result["status"]["result"] == status

    family["stand_off_clearance_m"] = 0.149
    with pytest.raises(ValueError, match="distance_m"):
        _run(cfg)

    # Supplying the matching factor explicitly must not apply it twice.
    family.update(stand_off_clearance_m=0.20, stand_off_resistance_factor=1.3)
    row = _run(cfg)["anode_families"]["sea"]
    assert row["current_output_initial_A"] == pytest.approx(2.616655 / 1.3)
    assert row["current_output_final_A"] == pytest.approx(1.966541 / 1.3)


@pytest.mark.parametrize("life", [0, False, True])
def test_family_life(life):
    cfg = _sea()
    cfg["inputs"]["design_data"]["design_life"] = life
    with pytest.raises((TypeError, ValueError), match="design_life"):
        _run(cfg)


def test_component_coating_mapping():
    cfg = _config("multi_component_riser")
    zone = cfg["inputs"]["components"][0]["zones"][0]
    del zone["coating_category"]
    zone["coating"] = "bare"
    with pytest.raises(ValueError, match="coating"):
        _run(cfg)


def test_component_effective_density():
    cfg = _config("multi_component_riser")
    cfg["inputs"]["anode_families"][-1]["count"] = 41
    zone = cfg["inputs"]["components"][0]["zones"][0]
    zone.update(
        area_m2=15,
        coating_category="bare",
        effective_current_density_A_m2=dict(initial=0.4, mean=0.2, final=0.3),
        density_source=dict(
            url="https://example.org",
            title="Synthetic",
            locator="Table 1",
            read_on="2026-01-01",
        ),
    )
    result = _run(cfg)
    tank = result["components"]["buoyancy_tank"]
    assert tank["current_demand_A"]["mean"] == 3
    assert tank["required_mass_kg"] == pytest.approx(292)
    assert result["status"]["result"] == "FAIL"


def test_allocated_count():
    cfg = _config("multi_component_riser")
    result = _run(cfg)
    assert result["anode_families"]["lower_bracelet"]["recommended_anode_count"] == 41
    assert result["anode_requirements"]["required_anode_count"] == 50
    for family in cfg["inputs"]["anode_families"]:
        family["count"] = result["anode_families"][family["name"]][
            "recommended_anode_count"
        ]
    assert _run(cfg)["status"]["result"] == "PASS"
    cfg["inputs"]["anode_families"][-1]["count"] = 40
    assert _run(cfg)["status"]["result"] == "FAIL"


@pytest.fixture
def phased():
    cfg = _config("riser_base_phased")
    return cfg, cfg["inputs"]["riser_base_assessment"]


def test_spent_phase(phased):
    cfg, assessment = phased
    storage, operation = assessment["phases"]
    storage["life_years"] = 5
    storage["families"][0]["mean_current_A"] = 5
    operation["families"][0].update(initial_current_A=1, final_current_A=1)
    phases = _run(cfg)["riser_base_assessment"]["phases"]
    assert phases[0]["families"]["sea"]["consumed_mass_kg"] == 109.5
    for check in phases[1]["families"]["sea"]["output_checks"].values():
        assert check["output_A"] == 0
        assert check["result"] == "FAIL"


def test_phase_governor(phased):
    """Operation (1 A x 25 y x 8760 h / 2000 Ah/kg = 109.5 kg) exceeds the
    81.24 kg left after storage (90 - 1 x 2 x 8760 / 2000), so its final
    output is 0 A.  A 15-year operation (65.7 kg) keeps 8.641125 A."""
    status = _run(phased[0])["status"]
    assert status["governing_family"] == "sea"
    assert status["governing_case"] == "phase_output:output_unavailable"
    assert status["governing_ratio"] is None
    _sustained(phased[1])
    status = _run(phased[0])["status"]
    assert status["governing_family"] == "sea"
    assert status["governing_ratio"] == pytest.approx(20 / 8.641125)


@pytest.mark.parametrize("mass", [10, 10.1])
def test_remaining_charge(phased, mass):
    cfg, assessment = phased
    assessment["retrofit"].update(
        measured_remaining_mass_kg=mass,
        remaining_mass_basis="measured_remaining_mass",
        remaining_mass_source="measurement",
        future_life_years=2,
        future_mean_current_A=2,
        future_initial_current_A=2,
        future_final_current_A=2,
    )
    row = _run(cfg)["riser_base_assessment"]["retrofit"]
    if mass == 10:
        assert row["usable_remaining_mass_kg"] == 0
        assert row["combined_output_checks"]["initial"]["existing_output_A"] == 0
    assert row["recommended_additional_count"] == 2
    assert row["combined_output_checks"]["final"]["total_output_A"] == 2


def test_proposed_zinc_charge(phased):
    cfg, assessment = phased
    assessment["retrofit"]["proposed_anode"].update(material="zinc", capacity_Ah_kg=780)
    row = _run(cfg)["riser_base_assessment"]["retrofit"]
    assert row["additional_gross_mass_kg"] == pytest.approx(39000 / (780 * 0.9))
    assert row["recommended_additional_count"] == 3


def test_existing_charge_deliverable(phased):
    """Existing credit is capped by deliverable current: 5 x 0.05 A x 87,600 h."""
    cfg, assessment = phased
    cfg["inputs"]["anode_families"][0].update(material="zinc", density_kg_m3=7140)
    assessment["retrofit"].update(
        historical_mean_current_A=0.1,
        future_mean_current_A=1.4,
        existing_output_per_anode_A=0.05,
        existing_output_basis={"source": "project_practice", "reason": "Repro."},
    )
    assessment["retrofit"]["proposed_anode"]["capacity_Ah_kg"] = 2000
    row = _run(cfg)["riser_base_assessment"]["retrofit"]
    hours = 10 * 8760
    required = 1.4 * hours
    existing = 5 * 0.05 * hours
    assert (required, existing) == pytest.approx((122640, 21900))
    assert row["additional_gross_mass_kg"] == pytest.approx(
        (required - existing) / (0.9 * 2000)
    )
    assert row["recommended_additional_count"] == 3


@pytest.mark.parametrize("phase", [True, False])
def test_boolean_demand(phased, phase):
    cfg, assessment = phased
    if phase:
        assessment["phases"][0]["families"][0]["mean_current_A"] = False
    else:
        assessment["retrofit"]["future_mean_current_A"] = False
    with pytest.raises((TypeError, ValueError)):
        _run(cfg)


@pytest.mark.parametrize(
    "edition, temp", [("2017", float("nan")), ("2021", -float("inf")), ("2021", True)]
)
def test_b401_temperature(edition, temp):
    with pytest.raises((TypeError, ValueError)):
        b401_tables.anode_capacity("Al-based", "seawater", edition, temp)


def test_component_separator(phased):
    cfg, assessment = phased
    assessment["components"][-1]["name"] = "base::hatch"
    with pytest.raises(ValueError, match="component"):
        _run(cfg)


@pytest.mark.parametrize("alias", ["same", "hardlink", "symlink"])
def test_preserve_spec(tmp_path, alias):
    original = (
        TESTS.parent / "examples/cathodic_protection/synthetic_design.yml"
    ).read_bytes()
    spec = tmp_path / "design.yml"
    spec.write_bytes(original)
    target = tmp_path / "ledger.json"
    if alias == "same":
        target = spec
    elif alias == "hardlink":
        target.hardlink_to(spec)
    else:
        target.symlink_to(spec)
    assert (
        cli.main(
            ["design", "--checked", "--config", str(spec), "--ledger-out", str(target)]
        )
        == 1
    )
    assert spec.read_bytes() == original


def _spent(assessment):
    storage = assessment["phases"][0]
    storage["life_years"] = 5
    storage["families"][0].update(
        mean_current_A=5, initial_current_A=5, final_current_A=5
    )


def _echo(check):
    return {
        "family": "sea",
        "phase": "operation",
        "criterion": "initial_output",
        "demand_A": check["demand_A"],
        "output_A": check["output_A"],
        "ratio": check["ratio"],
        "owner_reason": "Temporary exception with monitoring controls.",
        "basis": {"source": "project_practice", "reason": "Owner disposition."},
    }


def test_spent_family_round_trip(phased):
    """5 A x 5 y x 8760 h / 2000 Ah/kg = 109.5 kg against 90 kg usable."""
    import copy
    import json

    cfg, assessment = phased
    _spent(assessment)
    first = _run(copy.deepcopy(cfg))
    check = first["riser_base_assessment"]["phases"][1]["families"]["sea"][
        "output_checks"
    ]["initial_output"]
    assert check == {
        "demand_A": 20.0,
        "output_A": 0.0,
        "output_available": False,
        "ratio": None,
        "result": "FAIL",
    }
    status = first["status"]
    assert status["result"] == "FAIL"
    assert status["governing_case"] == "phase_output:output_unavailable"
    assert status["governing_family"] == "sea"
    assert status["governing_ratio"] is None
    json.dumps(first, allow_nan=False)
    assessment["accepted_output_shortfalls"] = [_echo(check)]
    second = _run(cfg)
    record = second["riser_base_assessment"]["accepted_output_shortfalls"][0]
    assert record["ratio"] is None
    assert record["engineering_result"] == "FAIL"
    assert second["status"]["result"] == "FAIL"
    json.dumps(second, allow_nan=False)


def test_spent_family_storage_final_output(phased):
    """Storage consumes 109.5 kg against 90 kg usable, so it ends spent.

    The family starts with usable mass, so the initial output stays at
    15.481805 A (5 / 15.481805 = 0.322960); the nominal 8.641125 A final
    output credit is removed.
    """
    cfg, assessment = phased
    _spent(assessment)
    storage = _run(cfg)["riser_base_assessment"]["phases"][0]["families"]["sea"]
    assert storage["usable_mass_end_kg"] == 0
    assert storage["physical_mass_end_kg"] == 0
    assert storage["mass_shortfall_kg"] == pytest.approx(19.5)
    checks = storage["output_checks"]
    assert checks["initial_output"]["output_A"] == pytest.approx(15.481805)
    assert checks["initial_output"]["output_available"] is True
    assert checks["initial_output"]["ratio"] == pytest.approx(0.322960, abs=1e-6)
    assert checks["initial_output"]["result"] == "PASS"
    assert checks["final_output"] == {
        "demand_A": 5.0,
        "output_A": 0.0,
        "output_available": False,
        "ratio": None,
        "result": "FAIL",
    }


def test_storage_within_mass_keeps_final_output(phased):
    """1 A x 5 y x 8760 h / 2000 Ah/kg = 21.9 kg, within 90 kg usable."""
    cfg, assessment = phased
    _spent(assessment)
    assessment["phases"][0]["families"][0].update(
        mean_current_A=np.int32(1), final_current_A=np.int32(5)
    )
    storage = _run(cfg)["riser_base_assessment"]["phases"][0]["families"]["sea"]
    assert storage["consumed_mass_kg"] == pytest.approx(21.9)
    final = storage["output_checks"]["final_output"]
    assert final["output_available"] is True
    assert final["result"] == "PASS"


@pytest.mark.parametrize(
    "ratio", [float("inf"), float("nan"), 0.0, 2.3, True, "inf", "missing"]
)
def test_spent_family_ratio_echo(phased, ratio):
    cfg, assessment = phased
    _spent(assessment)
    record = _echo({"demand_A": 20.0, "output_A": 0.0, "ratio": None})
    if ratio == "missing":
        del record["ratio"]
    else:
        record["ratio"] = ratio
    assessment["accepted_output_shortfalls"] = [record]
    with pytest.raises(ValueError, match="ratio must be null"):
        _run(cfg)


@pytest.mark.parametrize(
    "ratio", [None, float("nan"), float("inf"), True, np.timedelta64(2, "s"), "2.3"]
)
def test_finite_ratio_echo_refuses(phased, ratio):
    cfg, assessment = phased
    record = _echo({"demand_A": 20.0, "output_A": 20 / (20 / 8.641125), "ratio": ratio})
    assessment["accepted_output_shortfalls"] = [record]
    with pytest.raises((TypeError, ValueError)):
        _run(cfg)


def _sustained(assessment):
    """Shorten operation so 65.7 kg of the 81.24 kg usable is consumed."""
    assessment["phases"][1]["life_years"] = np.int32(15)


def test_finite_ratio_echo_accepts_numpy(phased):
    cfg, assessment = phased
    _sustained(assessment)
    calc = _run(cfg)["riser_base_assessment"]["phases"][1]["families"]["sea"]
    check = calc["output_checks"]["initial_output"]
    record = _echo(check)
    record.update(demand_A=np.int32(20), ratio=np.float64(check["ratio"]))
    assessment["accepted_output_shortfalls"] = [record]
    assert _run(cfg)["status"]["governing_ratio"] == pytest.approx(20 / 8.641125)


@pytest.mark.parametrize(
    "demand", [float("nan"), None, True, np.bool_(True), "20", np.timedelta64(20), 1j]
)
def test_phase_demand_domain(phased, demand):
    cfg, assessment = phased
    assessment["phases"][1]["families"][0]["initial_current_A"] = demand
    with pytest.raises((TypeError, ValueError)):
        _run(cfg)


def test_zero_demand_zero_output_ratio(phased):
    cfg, assessment = phased
    _spent(assessment)
    assessment["phases"][1]["families"][0].update(
        initial_current_A=0, final_current_A=np.int32(0)
    )
    checks = _run(cfg)["riser_base_assessment"]["phases"][1]["families"]["sea"][
        "output_checks"
    ]
    for check in checks.values():
        assert (check["ratio"], check["result"]) == (0.0, "PASS")
        assert check["output_available"] is False
