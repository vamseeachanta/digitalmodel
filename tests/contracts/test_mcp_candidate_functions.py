"""Contract for digitalmodel functions prepared for the aceengineer.com MCP server.

The table is ``tests/contracts/mcp_candidate_functions.yaml``. For each
candidate the test checks that the function imports, that its parameter names
are unchanged, and that the worked case returns the pinned value. A rename, a
reordered parameter or a changed result fails here, in the pull request gate,
before a website port is written against it.
"""

from __future__ import annotations

import importlib
import inspect
from collections import defaultdict
from pathlib import Path

import pytest
import yaml

TABLE = Path(__file__).with_name("mcp_candidate_functions.yaml")
ENTRIES = yaml.safe_load(TABLE.read_text(encoding="utf-8"))["functions"]
REQUIRED = {
    "path", "issue", "tool", "standard", "parameters", "units", "limits",
    "inputs", "output", "expected", "source",
}


def resolve(path: str):
    module, _, name = path.rpartition(".")
    return getattr(importlib.import_module(module), name)


def _rainflow_count(result):
    totals: dict[float, float] = defaultdict(float)
    for rng, cyc in zip(result["stress_range"], result["cycles"]):
        totals[float(rng)] += float(cyc)
    return dict(totals)


def _dirlik_damage(result):
    return result.damage_rate


def _dirlik_inputs(inputs):
    from digitalmodel.fatigue.spectral_fatigue import SpectralMoments

    return {**inputs, "moments": SpectralMoments(**inputs["moments"])}


def _touchdown_state(result):
    line = result.line
    return [
        line.horizontal_tension_n,
        line.lift_off_angle_rad,
        result.residual_tension_N,
        result.residual_curvature_per_m,
    ]


def _spudcan_punch_through(result):
    return [result["peak_load_kn"], result["interface_load_kn"],
            result["preload_equilibrium_depth_m"], result["punch_through_flag"]]


def _stiff_over_soft_clay_screen(result):
    return [result["peak_load_kn"],
            result["methods"][result["governing_method"]]["interface_load_kn"],
            result["preload_to_peak_ratio"], result["punch_through_flag"]]


def _line_pressure_drop(result):
    return [result["velocity_m_s"], result["friction_factor"], result["head_loss_m"],
            result["pressure_drop_kpa"]]


def _service_line_pressure_drop(result):
    return [result["velocity_m_s"], result["minor_loss_k"], result["minor_head_m"]]


def _fire_water_demand(result):
    ring = result["ring_main"]
    return [result["demand_m3_h"], ring["path_a_flow_m3_h"], ring["head_loss_m"],
            result["pump_discharge_pressure_kpa"]]


def _ballast_list_trim(result):
    step = result["steps"][0]
    return [step["list_deg"], step["trim_change_m"], step["draft_change_fwd_m"], step["gm_t_m"]]


def _static_embedment(result):
    return [result.penetration_m, result.z_over_d]


def _touchdown_embedment(result):
    return [result.penetration_m, result.lay_factor, result.static_penetration_m]


def _assess_piping(result):
    import datetime as dt

    latest = dt.date.fromisoformat(result["readings_used"]["actual"]["date"])
    days = (dt.date.fromisoformat(result["next_inspection_date"]) - latest).days
    return [result["long_term_rate_mm_yr"], result["short_term_rate_mm_yr"],
            result["t_min_mm"], result["remaining_life_years"], days]


# Conversion of the table's plain inputs to the call's types, keyed by name.
PREPARE = {
    "dirlik_damage": _dirlik_inputs,
}

# Reduction of each function's result to the table's ``output``, keyed by name.
REDUCE = {
    "push_capacity_at_condition": lambda r: [
        r["push_fraction_of_bollard_pull"], r["minimum_push_fraction"], r["margin_tf"]
    ],
    "arc_flash_incident_energy": lambda result: result["incident_energy_j_per_cm2"],
    "rainflow_count": _rainflow_count,
    "dirlik_damage": _dirlik_damage,
    "touchdown_state": _touchdown_state,
    "spudcan_punch_through": _spudcan_punch_through,
    "stiff_over_soft_clay_screen": _stiff_over_soft_clay_screen,
    "line_pressure_drop": _line_pressure_drop,
    "service_line_pressure_drop": _service_line_pressure_drop,
    "fire_water_demand": _fire_water_demand,
    "ballast_list_trim": _ballast_list_trim,
    "static_embedment": _static_embedment,
    "touchdown_embedment": _touchdown_embedment,
    "assess_piping": _assess_piping,
}


def _id(entry):
    return f"{entry['issue']}-{entry['path'].rsplit('.', 1)[-1]}"


def test_piping_rate_selection_is_a_screening_assumption():
    entry = next(e for e in ENTRIES if e["tool"] == "api570_piping_inspection")
    result = resolve(entry["path"])(**entry["inputs"])
    assert result["governing_rate_mm_yr"] == pytest.approx(0.0675)
    assert "larger rate is a screening assumption" in entry["standard"]


def test_table_is_not_empty_and_unique():
    paths = [e["path"] for e in ENTRIES]
    assert paths
    assert len(paths) == len(set(paths))


@pytest.mark.parametrize("entry", ENTRIES, ids=_id)
def test_entry_has_every_field(entry):
    assert REQUIRED <= set(entry), REQUIRED - set(entry)


@pytest.mark.parametrize("entry", ENTRIES, ids=_id)
def test_signature_is_stable(entry):
    fn = resolve(entry["path"])
    assert list(inspect.signature(fn).parameters) == entry["parameters"]


@pytest.mark.parametrize("entry", ENTRIES, ids=_id)
def test_worked_case(entry):
    fn = resolve(entry["path"])
    name = entry["path"].rsplit(".", 1)[-1]
    inputs = PREPARE.get(name, dict)(entry["inputs"])
    got = REDUCE[name](fn(**inputs))
    expected = entry["expected"]
    if isinstance(expected, dict):
        assert set(got) == {float(k) for k in expected}
        for key, value in expected.items():
            assert got[float(key)] == pytest.approx(value, rel=1e-9)
    else:
        assert got == pytest.approx(expected, rel=1e-9)
