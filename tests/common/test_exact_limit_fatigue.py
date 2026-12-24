"""Exact-limit verdicts of the fatigue, riser and mooring checks."""

import tempfile
from types import SimpleNamespace
from unittest import mock

import numpy as np
import pandas as pd
import pytest

from digitalmodel.data_systems.data_procurement.mooring import client as mooring
from digitalmodel.drilling_riser import assembly, operability, operability_screening, tsj_workflow
from digitalmodel.fatg_spectral_fatigue import workflow as fatg
from digitalmodel.fatigue import assessment, damage, fatigue_reporting, orcaflex_fatigue_batch
from digitalmodel.fatigue import rainflow
from digitalmodel.fatigue.sn_curves import get_sn_curve

from tests.common.limit_probe import Probe, assert_exact_limit

_OUTPUT = tempfile.TemporaryDirectory()
_CURVE_D = get_sn_curve("D")
_ALLOWABLE_20 = float(_CURVE_D.cycles(np.array([20.0]))[0])
_OMEGA = [0.2 + 0.1 * i for i in range(18)]
_RAO = [120.0, 260.0, 450.0, 700.0, 1050.0, 1500.0, 2050.0, 2600.0, 2950.0, 3000.0, 2750.0,
        2300.0, 1800.0, 1350.0, 950.0, 620.0, 380.0, 210.0]


def _mooring_line(chain=5000.0, rope=5000.0, anchor=5000.0):
    return {
        "design_load": 1000.0, "mooring_type": "catenary", "total_length": 3000.0,
        "water_depth": 1000.0, "anchor": {"design_capacity_kn": anchor},
        "segments": [{"type": "chain", "component": {
            "minimum_breaking_load": chain, "grade": "R4", "diameter": 100}},
            {"type": "wire_rope", "component": {"minimum_breaking_load": rope}}]}


def _mooring_valid(key):
    return lambda x: mooring.MooringClient.validate_design(
        None, _mooring_line(**{key: x}), 1.0)["valid"]


def _rig(min_tension):
    rig = SimpleNamespace(rig_ref="synthetic", tensioner_type="direct-acting", n_tensioners=4,
                          n_tension_wires=None, tensioner_capacity_kips=1000.0,
                          tensioner_capacity_basis="per_unit")
    return assembly.check_rig_capability(min_tension, rig, n_fail=1).verdict


class _Atlas:
    def __init__(self, value):
        self.value = value
        self.provenance = {}
        self.atlas_id = "synthetic"
        # A validated atlas: the limit under test is the verdict, not missing evidence (#5744).
        self.validation_unavailable_reason = None

    def predict(self, point):
        return SimpleNamespace(in_range=True, value=self.value, reason="")

    def local_error(self, point):
        return 0.0


def _screen(utilisation):
    if utilisation == 1.0:  # exactly 1.0 escalates before the verdict is reached
        utilisation = float(np.nextafter(1.0, 2.0))
    with mock.patch.object(operability_screening, "_atlas", lambda root: _Atlas(utilisation)):
        return operability_screening.screen_operability("c", 1.0, 1.0).light


def _tsj(tension):
    cfg = {"basename": "tsj", "_config_dir_path": _OUTPUT.name, "tsj_sizing": {
        "effective_tension_N": tension, "internal_pressure_Pa": 1.2e7,
        "external_pressure_Pa": 1e6, "SMYS_Pa": 5.52e8, "design_factor": 0.67,
        "taper": [{"position_m": 0.0, "outer_diameter_mm": 508.0, "wall_thickness_mm": 38.0}],
        "output_dir": "results"}}
    return tsj_workflow.router(cfg)["tsj_sizing"]["passes"]


def _fatg(design_life, key):
    cfg = {"basename": "fatg", "_config_dir_path": _OUTPUT.name, "fatg_spectral_fatigue": {
        "design_life_years": design_life, "dff": 1.0, "sn_curve": "F",
        "rao": {"omega_rad_per_s": _OMEGA, "stress_per_wave_height": _RAO},
        "sea_states": [{"hs": 3.0, "tz": 5.0}], "output_dir": "results"}}
    return fatg.router(cfg)["fatg_spectral_fatigue"][key]


def _assessment(design_years):
    return assessment.assess_fatigue(assessment.AssessmentInput(
        block_years=1.0, design_years=design_years,
        load_cases=[dict(name="a", kind="history", stress_history_mpa=[10.0, -10.0, 10.0])]
    )).passed


def _life_check(target):
    cycles = float(_CURVE_D.cycles(100.0)) / 50.0
    histogram = pd.DataFrame({"stress_range": [100.0], "cycles": [cycles]})
    return damage.design_life_check(histogram, _CURVE_D, target_years=target)["pass_fail"]


class _Cubic:
    def cycles(self, stress_ranges):
        return 1e12 / np.asarray(stress_ranges, dtype=float) ** 3


def _batch(design_life):
    times = np.linspace(0.0, 3600.0, 21)
    rows = ["time_s,toe"] + [f"{t},{20.0 * (i % 2)}" for i, t in enumerate(times)]
    path = _OUTPUT.name + "/history.csv"
    with open(path, "w", encoding="utf-8") as stream:
        stream.write("\n".join(rows) + "\n")
    history = orcaflex_fatigue_batch.load_stress_histories_csv(path)
    states = [orcaflex_fatigue_batch.SeaState("mild", 6000.0, history)]
    return orcaflex_fatigue_batch.batch_fatigue(
        states, _Cubic(), curve_description="cubic", design_life_years=design_life,
        design_fatigue_factor=1.0)["passed"][0]


SINE = 100.0 * np.sin(np.linspace(0, 2 * np.pi * 5, 1000))

PROBES = [
    Probe("data_systems.data_procurement.mooring.client", _mooring_valid("chain"),
          5000.0, 500.0, "mooring_chain"),
    Probe("data_systems.data_procurement.mooring.client", _mooring_valid("rope"),
          5000.0, 500.0, "mooring_rope"),
    Probe("data_systems.data_procurement.mooring.client", _mooring_valid("anchor"),
          5000.0, 500.0, "mooring_anchor"),
    Probe("drilling_riser.assembly", _rig, 1000.0, 1e5, "rig_capability"),
    Probe("drilling_riser.operability", lambda hs: operability.operability_fraction([hs], 2.0),
          1.0, 3.0, "operability_fraction"),
    Probe("drilling_riser.operability_screening", _screen, 0.5, 1.5, "operability_screen"),
    Probe("drilling_riser.tsj_workflow", _tsj, 1e6, 5e7, "tsj_passes"),
    Probe("fatg_spectral_fatigue.workflow", lambda x: _fatg(x, "screening_status"), 0.1, 1.0,
          "fatg_status"),
    Probe("fatg_spectral_fatigue.workflow", lambda x: _fatg(x, "passes"), 0.1, 1.0, "fatg_passes"),
    Probe("fatigue.assessment", _assessment, 0.5 * _ALLOWABLE_20, 2.0 * _ALLOWABLE_20,
          "assessment"),
    Probe("fatigue.damage", _life_check, 25.0, 100.0, "design_life_check"),
    Probe("fatigue.fatigue_reporting", lambda u: fatigue_reporting.FatigueCheckLocation(
        location_id="a", utilisation=u).pass_fail, 0.5, 2.0, "reporting_verdict"),
    Probe("fatigue.orcaflex_fatigue_batch", _batch, 1.0, 1e4, "batch_fatigue"),
    Probe("fatigue.rainflow", lambda t: rainflow.fatigue_life(SINE, "D", target_years=t)[
        "pass_fail"], 1.0, 1e9, "rainflow_life"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)
