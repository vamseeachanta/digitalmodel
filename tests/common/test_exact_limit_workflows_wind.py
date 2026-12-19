"""Exact-limit verdicts of the seakeeping, VIV, installation and workflow checks."""

import tempfile

import numpy as np
import pytest

from digitalmodel.vessel_seakeeping.workflow import router as seakeeping_router
from digitalmodel.viv_screening.workflow import router as viv_router
from digitalmodel.wind_energy.installation import Operation, simulate_operation
from digitalmodel.workflows import installation_assumed_envelope as envelope
from digitalmodel.workflows import installation_full_report as full_report
from digitalmodel.workflows import installation_response_metrics as metrics
from digitalmodel.workflows import subsea_lowering as lowering

from tests.common.limit_probe import Probe, assert_exact_limit

_OUT = tempfile.TemporaryDirectory()


def _seakeeping(required, criterion=5.0, field="status"):
    freqs = [0.4, 0.6, 0.8, 1.0, 1.2, 1.4, 1.6, 1.8, 2.0]
    states = [{"hs": 1.0, "tp": tp, "probability": 0.5} for tp in (8.0, 30.0)]
    cfg = {"vessel_seakeeping": {
        "vessel": "v", "spectrum_type": "jonswap", "required_operability_pct": required,
        "output_dir": _OUT.name, "rao_frequency_rad_s": freqs, "sea_states": states,
        "dofs": [{"name": "heave", "unit": "m", "rao_amplitude": [1.0] * len(freqs),
                  "criterion": criterion}]}}
    return seakeeping_router(cfg)["vessel_seakeeping"]["dofs"][0][field]


def _viv(life):
    cfg = {"basename": "viv_screening", "viv_screening": {
        "design_life_years": life, "dff": 3.0, "output_dir": _OUT.name,
        "sn_curve": {"curve": "F1", "environment": "seawater_cp"},
        "structure": {"length_m": 60.0, "outer_diameter_m": 0.2731, "inner_diameter_m": 0.2287,
                      "youngs_modulus_Pa": 2.07e11, "mass_per_length_kg_m": 180.0,
                      "effective_tension_N": 0.0, "boundary": "pinned_pinned"},
        "environment": {"kinematic_viscosity_m2_s": 1.19e-6, "mass_ratio": 1.8,
                        "damping_ratio": 0.01, "current": {"speed_m_s": 0.22},
                        "exposure_fraction": 0.05},
        "unit_modal_stress_MPa": 45.0}}
    return viv_router(cfg)["viv_screening"]["screening_status"]


def _tension(demand):
    values = {"units": "kN", "variable": "Effective tension", "maximum": demand}
    check = {"id": "c", "kind": "maximum_tension"}
    return envelope._channel_check("ch", values, check, 1000.0)["status"]


def _hoist(ratio):
    check = {"status": "PASS", "minimum_static_ratio": ratio, "required_ratio": 1.0,
             "governing_channel": "ch"}
    case = {"status": "WITHIN_ASSUMPTIONS", "index": 1, "hs_m": 1.0, "tp_s": 5.0, "checks": [check]}
    return "meets or exceeds" in full_report._findings({"cases": [case]})[0]


def _lowering(bound, value):
    record = {"metrics": [{"name": "n", "phase": "p", "unit": "kN", "value": value}]}
    criterion = {"name": "n", "phase": "p", "bound": bound,
                 "limit": {"value": 10.0, "unit": "kN", "source": "s"}}
    return lowering._checks(record, [criterion])[0]["status"]


PROBES = [
    Probe("vessel_seakeeping.workflow", _seakeeping, 40.0, 60.0, "seakeeping_lower_bound"),
    Probe("vessel_seakeeping.workflow", lambda r: _seakeeping(r, 0.01), 40.0, 60.0,
          "seakeeping_upper"),
    Probe("vessel_seakeeping.workflow", lambda r: _seakeeping(r, field="passes"), 40.0, 60.0,
          "seakeeping_passes"),
    Probe("viv_screening.workflow", _viv, 0.001, 20.0, "viv_required_life"),
    Probe("workflows.installation_assumed_envelope", _tension, 900.0, 1100.0, "assumed_tension"),
    Probe("workflows.installation_full_report", _hoist, 1.5, 0.5, "hoist_ratio"),
    Probe("workflows.installation_response_metrics",
          lambda v: metrics._criterion({"units": "kN", "value": v},
                                       {"units": "kN", "maximum": 10.0}),
          5.0, 20.0, "response_criterion"),
    Probe("workflows.subsea_lowering", lambda v: _lowering("maximum", v), 5.0, 20.0,
          "lowering_maximum"),
    Probe("workflows.subsea_lowering", lambda v: _lowering("minimum", v), 20.0, 5.0,
          "lowering_minimum"),

]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)


def _operation(hs, wind=None):
    op = Operation("op", 1, [2.0], hs_limit_m=2.0, vessel="v", wind_limit_ms=10.0)
    try:
        simulate_operation(hs, op, wind=wind)
    except ValueError:
        return False
    return True


@pytest.mark.parametrize("series", ["hs", "wind"])
def test_installation_limits_are_exact_for_arrays(series):
    def run(factor):
        hs = np.full(200, 2.0 * (factor if series == "hs" else 0.5))
        wind = np.full(200, 10.0 * (factor if series == "wind" else 0.5))
        return _operation(hs, wind)

    assert run(1 + 3e-16) and not run(1 + 1e-6)
