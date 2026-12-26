"""Input contracts for the parametric VIV workflow and its response output."""

import csv
import json
import math

import pytest

from digitalmodel.orcaflex.viv_screening_workflow import VIVParametricScreeningWorkflow


@pytest.fixture
def pinned_beam_case():
    """Independent zero-tension Euler-Bernoulli pinned-beam calculation.

    With y = sin(pi*x/L), EI*y'''' = m*omega**2*y gives
    f1 = pi/(2*L**2) * sqrt(EI/m), with I = pi*(D**4-d**4)/64.
    Geometry is in m, E in Pa and line mass (including added mass) in kg/m.
    No production frequency routine or derived beam property sets the current.
    """
    beam = {
        "length": 100.0,
        "outer_diameter": 0.273,
        "inner_diameter": 0.203,
        "youngs_modulus": 207e9,
        "mass_per_length": 120.0,
        "effective_tension": 0.0,
        "boundary": "pinned_pinned",
    }
    inertia = math.pi * (0.273**4 - 0.203**4) / 64
    frequency = math.pi / (2 * 100.0**2) * math.sqrt(207e9 * inertia / 120.0)
    return beam, frequency


# Explicit case data equal to the illustrative model defaults: the adapter
# requires every physical input to be declared (#3283 V09).
DECLARED_INPUT = {"outer_diameter": 0.273, "current_speed": 0.8,
                  "kinematic_viscosity": 1.19e-6, "mass_ratio": 1.5, "damping_ratio": 0.01}
DECLARED_BEAM = {"length": 100.0, "outer_diameter": 0.273, "inner_diameter": 0.203,
                 "youngs_modulus": 207e9, "mass_per_length": 120.0,
                 "effective_tension": 0.0, "boundary": "pinned_pinned"}


def run_screen(result_dir, declare=True, **params):
    basename = "viv_parametric_screening"
    if declare:
        params = {**params,
                  "input": {**DECLARED_INPUT, **(params.get("input") or {})},
                  "beam": {**DECLARED_BEAM, **(params.get("beam") or {})}}
    cfg = {
        "basename": basename,
        "Analysis": {"result_folder": result_dir},
        basename: params,
    }
    return VIVParametricScreeningWorkflow().router(cfg)[basename]


@pytest.mark.parametrize("n_modes", [1.9, True, "1"])
def test_workflow_rejects_coerced_mode_counts(tmp_path, n_modes):
    with pytest.raises(ValueError, match="n_modes must be a positive integer"):
        run_screen(tmp_path, n_modes=n_modes)
    assert not list(tmp_path.iterdir())


def test_workflow_rejects_band_unsupported_by_response_model(tmp_path, pinned_beam_case):
    beam, frequency = pinned_beam_case
    speed = 6 * frequency * 0.273
    with pytest.raises(ValueError, match="lock_in_vr_range"):
        run_screen(tmp_path, input={"current_speed": speed, "lock_in_vr_range": [8, 10]},
                   beam=beam, n_modes=1)
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize(
    "reduced_velocity,damping_ratio,expected_amplitude",
    # At V_R = 6: exp(-0.15 Ks) with Ks = pi^2 x 1.5 x 0.01 = 0.14804.
    [(6, 0.01, math.exp(-.15 * math.pi**2 * 1.5 * .01)), (5, 0.0, 0.75)],
)
def test_workflow_accepts_explicit_lock_in_band_and_integer_mode_count(
    tmp_path, pinned_beam_case, reduced_velocity, damping_ratio, expected_amplitude
):
    beam, frequency = pinned_beam_case
    speed = reduced_velocity * frequency * 0.273
    result = run_screen(
        tmp_path,
        input={"current_speed": speed, "outer_diameter": 0.273,
               "lock_in_vr_range": [3, 16], "damping_ratio": damping_ratio},
        beam=beam, n_modes=1,
    )
    payload = json.loads((tmp_path / "results.json").read_text(encoding="utf-8"))
    assert payload["meta"]["n_modes"] == 1
    assert result["critical_vr"] == reduced_velocity
    assert result["lock_in"] is True
    # At Vr=5 and Ks=0: 1 - ((5 - 6) / 2)**2 = 0.75.
    assert result["a_d_ratio"] == pytest.approx(expected_amplitude)
    assert payload["screening"]["critical_vr"] == reduced_velocity
    assert payload["screening"]["lock_in"] is True
    assert payload["screening"]["a_d_ratio"] == pytest.approx(expected_amplitude)
    assert len(payload["modes"]) == 1
    with (tmp_path / "cases.csv").open(encoding="utf-8", newline="") as stream:
        modes = list(csv.DictReader(stream))
    assert len(modes) == 1
    assert int(modes[0]["mode"]) == 1
    assert float(modes[0]["natural_freq_Hz"]) == pytest.approx(frequency, abs=5e-5)
    assert float(modes[0]["reduced_velocity"]) == reduced_velocity
    assert modes[0]["cross_flow_lock_in"] == "True"
