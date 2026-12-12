"""Regression tests for DNV-OS-F101 RigidPipe review leftovers (#4349).

The legacy module imports ``custom.DNV_OS_F101`` and reads its .ini through a
relative path, so the tests put the pipe_capacity folder on ``sys.path`` and
replace the module-level configuration manager with one bound to the absolute
.ini path.
"""

import importlib
import logging
from pathlib import Path

import pytest

PIPE_CAPACITY_DIR = (
    Path(__file__).resolve().parents[3] / "src" / "digitalmodel" / "structural" / "pipe_capacity"
)
F101_INI = PIPE_CAPACITY_DIR / "custom" / "DNV_OS_F101" / "DNV-OS-F101.ini"
OD = 12.75  # in


@pytest.fixture
def make_pipe(monkeypatch):
    monkeypatch.syspath_prepend(str(PIPE_CAPACITY_DIR))
    rigid_pipe = importlib.import_module("custom.DNV_OS_F101.RigidPipe")
    config = importlib.import_module("custom.DNV_OS_F101.ConfigurationManager")
    monkeypatch.setattr(
        rigid_pipe, "configuration_manager", config.ConfigurationManager(str(F101_INI))
    )

    def make(wall=0.5, strain=None):
        pipe = rigid_pipe.DNVOSF101Pipe(OD, wall)
        if strain is not None:
            pipe.Parameters.load.values["strain"] = dict(strain)
        pipe.updateThicknessFabricationTolerance(0.0)
        pipe.updateCorrosionAllowance(0.0)
        pipe.updateErosionAllowance(0.0)
        pipe.updateOvality()
        pipe.temperatureDeratingValues()
        pipe.updateStrengthValues()
        pipe.DNVThickness()
        pipe.pressureContainment("installation", "high")
        return pipe

    return make


def _load_controlled_margin(pipe, pipe_condition, wall=0.5):
    pipe.localBucklingCombinedLoadingLoadControlled(
        wall, "UOE", "installation", "high", "ULS", pipe_condition, "Other"
    )
    return pipe.localBucklingCombinedLoadingLoadControlledCheckMargin


def test_cold_pipe_uses_characteristic_yield_strength(make_pipe):
    # The configured fluid temperature (25 deg C) is below the derating limit,
    # so the hot characteristic strength carries no temperature reduction and
    # a cold pipe must give the same load-controlled result.
    hot = make_pipe()
    assert hot.fy_temp == 0
    cold = make_pipe()
    assert _load_controlled_margin(cold, "Cold") == pytest.approx(
        _load_controlled_margin(hot, "Hot"), rel=1e-12
    )


@pytest.mark.parametrize(
    "strain",
    [
        # Configured strains: the internal-overpressure check fails.
        {"functional": 0.01, "environmental": 0.01, "interference": 0.001, "accidental": 0.001},
        # One tenth of the configured strains: the check passes.
        {"functional": 0.001, "environmental": 0.001, "interference": 0.0001, "accidental": 0.0001},
    ],
)
def test_displacement_controlled_margin_sign_matches_pass_flag(make_pipe, strain):
    pipe = make_pipe(strain=strain)
    pipe.localBucklingCombinedLoadingDisplacementControlled(
        0.5, "UOE", "installation", "high", "ULS", "Cold", "Other"
    )
    margin = pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin
    passed = pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass
    assert margin != 0
    # Module convention: margin = (capacity - demand) / capacity, nonnegative on pass.
    assert (margin > 0) == passed


@pytest.mark.parametrize(
    "wall, external_pressure",
    [
        (0.5, 1.2),  # Internal overpressure with a negative pressure-adjusted capacity.
        (OD / 100, 4.0),  # External overpressure with zero strain capacity.
    ],
)
def test_nonpositive_strain_capacity_fails_without_a_margin(
    make_pipe, caplog, wall, external_pressure
):
    pipe = make_pipe(wall=wall)
    pipe.Parameters.loadPressure.external = external_pressure
    pipe.localBucklingCombinedLoadingDisplacementControlled(
        wall, "UOE", "installation", "high", "ULS", "Cold", "Other"
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is False
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin is None
    assert "nonpositive strain capacity" in caplog.text.lower()


@pytest.mark.parametrize(
    "minimum_internal, strain_scale, expected_margin, expected_pass",
    [
        (0.0, 1.0, -4.9231, False),
        (3.0, 0.05, 0.0056, True),
    ],
)
def test_external_overpressure_displacement_margin(
    make_pipe, minimum_internal, strain_scale, expected_margin, expected_pass
):
    # Both reference margins use the physical collapse root (2.0241 in input
    # pressure units), the unpressurized strain capacity (0.015495) and the
    # F101 Sec. 5 D606 pressure term (pe - pmin) * gamma_m * gamma_SC / pc
    # with gamma_m = 1.15, gamma_SC = 1.26.
    pipe = make_pipe()
    pipe.Parameters.loadPressure.external = 4.0
    pipe.Parameters.loadPressure.minimumInternal = minimum_internal
    strains = pipe.Parameters.load.values["strain"]
    pipe.Parameters.load.values["strain"] = {
        key: value * strain_scale for key, value in strains.items()
    }
    pipe.localBucklingCombinedLoadingDisplacementControlled(
        0.5, "UOE", "installation", "high", "ULS", "Cold", "Other"
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is expected_pass
    margin = pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin
    assert margin == pytest.approx(expected_margin, abs=0.00005)


def test_internal_overpressure_displacement_check_applies_strain_resistance_factor(make_pipe):
    # F101 Sec. 5 D605: esd <= ec / gamma_e. Pressurized ec = 0.0082240 and
    # gamma_e(high) = 3.3 give a design capacity of 0.0024921; esd = 0.00475
    # lies between the two, so the check fails with margin -0.9060.
    pipe = make_pipe(
        strain={"functional": 0.0025, "environmental": 0.0025, "interference": 0.0, "accidental": 0.0}
    )
    pipe.localBucklingCombinedLoadingDisplacementControlled(
        0.5, "UOE", "installation", "high", "ULS", "Cold", "Other"
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is False
    margin = pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin
    assert margin == pytest.approx(-0.90601, abs=0.00005)


def test_load_controlled_interaction_uses_gamma_m_times_gamma_sc(make_pipe):
    # F101 Sec. 5 D600 internal overpressure with ten times the configured
    # moments: Msd = -5309.83, Mp = 14708.78, alpha_c = 1.07077,
    # (pi - pe)/pb = 0.40803, alpha_p = 0.61667, gamma_m * gamma_SC = 1.449.
    pipe = make_pipe()
    moments = pipe.Parameters.load.values["bendingMoment"]
    pipe.Parameters.load.values["bendingMoment"] = {k: v * 10 for k, v in moments.items()}
    assert _load_controlled_margin(pipe, "Cold") == pytest.approx(0.70613, abs=0.00005)


def test_cold_propagation_pressure_uses_characteristic_yield_strength(make_pipe):
    # ppr = 35 * (65 * 0.96) * 0.85 * (0.5 / 12.75) ** 2.5 = 0.56535
    pipe = make_pipe()
    pipe.propagationBuckling(0.5, "UOE", "high", "ULS", "Cold")
    assert pipe.propagationPressure == pytest.approx(0.56535, abs=0.000005)


def _dt_cautions(caplog):
    return [r.getMessage() for r in caplog.records if "D/t ratio outside of code limits" in r.getMessage()]


@pytest.mark.parametrize(
    "wall, expect_caution",
    [
        (OD / 30, False),  # D/t = 30, inside 15 <= D/t <= 45
        (OD / 12, True),  # D/t = 12, below 15
        (OD / 50, True),  # D/t = 50, above 45
    ],
)
def test_load_controlled_dt_caution_only_outside_range(make_pipe, caplog, wall, expect_caution):
    pipe = make_pipe(wall=wall)
    with caplog.at_level(logging.CRITICAL):
        _load_controlled_margin(pipe, "Hot", wall=wall)
    assert bool(_dt_cautions(caplog)) is expect_caution


@pytest.mark.parametrize(
    "wall, expect_caution",
    [
        (OD / 30, False),  # D/t = 30, inside D/t <= 45
        (OD / 50, True),  # D/t = 50, above 45
    ],
)
def test_displacement_controlled_dt_caution_only_above_45(make_pipe, caplog, wall, expect_caution):
    pipe = make_pipe(wall=wall)
    with caplog.at_level(logging.CRITICAL):
        pipe.localBucklingCombinedLoadingDisplacementControlled(
            wall, "UOE", "installation", "high", "ULS", "Cold", "Other"
        )
    assert bool(_dt_cautions(caplog)) is expect_caution
