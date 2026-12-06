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
        (0.0, 1.0, -4.2249, False),
        (3.0, 0.05, 0.1802, True),
    ],
)
def test_external_overpressure_displacement_margin(
    make_pipe, minimum_internal, strain_scale, expected_margin, expected_pass
):
    # Both reference margins use the physical collapse root (2.0241 in input
    # pressure units) and the unpressurized strain capacity (0.015495).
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
