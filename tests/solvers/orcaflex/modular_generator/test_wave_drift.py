"""Typed slow-drift settings: QTF method, cutoff, effects and motion split (#4817).

No OrcaFlex licence is used. The full QTF columns are compared with the
sum-frequency table of a file saved by OrcaFlex, which shares the layout.
"""

from __future__ import annotations

import math
from copy import deepcopy
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders.generic_builder import (
    GenericModelBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.post_validator import (
    PostGenerationValidator,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.generic import (
    GenericVessel,
    GenericVesselType,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.wave_drift import (
    FULL_QTF_COLUMNS,
    FULL_QTF_KEY,
    VesselSlowDrift,
    VesselTypeWaveDrift,
)
from digitalmodel.solvers.orcaflex.yaml_validator import OrcaFlexYAMLValidator

REPO = Path(__file__).resolve().parents[4]
EXAMPLES = REPO / "docs/domains/orcaflex/examples"
EXAMPLE = EXAMPLES / "modular/typed/shallow_tanker_full_qtf/spec.yml"
GOLDEN = Path(__file__).parent / "goldens/typed/shallow_tanker_full_qtf"
NATIVE = EXAMPLES / "raw/C03/C03 Turret moored FPSO.yml"
MEAN_DRIFT = {"RAOOrigin": [1, 0, 0], "RAOs": [{"RAODirection": 0, "rows": [[8, 1]]}]}


def _row(period_1, period_2, surge=1.0, phase=0.0, direction_1=180, direction_2=180):
    return [period_1, period_2, direction_1, direction_2, surge, phase, *[0] * 10]


TRIANGLE = [_row(8, 8), _row(10, 8, phase=25), _row(10, 10)]


def _type(wave_drift: dict, *draughts: dict) -> dict:
    return GenericModelBuilder._merge_object(GenericVesselType(
        name="Type", wave_drift=wave_drift, properties={"Draughts": list(draughts)},
    ))


def _vessel(slow_drift: dict, **properties) -> dict:
    return GenericModelBuilder._merge_object(GenericVessel(
        name="Ship", vessel_type="Type", slow_drift=slow_drift,
        properties={"PrimaryMotion": "Calculated (6 DOF)", **properties},
    ))


# --------------------------------------------------------------- vessel type
def test_columns_match_the_table_saved_by_orcaflex():
    """The sum-frequency table of a native file has the same sixteen columns."""
    line = next(line for line in NATIVE.read_text(encoding="utf-8-sig").splitlines()
                if "RAOPeriodOrFrequency1" in line)
    assert line.strip().removesuffix(": []") == FULL_QTF_KEY
    assert len(FULL_QTF_COLUMNS) == 16


def test_full_qtfs_replace_the_mean_drift_rows():
    source = {"Name": "Loaded", "Mass": 5, "WaveDriftQTFMethod": "Newman's approximation",
              "WaveDrift": MEAN_DRIFT}
    before = deepcopy(source)
    draught = _type({"method": "full_qtf", "cutoff_period": 20, "full_qtfs": TRIANGLE},
                    source)["Draughts"][0]
    assert draught["WaveDriftQTFMethod"] == "Full QTFs"
    assert draught["WaveDrift"] == {
        "RAOOrigin": [1, 0, 0], "QTFCutoffPeriod": 20, FULL_QTF_KEY: TRIANGLE}
    keys = list(draught)
    assert keys.index("WaveDriftQTFMethod") < keys.index("WaveDrift")
    assert source == before   # the input is not changed


def test_existing_full_qtf_rows_are_kept():
    block = {FULL_QTF_KEY: TRIANGLE}
    draught = _type({"method": "full_qtf", "cutoff_period": 15},
                    {"Name": "A", "WaveDrift": block})["Draughts"][0]
    assert list(draught["WaveDrift"]) == ["QTFCutoffPeriod", FULL_QTF_KEY]
    assert draught["WaveDrift"][FULL_QTF_KEY] == TRIANGLE


def test_newman_keeps_the_mean_drift_rows():
    draught = _type({"method": "newman", "qtf_origin": [0, 0, 2]},
                    {"Name": "A", "WaveDrift": MEAN_DRIFT})["Draughts"][0]
    assert draught["WaveDriftQTFMethod"] == "Newman's approximation"
    assert draught["WaveDrift"] == {**MEAN_DRIFT, "RAOOrigin": [0, 0, 2]}


def test_one_draught_can_be_chosen():
    ballast = {"Name": "Ballast", "WaveDrift": MEAN_DRIFT}
    result = _type({"method": "full_qtf", "draught": "Loaded", "full_qtfs": TRIANGLE},
                   ballast, {"Name": "Loaded"})["Draughts"]
    assert result[0] == ballast
    assert result[1]["WaveDriftQTFMethod"] == "Full QTFs"


@pytest.mark.parametrize("drift, draughts, message", [
    ({"method": "full_qtf"}, [{"Name": "A", "WaveDrift": MEAN_DRIFT}], "no QTF rows"),
    ({"method": "newman"}, [{"Name": "A"}], "needs mean drift QTFs"),
    ({"method": "newman", "draught": "B"}, [{"Name": "A"}], "no draught named 'B'"),
    ({"method": "newman"}, [], "needs Draughts"),
])
def test_missing_drift_data_is_reported(drift, draughts, message):
    with pytest.raises(ValueError, match=message):
        _type(drift, *draughts)


@pytest.mark.parametrize("rows", [
    TRIANGLE,
    [_row(8, 8), _row(8, 10), _row(10, 10)],
    [*TRIANGLE, _row(8, 10, phase=-25)],
    [_row(8, 8, phase=180)],
    # A crossing pair is not a mean drift load, so any phase is allowed.
    [_row(8, 8, phase=phase, direction_1=x, direction_2=y)
     for x, y, phase in [(0, 0, 0), (0, 30, 40), (30, 0, -40), (30, 30, 0)]],
])
def test_complete_tables_are_accepted(rows):
    assert VesselTypeWaveDrift(method="full_qtf", full_qtfs=rows).full_qtfs == rows


@pytest.mark.parametrize("rows, message", [
    ([[8, 8, 180]], "row 1 has 3 values"),
    ([_row(8, 8), _row(8, 8)], "row 2 repeats"),
    ([_row(-8, 8)], "negative"),
    ([_row(8, 8, phase=30)], "surge mean drift must have phase 0 or 180"),
    (TRIANGLE[:2], "whole upper or lower triangle"),
    ([_row(8, 8), _row(10, 10)], "whole upper or lower triangle"),
    ([_row(8, 8, surge=math.nan)], "finite"),
    ([], "at least 1"),
])
def test_bad_tables_are_rejected(rows, message):
    with pytest.raises(ValidationError, match=message):
        VesselTypeWaveDrift(method="full_qtf", full_qtfs=rows)


@pytest.mark.parametrize("extra", [{"cutoff_period": 20}, {"full_qtfs": TRIANGLE}])
def test_full_qtf_settings_need_the_full_qtf_method(extra):
    with pytest.raises(ValidationError, match="need method 'full_qtf'"):
        VesselTypeWaveDrift(method="newman", **extra)


# -------------------------------------------------------------------- vessel
def test_slow_drift_settings_replace_the_raw_ones():
    native = _vessel(
        {"drift_damping": False, "calculation_mode": "QTF modification",
         "dividing_period": 40},
        IncludeWaveDriftLoad2ndOrder=False, PrimaryMotionDividingPeriod=5, Draught="A")
    assert native == {
        "Name": "Ship", "VesselType": "Type", "PrimaryMotion": "Calculated (6 DOF)",
        "Draught": "A",
        "IncludeWaveDriftLoad2ndOrder": True, "IncludeWaveDriftDamping": False,
        "IncludeManoeuvringLoad": True,
        "PrimaryMotionIsTreatedAs": "Both low and wave frequency",
        "PrimaryMotionDividingPeriod": 40, "CalculationMode": "QTF modification",
    }
    order = list(native)
    assert order.index("PrimaryMotion") < order.index("IncludeWaveDriftLoad2ndOrder")
    assert order.index("PrimaryMotionIsTreatedAs") < order.index(
        "PrimaryMotionDividingPeriod")


def test_vessel_type_comes_before_the_draught():
    """A draught can be chosen only once its vessel type is set."""
    order = list(GenericModelBuilder._merge_object(GenericVessel(
        name="Ship", vessel_type="Type", properties={"Draught": "Loaded"})))
    assert order == ["Name", "VesselType", "Draught"]


def test_single_frequency_motion_has_no_dividing_period():
    native = _vessel({"motion_treated_as": "Low frequency"},
                     PrimaryMotionDividingPeriod=40)
    assert "PrimaryMotionDividingPeriod" not in native


@pytest.mark.parametrize("fields, message", [
    ({}, "dividing_period is needed"),
    ({"motion_treated_as": "Low frequency", "dividing_period": 40}, "applies only"),
    ({"dividing_period": 0}, "greater than 0"),
    ({"dividing_period": 40, "calculation_mode": "Filter"}, "Filtering"),
    ({"dividing_period": 40, "drift_loads": True}, "Extra inputs"),
])
def test_bad_slow_drift_is_rejected(fields, message):
    with pytest.raises(ValidationError, match=message):
        VesselSlowDrift(**fields)


@pytest.mark.parametrize("motion", ["None", "Prescribed", None])
def test_slow_drift_needs_a_calculated_motion(motion):
    with pytest.raises(ValueError, match="calculated motion"):
        _vessel({"dividing_period": 40}, PrimaryMotion=motion)


# ------------------------------------------------------------------- example
@pytest.fixture(scope="module")
def generated(tmp_path_factory) -> Path:
    out = tmp_path_factory.mktemp("drift")
    ModularModelGenerator(EXAMPLE).generate(out)
    return out


def test_example_passes_both_validators(generated):
    assert PostGenerationValidator().validate_directory(generated / "includes") == []
    validator = OrcaFlexYAMLValidator()
    for path in (generated / "master.yml", *sorted((generated / "includes").iterdir())):
        assert validator.validate_file(path).errors == [], path.name


def test_example_matches_golden(generated):
    names = sorted(p.name for p in (generated / "includes").iterdir())
    assert names == sorted(p.name for p in GOLDEN.iterdir())
    for name in names:
        assert yaml.safe_load((generated / "includes" / name).read_text("utf-8")) == (
            yaml.safe_load((GOLDEN / name).read_text("utf-8"))), name


def test_example_numbers_follow_its_stated_formulas():
    """Recompute the drift table, periods and stiffness given in the header."""
    spec = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))
    vessel_type = spec["generic"]["vessel_types"][0]
    vessel = spec["generic"]["vessels"][0]
    rho_g = 1.025 * 9.80665
    reflected = dict(zip((8, 10, 12, 14), (0.50, 0.25, 0.10, 0.04)))
    mean = {t: r2 * 0.5 * rho_g * 45 for t, r2 in reflected.items()}
    rows = vessel_type["wave_drift"]["full_qtfs"]
    assert len(rows) == 10
    for period_1, period_2, _, _, amplitude, phase, *rest in rows:
        w1, w2 = 2 * math.pi / period_1, 2 * math.pi / period_2
        d = 2 * abs(w1 - w2) / (w1 + w2)
        expected = math.sqrt(mean[period_1] * mean[period_2]) * (1 + 3 * d)
        assert amplitude == pytest.approx(expected, rel=0.01)
        assert phase == pytest.approx(180 + 90 * d, abs=0.1)
        assert not any(rest)

    cutoff = vessel_type["wave_drift"]["cutoff_period"]
    dividing = vessel["slow_drift"]["dividing_period"]
    assert max(reflected) < dividing <= cutoff < 90
    assert 1 / (1 / 8 - 1 / 14) < cutoff   # the pair said to be dropped

    draught = vessel_type["properties"]["Draughts"][0]
    assert draught["Mass"] == pytest.approx(1.025 * draught["DisplacedVolume"], rel=1e-5)
    stiffness = draught["HydrostaticStiffnessz, HydrostaticStiffnessRx, "
                        "HydrostaticStiffnessRy"]
    arms = draught["Mass"] * 9.80665 * (
        draught["CentreOfBuoyancy"][2] - draught["CentreOfMass"][2])
    assert stiffness[0][0] == pytest.approx(rho_g * 9000, rel=1e-3)
    assert stiffness[1][1] == pytest.approx(
        rho_g * 0.65 * 250 * 45**3 / 12 + arms, rel=1e-3)
    assert stiffness[2][2] == pytest.approx(
        rho_g * 0.60 * 45 * 250**3 / 12 + arms, rel=1e-3)


def test_example_numbers_are_numbers(generated):
    """YAML reads 8.1e6 (no sign) as text, and quoted text is not a number."""
    def texts(node):
        if isinstance(node, dict):
            for value in node.values():
                yield from texts(value)
        elif isinstance(node, list):
            for value in node:
                yield from texts(value)
        elif isinstance(node, str):
            yield node

    data = yaml.safe_load((generated / "includes/20_generic_objects.yml").read_text("utf-8"))
    assert [t for t in texts(data) if t[:1].isdigit() and "e" in t] == []
