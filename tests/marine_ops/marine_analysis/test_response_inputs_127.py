"""Synthetic six-pair AQWA and OrcaFlex RAO tables."""

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.marine_analysis import aqwa_enhanced_parser as enhanced
from digitalmodel.marine_ops.marine_analysis import aqwa_reader_fixed as fixed
from digitalmodel.marine_ops.marine_analysis.orcaflex_reader import OrcaFlexFileError, OrcaFlexReader
from digitalmodel.marine_ops.marine_analysis.rao_interpolator import RAOInterpolator
from digitalmodel.marine_ops.marine_analysis.rao_processor import RAOData


HEADER = """R.A.O.S-VARIATION WITH WAVE DIRECTION
PERIOD FREQ DIRECTION X Y Z RX RY RZ
------
(S) (RAD/S) (DEG)
------
"""


def row(surge, heading=0, period=10, heave=1):
    prefix = f"{period:8.3f}{2*np.pi/period:8.3f}" if period else " " * 16
    fields = [surge, 0, 1, 0, heave, 30, 1, 0, 1, 0, 1, 0]
    return prefix + f"{heading:11.3f}" + "".join(f"{v:>9}" for v in fields) + "\n"


def listing(tmp_path, text, parser=None):
    path = tmp_path / "test.lis"
    path.write_text(HEADER + text)
    return (parser or fixed.AQWAReaderFixed()).parse_lis_file(str(path))["raos"]["surge"]["amplitude"]


def test_displacement_boundary(tmp_path):
    text = row(1) + "VEL " + HEADER + row(0.628) + "ACC " + HEADER + row(0.394)
    assert listing(tmp_path, text)[0, 0] == 1


def test_negative_continuation(tmp_path):
    text = row(1, -180) + row(9, -90, None) + row(2, 0, None)
    assert listing(tmp_path, text).max() == 9


def test_broken_frequency(tmp_path):
    text = row(1) + row(2, period=5, heave="*****") + row(8, 90, None)
    with pytest.raises(enhanced.AQWAFileError):
        listing(tmp_path, text, enhanced.AQWAEnhancedParser())


@pytest.mark.parametrize("missing", ["", "*****", "NaN"])
def test_missing_amplitude(tmp_path, missing):
    with pytest.raises(fixed.AQWAFileError):
        listing(tmp_path, row(1, heave=missing))


def test_matrix_needs_six_rows(tmp_path):
    path = tmp_path / "mass.lis"
    matrix = np.diag(np.arange(100, 601, 100))
    for count in (6, 5):
        path.write_text("ADDED MASS AT INFINITE FREQUENCY\n" +
                        "\n".join(" ".join(map(str, r)) for r in matrix[:count]))
        parse = enhanced.AQWAEnhancedParser().extract_added_mass_at_infinite_frequency
        if count == 6:
            assert parse(str(path))["diagonal"]["A66"] == 600
        else:
            with pytest.raises(enhanced.AQWAFileError):
                parse(str(path))


def test_conflicting_rows(tmp_path):
    with pytest.raises(enhanced.AQWAFileError, match="Conflicting"):
        listing(tmp_path, row(1) + row(0.3), enhanced.AQWAEnhancedParser())


def vessel_file(tmp_path, axes, phase=0, **conventions):
    tables = [
        {"RAODirection": heading, "RAOPeriodOrFreq, pairs": [
            [x, 1, 0, 1, 0, 1, phase, 0.02, 0, 0, 0, 0, 0] for x in grid
        ]} for heading, grid in axes.items()
    ]
    vessel = dict(Name="test", Draughts=[dict(DisplacementRAOs=dict(RAOs=tables))], **conventions)
    path = tmp_path / "test.yml"
    path.write_text(yaml.safe_dump(dict(VesselTypes=[vessel])))
    return OrcaFlexReader().parse_yml_file(str(path))


@pytest.mark.parametrize("axis, scale", [("frequency (rad/s)", 1), ("frequency (Hz)", 2*np.pi)])
def test_frequency_axis(tmp_path, axis, scale):
    data = vessel_file(tmp_path, {0: [0.8]}, WavesReferredToBy=axis)
    assert data["frequencies"][0] == pytest.approx(0.8 * scale)
    assert data["raos"]["heave"]["amplitude"][0, 0] == 1


def test_radian_angles(tmp_path):
    data = vessel_file(tmp_path, {0: [10]}, phase=np.pi/2, RAOResponseUnits="radians",
                       RAOPhaseUnitsConvention="radians")
    assert data["raos"]["roll"]["amplitude"][0, 0] == pytest.approx(1.145916)
    assert data["raos"]["heave"]["phase"][0, 0] == pytest.approx(90)


def test_incomplete_grid(tmp_path):
    with pytest.raises(OrcaFlexFileError):
        vessel_file(tmp_path, {0: [8, 10, 12], 90: [8, 12]})


def test_missing_phase(tmp_path):
    with pytest.raises(OrcaFlexFileError):
        vessel_file(tmp_path, {0: [8, 10, 12]}, phase=None)


def interpolate(target):
    response = dict(amplitude=np.array([[0.5], [1.0]]), phase=np.zeros((2, 1)))
    data = RAOData(np.array([0.8, 1.2]), np.array([0]), {"heave": response})
    interp = RAOInterpolator({"interpolation": {"method": "linear"}})
    return interp.interpolate_1d_frequency(data, np.array([target]))["heave"]["amplitude"][0]


def test_integer_target():
    assert interpolate(1) == pytest.approx(0.75)


def test_nan_target():
    with pytest.raises(ValueError):
        interpolate(np.nan)
