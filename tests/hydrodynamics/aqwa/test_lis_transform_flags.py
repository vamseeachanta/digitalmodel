"""A disabled LIS response transform keeps the frame (module report #3314).

Before the fix, ``transform_by_data_key`` returned ``None`` when its flag was
off, so ``get_output_transformed_data`` with velocity on and acceleration off
handed ``None`` to the CSV writer, and with velocity off and acceleration on the
acceleration step raised ``AttributeError`` on ``None``. Expected values are
hand arithmetic: velocity = omega * X and acceleration = omega**2 * X.
"""
import numpy as np
import pandas as pd
import pytest

from digitalmodel.hydrodynamics.aqwa.aqwa_lis_files import AqwaLISFiles


def config(velocity, acceleration):
    return {"output_transformation": {
        "flag": True,
        "input": {"columns": {"frequency": "freq", "transform": ["heave"]}},
        "output": {
            "rao_velocity": {"flag": velocity, "columns": ["heave_vel"]},
            "rao_acceleration": {"flag": acceleration, "columns": ["heave_acc"]},
        },
    }}


@pytest.mark.parametrize("velocity,acceleration", [(True, False), (False, True),
                                                    (False, False), (True, True)])
def test_each_flag_combination_returns_the_frame(velocity, acceleration):
    frame = pd.DataFrame({"freq": [0.5, 2.0], "heave": [1.2, 0.25]})
    result = AqwaLISFiles().get_output_transformed_data(frame, config(velocity, acceleration))
    assert isinstance(result, pd.DataFrame)
    assert list(result["heave"]) == [1.2, 0.25]
    if velocity:
        assert list(result["heave_vel"]) == [0.6, 0.5]  # 0.5*1.2, 2.0*0.25
    else:
        assert "heave_vel" not in result
    if acceleration:
        assert list(result["heave_acc"]) == [0.3, 1.0]  # 0.25*1.2, 4.0*0.25
    else:
        assert "heave_acc" not in result


def test_numpy_integer_columns_and_numpy_bool_flags():
    frame = pd.DataFrame({"freq": np.array([1, 2], dtype=np.int64),
                          "heave": np.array([3, 4], dtype=np.int32)})
    cfg = config(np.bool_(True), np.bool_(True))
    result = AqwaLISFiles().get_output_transformed_data(frame, cfg)
    assert list(result["heave_vel"]) == [3.0, 8.0]    # 1*3, 2*4
    assert list(result["heave_acc"]) == [3.0, 16.0]   # 1*3, 4*4
    off = AqwaLISFiles().get_output_transformed_data(
        pd.DataFrame({"freq": [1], "heave": [3]}), config(np.bool_(False), np.bool_(False)))
    assert list(off.columns) == ["freq", "heave"]


def test_nan_amplitude_stays_nan_in_its_own_row():
    frame = pd.DataFrame({"freq": [0.5, 2.0], "heave": [np.nan, 0.25]})
    result = AqwaLISFiles().get_output_transformed_data(frame, config(True, True))
    assert np.isnan(result["heave_vel"][0]) and np.isnan(result["heave_acc"][0])
    assert result["heave_vel"][1] == 0.5 and result["heave_acc"][1] == 1.0


@pytest.mark.parametrize("missing", ["heave", "freq"])
def test_a_fully_missing_column_is_refused_when_a_transform_is_on(missing):
    frame = pd.DataFrame({"freq": [0.5, 2.0], "heave": [1.2, 0.25]}).drop(columns=missing)
    with pytest.raises(KeyError, match=missing):
        AqwaLISFiles().get_output_transformed_data(frame, config(False, True))
    # With both transforms off nothing is read, and the frame is returned as given.
    kept = AqwaLISFiles().get_output_transformed_data(frame.copy(), config(False, False))
    assert list(kept.columns) == list(frame.columns)


def test_four_decimal_rounding_depends_on_frequency():
    # Finding F2: X = 1e-5 gives 5e-6 and 2.5e-6 at 0.5 rad/s, both rounded to
    # zero; at 4 rad/s velocity 4e-5 rounds to zero, acceleration 1.6e-4 to 0.0002.
    frame = pd.DataFrame({"freq": [0.5, 4.0], "heave": [1e-5, 1e-5]})
    result = AqwaLISFiles().get_output_transformed_data(frame, config(True, True))
    assert list(result["heave_vel"]) == [0.0, 0.0]
    assert list(result["heave_acc"]) == [0.0, 0.0002]
