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


def test_disabled_outputs_do_not_require_transform_list():
    cfg = config(False, False)
    cfg["output_transformation"]["input"]["columns"] = {"frequency": "freq"}
    frame = pd.DataFrame({"freq": [0.5]})
    assert AqwaLISFiles().get_output_transformed_data(frame, cfg) is frame


@pytest.mark.parametrize("key", ["rao_velocity", "rao_acceleration"])
def test_existing_direction_survives_output_collision(key):
    cfg = config(True, True)
    cfg["output_transformation"]["output"][key]["columns"] = ["direction"]
    frame = pd.DataFrame({"freq": [0.5], "heave": [1.2], "direction": [90]})
    original = frame.copy()
    with pytest.raises(ValueError, match="direction"):
        AqwaLISFiles().get_output_transformed_data(frame, cfg)
    pd.testing.assert_frame_equal(frame, original)


@pytest.mark.parametrize("column", ["freq", "heave"])
def test_lis_rejects_invalid_samples_before_writing(column):
    for bad in (np.nan, None, True, np.bool_(False), np.ma.masked, 1j,
                np.timedelta64(1, "ns"), np.datetime64("2026-01-01"), "invalid"):
        frame = pd.DataFrame({"freq": [0.5, 2.0], "heave": [1.2, 0.25]})
        frame[column] = pd.Series([bad, 1], dtype=object)
        with pytest.raises(ValueError, match=column):
            AqwaLISFiles().get_output_transformed_data(frame, config(True, True))
        assert list(frame) == ["freq", "heave"]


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


def test_direct_lis_call_respects_disabled_and_existing_columns():
    cfg = config(True, False)["output_transformation"]
    cfg["output"]["rao_velocity"]["columns"] = ["direction"]
    frame = pd.DataFrame({"freq": [0.5], "heave": [1.2], "direction": [90]})
    reader = AqwaLISFiles()
    with pytest.raises(ValueError, match="direction"):
        reader.transform_by_data_key(frame, cfg, "freq", "rao_velocity")
    assert reader.transform_by_data_key(
        frame, {"output": cfg["output"]}, "freq", "rao_acceleration"
    ) is frame
