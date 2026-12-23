"""A disabled LIS response transform keeps the frame (module report #3314).

Before the fix, ``transform_by_data_key`` returned ``None`` when its flag was
off, so ``get_output_transformed_data`` with velocity on and acceleration off
handed ``None`` to the CSV writer. Expected values are hand arithmetic:
velocity = omega * X and acceleration = omega**2 * X.
"""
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
