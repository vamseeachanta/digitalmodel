"""Remaining #4979 fail-open findings in naval architecture: NA-20 and NB-22.

Each test failed on main before its fix; hand values are in the comments.
"""

import pytest
import yaml

from digitalmodel.naval_architecture.hull_form import series_60_cr
from digitalmodel.naval_architecture.yaw_moment import behind_hull_flag, load_yaw_moment_input


# ---- NA-20: Series 60 Cr only within its stated validity ----


def test_series_60_cr_inside_validity_hand_value():
    # 0.5 + 3.5 x 0.10 + 8 x 0.25^2 + 12 x 0.10 x 0.25^2 = 0.5 + 0.35 + 0.5 + 0.075
    assert series_60_cr(cb=0.70, fn=0.25) == pytest.approx(1.425)


@pytest.mark.parametrize(
    "cb, fn", [(0.55, 0.20), (0.85, 0.20), (0.70, 0.10), (0.70, 0.35)]
)
def test_series_60_cr_outside_validity_is_refused(cb, fn):
    with pytest.raises(ValueError, match="validity range"):
        series_60_cr(cb=cb, fn=fn)


# ---- NB-22: rudder flag and yaw sign are read, not guessed ----


@pytest.mark.parametrize("value, expected", [(True, True), (False, False)])
def test_behind_hull_accepts_booleans(value, expected):
    assert behind_hull_flag({"behind_hull": value}) is expected
    assert behind_hull_flag({}) is True


@pytest.mark.parametrize("value", ["false", "no", 0, 1, None])
def test_behind_hull_refuses_non_booleans(value):
    # bool("false") is True: the quoted value used to give the behind-hull case.
    with pytest.raises(ValueError, match="true or false"):
        behind_hull_flag({"behind_hull": value})


def _yaw_input(tmp_path, sign_convention):
    from digitalmodel.naval_architecture import yaw_moment

    from importlib import resources

    source = (
        resources.files(yaw_moment.__package__) / "data" / "yaw_moment_typical_ship.yml"
    )
    payload = yaml.safe_load(source.read_text(encoding="utf-8"))
    if sign_convention is None:
        payload.pop("sign_convention", None)
    else:
        payload["sign_convention"] = sign_convention
    path = tmp_path / "yaw.yml"
    path.write_text(yaml.safe_dump(payload), encoding="utf-8")
    return path


def test_yaw_input_with_sign_convention_loads(tmp_path):
    config = load_yaw_moment_input(
        _yaw_input(tmp_path, {"positive_force_direction": "starboard"})
    )
    assert config.positive_force_direction == "starboard"


@pytest.mark.parametrize("sign_convention", [None, {}, {"axes": "+y port"}])
def test_yaw_input_without_positive_direction_is_refused(tmp_path, sign_convention):
    with pytest.raises(ValueError, match="positive_force_direction is required"):
        load_yaw_moment_input(_yaw_input(tmp_path, sign_convention))
