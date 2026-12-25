"""Hand checks for the DP capability polar plot (#3929, fourth slice)."""

import math
from pathlib import Path, PurePosixPath

import numpy as np
import pytest

from digitalmodel.common.figure_path import figure_path
from digitalmodel.marine_ops.dp_capability import CapabilityPoint, Thruster, capability_polar
from digitalmodel.marine_ops.dp_capability_plot import plot_capability_polar, polar_curves


def _four_azimuths():
    return [Thruster(name, x, y, 100.0)
            for name, x, y in (("T1", 30, 10), ("T2", 30, -10), ("T3", -30, 10), ("T4", -30, -10))]


def test_radius_is_the_square_root_of_the_level():
    # Surge load 1 kN per (m/s)^2 against four 100 kN azimuths: q = 400,
    # radius sqrt(400) = 20 m/s at heading 0 (0 rad).
    polar = capability_polar(_four_azimuths(), [0.0], lambda h: (1.0, 0.0, 0.0))
    curve = polar_curves({"intact": polar})["intact"]
    assert curve["theta_rad"].tolist() == [0.0]
    assert curve["radius"][0] == pytest.approx(20.0, rel=1e-9)
    assert curve["infeasible_rad"].size == 0


def test_infeasible_at_centre_and_unlimited_is_a_gap():
    # Heading 90 deg = pi/2 rad infeasible (radius 0, crossed); heading 180
    # deg unlimited (NaN gap); heading 270 deg level 25 -> radius 5.
    points = [CapabilityPoint(90.0, 0.0, False, {}),
              CapabilityPoint(np.int32(180), math.inf, True, {}),
              CapabilityPoint(270.0, 25.0, np.bool_(True), {})]
    curve = polar_curves({"failure": points})["failure"]
    assert curve["theta_rad"] == pytest.approx([math.pi / 2, math.pi, 1.5 * math.pi])
    assert curve["radius"][0] == 0.0
    assert math.isnan(curve["radius"][1])
    assert curve["radius"][2] == pytest.approx(5.0)
    assert curve["infeasible_rad"] == pytest.approx([math.pi / 2])


@pytest.mark.parametrize("point, error", [
    (CapabilityPoint(math.nan, 1.0, True, {}), ValueError),
    (CapabilityPoint(math.inf, 1.0, True, {}), ValueError),
    (CapabilityPoint(None, 1.0, True, {}), TypeError),
    (CapabilityPoint(True, 1.0, True, {}), TypeError),
    (CapabilityPoint(1 + 0j, 1.0, True, {}), TypeError),
    (CapabilityPoint("0", 1.0, True, {}), TypeError),
    (CapabilityPoint(0.0, math.nan, True, {}), ValueError),
    (CapabilityPoint(0.0, -1.0, True, {}), ValueError),
    (CapabilityPoint(0.0, np.bool_(True), True, {}), TypeError),
    (CapabilityPoint(0.0, np.ma.masked, True, {}), TypeError),
    (CapabilityPoint(0.0, 1.0, 1, {}), TypeError),
    (CapabilityPoint(0.0, 1.0, None, {}), TypeError),
    (CapabilityPoint(0.0, 1.0, False, {}), ValueError),
    ((0.0, 1.0, True), TypeError),
])
def test_bad_points_are_refused(point, error):
    with pytest.raises(error):
        polar_curves({"case": [point]})


@pytest.mark.parametrize("polars, error", [
    ({}, ValueError),
    ([("case", [])], ValueError),
    ({"case": []}, ValueError),
    ({"": [CapabilityPoint(0.0, 1.0, True, {})]}, TypeError),
    ({1: [CapabilityPoint(0.0, 1.0, True, {})]}, TypeError),
])
def test_bad_mappings_are_refused(polars, error):
    with pytest.raises(error):
        polar_curves(polars)


def test_plot_writes_a_png(tmp_path):
    polar = capability_polar(_four_azimuths(), np.arange(0, 361, 30),
                             lambda h: (math.cos(math.radians(h)), math.sin(math.radians(h)), 0.0))
    worst = [CapabilityPoint(0.0, 0.0, False, {}), CapabilityPoint(90.0, math.inf, True, {})]
    out = plot_capability_polar({"intact": polar, "worst failure": worst},
                                tmp_path / "polar.png", radial_label="wind speed (m/s)")
    assert out == tmp_path / "polar.png"
    assert out.read_bytes()[:8] == b"\x89PNG\r\n\x1a\n"


@pytest.mark.parametrize("kwargs", [{"title": None}, {"radial_label": 3}])
def test_plot_refuses_non_text_labels(tmp_path, kwargs):
    with pytest.raises(TypeError):
        plot_capability_polar({"case": [CapabilityPoint(0.0, 1.0, True, {})]},
                              tmp_path / "polar.png", **kwargs)
    assert not (tmp_path / "polar.png").exists()


# #6919 after-merge read, point 1: a path with no extension made matplotlib
# write "<path>.png" while the function returned the path it was given.
@pytest.mark.parametrize("name", ["polar", "polar.", ".png", ""])
def test_plot_refuses_a_path_without_a_format_extension(tmp_path, monkeypatch, name):
    monkeypatch.chdir(tmp_path)
    with pytest.raises(ValueError, match="figure format extension"):
        plot_capability_polar({"case": [CapabilityPoint(0.0, 4.0, True, {})]},
                              tmp_path / name if name else name)
    assert sorted(p.name for p in tmp_path.iterdir()) == []


@pytest.mark.parametrize("name", ["polar.PNG", "polar.pdf", "polar.v1.svg"])
def test_plot_returns_the_file_it_wrote(tmp_path, name):
    out = plot_capability_polar({"case": [CapabilityPoint(0.0, 4.0, True, {})]},
                                np.str_(str(tmp_path / name)))
    assert out == tmp_path / name and out.is_file()
    assert sorted(p.name for p in tmp_path.iterdir()) == [name]


@pytest.mark.parametrize("out_path, error", [
    (None, TypeError), (np.int64(3), TypeError), (b"polar.png", TypeError),
    (math.nan, TypeError), ("polar.xyz", ValueError)])
def test_plot_refuses_bad_out_paths_before_drawing(tmp_path, monkeypatch, out_path, error):
    import matplotlib.pyplot as plt

    monkeypatch.chdir(tmp_path)
    before = set(plt.get_fignums())
    with pytest.raises(error):
        plot_capability_polar({"case": [CapabilityPoint(0.0, 4.0, True, {})]}, out_path)
    assert set(plt.get_fignums()) == before
    assert list(tmp_path.iterdir()) == []


# The shared extension check (common/figure_path.py) on its own.
class _BytesPath:
    def __fspath__(self):
        return b"plot.png"


@pytest.mark.parametrize("value", ["plot.png", Path("a/plot.SVG"), np.str_("plot.pdf"),
                                   PurePosixPath("plot.v2.png")])
def test_paths_with_a_figure_extension_are_returned_as_path(value):
    assert figure_path(value) == Path(str(value))


@pytest.mark.parametrize("value", ["plot", "plot.", ".png", "", "dir.png/plot", "plot.xyz"])
def test_paths_matplotlib_would_rename_or_refuse_raise_value_error(value):
    with pytest.raises(ValueError, match="figure format extension"):
        figure_path(value)


@pytest.mark.parametrize("value", [None, 3, np.int64(3), math.nan, b"plot.png", _BytesPath()])
def test_non_text_paths_raise_type_error(value):
    with pytest.raises(TypeError):
        figure_path(value)
