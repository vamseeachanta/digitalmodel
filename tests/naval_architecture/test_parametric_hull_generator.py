"""Parametric hull generator (PRO-04): hydrostatics against analytic/published values, watertightness.

Tolerances, stated once here and used below:

* Wigley, ``medium`` grid: volume within 0.2 %, waterplane area within 0.05 %, LCB within
  0.02 % L of midships. The mesh is a piecewise-linear interpolant of the analytic
  surface, so the residual is a discretisation error; ``test_wigley_converges`` checks it
  falls at second order (ratio > 3 per grid doubling) rather than plateauing.
* KCS: published V = 52 030 m^3 is given to 4 significant figures (rounding +/- 0.01 %),
  so volume is checked to 0.05 %; C_B (published 0.6505) to 5e-4; LCB (published
  -1.48 % Lpp) to 0.02 % Lpp. The KCS waterplane area is not checked against a published
  value: none was available (see module docstring); it is pinned as a regression only.
"""

from __future__ import annotations

import csv

import numpy as np
import pytest

from digitalmodel.naval_architecture.parametric_hull_generator import (
    FORMS,
    RESOLUTIONS,
    UNAVAILABLE_FORMS,
    edge_use_counts,
    generate_hull,
    read_binary_stl,
    reference_hydrostatics,
)

WIGLEY_LBT = (100.0, 10.0, 6.25)  # classic B/L = 0.1, T/L = 0.0625
KCS_LBT = (230.0, 32.2, 10.8)  # published full scale


def _rel(a, b):
    return abs(a - b) / abs(b)


@pytest.fixture(scope="module")
def wigley():
    return generate_hull("wigley", *WIGLEY_LBT)


@pytest.fixture(scope="module")
def kcs():
    return generate_hull("kcs", *KCS_LBT)


@pytest.fixture(scope="module")
def kcs_hydro(kcs):
    return kcs.hydrostatics()


# --------------------------------------------------------------------------- #
#  Wigley against the analytic values
# --------------------------------------------------------------------------- #


def test_wigley_hydrostatics_match_analytic(wigley):
    h = wigley.hydrostatics()
    ref = reference_hydrostatics("wigley", *WIGLEY_LBT)
    assert ref["volume"] == pytest.approx(4 / 9 * 100 * 10 * 6.25)
    assert _rel(h["volume"], ref["volume"]) < 2e-3
    assert _rel(h["waterplane_area"], ref["waterplane_area"]) < 5e-4
    assert abs(h["lcb_pct_lpp"] - ref["lcb_pct_lpp"]) < 0.02


def test_wigley_converges():
    L, B, T = WIGLEY_LBT
    ref = reference_hydrostatics("wigley", L, B, T)
    errs = [
        abs(generate_hull("wigley", L, B, T, resolution=r).hydrostatics()["volume"] - ref["volume"])
        for r in ("coarse", "medium", "fine")
    ]
    # medium and fine each double the coarse grid density in x and z
    assert errs[0] / errs[1] > 3 and errs[1] / errs[2] > 3
    assert errs[2] / ref["volume"] < 5e-4


def test_wigley_scales_with_inputs():
    h = generate_hull("wigley", 3.0, 0.3, 0.1875, resolution="coarse").hydrostatics()
    ref = reference_hydrostatics("wigley", 3.0, 0.3, 0.1875)
    assert _rel(h["volume"], ref["volume"]) < 5e-3


def test_wigley_offsets_match_equation(wigley):
    L, B, T = WIGLEY_LBT
    table = wigley.offsets(n_stations=21, n_waterlines=11)
    X, Z = np.meshgrid(table.x_from_ap, table.z, indexing="ij")
    xi = 2 * (X - L / 2) / L
    exact = 0.5 * B * (1 - xi**2) * (1 - ((Z - T) / T) ** 2)
    assert np.max(np.abs(table.half_breadth - exact)) < 5e-3 * (B / 2)


# --------------------------------------------------------------------------- #
#  KCS against the published particulars
# --------------------------------------------------------------------------- #


def test_kcs_hydrostatics_match_published(kcs_hydro):
    ref = reference_hydrostatics("kcs", *KCS_LBT)
    assert _rel(kcs_hydro["volume"], ref["volume"]) < 5e-4
    assert abs(kcs_hydro["block_coefficient"] - ref["block_coefficient"]) < 5e-4
    assert abs(kcs_hydro["lcb_pct_lpp"] - ref["lcb_pct_lpp"]) < 0.02
    assert kcs_hydro["b_wl"] == pytest.approx(32.2, rel=1e-4)


def test_kcs_waterplane_regression_only(kcs_hydro):
    # Regression pin, not validation: no published KCS waterplane area was available.
    assert kcs_hydro["waterplane_area"] == pytest.approx(6153.28, rel=1e-4)


def test_kcs_affine_scaling_preserves_form_coefficients(kcs_hydro):
    model = generate_hull("kcs", 7.2786, 7.2786 * 32.2 / 230, 7.2786 * 10.8 / 230).hydrostatics()
    assert model["block_coefficient"] == pytest.approx(kcs_hydro["block_coefficient"], rel=1e-9)
    assert model["lcb_pct_lpp"] == pytest.approx(kcs_hydro["lcb_pct_lpp"], abs=1e-9)
    # matches the existing generator's published-volume check at model scale
    assert _rel(model["volume"], reference_hydrostatics("kcs", 7.2786, 7.2786 * 32.2 / 230,
                                                        7.2786 * 10.8 / 230)["volume"]) < 5e-4


def test_kcs_offsets_midship_full_breadth(kcs):
    table = kcs.offsets(n_stations=21, n_waterlines=11)
    mid = table.half_breadth[10]
    assert mid[-1] == pytest.approx(16.1, rel=1e-3)
    assert np.all(np.diff(mid) >= -1e-9)  # midship section widens monotonically upward


# --------------------------------------------------------------------------- #
#  Watertightness of the written STL
# --------------------------------------------------------------------------- #


@pytest.mark.parametrize("form", ["wigley", "kcs"])
def test_written_stl_is_watertight(form, wigley, kcs, tmp_path):
    hull = {"wigley": wigley, "kcs": kcs}[form]
    path = hull.write_stl(tmp_path / f"{form}.stl")
    assert path.stat().st_size == 84 + 50 * hull.n_triangles
    _, faces = read_binary_stl(path)
    counts = edge_use_counts(faces)
    assert counts["open"] == 0
    assert counts["nonmanifold"] == 0
    assert counts["misoriented"] == 0
    assert len(faces) == hull.n_triangles


@pytest.mark.parametrize("resolution", sorted(RESOLUTIONS))
def test_wigley_every_resolution_is_closed(resolution):
    hull = generate_hull("wigley", *WIGLEY_LBT, resolution=resolution)
    assert edge_use_counts(hull.faces)["open"] == 0
    hull.mesh  # the hydrostatics adapter's contract check accepts it


def test_offsets_csv_round_trip(wigley, tmp_path):
    table = wigley.offsets(n_stations=5, n_waterlines=3)
    rows = list(csv.reader(table.write_csv(tmp_path / "offsets.csv").open(encoding="utf-8")))
    assert rows[0][0] == "x_from_ap_m" and len(rows) == 6 and len(rows[1]) == 4
    assert float(rows[3][-1]) == pytest.approx(5.0, rel=1e-6)


# --------------------------------------------------------------------------- #
#  Inputs
# --------------------------------------------------------------------------- #


def test_block_coefficient_is_a_consistency_check_only():
    generate_hull("wigley", *WIGLEY_LBT, block_coefficient=4 / 9, resolution="coarse")
    with pytest.raises(ValueError, match="fixed block coefficient"):
        generate_hull("wigley", *WIGLEY_LBT, block_coefficient=0.6)
    with pytest.raises(ValueError, match="fixed block coefficient"):
        generate_hull("kcs", *KCS_LBT, block_coefficient=0.7)


def test_series_60_is_reported_unavailable():
    assert "series_60" in UNAVAILABLE_FORMS and "series_60" not in FORMS
    with pytest.raises(NotImplementedError, match="Todd 1963"):
        generate_hull("Series 60", 121.92, 16.26, 6.5)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"form": "box"},
        {"form": "wigley", "length": -1.0},
        {"form": "wigley", "resolution": "ultra"},
        {"form": "kcs", "resolution": "fine"},
        {"form": "kcs", "depth": 20.0},
    ],
)
def test_bad_inputs_refused(kwargs):
    args = {"form": "wigley", "length": 100.0, "beam": 10.0, "draft": 6.25, **kwargs}
    with pytest.raises(ValueError):
        generate_hull(**args)


def test_geometry_cannot_diverge_from_cached_mesh():
    hull = generate_hull("wigley", 100, 10, 4)
    assert hull.hydrostatics()["volume"] == pytest.approx(4000 * 4 / 9, rel=.002)
    with pytest.raises(ValueError):
        hull.vertices[:, 1] *= 2
    with pytest.raises(ValueError):
        hull.faces[0] = hull.faces[1]


def test_nonfinite_block_coefficient():
    with pytest.raises(ValueError, match="block coefficient"):
        generate_hull("wigley", 100, 10, 4, block_coefficient=np.nan)
