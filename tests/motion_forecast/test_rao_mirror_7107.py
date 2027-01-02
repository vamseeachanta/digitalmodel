"""Port-starboard mirror of a half-symmetric RAO grid, GridRAO F7 (#7107).

A hull symmetric about its xz plane with centreline RAO and phase origins is unchanged by the
reflection y -> -y, which sends a wave heading beta to -beta. Under it surge
(x), heave (z) and pitch (rotation about y) keep their sign, while sway (y),
roll (rotation about x) and yaw (rotation about z) change sign (derived here):
    H_dof(omega, -beta) = +H_dof(omega, beta)  for surge, heave, pitch
    H_dof(omega, -beta) = -H_dof(omega, beta)  for sway, roll, yaw
The rule does not depend on the sense in which beta is measured. A 0-180 deg
grid then covers 180-360 deg through the existing 360 deg shift.
"""
from copy import deepcopy
from datetime import datetime, timedelta
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest
import yaml

from digitalmodel.motion_forecast import GridRAO
from digitalmodel.motion_forecast.conventions import RAOSource
from digitalmodel.motion_forecast.models import DOF_NAMES

BAD_NUMBERS = (True, np.bool_(False), np.ma.masked, np.nan, None, np.inf, 1j,
               timedelta(days=1), datetime.min, np.timedelta64(90, "s"),
               np.datetime64("NaT"), "90", "bad")
FREQS = np.array([0.5, 1.0])
HEADINGS = np.array([0.0, 45.0, 90.0, 135.0, 180.0])
SIGN = {"surge": 1, "sway": -1, "heave": 1, "roll": -1, "pitch": 1, "yaw": -1}


class _Rao:
    """Minimal DisplacementRAO stand-in: distinct amplitude and phase per node."""

    def __init__(self, headings=HEADINGS):
        self.frequencies = FREQS
        self.headings = np.asarray(headings, dtype=float)

    def get_dof_data(self, dof):
        k = DOF_NAMES.index(dof) + 1
        f, h = np.meshgrid(FREQS, self.headings, indexing="ij")
        amplitude = 0.1 * k + f + h / 360.0
        if SIGN[dof] == -1:
            amplitude[:, (self.headings == 0) | (self.headings == 180)] = 0
        return SimpleNamespace(amplitude=amplitude,
                               phase=10.0 * k + 20.0 * f + h / 4.0)


def _grid(**kw):
    return GridRAO(_Rao(), RAOSource.ORCAFLEX, **kw)


@pytest.mark.parametrize("options", [{}, {"phase_origin_y_m": 6.25}, {"phase_origin_y_m": False}])
def test_mirror_requires_known_centreline_phase_origin(options):
    with pytest.raises(ValueError, match="phase_origin_y_m"):
        _grid(mirror_xz=True, **options)


def _half_file(tmp_path, phase_y, residual=0.0, endpoint=0):
    fixture = Path(__file__).parent / "fixtures" / "orcaflex_rao_min.yml"
    data = yaml.safe_load(fixture.read_text(encoding="utf-8"))
    disp = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]
    disp.update(RAOOrigin=[0, 0, 0], PhaseOrigin=[1, phase_y, 0])
    rows = disp["RAOs"]
    rows.append(dict(rows[0], RAODirection=180.0,
                     RAOPeriodOrFrequency=[r.copy() for r in rows[0]["RAOPeriodOrFrequency"]]))
    rows[endpoint]["RAOPeriodOrFrequency"][0][3] = residual
    path = tmp_path / "half.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return str(path)


@pytest.mark.parametrize("override", [{}, {"phase_origin_y_m": 0}])
def test_file_mirror_refuses_off_axis_phase_origin(tmp_path, override):
    # A 50 m beam wave would change reference phase by 2 * 360 * 6.25 / 50 = 90 deg.
    with pytest.raises(ValueError, match="PhaseOrigin"):
        GridRAO.from_file(_half_file(tmp_path, 6.25), RAOSource.ORCAFLEX,
                          mirror_xz=True, **override)


@pytest.mark.parametrize("endpoint", [0, -1])
def test_file_mirror_refuses_odd_endpoint_residual(tmp_path, endpoint):
    with pytest.raises(ValueError, match="sway"):
        GridRAO.from_file(_half_file(tmp_path, 0, 0.01, endpoint), RAOSource.ORCAFLEX, mirror_xz=True)


@pytest.mark.parametrize("residual", [0.01, 0.0])
def test_mirror_uses_all_rows_with_decimal_frequencies(tmp_path, residual):
    path = Path(_half_file(tmp_path, 0, residual))
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    disp = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]
    # 2 pi / T for 10 s and 5 s rounded to ten decimal places.
    low, high = disp["Frequencies"] = [0.6283185307, 1.2566370614]
    path.write_text(yaml.safe_dump(data), encoding="utf-8")

    if residual:
        with pytest.raises(ValueError, match="zero sway"):
            GridRAO.from_file(str(path), RAOSource.ORCAFLEX, mirror_xz=True)
        return

    grid = GridRAO.from_file(str(path), RAOSource.ORCAFLEX, mirror_xz=True)
    np.testing.assert_array_equal(grid.freqs, [low, high])
    assert grid.H("sway", 2 * np.pi / 10, 270) == pytest.approx(-0.90)
    assert grid.H("sway", 2 * np.pi / 5, 270) == pytest.approx(-0.70)
    expected = -0.90 + (0.90 - 0.70) * (1.0 - low) / (high - low)
    assert grid.H("sway", 1.0, 270) == pytest.approx(expected, abs=1e-12)


@pytest.mark.parametrize("axis", [
    [0.63, 1.2566370614],  # No match for 10 s.
    [0.6283185307, 0.6283185308, 1.2566370614],  # Two candidates for 10 s.
    [0.6283185307, 1.2566370614, 1.2566370614],  # Duplicate 5 s node.
])
def test_mirror_refuses_unmatched_or_ambiguous_frequency(tmp_path, axis):
    path = Path(_half_file(tmp_path, 0))
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    disp = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]
    disp["Frequencies"] = axis
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="frequency"):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX, mirror_xz=True)


def test_distinct_row_periods_cannot_share_one_explicit_frequency(tmp_path):
    path = Path(_half_file(tmp_path, 0))
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    disp = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]
    disp["Frequencies"] = [0.6283185307, 1.2566370614]
    disp["RAOs"][1]["RAOPeriodOrFrequency"][0][0] = 10.000000001
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="frequency"):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX, mirror_xz=True)


@pytest.mark.parametrize("first", [True, False], ids=["duplicate-first", "duplicate-last"])
@pytest.mark.parametrize("direction, sway", [(90, 0.45), (0, 0.01), (180, 0.01), (-0.0, 0.0)])
def test_file_mirror_refuses_repeated_directions(tmp_path, direction, sway, first):
    path = Path(_half_file(tmp_path, 0))
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    blocks = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]["RAOs"]
    duplicate = deepcopy(next(b for b in blocks if b["RAODirection"] == direction))
    duplicate["RAODirection"] = direction
    duplicate["RAOPeriodOrFrequency"][0][3] = sway
    blocks.insert(0 if first else len(blocks), duplicate)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")

    # The ordinary reader still keeps the last value at the 10 s node.
    plain = GridRAO.from_file(str(path), RAOSource.ORCAFLEX)
    original = 0.90 if direction == 90 else 0.0
    assert plain.H("sway", 2 * np.pi / 10, direction) == pytest.approx(original if first else sway)
    with pytest.raises(ValueError, match="repeated"):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX, mirror_xz=True)


@pytest.mark.parametrize("first", [True, False], ids=["duplicate-first", "duplicate-last"])
@pytest.mark.parametrize("direction, sway", [(0, 0.01), (180, 0.01), (90, 0.45)])
def test_file_mirror_refuses_repeated_period_in_one_block(tmp_path, direction, sway, first):
    path = Path(_half_file(tmp_path, 0))
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    blocks = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]["RAOs"]
    block = next(b for b in blocks if b["RAODirection"] == direction)
    rows = block["RAOPeriodOrFrequency"]
    duplicate = rows[0].copy()  # Same 10 s period, different sway.
    duplicate[3] = sway
    rows.insert(0 if first else len(rows), duplicate)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")

    plain = GridRAO.from_file(str(path), RAOSource.ORCAFLEX)
    original = 0.90 if direction == 90 else 0.0
    assert plain.H("sway", 2 * np.pi / 10, direction) == pytest.approx(original if first else sway)
    with pytest.raises(ValueError, match="repeated.*frequency"):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX, mirror_xz=True)


@pytest.mark.parametrize("period", [np.int32(10), np.inf])
def test_repeated_rows_with_explicit_axes(tmp_path, monkeypatch, period):
    from digitalmodel.marine_ops.marine_analysis.unified_rao_reader import read_rao_file

    path = _half_file(tmp_path, 0)
    data = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    disp = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]
    disp.update(Headings=[0, 90, 180], Frequencies=[2 * np.pi / period, 2 * np.pi / 5])
    monkeypatch.setattr(yaml, "safe_load_all", lambda stream: [data])
    for block in disp["RAOs"]:
        block["RAOPeriodOrFrequency"][0][0] = period
    rows = disp["RAOs"][1]["RAOPeriodOrFrequency"]
    grid = GridRAO.from_file(path, RAOSource.ORCAFLEX, mirror_xz=True)
    assert grid.H("sway", 2 * np.pi / period, 270) == pytest.approx(-0.90)
    rows.append(rows[0].copy())
    with pytest.raises(ValueError, match="repeated.*frequency"):
        GridRAO.from_unified(read_rao_file(path), RAOSource.ORCAFLEX, mirror_xz=True)


def test_file_directions_checked_before_grid_conversion(tmp_path, monkeypatch):
    path = _half_file(tmp_path, 0)
    data = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    disp = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]
    blocks = disp["RAOs"]
    # Inject typed values at the YAML loader boundary, before dtype inference.
    monkeypatch.setattr(yaml, "safe_load_all", lambda stream: [data])
    for block in blocks:
        block["RAODirection"] = np.int32(block["RAODirection"])
    g = GridRAO.from_file(path, RAOSource.ORCAFLEX, mirror_xz=True)
    assert g.H("sway", 2 * np.pi / 10, 270) == pytest.approx(-0.90)
    for bad in BAD_NUMBERS:
        blocks[1]["RAODirection"] = bad
        with pytest.raises(ValueError, match="RAODirection"):
            GridRAO.from_file(path, RAOSource.ORCAFLEX, mirror_xz=True)
    blocks[1]["RAODirection"] = np.int32(90)
    disp["Headings"] = [False, 90, 180]
    with pytest.raises(ValueError, match="Headings"):
        GridRAO.from_file(path, RAOSource.ORCAFLEX, mirror_xz=True)
    disp["Headings"] = [0, 90, 180]
    for block in blocks:
        del block["RAODirection"]
    with pytest.raises(ValueError, match="RAODirection"):
        GridRAO.from_file(path, RAOSource.ORCAFLEX, mirror_xz=True)


@pytest.mark.parametrize("problem", ["repeated", "missing"])
def test_file_mirror_checks_directions_even_with_explicit_headings(tmp_path, problem):
    path = Path(_half_file(tmp_path, 0))
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    disp = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]
    disp["Headings"] = [0, 90, 180]
    if problem == "repeated":
        disp["RAOs"].append(deepcopy(disp["RAOs"][1]))
    else:
        disp["RAOs"].pop(1)  # Missing the entire 90 deg column, not zero motion.
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match=problem):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX, mirror_xz=True)


def test_file_mirror_refuses_axes_without_any_direction_blocks(tmp_path):
    path = Path(_half_file(tmp_path, 0))
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    disp = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]
    disp.update(Headings=[0, 90, 180], Periods=[5, 10])
    del disp["RAOs"]
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="RAODirections"):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX, mirror_xz=True)


@pytest.mark.parametrize("field", ["amplitude", "phase"])
def test_mirror_checks_each_heading_column_before_conversion(tmp_path, field):
    from digitalmodel.marine_ops.marine_analysis.unified_rao_reader import read_rao_file

    data = read_rao_file(_half_file(tmp_path, 0))
    sway = data.displacement.sway
    values = getattr(sway, field).astype(object)
    setattr(sway, field, values)
    for bad in BAD_NUMBERS:
        # Assign cells individually. Slice assignment casts np.ma.masked to 0.
        for row in values:
            row[1] = bad
        with pytest.raises(ValueError, match=f"sway {field}"):
            GridRAO.from_unified(data, RAOSource.ORCAFLEX, mirror_xz=True)
    setattr(sway, field, np.zeros((2, 1)))
    with pytest.raises(ValueError, match="must each have shape"):
        GridRAO.from_unified(data, RAOSource.ORCAFLEX, mirror_xz=True)


@pytest.mark.parametrize("column", [0, 3, 4], ids=["period", "sway-amplitude", "sway-phase"])
def test_file_refuses_malformed_motion_column(tmp_path, column):
    path = Path(_half_file(tmp_path, 0))
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    blocks = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]["RAOs"]
    for bad in (True, None, np.nan, "10.0"):
        for block in blocks:
            for row in block["RAOPeriodOrFrequency"]:
                row[column] = bad
        path.write_text(yaml.safe_dump(data), encoding="utf-8")
        with pytest.raises(ValueError, match="period|amplitude|phase"):
            GridRAO.from_file(str(path), RAOSource.ORCAFLEX, mirror_xz=True)
    for block in blocks:
        for row in block["RAOPeriodOrFrequency"]:
            row.pop(column)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="period|amplitude|phase"):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX, mirror_xz=True)


def test_first_mirrored_interval_uses_zero_odd_endpoint(tmp_path):
    g = GridRAO.from_file(_half_file(tmp_path, 0), RAOSource.ORCAFLEX, mirror_xz=True)
    # At 10 s, linear interpolation gives 0.90 * 15 / 90 = 0.15.
    assert g.H("sway", 2 * np.pi / 10, 15) == pytest.approx(0.15)
    assert g.H("sway", 2 * np.pi / 10, 345) == pytest.approx(-0.15)


def test_half_grid_without_mirror_still_refuses_port_headings():
    with pytest.raises(ValueError, match="outside the RAO grid"):
        _grid().H("heave", 0.5, 270.0)


@pytest.mark.parametrize("dof", DOF_NAMES)
@pytest.mark.parametrize("beta", [15.0, 45.0, 90.0, 135.0, 60.0])
def test_mirror_gives_sign_rule_at_minus_beta(dof, beta):
    g = _grid(mirror_xz=True, phase_origin_y_m=0)
    star = g.H(dof, 0.75, beta)
    for port in (-beta, 360.0 - beta):
        assert g.H(dof, 0.75, port) == pytest.approx(SIGN[dof] * star, rel=1e-12)


def test_mirror_node_value_by_hand():
    # yaw is DOF 6: at 1.0 rad/s, 90 deg: amplitude 0.6 + 1.0 + 0.25 = 1.85,
    # phase 60 + 20 + 22.5 = 102.5 deg; at 270 deg the mirror negates it.
    h = _grid(mirror_xz=True, phase_origin_y_m=0).H("yaw", 1.0, 270.0)
    assert abs(h) == pytest.approx(1.85, rel=1e-12)
    assert np.degrees(np.angle(h)) == pytest.approx(102.5 - 180.0, abs=1e-9)


def test_mirror_keeps_starboard_values():
    plain, mirrored = _grid(), _grid(mirror_xz=True, phase_origin_y_m=0)
    for dof in DOF_NAMES:
        for beta in (0.0, 30.0, 180.0):
            assert mirrored.H(dof, 0.6, beta) == plain.H(dof, 0.6, beta)


@pytest.mark.parametrize("headings", [[0.0, 90.0, 270.0], [-90.0, 0.0, 90.0],
                                      [10.0, 90.0, 190.0]])
def test_mirror_refuses_grids_outside_0_to_180(headings):
    with pytest.raises(ValueError, match="0 to 180"):
        GridRAO(_Rao(headings), RAOSource.ORCAFLEX, mirror_xz=True, phase_origin_y_m=0)


def test_mirror_refuses_a_single_heading_grid():
    with pytest.raises(ValueError, match="0 to 180"):
        GridRAO(_Rao([90.0]), RAOSource.ORCAFLEX, mirror_xz=True, phase_origin_y_m=0)


class _SwayRao:
    """One-frequency grid (0.5 rad/s): sway as given, roll and yaw zero, zero phases."""

    def __init__(self, headings, sway, info=None):
        self.frequencies = np.array([0.5])
        self.headings = np.asarray(headings, dtype=float)
        self._sway = np.asarray([sway], dtype=float)
        self.metadata = SimpleNamespace(additional_info=dict(info or {}))

    def get_dof_data(self, dof):
        amp = self._sway if dof == "sway" else np.zeros_like(self._sway)
        if dof in ("surge", "heave", "pitch"):
            amp = np.ones_like(self._sway)
        return SimpleNamespace(amplitude=amp, phase=np.zeros_like(amp))


@pytest.mark.parametrize("headings, sway", [
    # Without the check: +0.158333 at 15 deg against -0.150000 at 345 deg.
    ([0.0, 0.0, 90.0, 180.0], [0.0, 0.01, 0.9, 0.0]),
    # Without the check: 0.01 at 180 deg against 0 at -180 deg.
    ([0.0, 90.0, 180.0, 180.0], [0.0, 0.9, 0.01, 0.0]),
    ([0.0, 90.0, 90.0, 180.0], [0.0, 0.9, 0.8, 0.0]),
    ([0.0, -0.0, 90.0, 180.0], [0.0, 0.0, 0.9, 0.0]),
])
def test_mirror_refuses_repeated_headings(headings, sway):
    with pytest.raises(ValueError, match="repeated"):
        GridRAO(_SwayRao(headings, sway), RAOSource.ORCAFLEX, mirror_xz=True, phase_origin_y_m=0)


def test_repeated_headings_still_accepted_without_mirror():
    g = GridRAO(_SwayRao([0.0, 0.0, 90.0, 180.0], [0.0, 0.01, 0.9, 0.0]), RAOSource.ORCAFLEX)
    assert g.H("sway", 0.5, 90.0) == pytest.approx(0.9)


def _unified(container_info, displacement_info=None):
    disp = _SwayRao([0.0, 90.0, 180.0], [0.0, 0.9, 0.0], displacement_info)
    return SimpleNamespace(displacement=disp, has_displacement=lambda: True,
                           metadata=SimpleNamespace(additional_info=container_info))


@pytest.mark.parametrize("container, displacement, override", [
    # Off-axis container PhaseOrigin: a 50 m beam wave shifts the reference phase by
    # 360 * 2 * 6.25 / 50 = 90 deg, which the mirror would omit.
    ({"PhaseOrigin": [0, 6.25, 0]}, {}, {"phase_origin_y_m": 0}),
    ({"RAOOrigin": [0, 6.25, 0]}, {"PhaseOrigin": [0, 0, 0]}, {}),
    ({"PhaseOrigin": [0, "6.25", 0]}, {}, {"phase_origin_y_m": 0}),
    ({"PhaseOrigin": [0, np.nan, 0]}, {}, {"phase_origin_y_m": 0}),
    ({"PhaseOrigin": [0, 0]}, {}, {"phase_origin_y_m": 0}),
])
def test_from_unified_refuses_off_axis_container_origin(container, displacement, override):
    with pytest.raises(ValueError, match="Origin"):
        GridRAO.from_unified(_unified(container, displacement), RAOSource.ORCAFLEX,
                             mirror_xz=True, **override)


@pytest.mark.parametrize("key", ["RAOOrigin", "PhaseOrigin"])
def test_from_unified_refuses_conflicting_centreline_origins(key):
    with pytest.raises(ValueError, match=f"conflicting {key}"):
        GridRAO.from_unified(_unified({key: [5, 0, 0]}, {key: [1, 0, 0]}),
                             RAOSource.ORCAFLEX, mirror_xz=True, phase_origin_y_m=0)


def test_from_unified_container_phase_origin_counts_as_declaration():
    g = GridRAO.from_unified(_unified({"PhaseOrigin": [1, 0, 0]}, {"RAOOrigin": [0, 0, 0]}),
                             RAOSource.ORCAFLEX, mirror_xz=True)
    assert g.H("sway", 0.5, 270.0) == pytest.approx(-0.9)


def test_from_unified_accepts_equal_origins_in_both_records():
    info = {"RAOOrigin": [0, 0, 0], "PhaseOrigin": [np.int32(1), -0.0, 0]}
    g = GridRAO.from_unified(_unified(info, dict(info)), RAOSource.ORCAFLEX, mirror_xz=True)
    assert g.H("sway", 0.5, 270.0) == pytest.approx(-0.9)


@pytest.mark.parametrize("bad", [True, np.bool_(False), None, np.nan, np.timedelta64(1, "s"),
                                 1j, "1.0", np.ma.masked])
@pytest.mark.parametrize("axis", [0, 2])
def test_mirror_refuses_malformed_origin_x_or_z(bad, axis):
    origin = [0, 0, 0]
    origin[axis] = bad
    rao = _SwayRao([0.0, 90.0, 180.0], [0.0, 0.9, 0.0], {"PhaseOrigin": origin})
    with pytest.raises(ValueError, match="PhaseOrigin must be finite"):
        GridRAO(rao, RAOSource.ORCAFLEX, mirror_xz=True, phase_origin_y_m=0)


def test_mirror_accepts_int32_headings_and_origin():
    rao = _SwayRao(np.array([0, 90, 180], dtype=np.int32), [0.0, 0.9, 0.0],
                   {"PhaseOrigin": [np.int32(2), np.int32(0), np.int32(0)]})
    assert GridRAO(rao, RAOSource.ORCAFLEX, mirror_xz=True).H("sway", 0.5, 270.0) == pytest.approx(-0.9)


def _real_unified(freqs, sway_at_90):
    """An in-memory grid built from the repository's RAO classes (no parser metadata)."""
    from digitalmodel.marine_ops.marine_analysis.models.rao_data import (
        DisplacementRAO, DOFData, RAOMetadata, UnifiedRAOData,
    )
    freqs = np.asarray(freqs)
    headings = np.array([0.0, 90.0, 180.0])
    shape = (freqs.size, headings.size)
    dofs = {}
    for dof in DOF_NAMES:
        amplitude = np.zeros(shape)
        if dof == "sway":
            amplitude[:, 1] = sway_at_90
        dofs[dof] = DOFData(amplitude=amplitude, phase=np.zeros(shape))
    disp = DisplacementRAO(frequencies=freqs, headings=headings,
                           metadata=RAOMetadata(additional_info={"PhaseOrigin": [0, 0, 0]}),
                           **dofs)
    return UnifiedRAOData(displacement=disp,
                          metadata=RAOMetadata(additional_info={"PhaseOrigin": [0, 0, 0]}))


@pytest.mark.parametrize("freqs, sway", [
    # Without the check, reversing the duplicate rows changes H(sway, 0.5, 270 deg)
    # from -0.45 to -0.90 and H(sway, 0.75, 270 deg) from -0.575 to -0.800:
    # (0.45 + 0.70) / 2 = 0.575 and (0.90 + 0.70) / 2 = 0.800.
    ([0.5, 0.5, 1.0], [0.90, 0.45, 0.70]),
    ([0.5, 0.5, 1.0], [0.45, 0.90, 0.70]),
    ([1.0, 0.5, 0.5], [0.70, 0.90, 0.45]),
    # Within the reader's 1e-9 relative tolerance, and repeated zero frequency.
    ([0.5, 0.5 * (1 + 0.9e-9), 1.0], [0.90, 0.45, 0.70]),
    ([0.0, 0.0, 1.0], [0.90, 0.45, 0.70]),
    (np.array([1, 1, 2], dtype=np.int32), [0.90, 0.45, 0.70]),
])
def test_in_memory_mirror_refuses_repeated_frequencies(freqs, sway):
    with pytest.raises(ValueError, match="repeated frequencies"):
        GridRAO.from_unified(_real_unified(freqs, sway), RAOSource.ORCAFLEX, mirror_xz=True)


def test_in_memory_mirror_accepts_distinct_frequencies():
    # 1.1e-9 relative separation is outside the tolerance, so the nodes are distinct.
    g = GridRAO.from_unified(_real_unified([0.5, 0.5 * (1 + 1.1e-9), 1.0], [0.90, 0.45, 0.70]),
                             RAOSource.ORCAFLEX, mirror_xz=True)
    assert g.H("sway", 0.5, 270.0) == pytest.approx(-0.90)
    assert g.H("sway", 1.0, 270.0) == pytest.approx(-0.70)


def test_repeated_frequencies_still_accepted_without_mirror():
    g = GridRAO.from_unified(_real_unified([0.5, 0.5, 1.0], [0.90, 0.45, 0.70]),
                             RAOSource.ORCAFLEX)
    assert g.H("sway", 1.0, 90.0) == pytest.approx(0.70)
