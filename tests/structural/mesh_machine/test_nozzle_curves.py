"""Step 10 for six public NPS rows: hand checks, then one native size.

Hand values, written out:

* Dimensions. 1 in = 25.4 mm exactly. NPS 2 Sch 40: OD 2.375 in = 60.325 mm,
  wall 0.154 in = 3.9116 mm, ID = 60.325 - 2*3.9116 = 52.5018 mm.
  NPS 6 Sch 80: OD 6.625 in = 168.275 mm, wall 0.432 in = 10.9728 mm,
  ID = 168.275 - 21.9456 = 146.3294 mm. The page prints 60.33, 3.91,
  168.28 and 10.97 mm, which are these values to two decimals.
* Stress intensity is the principal spread (Tresca). The membrane tensor
  (axial, hoop, radial) = (50.5, 101, -1) MPa has SI = 101 - (-1) = 102 MPa.
  Faces (52, 103, -2) and (49, 99, 0) give 105 and 99 MPa, so the
  membrane+bending SI is 105 MPa. Against a stated 100 MPa input the
  ratios are 1.02 and 1.05.
* Pressure interpolation. Native tensors at 1 and 2 MPa, the first exactly
  half the second, give at 1.5 MPa the tensor (37.875, 75.75, -0.75) with
  SI = 76.5 MPa and ratio 0.765. 2.01 MPa and 0.99 MPa are outside the
  natively run range and raise.
* Linearity. SI/p of 51, 51 and 51.3 MPa/MPa deviate from the last by
  0.585% > 0.5%, which is NOT_ESTABLISHED.
"""

import json
import shutil
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.fea.mesh_machine.catalog import (
    COLLECTION_MANIFEST,
    PUBLIC_DIMENSIONS,
    PUBLIC_SOURCE,
    public_row,
)
from digitalmodel.fea.mesh_machine.nozzle_curves import (
    SHELL,
    NativePoint,
    SizeResult,
    StationResponse,
    UtilizationCurve,
    linearity_pct,
    nozzle_vessel,
    run_size,
)
from digitalmodel.fea.mesh_machine.schema import Allowable

S100 = Allowable(value=100, unit="MPa", provenance="stated input for the test")


def _station(name, scale=1.0):
    membrane = np.array([50.5, 101, -1, 0, 0, 0]) * scale
    faces = np.array([[52, 103, -2, 0, 0, 0], [49, 99, 0, 0, 0, 0]]) * scale
    return StationResponse(name, membrane, faces)


def _point(p, scale):
    return NativePoint(p, tuple(_station(n, scale) for n in SizeResult.STATIONS))


def _size(**changes):
    row = PUBLIC_DIMENSIONS[(2, 40)]
    base = SizeResult(
        row=row,
        study_status="REFERENCE_MATCH",
        points=(_point(1.0, 0.5), _point(2.0, 1.0)),
        diagnostics={"remote_error_max_pct": 0.4, "balanced": True},
    )
    return replace(base, **changes)


def test_public_rows_cover_the_manifest_with_exact_inch_conversion():
    assert set(PUBLIC_DIMENSIONS) == {(e.nps, e.schedule) for e in COLLECTION_MANIFEST}
    small, large = PUBLIC_DIMENSIONS[(2, 40)], PUBLIC_DIMENSIONS[(6, 80)]
    assert (small.od_mm, small.nominal_wall_mm) == pytest.approx((60.325, 3.9116))
    assert small.nominal_id_mm == pytest.approx(52.5018)
    assert (large.od_mm, large.nominal_wall_mm) == pytest.approx((168.275, 10.9728))
    assert large.nominal_id_mm == pytest.approx(146.3294)
    printed_mm = {
        (2, 40): (60.33, 3.91),
        (2, 80): (60.33, 5.54),
        (4, 40): (114.30, 6.02),
        (4, 80): (114.30, 8.56),
        (6, 40): (168.28, 7.11),
        (6, 80): (168.28, 10.97),
    }
    for key, (od, wall) in printed_mm.items():
        row = PUBLIC_DIMENSIONS[key]
        assert row.od_mm == pytest.approx(od, abs=0.0051)
        assert row.nominal_wall_mm == pytest.approx(wall, abs=0.0051)
        assert row.source == PUBLIC_SOURCE
        assert row.independent_review == "not established"
    assert "revision 1392330111" in PUBLIC_SOURCE


def test_public_row_needs_a_source_and_a_bore():
    with pytest.raises(ValidationError):
        public_row(2, 40, 2.375, 0.154, source="not established")
    with pytest.raises(ValidationError):
        public_row(2, 40, 2.375, 1.2, source=PUBLIC_SOURCE)


def test_nozzle_on_the_fixed_shell():
    v = nozzle_vessel(PUBLIC_DIMENSIONS[(6, 80)])
    assert (v.diameter, v.t, v.half_length, v.projection) == (1000, 10, 1200, 100)
    assert v.nozzle_diameter == pytest.approx(146.3294)
    assert v.tn == pytest.approx(10.9728)
    assert SHELL.nozzle_diameter == 80  # the step 8 vessel is unchanged


def test_stress_intensity_hand_values():
    s = _station("far")
    assert s.membrane_si == pytest.approx(102)
    assert s.combined_si == pytest.approx(105)
    with pytest.raises(ValueError):
        StationResponse("far", np.zeros(5), np.zeros((2, 6)))
    with pytest.raises(ValueError):
        StationResponse("nowhere", np.zeros(6), np.zeros((2, 6)))


def test_ratios_and_interpolation_inside_the_run_range():
    curve = UtilizationCurve(_size(), S100)
    assert curve.valid_range_mpa == (1.0, 2.0)
    top = curve.at(2.0)
    assert top["far"] == pytest.approx((1.02, 1.05))
    mid = curve.at(1.5)
    assert mid["junction"][0] == pytest.approx(0.765)
    assert curve.governing(1.5) == ("far", "membrane+bending", pytest.approx(0.7875))
    for p in (0.99, 2.01, float("nan")):
        with pytest.raises(ValueError):
            curve.at(p)


def test_opposite_tensors_cancel_before_the_invariant():
    # Equal and opposite signed tensors halfway between the native points
    # interpolate to zero; averaging the two SI values (102 each) would not.
    plus = NativePoint(1.0, tuple(_station(n, 1.0) for n in SizeResult.STATIONS))
    minus = NativePoint(2.0, tuple(_station(n, -1.0) for n in SizeResult.STATIONS))
    size = _size(points=(plus, minus))
    curve = UtilizationCurve(size, S100, check_linearity=False)
    assert curve.at(1.5)["crown"] == pytest.approx((0, 0))


def test_linearity_screen():
    points = (_point(1.0, 0.5), _point(2.0, 1.0))
    assert linearity_pct(points) == pytest.approx(0, abs=1e-12)
    # SI/p = 51, 51, 51.3 on the membrane: 0.3/51.3 = 0.585%.
    bent = _point(3.0, 1.5 * 51.3 / 51)
    pct = linearity_pct((_point(1.0, 0.5), _point(2.0, 1.0), bent))
    assert pct == pytest.approx(100 * 0.3 / 51.3)
    assert _size(points=(*points, bent)).status == "NOT_ESTABLISHED"
    assert _size().status == "REFERENCE_MATCH"


@pytest.mark.parametrize(
    "change",
    [
        dict(study_status="NOT_ESTABLISHED"),
        dict(points=(_point(2.0, 1.0),)),
    ],
)
def test_unqualified_sizes_stay_visible_without_a_curve(change):
    size = _size(**change)
    assert size.status == "NOT_ESTABLISHED"
    assert size.to_dict()["status"] == "NOT_ESTABLISHED"
    with pytest.raises(ValueError):
        UtilizationCurve(size, S100)


def test_allowable_is_a_stated_input_with_provenance():
    with pytest.raises(ValidationError):
        Allowable(value=100, unit="MPa", provenance="not established")
    doubled = UtilizationCurve(
        _size(), Allowable(value=200, unit="MPa", provenance="x")
    )
    assert doubled.at(2.0)["far"] == pytest.approx((0.51, 0.525))


def test_json_round_trip():
    size = _size()
    data = json.loads(json.dumps(size.to_dict(), allow_nan=False))
    again = SizeResult.from_dict(data)
    assert again.row == size.row
    assert UtilizationCurve(again, S100).at(1.5) == UtilizationCurve(size, S100).at(1.5)
    assert data["validity"]["pressure_mpa"] == [1.0, 2.0]
    assert "external nozzle loads" in " ".join(data["validity"]["not_assessed"])


def test_native_curve_receipt_matches_signed_pressure_screen():
    """Replay the six stored Gmsh/CalculiX cases even without either executable."""
    root = Path(__file__).resolve().parents[3]
    path = root / "docs/domains/fea/nozzle-curves/native-results.json"
    rows = json.loads(path.read_text(encoding="utf-8"))["sizes"]
    # Governing SI / 100 MPa at 2 MPa, to the precision of nozzle-curves.md.
    ratios = {(4, 40): 2.911, (4, 80): 2.436, (6, 40): 3.441, (6, 80): 2.702}
    deviations = {}
    for row in rows:
        size = SizeResult.from_dict(row)
        key = (size.row.nps, size.row.schedule)
        assert size.balanced
        assert [pt.pressure_mpa for pt in size.points] == [0.5, 1.0, 1.5, 2.0]
        deviations[key] = linearity_pct(size.points)
        assert row["linearity_pct"] == pytest.approx(deviations[key]), key
        if key in ratios:
            assert size.status == row["status"] == "REFERENCE_MATCH"
            assert UtilizationCurve(size, S100).governing(2.0) == (
                "junction", "membrane+bending", pytest.approx(ratios[key], abs=0.0005)
            )
        else:
            assert size.status == row["status"] == "NOT_ESTABLISHED"
            with pytest.raises(ValueError, match="Mesh study"):
                UtilizationCurve(size, S100)
    assert deviations.keys() == ratios.keys() | {(2, 40), (2, 80)}
    # NPS 4 Sch 40, far inner face, hoop MPa at 0.5 and 2 MPa pressure.
    worst = 100 * abs(4 * 25.3731375 - 101.49203203125) / 101.49203203125
    assert max(deviations.values()) == deviations[4, 40] == pytest.approx(worst)


@pytest.mark.slow
@pytest.mark.skipif(
    not (shutil.which("gmsh") and shutil.which("ccx")),
    reason="Native nozzle curve not established without Gmsh and ccx",
)
def test_native_nps4_sch80(tmp_path):
    size = run_size(tmp_path, PUBLIC_DIMENSIONS[(4, 80)], (1.0, 2.0))
    assert size.study_status == "REFERENCE_MATCH"
    assert size.diagnostics["remote_error_max_pct"] <= 5
    assert linearity_pct(size.points) <= 0.5
    curve = UtilizationCurve(size, S100)
    far = curve.at(2.0)["far"][0]
    # Remote Tresca membrane: hoop 101 MPa minus mean radial -1 MPa, within 5%.
    assert far == pytest.approx(1.02, rel=0.05)
    assert curve.governing(2.0)[:2] == ("junction", "membrane+bending")


def test_reversal_fails_despite_equal_intensity_per_pressure():
    size = _size(points=(_point(1, -0.5), _point(2, 1)))
    assert linearity_pct(size.points) == pytest.approx(200)
    with pytest.raises(ValueError):
        UtilizationCurve(size, S100)


def test_zero_reference_does_not_hide_crown_error():
    def point(p, scales):
        return NativePoint(p, tuple(_station(n, s) for n, s in zip(SizeResult.STATIONS, scales)))

    points = (point(1, (0.5, 1, 0)), point(2, (1, 1, 0)))
    assert linearity_pct(points) == pytest.approx(100)
    assert _size(points=points).status == "NOT_ESTABLISHED"
    assert np.isinf(linearity_pct((point(1, (0.5, 0.5, 1)), points[1])))


def test_balance_required_at_lower_pressure(monkeypatch, tmp_path):
    from types import SimpleNamespace as Record
    from digitalmodel.fea.mesh_machine import nozzle_curves as curves
    from digitalmodel.fea.mesh_machine.nozzle_study import Balance

    def level(p, residual):
        scale = p * np.pi * 500**2 / 2
        balance = Balance(np.array([residual, 0, 0]), np.zeros(3), scale, scale * 1200)
        s = _station("far", p / 2)
        station = Record(line=Record(membrane=s.membrane, membrane_bending=s.faces))
        return Record(balance=balance, elements=1, far=station, crown=station, junction=station)

    scl = Record(status="NUMERICALLY_CONVERGED", stop_reason="", quantities={})
    study = Record(status="REFERENCE_MATCH", levels=[level(2, 0)], remote_error_pct=[0],
                   global_scl=scl, local_scl=scl, corner_order=None)
    monkeypatch.setattr(curves, "run_pressure_study", lambda *args: study)
    monkeypatch.setattr(curves.QuarterNozzle, "build", lambda *args, **kwargs: None)
    monkeypatch.setattr(curves, "_solve", lambda *args: level(1, 39269.91))
    size = run_size(tmp_path, _size().row, (1, 2))
    assert not size.diagnostics["balanced"]
    assert size.status == "NOT_ESTABLISHED"
    with pytest.raises(ValueError):
        UtilizationCurve(size, S100)


@pytest.mark.parametrize("field,value", [("nominal_wall_mm", 5.5372), ("od_in", 2.5)])
def test_inconsistent_dimension_units(field, value):
    data = _size().to_dict()
    data["row"][field] = value
    with pytest.raises(ValueError):
        SizeResult.from_dict(data)


def test_duplicate_pressures_cannot_qualify():
    size = _size(points=(_point(2, 1), _point(2, 1)))
    assert size.status == "NOT_ESTABLISHED"
    with pytest.raises(ValueError):
        UtilizationCurve(size, S100, check_linearity=False)


@pytest.mark.parametrize("pressures", [[], [1], [2, 2], [0, 1], [1, np.nan], [1, np.inf]])
def test_invalid_pressures_rejected_before_solver(monkeypatch, tmp_path, pressures):
    from digitalmodel.fea.mesh_machine import nozzle_curves as curves

    monkeypatch.setattr(curves, "run_pressure_study", lambda *args: pytest.fail("solver called"))
    with pytest.raises(ValueError):
        run_size(tmp_path, _size().row, pressures)


# FIX 081 round 2, point 3: missing or textual balance evidence does not qualify.
@pytest.mark.parametrize("diagnostics", [
    {}, {"balanced": None}, {"balanced": "false"}, {"balanced": "true"}, {"balanced": 1},
    {"balanced": False}, {"balanced": np.bool_(False)},
])
def test_balance_evidence_must_be_an_explicit_true_boolean(diagnostics):
    size = SizeResult.from_dict(_size(diagnostics=diagnostics).to_dict())
    assert size.status == "NOT_ESTABLISHED"
    with pytest.raises(ValueError, match="equilibrium"):
        UtilizationCurve(size, S100)


@pytest.mark.parametrize("flag", [True, np.bool_(True)])
def test_explicit_true_balance_qualifies(flag):
    size = _size(diagnostics={"balanced": flag})
    assert size.status == "REFERENCE_MATCH"
    UtilizationCurve(size, S100)
