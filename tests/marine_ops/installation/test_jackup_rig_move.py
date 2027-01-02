"""Exact unit identities and one published datum check, never a composite field case."""

import json
import math
import os
import subprocess
import sys
from dataclasses import asdict, replace
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.geotechnical.spudcan import LayeredProfile, SoilLayer
from digitalmodel.marine_ops.jackup_rig_move import (
    Leg,
    Rack,
    Weight,
    hull_elevation_cd_m,
    jackup_rig_move,
    rack_phase,
)
from digitalmodel.marine_ops.preload_tide import HarmonicTide, JackMove, preload_window
from scripts.reusable.jackup_move_sheet import calculate, method, render


# Normalise to unit area, strength, effective unit weight and tip offset.
# Hu et al., PDF p. 4, eq. 5 at zero gradient (source in the generated note).
Q = 6.34
AXES = ((0, 0), (1, 0), (0, 1))
FLAT = Rack([(x, y, 0) for x, y in AXES], 1, None)


def inputs():
    """Unit simplex. No assumed project geometry, operating limits or site record."""
    clay = LayeredProfile((SoilLayer("clay", 0, Q + 3, 1, su_kpa=1),))
    legs = [
        Leg(
            name,
            xy,
            depth_cd_m=2,
            contact_tide_cd_m=1,
            current_mark_m=1,
            mark_at_bearing_flush_m=1,
            tip_to_bearing_m=1,
            draft_tip_m=1,
            zero_gap_tip_m=1 if name == "O" else 2,
            final_tip_m="retain_preload",
            diameter_m=2 / math.sqrt(math.pi),
            profile=clay,
            rack=FLAT,
        )
        for name, xy in zip("OXY", AXES, strict=True)
    ]
    return dict(
        legs=legs,
        operating=Weight(4 * Q, 1 / 4, 1 / 2),
        ballast=[Weight(1, 1, 0), Weight(1, 0, 1)],
        draft_m=1,
        draft_tide_cd_m=0,
        zero_gap_tide_cd_m=-1,
        preload_hull_cd_m=1,
        tide=[(0, 0), (1, 1)],
        min_gap_m=0,
        max_gap_m=1,
        final_tide_cd_m=1,
        final_gap_m=1,
    )


def test_culzean_datum_and_generated_note():
    # Hunt et al., New lessons learned from North Sea jack-up drilling
    # operations, PDF p. 4. LAT is the datum, not instantaneous sea level.
    assert hull_elevation_cd_m(40, 10) == 30
    note = Path("docs/domains/marine_ops/jackup-rig-move.md")
    assert note.read_text(encoding="utf-8") == method() + "\n"


def test_reactions_and_curve_depths():
    sheet = jackup_rig_move(**inputs())
    # Moments about the axes fix X = W/4 and Y = W/2. O takes the balance.
    # Each unit ballast sits over its own leg. Pressure = Q + bearing depth.
    assert sheet.preload_contact and sheet.still_water_contact
    assert [r.still_water_kn for r in sheet.legs] == pytest.approx([Q, Q, 2 * Q])
    assert [r.preload_kn for r in sheet.legs] == pytest.approx([Q, Q + 1, 2 * Q + 1])
    assert [r.still_water_margin_kn for r in sheet.legs] == pytest.approx([0, 1, 1])
    assert [r.stages["preload"].penetration_m for r in sheet.legs] == pytest.approx([1, 2, Q + 2])
    assert all(r.punch_through is False and r.support_gap is None for r in sheet.legs)


def test_five_stages_and_marks():
    case = inputs()
    # Change the calibration independently of the tip datum on X.
    case["legs"][1] = replace(case["legs"][1], mark_at_bearing_flush_m=0)
    case["legs"][2] = replace(case["legs"][2], depth_cd_m=3, final_tip_m=Q + 3)
    sheet = jackup_rig_move(**case)
    assert [r.lowering_to_contact_m for r in sheet.legs] == [1, 0, 2]
    stages = sheet.legs[1].stages
    assert list(stages) == ["contact", "draft", "zero gap", "preload", "final"]
    # Mudline at -2. Tip at -2, -3, -4, -4, -4. Mark is one unit shorter.
    assert [s.hull_cd_m for s in stages.values()] == [0, -1, -1, 1, 2]
    assert [s.gap_m for s in stages.values()] == [-1, -1, 0, 1, 1]
    assert [s.below_hull_to_tip_m for s in stages.values()] == pytest.approx([2, 2, 3, 5, 6])
    assert [s.mark_m for s in stages.values()] == pytest.approx([1, 1, 2, 4, 5])
    assert sheet.legs[2].stages["final"].below_hull_to_tip_m == pytest.approx(Q + 8)


def test_first_contact_needs_bracketed_history():
    case = inputs()
    # Mark rises from 1 to 2 while the contact mark falls from 2 to 1.
    # Clearances +1 and -1 put first contact halfway through the hour.
    leg = replace(
        case["legs"][0], contact_tide_cd_m=None, lowering_history=[(0, 1, 1), (1, 0, 2), (2, 1, 2)]
    )
    case["legs"][0] = leg
    timed, untimed, _ = jackup_rig_move(**case).legs
    assert timed.contact_hour == 1 / 2
    assert timed.lowering_to_contact_m == 1 / 2
    assert timed.stages["contact"].tide_cd_m == 1 / 2
    assert untimed.contact_hour is None
    case["legs"][0] = replace(leg, lowering_history=[(0, 1, 1), (1, 1, 1)])
    with pytest.raises(ValueError, match="not established"):
        jackup_rig_move(**case)


def test_capacity_loss_and_unresolved_support():
    case = inputs()
    # A unit crust over half-strength support, with no overburden
    # gain. At the interface the pressure drops to Q/2 and cannot recover.
    profile = LayeredProfile(
        (SoilLayer("clay", 0, 1, 0, su_kpa=1), SoilLayer("clay", 1, 2, 0, su_kpa=1 / 2))
    )
    case["legs"][2] = replace(case["legs"][2], profile=profile)
    sheet = jackup_rig_move(**case)
    leg = sheet.legs[2]
    assert leg.punch_through and leg.support_gap
    assert leg.stages["preload"].penetration_m is None
    assert leg.stages["final"].mark_m is None
    assert "Dynamic arrest is not established" in render(sheet)
    # A deeper observed tip cannot be replaced by the shallow first crossing.
    case["legs"][0] = replace(case["legs"][0], zero_gap_tip_m=2)
    row = jackup_rig_move(**case).legs[0]
    assert "shallower" in row.support_gap
    assert row.stages["preload"].mark_m is None


def test_uplift_invalidates_tripod():
    case = inputs()
    # Ballast over (1,1) adds its weight at each axis and subtracts it at O.
    case["ballast"] = [Weight(2 * Q, 1, 1)]
    sheet = jackup_rig_move(**case)
    assert sheet.still_water_contact and not sheet.preload_contact
    assert sheet.legs[0].still_water_margin_kn == pytest.approx(-2 * Q)
    assert all(r.punch_through is None and r.stages["preload"].mark_m is None for r in sheet.legs)
    assert "Preload loses contact" in render(sheet)


def test_rack_plane_and_manual_boundary():
    # Unit x and y gradients in mm/m. The plane diagonal is steeper than
    # either chord pair. Set the comparison exactly at the mathematical range.
    rack = Rack([(0, 0, -1), (1, 0, 0), (0, 1, 0)], 2, 1)
    result = rack_phase(rack)
    assert result.difference_mm == 1
    assert result.inclination_deg == pytest.approx(math.degrees(math.atan(math.sqrt(2) / 1000)))
    assert result.guide_offset_mm == pytest.approx(math.sqrt(8))
    assert result.margin_mm == 0
    assert rack_phase(replace(rack, manual_limit_mm=1 / 2)).margin_mm == -1 / 2
    assert rack_phase(FLAT).margin_mm is None
    assert rack_phase(FLAT).inclination_deg == 0


def test_linear_windows_and_cumulative_jacking():
    # On the rising unit ramp the gap 1-t reaches 1/2 halfway up.
    # Tracking ends at 3/2, then holds until falling water reaches 1/2.
    result = preload_window([(0, 0), (1, 1), (2, 0)], 1, 1 / 2, 1)
    assert result.fixed_windows_h == ((0, 1 / 2), (3 / 2, 2))
    assert result.moves == (JackMove(1 / 2, 1, 1 / 2, 3 / 2), JackMove(3 / 2, 2, -1 / 2, 1))
    assert (result.min_gap_m, result.max_gap_m) == (0, 1)


def test_flat_spans_point_windows_and_empty_band():
    table = [(0, -1), (1, 0), (2, 0), (3, 1), (4, 0)]
    # An exact unit clearance occurs only at zero tide.
    result = preload_window(table, 1, 1, 1)
    assert result.fixed_windows_h == ((1, 2), (4, 4))
    assert result.moves[0] == JackMove(0, 0, -1, 0)
    assert preload_window(table, 1, 0, 2).fixed_windows_h == ((0, 4),)
    assert preload_window(table, 3, 0, 1).fixed_windows_h == ()


def test_cosine_extrema_and_inverse():
    # Unit period. cos(2 pi t) = 1/2 at 1/6 and 5/6, not at 1/8 and 7/8.
    wave = HarmonicTide(0, 1, 1, 0, 0, 2)
    result = preload_window(wave, 1, 1 / 2, 2)
    assert len(result.fixed_windows_h) == 2
    assert result.fixed_windows_h[0] == pytest.approx((1 / 6, 5 / 6))
    assert result.fixed_windows_h[1] == pytest.approx((7 / 6, 11 / 6))
    assert result.moves[1].start_h == pytest.approx(1 / 3)
    assert result.moves[1].travel_m == -1 / 2
    assert preload_window(wave, 1, 2, 2).fixed_windows_h == ((1 / 2, 1 / 2), (3 / 2, 3 / 2))
    shifted = replace(wave, high_water_h=1 / 4, end_h=1)
    assert preload_window(shifted, 1, 1 / 2, 2).fixed_windows_h[1] == pytest.approx((5 / 12, 1))
    assert preload_window(shifted, 1, 1, 1).fixed_windows_h == ((0, 0), (1 / 2, 1 / 2), (1, 1))


def test_invalid_inputs():
    with pytest.raises(ValueError, match="increasing"):
        preload_window([(0, 0), (0, 1)], 1, 0, 1)
    with pytest.raises(ValueError, match="maximum"):
        preload_window([(0, 0), (1, 1)], 1, 1, 0)
    with pytest.raises(ValueError, match="period"):
        preload_window(HarmonicTide(0, 1, 0, 0, 0, 1), 1, 0, 1)
    with pytest.raises(ValueError, match="too many"):
        preload_window(HarmonicTide(0, 1, 1e-20, 0, 0, 1), 1, 0, 1)
    with pytest.raises(ValueError, match="noncollinear"):
        rack_phase(Rack([(0, 0, 0)] * 3, 1, None))
    with pytest.raises((TypeError, ValueError), match="manual"):
        rack_phase(replace(FLAT, manual_limit_mm=True))
    with pytest.raises(ValueError, match="finite"):
        jackup_rig_move(**{**inputs(), "draft_m": math.nan})
    case = inputs()
    case["legs"][0] = case["legs"][1]
    with pytest.raises(ValueError, match="distinct"):
        jackup_rig_move(**case)


def test_json_to_sheet():
    case = inputs()
    case["tide"] = HarmonicTide(0, 1, 1, 0, 0, 1)
    data = json.loads(json.dumps(case, default=asdict))
    sheet = calculate(data)
    assert sheet == jackup_rig_move(**case)
    report = render(sheet)
    assert "manual limit missing" in report
    assert "| X | preload | 1 | 1 | 0 | 2 | 5 | 5 |" in report
    assert "| 0.25 | 0.5 | -1 | 0 |" in report


def _observed_below_first_support(zero_gap_tip_m):
    """Second reader's case: crust, soft band, stiffer band, soft base (all 8 kN/m3)."""
    case = inputs()
    profile = LayeredProfile(
        (
            SoilLayer("clay", 0, 4, 8, su_kpa=120),
            SoilLayer("clay", 4, 6, 8, su_kpa=10),
            SoilLayer("clay", 6, 9, 8, su_kpa=60),
            SoilLayer("clay", 9, 30, 8, su_kpa=8),
        )
    )
    case["legs"][0] = replace(
        case["legs"][0],
        diameter_m=12,
        profile=profile,
        draft_tip_m=1,
        zero_gap_tip_m=zero_gap_tip_m,
    )
    # W x = W y = 1 kN m about the unit axes puts 1 kN on X and Y, 18,000 kN on O.
    weight = 18_002
    case["operating"] = Weight(weight, 1 / weight, 1 / weight)
    case["ballast"] = []
    return case


def test_hazard_rechecked_below_an_earlier_penetration():
    # From the 1 m tip the 21,918 kN full-engagement capacity carries 18,000 kN.
    # From 5.5 m the load passes the 16,254 kN peak at 7 m before the 13,879 kN
    # trough at 10 m, so the remaining curve does reach a capacity drop.
    sheet = jackup_rig_move(**_observed_below_first_support(5.5))
    leg = sheet.legs[0]
    assert leg.preload_kn == pytest.approx(18_000)
    assert "shallower" in leg.support_gap
    assert leg.stages["preload"].penetration_m is None
    assert leg.punch_through is True
    report = render(sheet)
    assert "O reaches a capacity drop" in report
    assert "| 18000 | 0 | yes |" in report
    # Nothing of the investigated profile remains below a 30 m or deeper tip.
    for tip in (30, 31):
        assert jackup_rig_move(**_observed_below_first_support(tip)).legs[0].punch_through is None


def test_ballast_must_be_a_json_array():
    data = json.loads(json.dumps(inputs(), default=asdict))
    for bad in ("", {}, None, 0):
        with pytest.raises(TypeError, match="ballast"):
            calculate({**data, "ballast": bad})
    with pytest.raises(KeyError):
        calculate({k: v for k, v in data.items() if k != "ballast"})
    # An explicit empty array still means zero added ballast.
    empty = calculate({**data, "ballast": []})
    assert [r.preload_kn for r in empty.legs] == pytest.approx([Q, Q, 2 * Q])
    with pytest.raises(TypeError, match="ballast"):
        jackup_rig_move(**{**inputs(), "ballast": ""})
    with pytest.raises(TypeError, match="Weight"):
        jackup_rig_move(**{**inputs(), "ballast": [(1, 1, 0)]})


@pytest.mark.parametrize(
    "bad",
    [True, np.bool_(True), None, math.nan, math.inf, 1j, "1", np.timedelta64(1, "s"),
     np.datetime64("2026-01-01"), timedelta(hours=1), datetime(2026, 1, 1)],
)
def test_scalar_domain_refusals(bad):
    for key in ("draft_m", "final_gap_m", "final_tide_cd_m"):
        with pytest.raises((TypeError, ValueError)):
            jackup_rig_move(**{**inputs(), key: bad})
    case = inputs()
    case["ballast"] = [Weight(bad, 1, 0)]
    with pytest.raises((TypeError, ValueError)):
        jackup_rig_move(**case)


def test_numpy_integer_scalars_match_python_numbers():
    case = inputs()
    case.update(draft_m=np.int32(1), final_gap_m=np.int64(1), final_tide_cd_m=np.int32(1))
    case["ballast"] = [Weight(np.int32(1), np.int32(1), 0), Weight(1, 0, np.int64(1))]
    assert jackup_rig_move(**case) == jackup_rig_move(**inputs())
    with pytest.raises(ValueError, match="positive"):
        jackup_rig_move(**{**inputs(), "draft_m": np.int32(0)})


def test_inventory_command_runs_from_the_documented_invocation(tmp_path):
    # Only the package source from this repository on the path (no site hooks,
    # which may add the repository root), launched from outside the repository.
    root = Path(__file__).resolve().parents[3]
    installed = [
        p for p in sys.path
        if p and Path(p).resolve() != root and root not in Path(p).resolve().parents
    ]
    env = {**os.environ, "PYTHONPATH": os.pathsep.join([str(root / "src"), *installed])}
    result = subprocess.run(
        [sys.executable, "-S", str(root / "scripts/reusable/jackup_move_sheet.py"), "--inventory"],
        cwd=tmp_path, env=env, capture_output=True, text=True, check=False,
    )
    assert result.returncode == 0, result.stderr
    note = root / "src/digitalmodel/marine_ops/docs/method-inventory.md"
    assert result.stdout == note.read_text(encoding="utf-8")
    assert "Total: 27 direct files and 183 explicit definitions." in result.stdout


# Second reader, round 2, point 1: values exactly on a limit in decimal input.
# Equality is judged with the repository rule (1e-9 relative, rounding only).


def test_rack_spread_equal_to_limit_in_decimals():
    # Readings 0.1, 0.4, 0.1 mm span 0.3 mm; 112.4 - 100.1 = 12.3 mm.
    at_limit = rack_phase(Rack([(0, 0, 0.1), (1, 0, 0.4), (0, 1, 0.1)], 1, 0.3))
    assert at_limit.margin_mm == 0
    assert rack_phase(Rack([(0, 0, 100.1), (1, 0, 112.4), (0, 1, 100.1)], 1, 12.3)).margin_mm == 0
    # One micrometre over the limit still reads as exceeded.
    over = rack_phase(Rack([(0, 0, 0.1), (1, 0, 0.401), (0, 1, 0.1)], 1, 0.3))
    assert over.margin_mm == pytest.approx(-0.001)
    case = inputs()
    rack = Rack([(0, 0, 0.1), (1, 0, 0.4), (0, 1, 0.1)], 1, 0.3)
    case["legs"] = [replace(leg, rack=rack) for leg in case["legs"]]
    assert "exceeds the supplied manual rack limit" not in render(jackup_rig_move(**case))


@pytest.mark.parametrize(("hull", "level"), [(15.1, 0.1), (17.1, 0.1), (16.3, 1.3), (18.4, 1.4)])
def test_gap_band_is_closed_in_decimals(hull, level):
    # Hull 15.1 over tide 0.1 is a 15.0 m gap, the minimum; 17.1 over 0.1 is
    # 17.0 m, the maximum. The band [15, 17] m is closed, so the whole hour holds.
    result = preload_window([(0, level), (1, level)], hull, 15.0, 17.0)
    assert result.fixed_windows_h == ((0, 1),)
    assert result.moves == ()


def test_harmonic_high_water_on_the_minimum_gap_keeps_one_window():
    # Mean 0.05 m, amplitude 0.05 m: high water 0.1 m gives the 15.0 m minimum gap
    # under a 15.1 m hull, so the gap spans 15.0 to 15.1 m and never leaves the band.
    wave = HarmonicTide(0.05, 0.05, 12.42, 6.21, 0, 12.42)
    result = preload_window(wave, 15.1, 15.0, 17.0)
    assert result.fixed_windows_h == ((0, 12.42),)
    assert result.moves == ()


def _touchdown_case(history):
    # Hull 3.7 - 5.7 = -2.0 m CD; tip at the 33.7 m mudline gives 31.7 m below
    # the hull; less the 3.0 m tip offset the contact mark is 28.7 m.
    case = inputs()
    case["draft_m"] = 5.7
    case["legs"] = [
        replace(leg, depth_cd_m=33.7, mark_at_bearing_flush_m=0, tip_to_bearing_m=3.0)
        for leg in case["legs"]
    ]
    case["legs"][0] = replace(case["legs"][0], contact_tide_cd_m=None, lowering_history=history)
    return case


def test_lowering_history_ending_at_touchdown_in_decimals():
    leg = jackup_rig_move(**_touchdown_case([(0, 3.7, 23.7), (1, 3.7, 28.7)])).legs[0]
    assert leg.contact_hour == 1
    assert leg.stages["contact"].mark_m == pytest.approx(28.7)
    with pytest.raises(ValueError, match="not established"):
        jackup_rig_move(**_touchdown_case([(0, 3.7, 23.7), (1, 3.7, 28.69)]))


def test_unchanged_leg_has_zero_still_water_margin():
    # W = 1234.5 kN at (0.1, 0.1): X and Y carry 123.45 kN, O 987.6 kN.
    # 10.1 kN of ballast on leg X raises X only, to 133.55 kN.
    case = inputs()
    case["operating"] = Weight(1234.5, 0.1, 0.1)
    case["ballast"] = [Weight(10.1, 1, 0)]
    rows = jackup_rig_move(**case).legs
    assert [r.still_water_margin_kn for r in rows] == [0, pytest.approx(10.1), 0]
    assert [r.preload_kn for r in rows] == pytest.approx([987.6, 133.55, 123.45])


# Second reader, round 2, point 2: preload_tide inputs go through common.validate.


def test_preload_window_numpy_scalars_match_python_numbers():
    table = [(0, 0), (1, 1), (2, 0)]
    reference = preload_window(table, 1, 1 / 2, 1)
    numpy_table = [(np.int32(t), np.int32(z)) for t, z in table]
    assert preload_window(numpy_table, np.int32(1), np.float32(0.5), np.int64(1)) == reference
    wave = HarmonicTide(0, 1, 1, 0, 0, 2)
    numpy_wave = HarmonicTide(np.int32(0), np.int32(1), np.int32(1), np.int32(0), 0, np.int32(2))
    assert preload_window(numpy_wave, np.int32(1), 0.5, 2) == preload_window(wave, 1, 0.5, 2)
    assert jackup_rig_move(**{**inputs(), "preload_hull_cd_m": np.int32(1)}) == jackup_rig_move(
        **inputs()
    )


BAD_SCALARS = [
    True, np.bool_(True), None, math.nan, math.inf, 1j, "1", np.ma.masked,
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), timedelta(hours=1), datetime(2026, 1, 1),
]


@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_preload_window_refuses_non_real_inputs(bad):
    table = [(0, 0), (1, 1)]
    for args in ((bad, 0, 1), (1, bad, 1), (1, 0, bad)):
        with pytest.raises((TypeError, ValueError)):
            preload_window(table, *args)
    for rows in ([(bad, 0), (1, 1)], [(0, bad), (1, 1)]):
        with pytest.raises((TypeError, ValueError)):
            preload_window(rows, 1, 0, 1)
    for field in ("mean_cd_m", "amplitude_m", "period_h", "high_water_h", "start_h", "end_h"):
        wave = replace(HarmonicTide(0, 1, 1, 0, 0, 1), **{field: bad})
        with pytest.raises((TypeError, ValueError)):
            preload_window(wave, 1, 0, 1)


def test_preload_window_domain_edges():
    with pytest.raises(ValueError, match="nonnegative"):
        preload_window([(0, 0), (1, 1)], 1, -0.1, 1)
    with pytest.raises(ValueError, match="follow"):
        preload_window(HarmonicTide(0, 1, 1, 0, 1, 1), 1, 0, 1)
    with pytest.raises(ValueError, match="nonnegative"):
        preload_window(HarmonicTide(0, -1, 1, 0, 0, 1), 1, 0, 1)
    with pytest.raises(ValueError, match="hour, level"):
        preload_window([(0, 0, 0), (1, 1, 1)], 1, 0, 1)
