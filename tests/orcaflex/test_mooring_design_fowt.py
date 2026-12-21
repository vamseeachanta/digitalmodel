# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Tests for digitalmodel.orcaflex.mooring_design_fowt (#576).

FOWT watch-circle envelope vs dynamic-cable curvature (caller-supplied MBR; DNV-ST-0359 scope reference).

Circular-arc helper (issue-576.md): L_s = 250 m, h = 80 m, x = 180 m,
chord 196.977 m, arc radius 107.092 m. Since #4278 item 56 that arc radius is
reported for reference only; the decision uses the catenary minimum radius.

Catenary comparators are forward constructions, not solver output. Grounded
line with horizontal touchdown (Irvine, *Cable Structures*, 1981): choose a,
then s = sqrt(h^2 + 2 a h), x = (L - s) + a acosh(1 + h/a), minimum radius a
(*Catenary Curve* (2019), Eq. 34). Inclined touchdown: choose a, the
reference-point abscissa u1 >= 0 from the vertex and the span x; then
h = a (cosh((u1 + x)/a) - cosh(u1/a)), L = a (sinh((u1 + x)/a) - sinh(u1/a))
and the minimum radius is a cosh^2(u1/a), at the reference point.
"""

import json
import math
import warnings
from pathlib import Path

import pytest

from digitalmodel.orcaflex.mooring_design_fowt import (
    DynamicCableConfig,
    FloaterType,
    MooringType,
    WatchCircleConstraint,
    WatchCircleResult,
    _arc_radius_from_chord,
    check_watch_circle_vs_cable,
)


@pytest.fixture(autouse=True)
def citation_tree(tmp_path, monkeypatch):
    """Provide valid synthetic metadata for the geometry-only tests."""
    page = (
        tmp_path / "wikis/engineering-standards/wiki/standards/dnv-st-0359.md"
    )
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\ncode_id: DNV-ST-0359\npublisher: DNV\nrevision: 2025-12\n---\n",
        encoding="utf-8",
    )
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))


def _suppress_standalone_warning():
    return warnings.catch_warnings()


class TestArcRadiusFromChord:
    """Unit tests for the circular-arc inversion helper."""

    def test_straight_cable_infinite_radius(self):
        assert _arc_radius_from_chord(250.0, 250.0) == math.inf
        assert _arc_radius_from_chord(250.0, 300.0) == math.inf

    def test_known_arc(self):
        # From the hand-verified compliant case.
        r = _arc_radius_from_chord(250.0, math.hypot(80.0, 180.0))
        assert r == pytest.approx(107.092, abs=0.01)

    def test_radius_increases_with_chord(self):
        # Longer chord (straighter) -> larger radius.
        r_short = _arc_radius_from_chord(250.0, 170.0)
        r_long = _arc_radius_from_chord(250.0, 215.0)
        assert r_long > r_short

    def test_invalid_arc_length(self):
        with pytest.raises(ValueError):
            _arc_radius_from_chord(0.0, 100.0)


class TestIndependentCircularArcGeometry:
    """Recover chosen radii from forward circle geometry, without a solver oracle."""

    GEOMETRY = json.loads(
        Path(__file__).with_name("fowt_circular_arc_geometry.json").read_text(
            encoding="utf-8"
        )
    )

    @pytest.mark.parametrize("case", GEOMETRY["cases"], ids=lambda case: case["id"])
    def test_recovers_synthetic_radius(self, case):
        # Derivation and rounding allowances are recorded beside the cases.
        radius = case["radius_m"]
        angle = math.radians(case["angle_degrees"])
        arc_length = radius * angle
        chord = math.hypot(
            radius * math.cos(angle) - radius, radius * math.sin(angle)
        )

        recovered = _arc_radius_from_chord(arc_length, chord)

        assert math.isfinite(recovered)
        assert recovered == pytest.approx(
            radius, rel=case["relative_tolerance"], abs=0.0
        )

    def test_closed_circle_radius(self):
        # Hand construction: one full turn has L = 2*pi*R and coincident endpoints.
        radius = 125.0  # Same arbitrary synthetic scale as the angle cases.
        arc_length = math.tau * radius

        assert _arc_radius_from_chord(arc_length, 0.0) == pytest.approx(
            radius, rel=1e-12, abs=0.0
        )

    @pytest.mark.parametrize(
        "arc_length", [-1.0, -250.0], ids=["negative-unit", "negative-span"]
    )
    def test_negative_arc_length_is_rejected(self, arc_length):
        # Synthetic negative unit/span lengths extend the existing zero-length case.
        with pytest.raises(ValueError, match="arc_length must be positive"):
            _arc_radius_from_chord(arc_length, 0.0)


L_REF, H_REF = 250.0, 80.0


def _grounded_span(a, length=L_REF, rise=H_REF):
    """Forward grounded catenary: span to the fixed reference point."""
    suspended = math.sqrt(rise**2 + 2.0 * a * rise)
    return (length - suspended) + a * math.acosh(1.0 + rise / a)


def _cfg(x0, mbr, length=L_REF, rise=H_REF, **kwargs):
    return DynamicCableConfig(
        suspended_length=length,
        hang_off_elevation=rise,
        nominal_horizontal_span=x0,
        mbr_limit_m=mbr,
        **kwargs,
    )


class TestCatenaryGoverningRadius:
    """Governing radius is the catenary minimum radius (#4278 item 56)."""

    def test_audit_case_fails_where_the_arc_passed(self):
        # a = z = 100 m: s = 173.205 m, x = 100 acosh(2) = 131.696 m, no
        # grounded length; minimum radius a = 100 m against MBR 130 m.
        length = math.sqrt(100.0**2 + 2.0 * 100.0 * 100.0)
        span = 100.0 * math.acosh(2.0)
        assert (length, span) == pytest.approx((173.205, 131.696), abs=5e-4)
        # A vanishing watch circle: any far excursion would lift the line off.
        res = check_watch_circle_vs_cable(
            1e-9, _cfg(span, 130.0, length=length, rise=100.0)
        )
        assert res.governing_bend_radius_m == pytest.approx(100.0, abs=1e-3)
        assert res.arc_bend_radius_m == pytest.approx(164.980, abs=1e-3)
        assert res.passes is False
        assert res.margin_m == pytest.approx(-30.0, abs=1e-3)

    @pytest.mark.parametrize("a", [20.0, 60.0, 150.0])
    def test_grounded_radius_equals_catenary_parameter(self, a):
        span = _grounded_span(a)
        res = check_watch_circle_vs_cable(1.0, _cfg(span + 1.0, 1.0))
        assert res.governing_bend_radius_m == pytest.approx(a, abs=1e-3)
        assert res.governing_offset_m == pytest.approx(1.0)

    def test_inclined_touchdown_radius_at_the_reference_point(self):
        a, u1, span = 200.0, 60.0, 180.0
        rise = a * (math.cosh((u1 + span) / a) - math.cosh(u1 / a))
        length = a * (math.sinh((u1 + span) / a) - math.sinh(u1 / a))
        expected = a * math.cosh(u1 / a) ** 2
        res = check_watch_circle_vs_cable(
            1e-9, _cfg(span, 1.0, length=length, rise=rise)
        )
        assert res.governing_bend_radius_m == pytest.approx(expected, abs=1e-3)

    def test_former_compliant_case_now_fails(self):
        # The issue-576 case passed on its 107.092 m arc radius; the catenary
        # through the same points rests 50+ m on the bed with a radius below
        # the 50 m MBR.
        res = check_watch_circle_vs_cable(20.0, _cfg(200.0, 50.0))
        assert res.arc_bend_radius_m == pytest.approx(107.092, abs=0.01)
        assert res.governing_chord_m == pytest.approx(196.977, abs=0.01)
        assert res.governing_bend_radius_m < 50.0
        assert res.passes is False


def _profile_from_force_balance(horizontal, weight, rise, steps=20_000):
    """Span and length of a cable from force equilibrium alone.

    Marches up from the lowest point, where the cable is horizontal. The
    vertical tension at arc length s is w s, so the slope is w s / H; no
    catenary formula is used for the shape. The smallest radius is
    ds / d(angle) over the first half element.
    """
    ds = math.sqrt(rise**2 + 2.0 * rise * horizontal / weight) / steps
    x = y = s = 0.0
    first_radius = 0.5 * ds / math.atan2(weight * 0.5 * ds, horizontal)
    while rise - y > 1e-9:
        angle = math.atan2(weight * (s + 0.5 * ds), horizontal)
        step = min(ds, (rise - y) / math.sin(angle))
        x, y, s = x + step * math.cos(angle), y + step * math.sin(angle), s + step
    return x, s, first_radius


class TestMinimumRadiusIsHorizontalTensionOverWeight:
    """Radius at the lowest point = H / w, from force equilibrium."""

    @pytest.mark.parametrize(
        ("horizontal", "weight", "rise"),
        [(50e3, 500.0, 100.0), (6e3, 300.0, 80.0), (45e3, 300.0, 90.0)],
    )
    @pytest.mark.parametrize("grounded", [0.0, 30.0])
    def test_governing_radius_is_h_over_w(self, horizontal, weight, rise, grounded):
        span, length, first_radius = _profile_from_force_balance(
            horizontal, weight, rise
        )
        expected = horizontal / weight
        assert first_radius == pytest.approx(expected, rel=1e-6)
        res = check_watch_circle_vs_cable(
            1e-9, _cfg(span + grounded, 1.0, length=length + grounded, rise=rise)
        )
        # 1e-3 m is the rounding of the reported radius; the marched endpoints
        # add a discretisation error below that.
        assert res.governing_bend_radius_m == pytest.approx(expected, abs=2e-3)


class TestWatchCircleCompliant:
    """Compliant case: catenary radius a = 60 m against a 50 m MBR."""

    def test_compliant_pass_with_margin(self):
        span = _grounded_span(60.0)  # 213.350 m
        cfg = _cfg(
            span + 10.0, 50.0,
            mooring_type=MooringType.CATENARY, floater_type=FloaterType.SEMI,
        )
        with _suppress_standalone_warning():
            warnings.simplefilter("ignore")
            res = WatchCircleConstraint(watch_circle_radius=10.0, cable=cfg).check()
        assert isinstance(res, WatchCircleResult)
        assert res.passes is True
        assert res.governing_bend_radius_m == pytest.approx(60.0, abs=1e-3)
        assert res.governing_chord_m == pytest.approx(math.hypot(80.0, span), abs=1e-3)
        assert res.margin_m == pytest.approx(10.0, abs=1e-3)
        assert res.governing_offset_m == pytest.approx(10.0)


class TestWatchCircleViolation:
    """Violating case: catenary radius a = 30 m against a 50 m MBR."""

    def test_violation_fails_closed(self):
        res = check_watch_circle_vs_cable(10.0, _cfg(_grounded_span(30.0) + 10.0, 50.0))
        assert res.passes is False
        assert res.governing_bend_radius_m == pytest.approx(30.0, abs=1e-3)
        assert res.margin_m == pytest.approx(-20.0, abs=1e-3)

    def test_offset_past_touchdown_collapses_span(self):
        # Near span clamps to 0 <= L - h: the cable folds onto the bed.
        res = check_watch_circle_vs_cable(110.0, _cfg(100.0, 60.0))
        assert res.governing_chord_m == pytest.approx(80.0, abs=0.01)
        assert res.governing_bend_radius_m == 0.0
        assert res.passes is False

    def test_span_at_length_minus_rise_folds(self):
        # x = L - h: vertical hang, zero radius in the bending-free model.
        res = check_watch_circle_vs_cable(10.0, _cfg(L_REF - H_REF + 10.0, 1.0))
        assert res.governing_bend_radius_m == 0.0
        assert res.passes is False

    @pytest.mark.parametrize("excess", [0.0, 1e-13, 1e-10, 1e-8, 1e-3])
    def test_span_just_above_the_fold_has_no_radius(self, excess):
        # A span above L - h = 230 m by rounding only still folds. Returning the
        # lift-off radius there (523.9 m) would pass any cable limit.
        cfg = _cfg(231.0 + excess, 4.0, length=320.0, rise=90.0)
        res = check_watch_circle_vs_cable(1.0, cfg)
        assert res.governing_bend_radius_m < 1e-3
        assert res.passes is False


class TestFarExcursion:
    """The far excursion must stay within reach (#4278 item 57)."""

    def test_far_chord_longer_than_cable_is_rejected(self):
        # Near chord hypot(60, 50) = 78.1 m fits; far hypot(60, 90) = 108.167 m
        # exceeds the 100 m cable.
        cfg = _cfg(70.0, 1.0, length=100.0, rise=60.0)
        with pytest.raises(ValueError, match="far excursion chord 108.167"):
            check_watch_circle_vs_cable(20.0, cfg)

    def test_near_chord_longer_than_cable_is_rejected(self):
        cfg = _cfg(139.0, 1.0, length=100.0, rise=100.0)
        with pytest.raises(ValueError, match="near excursion chord"):
            check_watch_circle_vs_cable(1e-9, cfg)


class TestWatchCircleBoundary:
    """Boundary case: governing radius a = 60 m straddles the MBR limit."""

    SPAN = _grounded_span(60.0)

    def test_boundary_just_passes(self):
        res = check_watch_circle_vs_cable(10.0, _cfg(self.SPAN + 10.0, 59.99))
        assert res.passes is True
        assert res.margin_m == pytest.approx(0.01, abs=1e-3)

    def test_boundary_just_fails(self):
        res = check_watch_circle_vs_cable(10.0, _cfg(self.SPAN + 10.0, 60.01))
        assert res.passes is False
        assert res.margin_m == pytest.approx(-0.01, abs=1e-3)


class TestMooringFloaterCombinations:
    """Cover catenary/taut/hybrid x spar/semi/TLP echoed through the result."""

    @pytest.mark.parametrize("mooring", list(MooringType))
    @pytest.mark.parametrize("floater", list(FloaterType))
    def test_combination_round_trips(self, mooring, floater):
        cfg = _cfg(
            _grounded_span(60.0) + 10.0, 50.0,
            mooring_type=mooring, floater_type=floater,
        )
        res = check_watch_circle_vs_cable(10.0, cfg)
        assert res.mooring_type == mooring
        assert res.floater_type == floater
        assert res.passes is True


class TestMonotonicity:
    """Governing radius must shrink monotonically as the watch circle grows."""

    def test_tighter_watch_circle_reduces_radius(self):
        cfg = _cfg(215.0, 1.0)
        radii = [
            check_watch_circle_vs_cable(r, cfg).governing_bend_radius_m
            for r in (2.0, 6.0, 10.0, 14.0)
        ]
        assert radii == sorted(radii, reverse=True)
        assert len(set(radii)) == len(radii)
