# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""FOWT (floating offshore wind turbine) watch-circle vs dynamic-cable check.

A FOWT dynamic export cable hangs from the floater hang-off point down to a
touchdown point. Unlike an FPSO, the FOWT mooring watch circle is sized
primarily to protect this *dynamic power cable*: the cable must never bend
tighter than its minimum bend radius (MBR) anywhere along its suspended length,
across the full envelope of horizontal platform excursions (the watch circle).

This module provides a solver-free geometric check
(``WatchCircleConstraint`` / ``check_watch_circle_vs_cable``) that returns
pass/fail plus the governing (minimum) bend radius and its margin against the
MBR limit, for a catenary, taut, or hybrid (lazy-wave) mooring × spar/semi/TLP
combination.

Governing radius (#4278 items 56, 57)
-------------------------------------
The pass/fail decision uses the minimum local radius of curvature of a
uniform, bending-free catenary (shape independent of weight) that spans the
hang-off point and the fixed seabed reference point with the given suspended
length. For horizontal tension ``H`` and submerged weight ``w`` per unit
length, vertical equilibrium of an element gives
``H y'' = w sqrt(1 + y'^2)``, so ``y = a cosh(u / a)`` with ``a = H / w``.
The local radius ``(1 + y'^2)^(3/2) / y''`` is then ``a cosh^2(u / a)``,
smallest at the lowest point, where it equals ``a = H / w`` (*Catenary Curve*
(2019), Eq. 34, recorded at
``src/digitalmodel/subsea/catenary_riser/docs/engineering-basis.md``).

* If the two-point catenary's vertex lies beyond the reference point
  (inclined touchdown), the minimum radius is ``a cosh^2(u_1 / a)`` at the
  reference point, with ``sqrt(L^2 - h^2) = 2 a sinh(x / (2 a))`` and
  ``u_1 = a atanh(h / L) - x / 2``.
* Otherwise the vertex would fall below the seabed: the cable rests on the bed
  from the reference point to a horizontal touchdown, with
  ``x = (L - s) + a acosh(1 + h / a)`` and ``s = sqrt(h^2 + 2 a h)``
  (Irvine, *Cable Structures*, 1981), and the minimum radius is ``a``.
* At ``x <= L - h`` the cable hangs vertically and folds onto the bed; the
  bending-free model gives zero radius and the check fails closed. Bending
  stiffness, which would give a finite radius there, is not modelled.

Both the near (``x0 - R_wc``) and far (``x0 + R_wc``) excursions are checked;
a chord longer than the suspended length at either is rejected. The circular
arc radius below is reported as ``arc_bend_radius_m`` for reference only; it
does not bound the catenary radius.

Reference circular-arc radius (not used for the decision)
---------------------------------------------------------
The suspended portion of the dynamic cable, of fixed length ``L_s``, is modelled
as a single circular arc spanning the straight-line **chord** between the
hang-off point and a fixed touchdown point. For a circular arc of length ``L``
and chord ``c``::

    c = 2 * R * sin(L / (2 * R))                     (1)

so the arc (bend) radius ``R`` is a monotonically *increasing* function of the
chord ``c`` for fixed ``L`` (a longer chord means a straighter, larger-radius
arc; a shorter chord means a tighter bend). The chord between hang-off
(elevation ``h`` above the touchdown reference, nominal horizontal span ``x0``)
and the touchdown point is::

    c(x) = sqrt(h**2 + x**2)

When the floater drifts horizontally by the watch-circle radius ``R_wc`` *toward*
the touchdown, the horizontal span shrinks to ``x = x0 - R_wc``, the chord
shrinks, and equation (1) gives the smallest arc radius. This arc radius is
reported for reference; it is not a bound on the catenary's local radius
(#4278 item 56), so the decision uses the catenary radius above. The cable is
assumed inextensible over the watch-circle timescale (suspended length ``L_s``
constant).

Assumptions / limitations
--------------------------
* Uniform bending-free catenary of the suspended span, resting on a flat
  frictionless seabed beyond touchdown. Distributed buoyancy (lazy-wave),
  bending stiffness, current and dynamics are not modelled; this is a
  preliminary static screen only.
* Hang-off elevation ``h`` and touchdown point are fixed; only the horizontal
  span varies with platform offset. Vertical heave is not superposed (add it to
  ``h`` envelope if required).
* The watch circle is taken as an isotropic radius (max horizontal offset). The
  governing direction is the floater-toward-touchdown direction.
* Fail-closed: a cable that folds onto the bed (zero catenary radius) fails.

Standards references
--------------------
* DNV-RP-0360, "Subsea power cables in shallow water", edition 2016-03,
  amended 2021-10: the public product page states a focus on static service in shallow water.
  It is not used here as the authority for a dynamic cable MBR requirement.
* DNV-ST-0359, "Subsea power cables for wind power plants", edition 2025-12:
  the public product page covers offshore wind power plant inter-array and
  export cable systems, including components and interfaces. It does not
  distinguish static from dynamic service. The emitted citation identifies
  that public scope only; dynamic applicability, MBR clauses and design factors
  are not established. The caller supplies the cable-specific ``mbr_limit_m``.
  Public source links and the access record are in
  ``docs/domains/orcaflex/wind/cable-standards.md``.

Citation posture
----------------
A configured wiki is validated at calculation time; a missing page or missing
or mismatched frontmatter raises CitationResolutionError. With no wiki configured,
the geometric screen warns once and returns an empty sidecar:
no universal standards-derived MBR is computed, and the caller supplies the
cable-specific limit. This exception does not establish standards compliance.
Unreadable pages also raise CitationResolutionError with reason
``page_unreadable:<exception type>``; file contents and local paths from the
underlying read error are omitted from the displayed exception.
* DNV-OS-E301 (position mooring), API RP 2SK (mooring) — covered in
  ``mooring_design.py``.
"""

from __future__ import annotations

import math
import warnings
from enum import Enum
from pathlib import Path
from typing import Annotated, List, Optional

from pydantic import BaseModel, BeforeValidator, Field

from digitalmodel.citations import Citation, validate_citation
from digitalmodel.common._screening import require_positive
from digitalmodel.common.limits import within_limit


# DNV-ST-0359 wiki page backing the wind-cable scope reference. Emitted only
# when a live wiki tree is available; a missing page or missing or mismatched
# metadata fails closed.
_DNV_ST_0359_WIKI_PATH = "wikis/engineering-standards/wiki/standards/dnv-st-0359.md"
_CITATION_EMITTED_CACHE: dict[str, bool] = {}


class MooringType(str, Enum):
    """Mooring configuration class for the host floater."""

    CATENARY = "catenary"
    TAUT = "taut"
    HYBRID = "hybrid"  # e.g. semi-taut / lazy-wave host


class FloaterType(str, Enum):
    """FOWT floater hull type."""

    SPAR = "spar"
    SEMI = "semi"
    TLP = "tlp"


_Length = Annotated[float, BeforeValidator(lambda value: require_positive("length", value))]


class DynamicCableConfig(BaseModel):
    """Geometry of a FOWT dynamic export cable's suspended span.

    All lengths in metres. The touchdown point is the fixed reference origin;
    the hang-off point sits at elevation ``hang_off_elevation`` above it and a
    nominal horizontal span ``nominal_horizontal_span`` from it (in still-water,
    zero-offset condition).
    """

    suspended_length: _Length = Field(
        ..., gt=0.0, description="Suspended cable length, hang-off to touchdown (m)"
    )
    hang_off_elevation: _Length = Field(
        ...,
        gt=0.0,
        description="Hang-off elevation above touchdown reference (m)",
    )
    nominal_horizontal_span: _Length = Field(
        ...,
        gt=0.0,
        description="Still-water horizontal span, hang-off to touchdown (m)",
    )
    mbr_limit_m: _Length = Field(
        ...,
        gt=0.0,
        description=(
            "Minimum bend radius limit (m), cable-specific input supplied by caller"
        ),
    )
    mooring_type: MooringType = MooringType.CATENARY
    floater_type: FloaterType = FloaterType.SEMI


class WatchCircleResult(BaseModel):
    """Outcome of a watch-circle vs cable-curvature check.

    ``passes`` is True iff the governing (minimum) catenary bend radius over the
    watch circle stays at or above the MBR limit.
    """

    passes: bool = Field(..., description="True iff governing radius >= MBR limit")
    governing_bend_radius_m: float = Field(
        ...,
        description=(
            "Minimum local radius of the bending-free catenary over the watch "
            "circle (m); 0 when the cable folds onto the bed"
        ),
    )
    arc_bend_radius_m: float = Field(
        ...,
        description=(
            "Chord-matched circular-arc radius at the governing offset (m); "
            "reference only, not a bound on the catenary radius"
        ),
    )
    mbr_limit_m: float = Field(..., description="MBR limit checked against (m)")
    margin_m: float = Field(
        ..., description="governing_bend_radius_m - mbr_limit_m (m); <0 means fail"
    )
    governing_offset_m: float = Field(
        ..., description="Platform offset (toward touchdown) giving the governing radius (m)"
    )
    governing_chord_m: float = Field(
        ..., description="Hang-off-to-touchdown chord at the governing offset (m)"
    )
    mooring_type: MooringType
    floater_type: FloaterType
    citations: List[Citation] = Field(default_factory=list)


class WatchCircleConstraint(BaseModel):
    """FOWT watch-circle envelope constraint against dynamic-cable curvature.

    Couples a platform watch-circle radius (max horizontal offset under
    environmental loading) to a dynamic-cable configuration and verifies, in
    closed form, that the cable's curvature stays within its caller-supplied MBR
    limit across the watch circle.

    Example:
    >>> cfg = DynamicCableConfig(
    ...     suspended_length=250.0, hang_off_elevation=80.0,
    ...     nominal_horizontal_span=225.0, mbr_limit_m=50.0)
    >>> WatchCircleConstraint(watch_circle_radius=10.0,
    ...                       cable=cfg).check().passes
    True
    """

    watch_circle_radius: _Length = Field(
        ...,
        gt=0.0,
        description="Max horizontal platform offset under environmental loading (m)",
    )
    cable: DynamicCableConfig

    def check(self, *, repo_root: Optional[Path] = None) -> WatchCircleResult:
        """Run the closed-form watch-circle vs cable-curvature check.

        Args:
            repo_root: Optional override to locate the wiki tree for citation
                emission. In standalone mode (no wiki) the result still computes;
                citation list is empty and a one-shot RuntimeWarning is issued.
                A configured wiki with a missing page or invalid metadata fails closed.

        Returns:
            WatchCircleResult with pass/fail, governing bend radius, MBR limit,
            margin, and the governing platform offset / chord.
        """
        c = self.cable
        # Near excursion: floater drifts the full watch-circle radius toward
        # the touchdown; far excursion: away from it (#4278 item 57).
        cases = []
        for offset in (self.watch_circle_radius, -self.watch_circle_radius):
            # A span collapsing past the vertical above touchdown is clamped
            # to zero, which fails closed below.
            span = max(c.nominal_horizontal_span - offset, 0.0)
            chord = math.hypot(c.hang_off_elevation, span)
            if chord > c.suspended_length and not math.isclose(
                chord, c.suspended_length, rel_tol=1e-9
            ):
                # An inextensible cable satisfies chord <= length; equality
                # within roundoff is a straight cable.
                side = "near" if offset > 0 else "far"
                raise ValueError(
                    f"{side} excursion chord {chord:.3f} m exceeds suspended length "
                    f"{c.suspended_length:.3f} m; the cable cannot span this geometry"
                )
            radius = _catenary_min_radius(
                c.suspended_length, c.hang_off_elevation, span
            )
            cases.append((radius, abs(offset), chord))
        governing_radius, governing_offset, chord = min(cases)
        arc_radius = _arc_radius_from_chord(c.suspended_length, chord)
        margin = governing_radius - c.mbr_limit_m
        passes = within_limit(c.mbr_limit_m, governing_radius)

        citations = self._emit_citation(repo_root)

        return WatchCircleResult(
            passes=passes,
            governing_bend_radius_m=round(governing_radius, 3),
            arc_bend_radius_m=round(arc_radius, 3),
            mbr_limit_m=c.mbr_limit_m,
            margin_m=round(margin, 3),
            governing_offset_m=round(governing_offset, 3),
            governing_chord_m=round(chord, 3),
            mooring_type=c.mooring_type,
            floater_type=c.floater_type,
            citations=citations,
        )

    def _emit_citation(self, repo_root: Optional[Path]) -> List[Citation]:
        """Emit a DNV-ST-0359 scope reference when a live wiki tree is available.

        Configured wikis fail closed on missing pages or invalid metadata.
        Unconfigured installations warn once and omit citations.
        """
        from digitalmodel.citations.resolver import resolve_wiki_base, resolve_wiki_path
        from digitalmodel.citations import CitationResolutionError

        try:
            wiki_base = resolve_wiki_base(override=repo_root)
        except CitationResolutionError as error:
            if not error.reason.startswith("resolver_unconfigured:"):
                raise
            wiki_base = None

        if wiki_base is None:
            if "standalone" not in _CITATION_EMITTED_CACHE:
                warnings.warn(
                    "digitalmodel standalone mode: DNV-ST-0359 citation "
                    "unavailable (no wiki tree found; set DIGITALMODEL_REPO_ROOT "
                    "or LLM_WIKI_PATH to enable). Watch-circle check proceeds.",
                    RuntimeWarning,
                    stacklevel=3,
                )
                _CITATION_EMITTED_CACHE["standalone"] = True
            return []

        citation = Citation(
            code_id="DNV-ST-0359",
            publisher="DNV",
            revision="2025-12",
            section="Scope (public product page)",
            wiki_path=_DNV_ST_0359_WIKI_PATH,
            source_sibling="generic",
            note=(
                "Public scope reference only; dynamic applicability and MBR criteria "
                "not established; MBR limit is a cable-specific design input "
                "supplied by caller"
            ),
        )
        try:
            page = resolve_wiki_path(citation.wiki_path, override=wiki_base)
            if not page.is_file():
                raise CitationResolutionError(
                    code_id=citation.code_id,
                    wiki_path=citation.wiki_path,
                    reason="page_missing",
                )
            validate_citation(citation, repo_root=wiki_base)
        except (OSError, UnicodeError) as error:
            # Calculation Output Citation Contract, section 4.1: resolution
            # failures identify the citation at calc time, including read errors.
            # Do not expose file contents or local paths from the original error.
            raise CitationResolutionError(
                code_id=citation.code_id,
                wiki_path=citation.wiki_path,
                reason=f"page_unreadable:{type(error).__name__}",
            ) from None
        return [citation]


def _bisect(function, lower: float, upper: float) -> float:
    """Root of a function with a sign change on [lower, upper]."""
    f_lower = function(lower)
    for _ in range(200):
        middle = 0.5 * (lower + upper)
        f_middle = function(middle)
        if (f_middle > 0.0) == (f_lower > 0.0):
            lower, f_lower = middle, f_middle
        else:
            upper = middle
    return 0.5 * (lower + upper)


def _catenary_min_radius(length: float, rise: float, span: float) -> float:
    """Minimum local radius (m) of a bending-free catenary of given length
    from the hang-off point down to a fixed seabed reference point.

    See the module docstring for the equations. Returns ``math.inf`` for a
    straight cable and ``0.0`` when ``span <= length - rise`` (the cable
    hangs vertically and folds onto the bed).
    """
    if span <= length - rise:
        return 0.0
    if math.hypot(rise, span) >= length:
        return math.inf
    # Two-point catenary, solved in log a: sqrt(L^2 - h^2) = 2 a sinh(x/(2a)).
    chord_term = math.sqrt(length * length - rise * rise)
    log_a = _bisect(
        lambda la: 2.0 * math.exp(la) * math.sinh(min(span / (2.0 * math.exp(la)), 700.0))
        - chord_term,
        math.log(span * 1e-9),
        math.log(span * 1e9),
    )
    a = math.exp(log_a)
    u_reference = a * math.atanh(rise / length) - 0.5 * span
    if u_reference >= 0.0:
        return a * math.cosh(u_reference / a) ** 2
    # Grounded: horizontal touchdown, x = (L - s) + a acosh(1 + h/a); the
    # residual increases with a, from L - h - x < 0 to a positive value at
    # s = L, where a = (L^2 - h^2) / (2 h).
    def span_residual(a: float) -> float:
        suspended = math.sqrt(rise * rise + 2.0 * a * rise)
        return length - suspended + a * math.acosh(1.0 + rise / a) - span

    a_floor = length * 1e-12
    if span_residual(a_floor) >= 0.0:
        # The span exceeds L - h by rounding only: the root is below the floor
        # and the cable folds. Bisecting here would return the lift-off radius.
        return 0.0
    a_lift_off = (length * length - rise * rise) / (2.0 * rise)
    return _bisect(span_residual, a_floor, a_lift_off)


def _arc_radius_from_chord(arc_length: float, chord: float) -> float:
    """Bend radius of a circular arc of given length spanning a given chord.

    Inverts ``chord = 2 * R * sin(arc_length / (2 * R))`` for ``R``. The
    dimensionless ratio ``chord / arc_length = sin(theta) / theta`` (with
    half-angle ``theta = arc_length / (2 * R)``) is strictly decreasing on
    ``(0, pi)``, so a bisection on ``theta`` converges robustly.

    Args:
        arc_length: Suspended arc (cable) length L (m), > 0.
        chord: Straight-line chord c between the arc endpoints (m), 0 <= c <= L.

    Returns:
        Bend radius R (m). Returns ``math.inf`` when ``chord >= arc_length``
        (a straight cable, zero curvature). As ``chord -> 0`` the arc closes on
        itself and R -> arc_length / (2 * pi).
    """
    if arc_length <= 0.0:
        raise ValueError("arc_length must be positive")
    if chord >= arc_length:
        return math.inf
    if chord <= 0.0:
        # Degenerate: full-circle-ish closure; smallest meaningful radius.
        return arc_length / (2.0 * math.pi)

    ratio = chord / arc_length  # = sin(theta)/theta, theta in (0, pi)
    lo, hi = 1e-12, math.pi - 1e-12
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        f = math.sin(mid) / mid
        # sin(t)/t is decreasing on (0, pi): if f > ratio we need a larger theta.
        if f > ratio:
            lo = mid
        else:
            hi = mid
    theta = 0.5 * (lo + hi)
    return arc_length / (2.0 * theta)


def check_watch_circle_vs_cable(
    offset: float,
    cable_config: DynamicCableConfig,
    *,
    repo_root: Optional[Path] = None,
) -> WatchCircleResult:
    """Convenience wrapper: check a watch-circle ``offset`` vs ``cable_config``.

    Args:
        offset: Watch-circle radius / max horizontal platform offset (m).
        cable_config: Dynamic-cable suspended-span geometry + MBR limit.
        repo_root: Optional wiki-tree override for citation emission.

    Returns:
        WatchCircleResult (pass/fail + governing radius + slack margin).
    """
    return WatchCircleConstraint(
        watch_circle_radius=offset, cable=cable_config
    ).check(repo_root=repo_root)
