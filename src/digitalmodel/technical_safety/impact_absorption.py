"""Energy absorbed by local denting of a tubular and by a boat-landing fender.

Local denting (#3840, first slice), DNV-RP-C204 *Design against accidental
loads* (October 2010, public), Section 3.6, Equation (3.6), page 14::

    R / R_c = k * c1 * (w_d / D)^c2
    R_c     = f_y * t^2 / 4 * sqrt(D / t)
    c1      = 22 + 1.2 * B / D
    c2      = 1.925 / (3.5 + B / D)
    k       = 1.0                          for N_Sd / N_Rd <= 0.2
            = 1.0 - 2 (N_Sd / N_Rd - 0.2)  for 0.2 < N_Sd / N_Rd < 0.6
            = 0                            for N_Sd / N_Rd >= 0.6

B is the width of the contact area, w_d the dent depth. The dent energy is the
closed-form integral of R over w_d::

    E_d(w_d) = k c1 R_c D (w_d / D)^(c2 + 1) / (c2 + 1)

The range is that of the plotted resistance curve, Figure 3-8: ``0 <= B/D <= 2``
and ``0 <= w_d/D <= 0.5``. Inputs outside it are refused rather than
extrapolated. Section 3.6 also states that the denting contribution to energy
dissipation is small for brace members in typical jackets and should be
neglected. The inverse :func:`dent_depth_for_energy` assumes the whole energy
goes into denting, so it gives an upper bound on the dent, not an energy share
between the vessel and the installation.

:func:`residual_axial_after_impact` passes the dent depth into the Cho (1987)
residual axial screen, :mod:`digitalmodel.structural.jacket_topside.dented_axial_screen`.
Cho normalises by the mid-wall diameter D - t; Eq. (3.6) is taken here with D
as the outer diameter. That reading is assumed, not established: the publisher
copy (read 26 Dec 2026) defines D in Sec. 1.6 Symbols, page 8, only as the
diameter of circular sections, and Sec. 3.6 does not say outer or mid-wall.
Every dent result carries ``diameter_status`` and ``diameter_basis``. The
hand-off converts w_d/D to w_d/(D - t) and D/t to (D - t)/t.

The curve constants are keyed by edition in :data:`DENT_CURVES`; an edition not
held there is refused. This is a screening calculation; no structural
acceptance is implied.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from types import MappingProxyType
from typing import Mapping, Sequence

from digitalmodel.structural.jacket_topside.dented_axial_screen import (
    DentedAxialInput,
    DentedAxialResult,
    screen_dented_axial,
)


@dataclass(frozen=True)
class DentCurve:
    """Constants of the local-denting resistance curve for one edition."""

    edition: str
    citation: str
    c1_base: float
    c1_slope: float
    c2_numerator: float
    c2_offset: float
    b_over_d_max: float
    dent_ratio_max: float
    diameter_reading: str
    diameter_status: str
    diameter_locator: str

    @property
    def diameter_basis(self) -> str:
        return (f"D read as the {self.diameter_reading} diameter "
                f"({self.diameter_status}); {self.diameter_locator}")


DENT_CURVES: Mapping[str, DentCurve] = MappingProxyType({
    "DNV-RP-C204:2010-10": DentCurve(
        edition="DNV-RP-C204:2010-10",
        citation=(
            "DNV-RP-C204 (October 2010), Sec. 3.6, Eq. (3.6) and Figure 3-8, "
            "page 14"
        ),
        c1_base=22.0,
        c1_slope=1.2,
        c2_numerator=1.925,
        c2_offset=3.5,
        b_over_d_max=2.0,
        dent_ratio_max=0.5,
        diameter_reading="outer",
        diameter_status="assumed",
        diameter_locator=(
            "DNV-RP-C204 (October 2010) Sec. 1.6 Symbols, page 8, defines D "
            "only as the diameter of circular sections; Sec. 3.6 does not "
            "say outer or mid-wall"
        ),
    ),
})
DEFAULT_EDITION = "DNV-RP-C204:2010-10"


def _finite(name: str, value: float, *, positive: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number, got {value!r}")
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if positive and value <= 0.0:
        raise ValueError(f"{name} must be > 0, got {value!r}")
    if value < 0.0:
        raise ValueError(f"{name} must be >= 0, got {value!r}")
    return value


@dataclass(frozen=True)
class TubularDentInput:
    """Struck tubular, SI units.

    diameter_m, wall_thickness_m, yield_strength_pa: D, t, f_y.
    contact_width_m: B, width of the contact area. Section 3.6 proposes
        B = D (B/D = 1) for a stern corner or bow against a brace when no
        better estimate exists; the caller must state it.
    axial_utilisation: N_Sd / N_Rd, design axial compression over design
        axial compressive resistance (0 for no compression).
    edition: key into :data:`DENT_CURVES`.
    """

    diameter_m: float
    wall_thickness_m: float
    yield_strength_pa: float
    contact_width_m: float
    axial_utilisation: float = 0.0
    edition: str = DEFAULT_EDITION

    def __post_init__(self) -> None:
        d = _finite("diameter_m", self.diameter_m, positive=True)
        t = _finite("wall_thickness_m", self.wall_thickness_m, positive=True)
        _finite("yield_strength_pa", self.yield_strength_pa, positive=True)
        _finite("contact_width_m", self.contact_width_m)
        _finite("axial_utilisation", self.axial_utilisation)
        if t >= d / 2.0:
            raise ValueError("wall_thickness_m must be less than diameter_m / 2")
        curve = self.curve
        if self.contact_width_m / d > curve.b_over_d_max:
            raise ValueError(
                f"B/D={self.contact_width_m / d:.4g} is outside the plotted "
                f"range 0 <= B/D <= {curve.b_over_d_max:g} ({curve.citation})"
            )

    @property
    def curve(self) -> DentCurve:
        if self.edition not in DENT_CURVES:
            raise ValueError(
                f"edition {self.edition!r} has no cited dent curve; "
                f"held: {sorted(DENT_CURVES)}"
            )
        return DENT_CURVES[self.edition]

    @property
    def b_over_d(self) -> float:
        return self.contact_width_m / self.diameter_m

    @property
    def c1(self) -> float:
        return self.curve.c1_base + self.curve.c1_slope * self.b_over_d

    @property
    def c2(self) -> float:
        return self.curve.c2_numerator / (self.curve.c2_offset + self.b_over_d)

    @property
    def k(self) -> float:
        n = self.axial_utilisation
        if n <= 0.2:
            return 1.0
        if n < 0.6:
            return 1.0 - 2.0 * (n - 0.2)
        return 0.0

    @property
    def characteristic_resistance_n(self) -> float:
        """R_c = f_y t^2 / 4 sqrt(D / t) [N]."""
        d, t = self.diameter_m, self.wall_thickness_m
        return self.yield_strength_pa * t**2 / 4.0 * math.sqrt(d / t)


def _check_dent(inp: TubularDentInput, dent_depth_m: float) -> float:
    w = _finite("dent_depth_m", dent_depth_m)
    limit = inp.curve.dent_ratio_max
    if w / inp.diameter_m > limit:
        raise ValueError(
            f"w_d/D={w / inp.diameter_m:.4g} is outside the plotted range "
            f"0 <= w_d/D <= {limit:g} ({inp.curve.citation})"
        )
    return w


def dent_resistance_n(inp: TubularDentInput, dent_depth_m: float) -> float:
    """Denting resistance R [N] at dent depth w_d [m], Eq. (3.6)."""
    w = _check_dent(inp, dent_depth_m)
    return inp.characteristic_resistance_n * inp.k * inp.c1 * (
        w / inp.diameter_m
    ) ** inp.c2


def dent_energy_j(inp: TubularDentInput, dent_depth_m: float) -> float:
    """Energy [J] absorbed by denting to w_d [m]: integral of Eq. (3.6)."""
    w = _check_dent(inp, dent_depth_m)
    p = inp.c2 + 1.0
    return (
        inp.k * inp.c1 * inp.characteristic_resistance_n * inp.diameter_m
        * (w / inp.diameter_m) ** p / p
    )


@dataclass(frozen=True)
class DentForEnergyResult:
    dent_depth_m: float
    dent_depth_ratio: float  # w_d / D (outer); Cho uses w_d / (D - t)
    resistance_n: float
    energy_j: float
    citation: str
    diameter_status: str
    diameter_basis: str
    note: str = (
        "All energy assigned to local denting: an upper bound on the dent. "
        "DNV-RP-C204 Sec. 3.6 says denting is small for typical jacket braces."
    )


def dent_depth_for_energy(
    inp: TubularDentInput, energy_j: float,
) -> DentForEnergyResult:
    """Dent depth at which the dent energy equals ``energy_j`` [J].

    Refuses k = 0 (N_Sd/N_Rd >= 0.6, no denting resistance) and an energy
    beyond the curve at w_d/D = 0.5.
    """
    e = _finite("energy_j", energy_j)
    if inp.k == 0.0:
        raise ValueError(
            "k = 0 for N_Sd/N_Rd >= 0.6: the curve gives no denting "
            "resistance, so no dent depth absorbs the energy"
        )
    p = inp.c2 + 1.0
    scale = inp.k * inp.c1 * inp.characteristic_resistance_n * inp.diameter_m / p
    limit = inp.curve.dent_ratio_max
    capacity = dent_energy_j(inp, limit * inp.diameter_m)
    if e > capacity + math.ulp(capacity):
        raise ValueError(
            f"energy {e:.6g} J exceeds the dent energy {capacity:.6g} J at "
            f"w_d/D={inp.curve.dent_ratio_max:g}, the end of the plotted "
            f"curve ({inp.curve.citation})"
        )
    ratio = limit if e >= capacity else min(limit, (e / scale) ** (1.0 / p))
    w = ratio * inp.diameter_m
    return DentForEnergyResult(
        dent_depth_m=w,
        dent_depth_ratio=ratio,
        resistance_n=dent_resistance_n(inp, w),
        energy_j=e,
        citation=inp.curve.citation,
        diameter_status=inp.curve.diameter_status,
        diameter_basis=inp.curve.diameter_basis,
    )


@dataclass(frozen=True)
class ImpactResidualAxialResult:
    """Dent from impact energy and the Cho (1987) residual axial screen."""

    dent: DentForEnergyResult
    axial_input: DentedAxialInput
    axial: DentedAxialResult


def residual_axial_after_impact(
    inp: TubularDentInput,
    energy_j: float,
    *,
    reduced_slenderness: float,
    neutral_axis_bow_ratio: float,
    elastic_to_yield_ratio: float,
    axial_demand_ratio: float,
    simply_supported: bool,
    sharp_midspan_dent: bool,
    bow_at_plastic_neutral_axis: bool,
    has_applied_bending: bool,
    has_hydrostatic_pressure: bool,
) -> ImpactResidualAxialResult:
    """Impact energy [J] -> dent depth -> Cho (1987) residual axial capacity.

    The dent is the upper bound of :func:`dent_depth_for_energy` (all energy
    into denting). The remaining arguments are those of
    :class:`DentedAxialInput`; axial_demand_ratio is axial stress over yield
    stress, not the N_Sd/N_Rd of ``inp.axial_utilisation``. A dent outside
    the Cho study envelope returns ``outside_applicability`` with no capacity.
    """
    if not isinstance(inp, TubularDentInput):
        raise TypeError("inp must be TubularDentInput")
    dent = dent_depth_for_energy(inp, energy_j)
    midwall = inp.diameter_m - inp.wall_thickness_m
    axial_input = DentedAxialInput(
        midwall_diameter_to_thickness=midwall / inp.wall_thickness_m,
        reduced_slenderness=reduced_slenderness,
        dent_depth_ratio=dent.dent_depth_m / midwall,
        neutral_axis_bow_ratio=neutral_axis_bow_ratio,
        elastic_to_yield_ratio=elastic_to_yield_ratio,
        axial_demand_ratio=axial_demand_ratio,
        simply_supported=simply_supported,
        sharp_midspan_dent=sharp_midspan_dent,
        bow_at_plastic_neutral_axis=bow_at_plastic_neutral_axis,
        has_applied_bending=has_applied_bending,
        has_hydrostatic_pressure=has_hydrostatic_pressure,
    )
    return ImpactResidualAxialResult(
        dent=dent, axial_input=axial_input, axial=screen_dented_axial(axial_input),
    )


@dataclass(frozen=True)
class FenderResult:
    deflection_m: float
    reaction_n: float
    energy_j: float
    capacity_j: float


def fender_response(
    deflection_m: Sequence[float],
    force_n: Sequence[float],
    energy_j: float,
) -> FenderResult:
    """Deflection and reaction at which a boat landing or fender absorbs E.

    The caller supplies the tabulated force-deflection curve (from the
    fender maker or a structural analysis), starting at (0, 0), with
    deflection strictly increasing and force non-negative. The curve is
    linear between points; energy is its trapezoidal integral. An energy
    above the area under the whole curve is refused (the fender bottoms
    out), with the capacity in the message.
    """
    x = [_finite("deflection_m", v) for v in deflection_m]
    f = [_finite("force_n", v) for v in force_n]
    e = _finite("energy_j", energy_j)
    if len(x) != len(f) or len(x) < 2:
        raise ValueError("deflection_m and force_n need equal length >= 2")
    if x[0] != 0.0 or f[0] != 0.0:
        raise ValueError("the curve must start at (0, 0)")
    if any(b <= a for a, b in zip(x, x[1:])):
        raise ValueError("deflection_m must be strictly increasing")
    cumulative = 0.0
    for i in range(1, len(x)):
        dx = x[i] - x[i - 1]
        seg = 0.5 * (f[i - 1] + f[i]) * dx
        end = cumulative + seg
        # Avoid a spurious overload or residual reaction at the last vertex.
        if i == len(x) - 1 and seg > 0 and abs(end - e) <= math.ulp(end):
            return FenderResult(deflection_m=x[i], reaction_n=f[i], energy_j=e, capacity_j=end)
        if end >= e:
            # Solve 0.5 * (2 f0 + s u) u = e_rem on this segment, s = slope.
            # The root is u = 2 e_rem / (f0 + sqrt(f0^2 + 2 s e_rem)): this
            # form has no cancellation on a near-flat segment (#7117 F1), and
            # covers s = 0. The discriminant is f1^2 >= 0 at e_rem = seg, so a
            # rounding residue below zero is clipped (#7117 F2).
            e_rem = max(e - cumulative, 0.0)
            f0, s = f[i - 1], (f[i] - f[i - 1]) / dx
            denominator = f0 + math.sqrt(max(f0 * f0 + 2.0 * s * e_rem, 0.0))
            u = 2.0 * e_rem / denominator if e_rem > 0.0 else 0.0
            u = min(u, dx)
            capacity = cumulative + sum(
                0.5 * (f[j - 1] + f[j]) * (x[j] - x[j - 1])
                for j in range(i, len(x))
            )
            return FenderResult(
                deflection_m=x[i - 1] + u,
                reaction_n=f0 + s * u,
                energy_j=e,
                capacity_j=capacity,
            )
        cumulative += seg
    raise ValueError(
        f"energy {e:.6g} J exceeds the curve capacity {cumulative:.6g} J: "
        "the fender bottoms out"
    )
