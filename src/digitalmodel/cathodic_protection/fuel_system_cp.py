"""Impressed current CP design for data center generator fuel piping systems.

Extends API RP 1632 galvanic anode calculations to impressed current systems,
sizing ground beds and rectifiers for buried fuel supply and return piping.

Protection verification
-----------------------
This module sizes the system; it does not predict whether the pipe is
protected. The former ``check_protection`` (``-0.55 - I*R`` compared with
-0.85 V CSE) was not a polarisation model and was deleted (issue #2247,
blocker B11). Verify protection from measured, IR-free potentials with
:mod:`digitalmodel.cathodic_protection.cp_survey`
(``check_potential_criteria``, ``analyze_cis_survey``), i.e. by survey
against the NACE SP0169 section 6 criteria.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from enum import Enum

from digitalmodel.cathodic_protection.api_rp_1632 import (
    CURRENT_DENSITY_BARE,
    anode_resistance_vertical_rod,
)
from digitalmodel.common import validate as _v


class CoatingType(Enum):
    """Pipe coating classification."""

    BARE = "bare"
    FBE = "fbe"
    POLYETHYLENE = "polyethylene"
    COAL_TAR = "coal_tar"


COATING_BREAKDOWN_FACTOR: dict[CoatingType, float] = {
    CoatingType.BARE: 1.0,
    CoatingType.FBE: 0.02,
    CoatingType.POLYETHYLENE: 0.01,
    CoatingType.COAL_TAR: 0.05,
}


@dataclass
class FuelPipeSegment:
    """A single buried fuel pipe segment."""

    segment_id: str
    length_m: float
    outer_diameter_m: float
    coating_type: CoatingType
    soil_resistivity_ohm_m: float
    burial_depth_m: float = 0.9

    def __post_init__(self) -> None:
        _v.positive("length_m", self.length_m)
        _v.positive("outer_diameter_m", self.outer_diameter_m)
        _v.positive("soil_resistivity_ohm_m", self.soil_resistivity_ohm_m)
        self.coating_type = CoatingType(self.coating_type)


@dataclass
class ImpressedCurrentGroundBed:
    """Impressed current ground bed design output."""

    anode_type: str
    anode_length_m: float
    anode_diameter_m: float
    anode_count: int
    anode_spacing_m: float
    ground_bed_resistance_ohm: float


@dataclass
class RectifierOutput:
    """Rectifier sizing output."""

    dc_voltage_v: float
    dc_current_a: float
    power_w: float


def pipe_surface_area(segment: FuelPipeSegment) -> float:
    """External surface area of a pipe segment [m^2]."""
    return math.pi * segment.outer_diameter_m * segment.length_m


def effective_bare_area(segment: FuelPipeSegment, years: int = 20) -> float:
    """Effective bare area accounting for coating breakdown over time [m^2].

    Breakdown factor increases linearly: f_final = f_initial + 0.01 * years,
    capped at 1.0.
    """
    if not _v.non_negative("years", years).is_integer():
        raise ValueError("years must be an integer")
    f_initial = COATING_BREAKDOWN_FACTOR[segment.coating_type]
    f_final = min(f_initial + 0.01 * years, 1.0)
    return pipe_surface_area(segment) * f_final


def current_demand_segment(
    segment: FuelPipeSegment, years: int = 20
) -> float:
    """Protection current required for a single segment [A].

    Uses bare-steel current density from API RP 1632 applied to effective
    bare area.
    """
    bare_area = effective_bare_area(segment, years)
    return bare_area * CURRENT_DENSITY_BARE / 1000.0


def total_current_demand(
    segments: list[FuelPipeSegment], years: int = 20
) -> float:
    """Total protection current for all pipe segments [A]."""
    return sum(current_demand_segment(s, years) for s in segments)


def design_ground_bed(
    total_current_a: float,
    soil_resistivity_ohm_m: float,
    anode_length_m: float = 1.5,
    anode_diameter_m: float = 0.075,
) -> ImpressedCurrentGroundBed:
    """Size an impressed current ground bed using high-silicon cast iron anodes.

    Anode count keeps each anode's output at or below 2 A, a sizing
    assumption (its manufacturer basis is not verified here). The anodes stand vertically in a line at spacing
    S = max(3 m, 3 L). One anode uses the Dwight single-rod equation (via
    api_rp_1632). Two or more use Sunde's equation for N vertical rods in a
    line, which accounts for mutual interference through the spacing::

        R = rho / (2 pi N L) * [ln(8 L / d) - 1 + (2 L / S) ln(0.656 N)]

    Source: Peabody, *Control of Pipeline Corrosion*, 2nd ed., NACE 2001,
    Ch. 7 (Ground Bed Design), p. 134, Eq. (2), where it is written in feet,
    ohm-cm and common logs. The SI natural-log form above, and the use of the
    single-rod equation for one anode, follow SRNL-STI-2026-00371 Rev. 0,
    p. 10, Eq. (1), for the anode resistance R2. At N = 1 the multi-rod form would fall below the single
    rod, since ln(0.656) < 0.

    Issue #5790: this replaces an unsourced 0.8 utilisation divisor on the
    parallel Dwight resistance.
    """
    _v.positive("soil_resistivity_ohm_m", soil_resistivity_ohm_m)
    _v.non_negative("total_current_a", total_current_a)
    _v.positive("anode_length_m", anode_length_m)
    _v.positive("anode_diameter_m", anode_diameter_m)
    if anode_length_m <= anode_diameter_m:
        raise ValueError("anode_length_m must exceed anode_diameter_m")
    max_current_per_anode = 2.0
    n_anodes = max(1, math.ceil(total_current_a / max_current_per_anode))
    anode_spacing = max(3.0, anode_length_m * 3.0)

    if n_anodes == 1:
        r_ground_bed = anode_resistance_vertical_rod(
            soil_resistivity_ohm_m, anode_length_m, anode_diameter_m
        )
    else:
        r_ground_bed = (
            soil_resistivity_ohm_m
            / (2.0 * math.pi * n_anodes * anode_length_m)
            * (
                math.log(8.0 * anode_length_m / anode_diameter_m)
                - 1.0
                + (2.0 * anode_length_m / anode_spacing)
                * math.log(0.656 * n_anodes)
            )
        )

    return ImpressedCurrentGroundBed(
        anode_type="high_silicon_cast_iron",
        anode_length_m=anode_length_m,
        anode_diameter_m=anode_diameter_m,
        anode_count=n_anodes,
        anode_spacing_m=anode_spacing,
        ground_bed_resistance_ohm=r_ground_bed,
    )


def design_rectifier(
    total_current_a: float,
    ground_bed: ImpressedCurrentGroundBed,
    structure_resistance_ohm: float = 0.5,
    cable_resistance_ohm: float = 0.2,
) -> RectifierOutput:
    """Size the rectifier for the impressed current system.

    Voltage = I * (R_groundbed + R_structure + R_cable), with 20% safety margin.
    """
    # #6299: refuse NaN as design_ground_bed already does.
    _v.non_negative("total_current_a", total_current_a)
    _v.non_negative("structure_resistance_ohm", structure_resistance_ohm)
    _v.non_negative("cable_resistance_ohm", cable_resistance_ohm)
    _v.positive("ground_bed_resistance_ohm", ground_bed.ground_bed_resistance_ohm)
    total_resistance = (
        ground_bed.ground_bed_resistance_ohm
        + structure_resistance_ohm
        + cable_resistance_ohm
    )
    voltage = total_current_a * total_resistance * 1.2  # 20% margin
    power = voltage * total_current_a

    return RectifierOutput(
        dc_voltage_v=voltage,
        dc_current_a=total_current_a,
        power_w=power,
    )
