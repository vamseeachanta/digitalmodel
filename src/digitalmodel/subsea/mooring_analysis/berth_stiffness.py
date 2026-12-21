"""Stiffness and natural periods of a ship held at a berth by synthetic lines.

Use it to see what a change of line material does before any time-domain run. Three steps:

1. ``line_stiffness``: axial stiffness k = EA / L of a line of one rope, or of a main line and a tail in
   series, 1/k = L1/EA1 + L2/EA2. EA comes from ``aqwa/rope.csv`` (modulus x area, one secant value per rope,
   no load dependence). Where the maker gives no stretch the catalogue carries a modulus assumption; the result
   is then flagged ``ea_is_estimate``. ``load_rope(..., modulus_gpa=)`` replaces the modulus and flags it too.
2. ``berth_stiffness``: surge, sway and yaw stiffness of the line set, linearised about the pretensioned
   position, with optional fenders as one-sided springs.
3. ``natural_periods``: periods from the stiffness and a mass and added mass that the caller supplies.

Units: m, kN, kN/m, tonne (1 t = 1 kN s^2/m), s. Axes as in ``berth_pretension``: x along the berth, y toward
the berth, z up. Ship coordinates are in one frame with the ship at its design position; surge, sway and yaw
are taken at ``reference`` (plan point, default the origin).

Line model: a straight, weightless line from fairlead to bitt that pulls on the ship with tension
T = T0 + k dL. For a small ship motion d of the fairlead the force on the ship changes by

    dF = -[ k u u^T + (T0 / L) (I - u u^T) ] d

(u is the unit vector fairlead to bitt). The second term is the geometric stiffness of the pretension. Yaw
adds r . F0 for each line, where r is the fairlead position from the reference and F0 = T0 u, because the
pretension force turns with the fairlead. Not modelled: heave, roll and pitch, line weight and sag, friction
at the fairlead, fender friction and the change of the fender contact point with yaw.
"""

from __future__ import annotations

import csv
import math
from dataclasses import dataclass
from functools import lru_cache
from pathlib import Path
from typing import Sequence

import numpy as np
from scipy.linalg import eigh

Point = tuple[float, float, float]

_DATA = Path(__file__).resolve().parents[2] / "data" / "marine_engineering" / "aqwa"
_NO_STRETCH_PHRASE = "gives no stretch"


def _finite_positive(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be a finite positive number")
    return float(value)


# ------------------------------------------------------------------ rope catalogue


@dataclass(frozen=True)
class Rope:
    """One catalogue rope. ``ea_kn`` is modulus x area; ``ea_is_estimate`` marks an assumed modulus."""

    series: str
    diameter_mm: float
    material: str
    mbl_kn: float
    area_mm2: float
    modulus_gpa: float
    ea_kn: float
    source: str
    catalogue_status: str
    ea_is_estimate: bool
    ea_note: str

    @property
    def label(self) -> str:
        return f"{self.series} {self.diameter_mm:g} mm"


@lru_cache(maxsize=1)
def _catalogue() -> tuple[dict[str, str], ...]:
    with open(_DATA / "rope.csv", newline="", encoding="utf-8") as handle:
        return tuple(csv.DictReader(handle))


@lru_cache(maxsize=1)
def _sources_without_stretch() -> frozenset[str]:
    with open(_DATA / "sources.csv", newline="", encoding="utf-8") as handle:
        return frozenset(r["source"] for r in csv.DictReader(handle) if _NO_STRETCH_PHRASE in r["scope"])


def _rope_from_row(row: dict[str, str], modulus_gpa: float | None) -> Rope:
    area = float(row["area_mm2"])
    modulus = float(row["modulus_GPa"])
    no_stretch = row["source"] in _sources_without_stretch()
    if modulus_gpa is not None:
        modulus = _finite_positive("modulus_gpa", modulus_gpa)
        estimate, note = True, f"modulus assumption {modulus:g} GPa set by the caller"
    elif no_stretch:
        estimate = True
        note = f"maker gives no stretch; catalogue modulus assumption {modulus:g} GPa"
    else:
        estimate, note = False, f"catalogue modulus {modulus:g} GPa x area"
    return Rope(
        series=row["series"],
        diameter_mm=float(row["diameter_mm"]),
        material=row["material"],
        mbl_kn=float(row["mbl_kN"]),
        area_mm2=area,
        modulus_gpa=modulus,
        ea_kn=float(row["ea_kN"]) if modulus_gpa is None else modulus * area,
        source=row["source"],
        catalogue_status=row["status"],
        ea_is_estimate=estimate,
        ea_note=note,
    )


def load_rope(series: str, diameter_mm: float, *, modulus_gpa: float | None = None) -> Rope:
    """Rope of one series and nominal diameter from the catalogue.

    ``modulus_gpa`` replaces the catalogue modulus (EA = modulus x area) and flags the result as an estimate.
    """
    for row in _catalogue():
        if row["series"] == series and math.isclose(float(row["diameter_mm"]), float(diameter_mm)):
            return _rope_from_row(row, modulus_gpa)
    raise ValueError(f"{series} {diameter_mm:g} mm is not in the catalogue")


def nearest_rope_by_mbl(
    target_mbl_kn: float, *, material: str, series: str | None = None, modulus_gpa: float | None = None
) -> Rope:
    """Catalogue rope of ``material`` (and ``series``) whose breaking load is closest to the target, in kN."""
    target = _finite_positive("target_mbl_kn", target_mbl_kn)
    rows = [r for r in _catalogue() if r["material"] == material and (series is None or r["series"] == series)]
    if not rows:
        raise ValueError(f"no catalogue rope of material {material!r} and series {series!r}")
    best = min(rows, key=lambda r: (abs(float(r["mbl_kN"]) - target), float(r["diameter_mm"]), r["series"]))
    return _rope_from_row(best, modulus_gpa)


def smallest_rope_with_mbl(
    minimum_mbl_kn: float, *, material: str, series: str | None = None, modulus_gpa: float | None = None
) -> Rope:
    """Catalogue rope of ``material`` (and ``series``) with the lowest breaking load of at least the minimum, in kN.

    Use it to pick a tail that is stronger than its line.
    """
    minimum = _finite_positive("minimum_mbl_kn", minimum_mbl_kn)
    rows = [
        r
        for r in _catalogue()
        if r["material"] == material and (series is None or r["series"] == series) and float(r["mbl_kN"]) >= minimum
    ]
    if not rows:
        raise ValueError(f"no catalogue rope of material {material!r} reaches {minimum:g} kN")
    best = min(rows, key=lambda r: (float(r["mbl_kN"]), float(r["diameter_mm"]), r["series"]))
    return _rope_from_row(best, modulus_gpa)


# ------------------------------------------------------------------ one line


@dataclass(frozen=True)
class LineStiffness:
    """Axial stiffness of one line, with its main rope and optional tail."""

    k_kn_per_m: float
    main: Rope
    main_length_m: float
    tail: Rope | None
    tail_length_m: float
    ea_is_estimate: bool

    @property
    def total_length_m(self) -> float:
        return self.main_length_m + self.tail_length_m

    @property
    def equivalent_ea_kn(self) -> float:
        """EA of a single rope of the same total length and stiffness."""
        return self.k_kn_per_m * self.total_length_m

    @property
    def mbl_kn(self) -> float:
        """Weakest part of the line. Compare it with the ship design MBL; the tail should be stronger."""
        return min(self.main.mbl_kn, self.tail.mbl_kn) if self.tail else self.main.mbl_kn

    def pretension_kn(self, share_percent: float) -> float:
        """Tension at a percentage of the main rope breaking load."""
        if not math.isfinite(share_percent) or not 0 <= share_percent < 100:
            raise ValueError("share_percent must be from 0 to below 100")
        return share_percent / 100.0 * self.main.mbl_kn


def line_stiffness(
    main: Rope, main_length_m: float, tail: Rope | None = None, tail_length_m: float = 0.0
) -> LineStiffness:
    """k = EA / L of a main line, or of main line and tail in series: 1/k = L1/EA1 + L2/EA2."""
    main_length = _finite_positive("main line length", main_length_m)
    if (tail is None) != (tail_length_m == 0):
        raise ValueError("a tail needs both a rope and a tail length above zero")
    flexibility = main_length / main.ea_kn
    if tail is not None:
        flexibility += _finite_positive("tail length", tail_length_m) / tail.ea_kn
    return LineStiffness(
        k_kn_per_m=1.0 / flexibility,
        main=main,
        main_length_m=main_length,
        tail=tail,
        tail_length_m=float(tail_length_m),
        ea_is_estimate=main.ea_is_estimate or bool(tail and tail.ea_is_estimate),
    )


# ------------------------------------------------------------------ berth


@dataclass(frozen=True)
class StiffLine:
    """A line (or ``count`` lines that share both ends) with its stiffness and pretension at the design position."""

    name: str
    fairlead: Point
    bitt: Point
    stiffness_kn_per_m: float
    pretension_kn: float
    count: int = 1

    def __post_init__(self) -> None:
        if len(self.fairlead) != 3 or len(self.bitt) != 3 or not all(map(math.isfinite, (*self.fairlead, *self.bitt))):
            raise ValueError(f"{self.name}: ends need three finite coordinates")
        if not math.isfinite(self.stiffness_kn_per_m) or self.stiffness_kn_per_m <= 0:
            raise ValueError(f"{self.name}: stiffness must be a finite positive number")
        if not math.isfinite(self.pretension_kn) or self.pretension_kn < 0:
            raise ValueError(f"{self.name}: pretension must be finite and not negative")
        if isinstance(self.count, bool) or not isinstance(self.count, int) or self.count < 1:
            raise ValueError(f"{self.name}: count must be a whole number of at least 1")
        if math.dist(self.fairlead, self.bitt) == 0:
            raise ValueError(f"{self.name}: fairlead and bitt are the same point")

    @property
    def length_m(self) -> float:
        return math.dist(self.fairlead, self.bitt)

    @property
    def direction(self) -> np.ndarray:
        """Unit vector from the fairlead to the bitt: the pull of the line on the ship."""
        v = np.subtract(self.bitt, self.fairlead)
        return v / np.linalg.norm(v)


@dataclass(frozen=True)
class Fender:
    """A fender at ``x_m`` along the berth as a one-sided spring in sway.

    It adds stiffness only while in contact, which is ``compression_m > 0`` at the design position.
    """

    x_m: float
    stiffness_kn_per_m: float
    compression_m: float = 0.0

    def __post_init__(self) -> None:
        if not math.isfinite(self.x_m) or not math.isfinite(self.compression_m) or self.compression_m < 0:
            raise ValueError("fender position and compression must be finite, compression not negative")
        _finite_positive("fender stiffness", self.stiffness_kn_per_m)

    @property
    def engaged(self) -> bool:
        return self.compression_m > 0


@dataclass(frozen=True)
class BerthStiffness:
    """Stiffness matrix for (surge, sway, yaw) in kN/m, kN/rad and kNm/rad."""

    matrix: np.ndarray
    fenders_engaged: tuple[bool, ...]

    @property
    def surge(self) -> float:
        return float(self.matrix[0, 0])

    @property
    def sway(self) -> float:
        return float(self.matrix[1, 1])

    @property
    def yaw(self) -> float:
        return float(self.matrix[2, 2])


def berth_stiffness(
    lines: Sequence[StiffLine],
    fenders: Sequence[Fender] = (),
    reference: tuple[float, float] = (0.0, 0.0),
) -> BerthStiffness:
    """Surge, sway and yaw stiffness of the line set about the pretensioned design position."""
    lines = list(lines)
    if not lines:
        raise ValueError("at least one line is needed")
    if len({ln.name for ln in lines}) != len(lines):
        raise ValueError("line names must be unique")
    if len(reference) != 2 or not all(map(math.isfinite, reference)):
        raise ValueError("reference must be two finite plan coordinates")
    k = np.zeros((3, 3))
    for ln in lines:
        u = ln.direction
        up = u[:2]
        n = ln.count
        k_force = ln.stiffness_kn_per_m * np.outer(up, up) + (ln.pretension_kn / ln.length_m) * (
            np.eye(2) - np.outer(up, up)
        )
        rx = ln.fairlead[0] - reference[0]
        ry = ln.fairlead[1] - reference[1]
        # Fairlead displacement for (surge, sway, yaw): d = J q.
        jac = np.array([[1.0, 0.0, -ry], [0.0, 1.0, rx]])
        k += n * jac.T @ k_force @ jac
        k[2, 2] += n * ln.pretension_kn * (rx * up[0] + ry * up[1])
    engaged = []
    for f in fenders:
        engaged.append(f.engaged)
        if f.engaged:
            arm = f.x_m - reference[0]
            k[1, 1] += f.stiffness_kn_per_m
            k[1, 2] += f.stiffness_kn_per_m * arm
            k[2, 1] += f.stiffness_kn_per_m * arm
            k[2, 2] += f.stiffness_kn_per_m * arm * arm
    return BerthStiffness(matrix=k, fenders_engaged=tuple(engaged))


# ------------------------------------------------------------------ natural periods


@dataclass(frozen=True)
class ShipMass:
    """Mass, yaw inertia and added mass of the ship, all supplied by the caller.

    Tonnes and t m^2. The ship mass is the same in surge and sway; added mass is set per motion.
    """

    mass_t: float
    added_mass_surge_t: float
    added_mass_sway_t: float
    yaw_inertia_tm2: float
    added_yaw_inertia_tm2: float


@dataclass(frozen=True)
class NaturalPeriods:
    """Periods in s. ``*_s`` use the diagonal terms only; ``coupled_s`` solves the 3 x 3 eigenproblem.

    A motion with no restoring stiffness has an infinite period. ``coupled_s`` is sorted from shortest.
    """

    surge_s: float
    sway_s: float
    yaw_s: float
    coupled_s: tuple[float, ...]


def _period(stiffness: float, mass: float) -> float:
    return 2 * math.pi * math.sqrt(mass / stiffness) if stiffness > 0 else math.inf


def natural_periods(stiffness: BerthStiffness, ship: ShipMass) -> NaturalPeriods:
    """T = 2 pi sqrt(M / K) per motion, and the coupled periods of the full 3 x 3 system."""
    values = (
        ship.mass_t,
        ship.added_mass_surge_t,
        ship.added_mass_sway_t,
        ship.yaw_inertia_tm2,
        ship.added_yaw_inertia_tm2,
    )
    if not all(map(math.isfinite, values)):
        raise ValueError("mass and added mass must be finite")
    if ship.mass_t <= 0 or ship.yaw_inertia_tm2 <= 0:
        raise ValueError("mass and yaw inertia must be positive")
    if min(ship.added_mass_surge_t, ship.added_mass_sway_t, ship.added_yaw_inertia_tm2) < 0:
        raise ValueError("added mass must not be negative")
    m = np.diag(
        [
            ship.mass_t + ship.added_mass_surge_t,
            ship.mass_t + ship.added_mass_sway_t,
            ship.yaw_inertia_tm2 + ship.added_yaw_inertia_tm2,
        ]
    )
    k = stiffness.matrix
    w2 = eigh(k, m, eigvals_only=True)
    coupled = sorted(2 * math.pi / math.sqrt(w) if w > 1e-9 * max(w2.max(), 1e-300) else math.inf for w in w2)
    return NaturalPeriods(
        surge_s=_period(k[0, 0], m[0, 0]),
        sway_s=_period(k[1, 1], m[1, 1]),
        yaw_s=_period(k[2, 2], m[2, 2]),
        coupled_s=tuple(coupled),
    )
