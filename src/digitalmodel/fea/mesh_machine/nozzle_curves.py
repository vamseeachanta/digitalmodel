"""Step 10: pressure utilization curves for six public NPS rows on one shell.

Each size runs the step 8 quarter-nozzle ladder natively at the highest
pressure, then the finest mesh at the other pressures. The curve is the
Tresca stress intensity of the linearised membrane and membrane+bending
tensors at the plan's three SCLs (far, crown, junction), divided by a stated
allowable input. No code limit or stress category is assigned (M01, M05 open).
"""

from dataclasses import dataclass, field, replace
from math import isfinite
from pathlib import Path
from typing import ClassVar

import numpy as np

from digitalmodel.common.validate import positive
from digitalmodel.solvers.calculix.stress_linearization import equivalent

from .catalog import PublicDimensions
from .components.nozzle import QuarterNozzle, Vessel
from .nozzle_study import _LADDER, PressureLevel, _solve, run_pressure_study
from .schema import Allowable, EvidenceStatus, Pressure

SHELL = Vessel()  # inside diameter 1000 mm, wall 10.000 mm, the step 8 shell
PRESSURES_MPA = (0.5, 1.0, 1.5, 2.0)
LINEARITY_PCT = 0.5
YOUNGS_MPA, POISSON = 200000.0, 0.3  # as written by solvers.calculix.nozzle

NOT_ASSESSED = (
    "external nozzle loads (pressure only, quarter symmetry)",
    "nozzle neck SCL and the reinforcement zone outside the three SCLs",
    "corroded or minimum-tolerance walls (nominal walls used)",
    "stress category and code allowables (owner decisions M01, M05 open)",
    "peak, fatigue, plastic collapse, local failure and buckling",
    "other shell diameters, shell walls, materials or temperatures",
    "pressures outside the natively run range (no extrapolation)",
)


def nozzle_vessel(row: PublicDimensions) -> Vessel:
    """Set-in nozzle with the row's nominal bore and wall on the fixed shell."""
    return replace(SHELL, nozzle_diameter=row.nominal_id_mm, tn=row.nominal_wall_mm)


def _tresca(tensors) -> np.ndarray:
    return np.asarray(equivalent(np.atleast_2d(tensors))[1], float)


@dataclass(frozen=True)
class StationResponse:
    """Signed local tensors (axial, hoop, through-wall order) in MPa."""

    station: str
    membrane: np.ndarray
    faces: np.ndarray  # membrane+bending at inner, outer face

    def __post_init__(self):
        object.__setattr__(self, "membrane", np.asarray(self.membrane, float))
        object.__setattr__(self, "faces", np.asarray(self.faces, float))
        if self.station not in SizeResult.STATIONS:
            raise ValueError(f"Unknown SCL {self.station!r}")
        if self.membrane.shape != (6,) or self.faces.shape != (2, 6):
            raise ValueError("Supply one membrane tensor and two face tensors")
        if not (np.isfinite(self.membrane).all() and np.isfinite(self.faces).all()):
            raise ValueError("Non-finite stress")

    @property
    def membrane_si(self) -> float:
        return float(_tresca(self.membrane)[0])

    @property
    def combined_si(self) -> float:
        return float(_tresca(self.faces).max())

    @classmethod
    def from_level(cls, level: PressureLevel, name: str) -> "StationResponse":
        line = getattr(level, name).line
        return cls(name, line.membrane, line.membrane_bending[[0, -1]])


@dataclass(frozen=True)
class NativePoint:
    pressure_mpa: float
    stations: tuple[StationResponse, ...]

    def __post_init__(self):
        object.__setattr__(self, "pressure_mpa", positive("pressure_mpa", self.pressure_mpa))
        if tuple(s.station for s in self.stations) != SizeResult.STATIONS:
            raise ValueError("Supply the three SCLs in plan order")


def linearity_pct(points) -> float:
    """Worst relative change in intensity or signed tensor per unit pressure."""
    points = sorted(points, key=lambda pt: pt.pressure_mpa)
    if len({pt.pressure_mpa for pt in points}) < 2:
        return float("inf")
    top = points[-1]

    def per_mpa(pt):
        for station in pt.stations:
            yield np.array([station.membrane_si]) / pt.pressure_mpa
            yield np.array([station.combined_si]) / pt.pressure_mpa
            for tensor in (station.membrane, *station.faces):
                yield tensor / pt.pressure_mpa

    reference = list(per_mpa(top))
    worst = 0.0
    for pt in points[:-1]:
        for value, ref in zip(per_mpa(pt), reference, strict=True):
            scale = np.max(np.abs(ref))
            delta = np.max(np.abs(value - ref))
            if scale == 0:
                if delta != 0:
                    return float("inf")
            else:
                worst = max(worst, float(delta / scale))
    return 100 * worst


@dataclass(frozen=True)
class SizeResult:
    """Native evidence for one size. Unqualified sizes remain visible."""

    STATIONS: ClassVar[tuple[str, ...]] = ("far", "crown", "junction")

    row: PublicDimensions
    study_status: str
    points: tuple[NativePoint, ...]
    diagnostics: dict = field(default_factory=dict)

    @property
    def valid_range_mpa(self) -> tuple[float, float]:
        p = [pt.pressure_mpa for pt in self.points]
        return (min(p), max(p))

    @property
    def balanced(self) -> bool:
        """True only for an explicit Boolean True balance result.

        Missing evidence, None and text such as "false" or "true" do not
        establish pressure equilibrium.
        """
        value = self.diagnostics.get("balanced") if isinstance(self.diagnostics, dict) else None
        return isinstance(value, (bool, np.bool_)) and bool(value)

    @property
    def status(self) -> str:
        if (
            self.study_status == EvidenceStatus.REFERENCE_MATCH
            and self.balanced
            and linearity_pct(self.points) <= LINEARITY_PCT
        ):
            return EvidenceStatus.REFERENCE_MATCH
        return EvidenceStatus.NOT_ESTABLISHED

    @property
    def validity(self) -> dict:
        v = nozzle_vessel(self.row)
        return {
            "pressure_mpa": list(self.valid_range_mpa),
            "shell_inside_diameter_mm": v.diameter,
            "shell_wall_mm": v.t,
            "shell_half_length_mm": v.half_length,
            "nozzle_projection_mm": v.projection,
            "nozzle_od_to_shell_id": self.row.od_mm / v.diameter,
            "material": f"linear elastic, E {YOUNGS_MPA:g} MPa, nu {POISSON:g}",
            "not_assessed": list(NOT_ASSESSED),
        }

    def to_dict(self) -> dict:
        deviation = linearity_pct(self.points)
        return {
            "row": self.row.model_dump(),
            "nominal_id_mm": self.row.nominal_id_mm,
            "study_status": str(self.study_status),
            "status": str(self.status),
            "linearity_pct": deviation if isfinite(deviation) else None,
            "diagnostics": self.diagnostics,
            "validity": self.validity if self.points else None,
            "points": [
                {
                    "pressure_mpa": pt.pressure_mpa,
                    "stations": {
                        s.station: {
                            "membrane": s.membrane.tolist(),
                            "faces": s.faces.tolist(),
                            "membrane_si_mpa": s.membrane_si,
                            "combined_si_mpa": s.combined_si,
                        }
                        for s in pt.stations
                    },
                }
                for pt in self.points
            ],
        }

    @classmethod
    def from_dict(cls, data: dict) -> "SizeResult":
        return cls(
            PublicDimensions(**data["row"]),
            data["study_status"],
            tuple(
                NativePoint(
                    pt["pressure_mpa"],
                    tuple(
                        StationResponse(name, s["membrane"], s["faces"])
                        for name, s in pt["stations"].items()
                    ),
                )
                for pt in data["points"]
            ),
            data["diagnostics"],
        )


@dataclass(frozen=True)
class UtilizationCurve:
    """Stress intensity ratio against a stated allowable, inside the run range."""

    size: SizeResult
    allowable: Allowable
    check_linearity: bool = True

    def __post_init__(self):
        if not isinstance(self.allowable, Allowable):
            raise ValueError("Supply a stated allowable with provenance")
        if self.size.study_status != EvidenceStatus.REFERENCE_MATCH:
            raise ValueError("Mesh study not established; no curve")
        if not self.size.balanced:
            raise ValueError("Pressure equilibrium not established")
        if len({pt.pressure_mpa for pt in self.size.points}) < 2:
            raise ValueError("Need at least two native pressures")
        if self.check_linearity and self.size.status != EvidenceStatus.REFERENCE_MATCH:
            raise ValueError("Native responses are not linear in pressure")

    @property
    def valid_range_mpa(self) -> tuple[float, float]:
        return self.size.valid_range_mpa

    def at(self, pressure_mpa: float) -> dict[str, tuple[float, float]]:
        """(membrane, membrane+bending) ratio per SCL; signed tensors interpolate."""
        low, high = self.valid_range_mpa
        if not (isfinite(pressure_mpa) and low <= pressure_mpa <= high):
            raise ValueError(f"Extrapolation forbidden, require {low} <= p <= {high}")
        points = sorted(self.size.points, key=lambda pt: pt.pressure_mpa)
        p = [pt.pressure_mpa for pt in points]
        j = min(int(np.searchsorted(p, pressure_mpa)), len(p) - 1)
        i = max(j - 1, 0)
        w = 0.0 if j == i else (pressure_mpa - p[i]) / (p[j] - p[i])
        s = self.allowable.mpa
        out = {}
        for a, b in zip(points[i].stations, points[j].stations, strict=True):
            membrane = (1 - w) * a.membrane + w * b.membrane
            faces = (1 - w) * a.faces + w * b.faces
            out[a.station] = (
                float(_tresca(membrane)[0]) / s,
                float(_tresca(faces).max()) / s,
            )
        return out

    def governing(self, pressure_mpa: float) -> tuple[str, str, float]:
        ratios = self.at(pressure_mpa)
        return max(
            (
                (name, kind, value)
                for name, pair in ratios.items()
                for kind, value in zip(("membrane", "membrane+bending"), pair)
            ),
            key=lambda item: item[2],
        )


def run_size(
    directory: Path, row: PublicDimensions, pressures=PRESSURES_MPA
) -> SizeResult:
    """Ladder at the highest pressure, then the finest mesh at the others."""
    pressures = sorted({positive("pressure", p) for p in pressures})
    if len(pressures) < 2:
        raise ValueError("Need at least two distinct pressures")
    vessel = nozzle_vessel(row)
    top = pressures[-1]
    study = run_pressure_study(directory, vessel, Pressure(value=top, unit="MPa"))
    layers, splits = _LADDER[-1]
    levels = {top: study.levels[-1]}
    for p in pressures[:-1]:
        folder = directory / f"curve-{p:g}"
        model = QuarterNozzle.build(
            folder, vessel, Pressure(value=p, unit="MPa"), layers, splits=splits
        )
        levels[p] = _solve(folder, model)
    points = tuple(
        NativePoint(
            p,
            tuple(
                StationResponse.from_level(levels[p], n) for n in SizeResult.STATIONS
            ),
        )
        for p in pressures
    )
    diagnostics = {
        "ladder_pressure_mpa": top,
        "remote_error_max_pct": float(np.max(study.remote_error_pct)),
        "balanced": all(level.balance.balanced for level in (*study.levels[:-1], *levels.values())),
        "global_scl": str(study.global_scl.status),
        "local_scl": str(study.local_scl.status),
        "local_scl_stop_reason": study.local_scl.stop_reason,
        "local_scl_history": {
            name: [
                {"h_mm": o.h_mm, "value_mpa": o.value, "change_pct": o.change_pct}
                for o in q.history
            ]
            for name, q in study.local_scl.quantities.items()
        },
        "corner_order": study.corner_order,
        "corner_edge_max_mpa": [row.edge_max_mpa for row in study.levels[2:]],
        "curve_mesh": {"layers": layers, "splits": splits},
        "elements": study.levels[-1].elements,
    }
    return SizeResult(row, str(study.status), points, diagnostics)
