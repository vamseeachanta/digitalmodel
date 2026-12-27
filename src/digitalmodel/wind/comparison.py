"""Comparison runner: one structure, several wind bases, one results table.

Each :class:`WindBasis` describes how one code (or one engineer's reading of a
code) turns the same design wind into a load: its averaging period and
conversion model, its height profile, air density, force coefficient, code
factors and vortex-shedding inputs. :func:`compare_bases` applies every basis
to one :class:`CylinderStructure` and returns a
:class:`~digitalmodel.wind.table.ResultsTable` whose spread row shows max/min
across bases for each quantity.

Steps per basis:

1. convert the design speed from its averaging period to the basis period at
   the design reference height (conversion model of the basis);
2. move to the structure's evaluation height with the basis profile. When no
   profile is given and the conversion model is a
   :class:`~digitalmodel.wind.averaging.FroyaTypeModel`, the model's own height
   dependence is used;
3. pressure and force (:mod:`digitalmodel.wind.loads`), after the basis's
   ``regime`` check, if any, on that final speed and pressure;
4. vortex-shedding check at the evaluation-height speed
   (:mod:`digitalmodel.wind.vortex`), if the basis gives a Strouhal number.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Callable, Mapping, Sequence

from digitalmodel.wind.averaging import ConversionModel, FroyaTypeModel, period_seconds
from digitalmodel.wind.loads import wind_force
from digitalmodel.wind.profiles import Profile
from digitalmodel.wind.sources import SourcedValue
from digitalmodel.wind.table import ResultsTable
from digitalmodel.wind.vortex import vortex_check

COLUMNS = (
    "period_s",
    "U_ref_m_s",
    "U_z_m_s",
    "q_Pa",
    "F_N",
    "f_s_Hz",
    "U_cr_m_s",
    "Vr",
    "Sc",
    "lock_in",
)


@dataclass(frozen=True)
class DesignWind:
    speed: float
    period: float | str
    height: float


@dataclass(frozen=True)
class CylinderStructure:
    """Circular cylinder evaluated at one height (e.g. a stack or chimney top)."""

    name: str
    diameter: float
    height: float
    projected_area: float
    natural_frequency: float
    mass_per_length: float
    damping_ratio: float | None = None
    log_decrement: float | None = None


@dataclass(frozen=True)
class WindBasis:
    name: str
    period: float | str
    conversion: ConversionModel
    rho: float | SourcedValue
    force_coefficient: float | SourcedValue
    profile: Profile | None = None
    factors: Mapping[str, float | SourcedValue] = field(default_factory=dict)
    strouhal: float | SourcedValue | None = None
    lock_in_band: Sequence[float] | SourcedValue | None = None
    scruton_limit: float | SourcedValue | None = None
    scruton_limit_min_reynolds: float | SourcedValue | None = None
    kinematic_viscosity: float | SourcedValue | None = None
    #: Validity check of the force coefficient, called with the final speed at
    #: the structure (m/s) and the dynamic pressure there (Pa); it raises
    #: ``ValueError`` outside the coefficient's regime. It runs on the speed the
    #: force uses, so it still holds when a run swaps the conversion model.
    regime: Callable[[float, float], None] | None = None


def _speed_at_structure(basis: WindBasis, design: DesignWind, structure: CylinderStructure) -> tuple[float, float]:
    model = basis.conversion
    u_ref = model.convert(design.speed, design.period, basis.period, design.height)
    if basis.profile is not None:
        return u_ref, basis.profile.speed(u_ref, design.height, structure.height)
    if isinstance(model, FroyaTypeModel):
        u0 = model.reference_speed(design.speed, design.period, design.height)
        return u_ref, model.speed(u0, basis.period, structure.height)
    if structure.height != design.height:
        raise ValueError(f"{basis.name}: a height profile is needed to move from "
                         f"{design.height} m to {structure.height} m")
    return u_ref, u_ref


def evaluate_basis(basis: WindBasis, design: DesignWind, structure: CylinderStructure) -> dict:
    u_ref, u_z = _speed_at_structure(basis, design, structure)
    load = wind_force(basis.rho, u_z, basis.force_coefficient, structure.projected_area, basis.factors)
    if basis.regime is not None:
        basis.regime(u_z, load.pressure)
    row: dict[str, object] = {
        "basis": basis.name,
        "period_s": period_seconds(basis.period),
        "U_ref_m_s": u_ref,
        "U_z_m_s": u_z,
        "q_Pa": load.pressure,
        "F_N": load.force,
    }
    if basis.strouhal is not None:
        if basis.lock_in_band is None:
            raise ValueError(f"{basis.name}: a Strouhal number is given without a lock-in band")
        check = vortex_check(
            speed=u_z,
            diameter=structure.diameter,
            natural_frequency=structure.natural_frequency,
            mass_per_length=structure.mass_per_length,
            rho=basis.rho,
            strouhal=basis.strouhal,
            lock_in_band=basis.lock_in_band,
            damping_ratio=structure.damping_ratio,
            log_decrement=structure.log_decrement,
            scruton_limit=basis.scruton_limit,
            scruton_limit_min_reynolds=basis.scruton_limit_min_reynolds,
            kinematic_viscosity=basis.kinematic_viscosity,
        )
        row.update({
            "f_s_Hz": check.shedding_frequency,
            "U_cr_m_s": check.critical_speed,
            "Vr": check.reduced_velocity,
            "Sc": check.scruton,
            "lock_in": check.lock_in,
        })
        if check.onset_reynolds is not None:
            row["Re_onset"] = check.onset_reynolds
    return row


def compare_bases(bases: Sequence[WindBasis], design: DesignWind, structure: CylinderStructure) -> ResultsTable:
    if not bases:
        raise ValueError("at least one basis is required")
    names = [b.name for b in bases]
    if len(set(names)) != len(names):
        raise ValueError("basis names must be unique")
    rows = [evaluate_basis(b, design, structure) for b in bases]
    return ResultsTable(label="basis", columns=list(COLUMNS), rows=rows)
