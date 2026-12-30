"""Stack-up assembly engine (#1280, epic #1279 child B).

Assembles a rig-specific riser string from normalized component records (the
``adapter`` SI vocabulary — sourced from the public wed component library or
from caller/wiki-side data) and evaluates the API RP 16Q minimum-top-tension
chain against a rig's tensioner system.

Two "top tension" answers coexist in this package by design:

* :func:`digitalmodel.drilling_riser.stackup.top_tension_required` — a flat
  dynamic-factor screening estimate;
* :func:`minimum_top_tension_16q` (here) — the code-basis minimum after
  tensioner-failure, efficiency and fleet-angle allowances.

Provenance discipline: this module carries NO standards-derived numeric
defaults — ``efficiency`` and ``fleet_angle_factor`` are required kwargs
supplied by the caller/rig data. The API RP 16Q, second edition (2017),
tension factors f_wt/f_bt (clause text pending held-edition confirmation) that
compose ``t_srmin_kn`` upstream now resolve as cited values via
``riser_database.getters.get_tension_weight_factor`` /
``get_buoyancy_tension_factor`` (#1246). Illustrative docstring numbers are
deliberately disjoint from any documented project calculation.
"""
from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Iterable, Mapping, Optional

import numpy as np

from digitalmodel.drilling_riser.adapter import (
    KIPS_TO_KN,
    compute_riser_string_weight_kn,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v

__all__ = [
    "RigCapabilityCheck",
    "RiserStackupModel",
    "StackupItem",
    "check_rig_capability",
    "minimum_top_tension_16q",
    "tensioner_system_factor",
]


@dataclass(frozen=True)
class StackupItem:
    """One component type in a stack-up: normalized record + joint count."""

    component: Mapping[str, object]
    count: int

    def __post_init__(self) -> None:
        # An integer count (NumPy integers accepted); NaN, floats, booleans and text are refused.
        # np.timedelta64 subclasses np.signedinteger, so it (and NaT) is refused by name here.
        if (isinstance(self.count, (bool, np.bool_, np.timedelta64))
                or not isinstance(self.count, (int, np.integer))):
            raise TypeError(f"count must be an integer, got {self.count!r}")
        if self.count < 1:
            raise ValueError(f"count must be >= 1, got {self.count}")

    @property
    def component_id(self) -> str:
        return str(self.component.get("component_id", "?"))


def _record_count(count: object) -> object:
    """A record's joint count as an integer when it is a whole number.

    Text is parsed as a base-10 integer and a finite float with no fractional
    part becomes that integer. Anything else is passed on unchanged, so
    ``StackupItem`` refuses it.
    """
    if isinstance(count, str):
        try:
            return int(count.strip())
        except ValueError:
            raise ValueError(f"count must be a whole number, got {count!r}") from None
    if (isinstance(count, (float, np.floating)) and math.isfinite(count)
            and float(count).is_integer()):
        return int(count)
    return count


@dataclass(frozen=True)
class RiserStackupModel:
    """A quantity-expanded riser string with fail-closed aggregates.

    ``rsu_id``/``rig_ref`` are provenance HANDLES only (they resolve in the
    private registry / ``riser_database`` tables); this model never fetches
    wiki-side values itself.
    """

    items: tuple[StackupItem, ...]
    rsu_id: str = ""
    rig_ref: str = ""

    # -- constructors -------------------------------------------------------------

    @classmethod
    def from_component_counts(
        cls,
        counts: Mapping[str, int],
        registry: Mapping[str, Mapping[str, object]],
        *,
        rsu_id: str = "",
        rig_ref: str = "",
    ) -> "RiserStackupModel":
        """Build from ``{component_id: count}`` against an adapter registry
        (e.g. the vendored wed component library). Unknown ids raise KeyError
        (escalate — no fuzzy matching)."""
        items = tuple(
            StackupItem(component=registry[component_id], count=count)
            for component_id, count in counts.items()
        )
        return cls(items=items, rsu_id=rsu_id, rig_ref=rig_ref)

    @classmethod
    def from_records(
        cls,
        records: Iterable[Mapping[str, object]],
        *,
        rsu_id: str = "",
        rig_ref: str = "",
    ) -> "RiserStackupModel":
        """Build from caller-supplied normalized records (count defaults to 1;
        pass an explicit ``count`` key per record to expand).

        A whole-number float (3.0) or digit text ("3") is read as that
        integer; a fractional count (1.5 or "1.5") is refused rather than
        truncated to one joint (#7102, F4)."""
        items = tuple(
            StackupItem(component=rec, count=_record_count(rec.get("count", 1)))
            for rec in records
        )
        return cls(items=items, rsu_id=rsu_id, rig_ref=rig_ref)

    # -- aggregates (fail-closed) ---------------------------------------------------

    def total_submerged_weight_kn(self) -> float:
        """NET submerged weight (buoyed joints contribute negative values)."""
        return sum(
            compute_riser_string_weight_kn([item.component]) * item.count
            for item in self.items
        )

    def total_dry_weight_kn(self) -> float:
        total = 0.0
        for item in self.items:
            if "weight_air_kn" not in item.component:
                raise ValueError(
                    f"Component {item.component_id} lacks weight_air_kn"
                )
            total += float(item.component["weight_air_kn"]) * item.count
        return total

    def gross_submerged_weight_and_uplift(self) -> tuple[float, float]:
        """(gross submerged steel weight Ws, buoyancy uplift Bn), both kN.

        Each item has a finite signed net weight in kN and a positive integer
        count. A supplied type is nonblank text. Optional module OD (mm) and
        uplift (kN) are positive finite reals. Coverage is a finite percentage
        in [0, 100] when supplied. A negative net weight, buoyant type or
        positive coverage requires uplift. When coverage is unknown, a module
        OD also requires uplift.
        """
        gross = 0.0
        uplift = 0.0
        offenders: list[str] = []
        for item in self.items:
            component = item.component
            kind = component.get("component_type", "unspecified")
            if not isinstance(kind, str) or not kind.strip():
                raise ValueError("component_type must be nonblank text")
            net = _v.finite("submerged_weight_kn", component["submerged_weight_kn"]) * item.count
            has_module = "buoyancy_od_mm" in component
            if has_module:
                _v.positive("buoyancy_od_mm", component["buoyancy_od_mm"])
            if "buoyancy_coverage_pct" in component:
                coverage = _v.in_range("buoyancy_coverage_pct", component["buoyancy_coverage_pct"], 0, 100)
                has_module = coverage > 0

            lift = 0.0
            if "buoyancy_uplift_kn" in component:
                lift = _v.positive("buoyancy_uplift_kn", component["buoyancy_uplift_kn"]) * item.count
            elif net < 0 or has_module or kind.strip() == "riser_joint_buoyant":
                offenders.append(item.component_id)
                continue
            gross += net + lift
            uplift += lift
        if offenders:
            raise ValueError(f"buoyancy uplift not established for buoyed components: {offenders}")
        return gross, uplift

    def total_length_m(
        self, length_overrides: Optional[Mapping[str, float]] = None
    ) -> float:
        """Stack length: ``length_m``, else ``height_m``, else a caller
        override keyed by component id (the caller states the convention,
        e.g. telescopic-joint effective length at a stroke position);
        still-unresolvable components raise, listing their ids."""
        overrides = dict(length_overrides or {})
        total = 0.0
        offenders: list[str] = []
        for item in self.items:
            if item.component_id in overrides:
                total += overrides[item.component_id] * item.count
                continue
            value = item.component.get("length_m", item.component.get("height_m"))
            if value is None:
                offenders.append(item.component_id)
                continue
            total += float(value) * item.count
        if offenders:
            raise ValueError(
                f"components with no length_m/height_m and no override: {offenders}"
            )
        return total


# -- API RP 16Q minimum top tension chain ---------------------------------------------


def _whole_count(name: str, value: object) -> int:
    """A count of units or wires: an integer, or a float with no fraction.

    Truncation would read 1.5 failed units as 1 and understate the tension
    (#7102); booleans, NaN, infinity and text are refused as well.
    """
    if isinstance(value, (bool, np.bool_)) or not isinstance(
        value, (int, float, np.integer, np.floating)
    ):
        raise ValueError(f"{name} must be a whole number, got {value!r}")
    if not math.isfinite(value) or value != int(value):
        raise ValueError(f"{name} must be a whole number, got {value!r}")
    return int(value)


def tensioner_system_factor(
    n_units: int | float, n_fail: int | float, efficiency: float
) -> float:
    """N / (Rf * (N - n)): the tensioner-system allowance for ``n_fail``
    sudden unit/wire failures at mechanical efficiency ``Rf``.

    ABS Guidance Notes on Drilling Riser Analysis (2017), Section 3,
    Subsection 3, item iii), Eq. (3.1); API RP 16Q, Design, Selection, Operation
    and Maintenance of Marine Drilling Riser Systems, second edition (2017),
    clause text pending held-edition confirmation. The equation folds the mechanical
    efficiency and the fleet-angle allowance into a single reduction factor
    Rf. This implementation splits them — ``efficiency`` here (the Rf in this
    N/(Rf(N-n)) expression) and ``fleet_angle_factor`` in
    :func:`minimum_top_tension_16q` — so a rig can vary them independently."""
    n = _whole_count("n_units", n_units)
    f = _whole_count("n_fail", n_fail)
    if n < 1:
        raise ValueError(f"n_units must be >= 1, got {n_units}")
    if not 0 <= f < n:
        raise ValueError(f"n_fail must be in [0, n_units), got {n_fail}")
    if not 0.0 < efficiency <= 1.0:
        raise ValueError(f"efficiency must be in (0, 1], got {efficiency}")
    return n / (efficiency * (n - f))


def minimum_top_tension_16q(
    t_srmin_kn: float,
    *,
    n_units: int | float,
    n_fail: int | float,
    efficiency: float,
    fleet_angle_factor: float = 1.0,
) -> float:
    """API RP 16Q minimum top tension: T_SRmin scaled by the tensioner-system
    factor and the fleet-angle factor.

    ``t_srmin_kn`` is the factored minimum slip-ring tension — see
    :func:`digitalmodel.drilling_riser.stackup.minimum_slip_ring_tension` for
    the Ws/Bn/mud composition. ``efficiency`` has no default here (supply it
    from rig data); ``fleet_angle_factor`` defaults to the neutral 1.0.
    The function is linear in ``t_srmin_kn`` (unit-consistent in/out).

    Example (synthetic): ``minimum_top_tension_16q(1000.0, n_units=8,
    n_fail=1, efficiency=0.9, fleet_angle_factor=1.02)``.
    ``fleet_angle_factor`` is a finite real scalar >= 1.0 (NumPy accepted); NaN,
    infinity, None, booleans and text are refused.
    """
    _v.non_negative("t_srmin_kn", t_srmin_kn)
    fleet_angle_factor = _v.finite("fleet_angle_factor", fleet_angle_factor)
    if fleet_angle_factor < 1.0:
        raise ValueError(
            f"fleet_angle_factor must be >= 1.0, got {fleet_angle_factor}"
        )
    return (
        t_srmin_kn
        * tensioner_system_factor(n_units, n_fail, efficiency)
        * fleet_angle_factor
    )


# -- rig capability -------------------------------------------------------------------


@dataclass(frozen=True)
class RigCapabilityCheck:
    """Outcome of checking a tension demand against a rig's tensioner system."""

    min_top_tension_kn: float
    capacity_kn: Optional[float]
    utilization: Optional[float]
    n_units: Optional[int]
    verdict: str  # PASS | EXCEEDS | INSUFFICIENT_DATA
    reason: str = ""


def _unit_count(rig) -> Optional[int]:
    """Unit-count selection rule: wireline rigs tension through wires
    (``n_tension_wires``); direct-acting rigs through tensioner units
    (``n_tensioners``)."""
    raw = (
        rig.n_tension_wires
        if getattr(rig, "tensioner_type", "") == "wireline"
        else rig.n_tensioners
    )
    return None if raw is None else int(raw)


def check_rig_capability(
    min_top_tension_kn: float,
    rig,
    *,
    n_fail: int,
) -> RigCapabilityCheck:
    """Check a 16Q minimum-top-tension demand against a
    ``RigRiserInterfaceRow``. Missing capability data yields
    ``INSUFFICIENT_DATA`` — never a guessed verdict. ``n_fail`` is
    caller-supplied (failure allowances are prose-only in the rig table).

    ``tensioner_capacity_basis`` (#4866) selects the capacity arithmetic:
    ``per_unit`` gives surviving units x unit capacity; ``system`` gives the
    system rating x surviving / installed units, which assumes equal units.
    Any other basis (``unconfirmed``, empty or absent) yields
    ``INSUFFICIENT_DATA``: a per-unit and a system reading of one number
    differ by the unit count.

    ``min_top_tension_kn`` must be finite and non-negative and ``n_fail`` a
    whole number of at least zero: a negative ``n_fail`` counted more
    surviving units than are installed and read PASS (#7102)."""
    _v.non_negative("min_top_tension_kn", min_top_tension_kn)
    n_fail = _whole_count("n_fail", n_fail)
    if n_fail < 0:
        raise ValueError(f"n_fail must be >= 0, got {n_fail}")
    n_units = _unit_count(rig)
    capacity_kips = rig.tensioner_capacity_kips
    basis = getattr(rig, "tensioner_capacity_basis", "") or ""
    if n_units is None or capacity_kips is None:
        missing = "n_units" if n_units is None else "tensioner_capacity_kips"
        return RigCapabilityCheck(
            min_top_tension_kn=min_top_tension_kn,
            capacity_kn=None,
            utilization=None,
            n_units=n_units,
            verdict="INSUFFICIENT_DATA",
            reason=f"rig row {rig.rig_ref!r} lacks {missing}",
        )
    if basis not in ("per_unit", "system"):
        return RigCapabilityCheck(
            min_top_tension_kn=min_top_tension_kn,
            capacity_kn=None,
            utilization=None,
            n_units=n_units,
            verdict="INSUFFICIENT_DATA",
            reason=(
                f"rig row {rig.rig_ref!r} tensioner capacity basis is "
                f"{basis or 'not stated'!s}; per-unit or system rating not established"
            ),
        )
    surviving = n_units - n_fail
    if surviving < 1:
        return RigCapabilityCheck(
            min_top_tension_kn=min_top_tension_kn,
            capacity_kn=None,
            utilization=None,
            n_units=n_units,
            verdict="INSUFFICIENT_DATA",
            reason=f"n_fail={n_fail} leaves no surviving units of {n_units}",
        )
    if basis == "per_unit":
        capacity_kn = surviving * float(capacity_kips) * KIPS_TO_KN
    else:
        capacity_kn = float(capacity_kips) * surviving / n_units * KIPS_TO_KN
    utilization = min_top_tension_kn / capacity_kn
    return RigCapabilityCheck(
        min_top_tension_kn=min_top_tension_kn,
        capacity_kn=capacity_kn,
        utilization=utilization,
        n_units=n_units,
        verdict="PASS" if within_limit(utilization, 1.0) else "EXCEEDS",
    )
