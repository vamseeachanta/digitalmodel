# ABOUTME: Weight-control register — SWBS/SFI groups, status margins, revisions,
# ABOUTME: CG roll-up, lightship check against an inclining, loading-condition export.
"""Weight and centre-of-gravity control register.

A register is a list of weight records. Each record carries an item id, a
group code, a mass, its centre (VCG, LCG, TCG), a status (estimated,
calculated or weighed) and the revision it was entered at. Entering the same
item id again at a later revision supersedes the earlier record, so the
register keeps its own growth history.

What it does:

1. **Grouping** by the US Navy SWBS one-digit groups 100-700 or the SFI main
   groups 1-8 (``scheme="SWBS"`` or ``"SFI"``). Only the leading digit of a
   code is used for the roll-up, so ``"164"`` rolls into SWBS 100 and
   ``"211"`` or ``"2.11"`` into SFI 2.
2. **Margins** per status from a caller-supplied :class:`MarginPolicy`: a
   weight fraction added at the item centre and a VCG allowance added to the
   item VCG. No margin values are built in; they come from the contract,
   design stage or owner policy.
3. **Roll-up** by group and in total: masses, margins, first moments about
   AP, baseline and centreline, centres, and the radii of gyration of the
   margined weight through :func:`gyradius_from_mass_distribution`.
4. **Growth history**: the roll-up at every revision with the change from
   the previous one and the mass by status.
5. **Lightship check** against an inclining result
   (:func:`~digitalmodel.naval_architecture.inclining_experiment.reduce_inclining`):
   the unaccounted weight and its centre from a moment balance.
6. **Export** of the lightship (one item, or one item per group) plus
   deadweight items as a ``LoadingCondition`` or as the ``loading_condition``
   section that the ``vessel_stability_screening`` workflow reads.
7. **CSV and XLSX** import and export of the register and the roll-up.

Arithmetic, with ``m`` the item mass, ``f`` the status weight fraction and
``dz`` the status VCG allowance::

    margin       = m * f
    margined     = m * (1 + f)          (at LCG, TCG and VCG + dz)
    moment_V     = sum(margined * (VCG + dz))
    VCG_group    = moment_V / sum(margined)
    unaccounted  = W_inclined - W_register
    VCG_unacc    = (W_inclined * VCG_inclined - W_reg * VCG_reg) / unaccounted

Units: tonnes and metres. LCG from the aft perpendicular, positive forward;
VCG above the moulded baseline; TCG from the centreline, positive to
starboard (the inclining convention in this package). Gyradius coordinates
are x = LCG, y = TCG, z = VCG.

Limits: the stability screen reads no TCG, so exported conditions are
upright; check list from the total TCG separately. Free-surface moments
belong to deadweight tank items, not to register records.
"""

from __future__ import annotations

import csv
import math
import warnings
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass, field
from enum import Enum
from numbers import Real
from pathlib import Path
from typing import TYPE_CHECKING, Any

import numpy as np

from .gyradius import CentroidalGyradiusResult, gyradius_from_mass_distribution
from .mass_properties import BodyInput
from .vessel_stability_screening import (
    LoadingCondition,
    WeightItem,
    build_loading_condition,
)

if TYPE_CHECKING:
    from .inclining_experiment import IncliningResult, ShipCondition


# -- group schemes ---------------------------------------------------------------

SWBS_GROUPS: Mapping[str, str] = {
    "100": "Hull structure",
    "200": "Propulsion plant",
    "300": "Electric plant",
    "400": "Command and surveillance",
    "500": "Auxiliary systems",
    "600": "Outfit and furnishings",
    "700": "Armament",
}
"""SWBS one-digit groups (NAVSEA S9040-AA-IDX-010/SWBS 5D). Groups 800 and
900 are engineering and assembly services and carry no weight."""

SFI_GROUPS: Mapping[str, str] = {
    "1": "Ship general",
    "2": "Hull",
    "3": "Equipment for cargo",
    "4": "Ship equipment",
    "5": "Equipment for crew and passengers",
    "6": "Machinery main components",
    "7": "Systems for machinery main components",
    "8": "Ship common systems",
}
"""SFI Group System main groups 1-8."""

SCHEMES: Mapping[str, Mapping[str, str]] = {"SWBS": SWBS_GROUPS, "SFI": SFI_GROUPS}


def _scheme(scheme: str) -> str:
    key = str(scheme).strip().upper()
    if key not in SCHEMES:
        raise ValueError(
            f"unknown group scheme {scheme!r}; use one of {sorted(SCHEMES)}"
        )
    return key


def group_of(code: str, scheme: str) -> str:
    """Main group key of a group code: ``"164"`` -> ``"100"`` (SWBS),
    ``"2.11"`` -> ``"2"`` (SFI)."""
    key = _scheme(scheme)
    text = str(code).strip()
    if not text or not text[0].isdigit():
        raise ValueError(f"group code {code!r} must start with a digit")
    if any(not (c.isdigit() or c == ".") for c in text):
        raise ValueError(f"group code {code!r} may contain only digits and '.'")
    lead = text[0]
    if key == "SWBS":
        digits = text.replace(".", "")
        if len(digits) != 3:
            raise ValueError(f"SWBS code {code!r} must have three digits")
        group = lead + "00"
    else:
        group = lead
    if group not in SCHEMES[key]:
        raise ValueError(f"{key} code {code!r} is outside groups {list(SCHEMES[key])}")
    return group


# -- status and margins ----------------------------------------------------------


class WeightStatus(str, Enum):
    """Maturity of a weight record."""

    ESTIMATED = "estimated"
    CALCULATED = "calculated"
    WEIGHED = "weighed"

    @classmethod
    def parse(cls, value: Any) -> WeightStatus:
        if isinstance(value, cls):
            return value
        text = str(value).strip().lower()
        for status in cls:
            if status.value == text:
                return status
        raise ValueError(f"status {value!r} must be one of {[s.value for s in cls]}")


@dataclass(frozen=True)
class StatusMargin:
    """Margin for one status: weight fraction and VCG allowance [m]."""

    weight_fraction: float = 0.0
    vcg_allowance_m: float = 0.0

    def __post_init__(self) -> None:
        for name in ("weight_fraction", "vcg_allowance_m"):
            value = getattr(self, name)
            if not isinstance(value, (int, float)) or not math.isfinite(value):
                raise ValueError(f"{name} must be finite")
            if value < 0.0:
                raise ValueError(f"{name} must be >= 0")
        if self.weight_fraction >= 1.0:
            raise ValueError("weight_fraction must be < 1 (a fraction, not a percent)")


@dataclass(frozen=True)
class MarginPolicy:
    """Margins by status. Every status must be given; values are caller inputs."""

    margins: Mapping[WeightStatus, StatusMargin]
    basis: str = ""

    def __post_init__(self) -> None:
        margins = {}
        for key, margin in self.margins.items():
            status = WeightStatus.parse(key)
            if status in margins:
                raise ValueError(f"duplicate margin for {status.value}")
            margins[status] = margin
        missing = [s.value for s in WeightStatus if s not in margins]
        if missing:
            raise ValueError(f"margin policy is missing statuses {missing}")
        for status, margin in margins.items():
            if not isinstance(margin, StatusMargin):
                raise ValueError(f"margin for {status.value} must be a StatusMargin")
        object.__setattr__(self, "margins", margins)

    @classmethod
    def none(cls) -> MarginPolicy:
        """Zero margins: the roll-up equals the bare register."""
        return cls({s: StatusMargin() for s in WeightStatus}, basis="no margins")

    @classmethod
    def from_mapping(cls, raw: Mapping[str, Any], basis: str = "") -> MarginPolicy:
        """``{"estimated": {"weight_fraction": 0.1, "vcg_allowance_m": 0.1}, ...}``

        Every status needs both keys; a missing or unknown key raises.
        """
        keys = {"weight_fraction", "vcg_allowance_m"}
        for status, values in raw.items():
            if set(values) != keys:
                raise ValueError(
                    f"margin for {status!r} needs exactly the keys {sorted(keys)}, "
                    f"got {sorted(values)}"
                )
        return cls(
            {
                k: StatusMargin(
                    float(v["weight_fraction"]),
                    float(v["vcg_allowance_m"]),
                )
                for k, v in raw.items()
            },
            basis=basis,
        )

    def for_status(self, status: WeightStatus) -> StatusMargin:
        return self.margins[status]


# -- register --------------------------------------------------------------------


@dataclass(frozen=True)
class RegisterItem:
    """One weight record at one revision.

    ``length_m``, ``breadth_m`` and ``height_m`` describe the item as a
    uniform cuboid for its own inertia; leave them zero for a point mass.
    ``removed=True`` deletes the item from this revision onwards.
    """

    item_id: str
    description: str
    group_code: str
    mass_t: float
    vcg_m: float
    lcg_m: float
    tcg_m: float = 0.0
    status: WeightStatus = WeightStatus.ESTIMATED
    revision: str = "A"
    removed: bool = False
    length_m: float = 0.0
    breadth_m: float = 0.0
    height_m: float = 0.0
    note: str = ""

    def __post_init__(self) -> None:
        if not isinstance(self.removed, bool):
            raise ValueError("removed must be boolean")
        item_id = _identifier(self.item_id)
        if not item_id:
            raise ValueError("register item needs a non-empty item_id")
        object.__setattr__(self, "item_id", item_id)
        object.__setattr__(self, "group_code", str(self.group_code).strip())
        object.__setattr__(self, "revision", str(self.revision).strip())
        if not self.revision:
            raise ValueError(f"item {item_id}: revision must be non-empty")
        object.__setattr__(self, "status", WeightStatus.parse(self.status))
        for name in (
            "mass_t",
            "vcg_m",
            "lcg_m",
            "tcg_m",
            "length_m",
            "breadth_m",
            "height_m",
        ):
            raw = getattr(self, name)
            if isinstance(raw, (bool, np.bool_)):
                raise ValueError(f"item {item_id}: {name} must be numeric")
            value = float(raw)
            if not math.isfinite(value):
                raise ValueError(f"item {item_id}: {name} must be finite")
            object.__setattr__(self, name, value)
        for name in ("length_m", "breadth_m", "height_m"):
            if getattr(self, name) < 0.0:
                raise ValueError(f"item {item_id}: {name} must be >= 0")
        if self.removed:
            if self.mass_t < 0.0:
                raise ValueError(f"item {item_id}: mass_t must be >= 0")
        elif self.mass_t <= 0.0:
            raise ValueError(f"item {item_id}: mass_t must be > 0")


@dataclass(frozen=True)
class WeightRegister:
    """Records over revisions. ``revisions`` sets their order; when omitted it
    is the order of first appearance."""

    scheme: str
    records: tuple[RegisterItem, ...]
    revisions: tuple[str, ...] = ()

    def __post_init__(self) -> None:
        object.__setattr__(self, "scheme", _scheme(self.scheme))
        records = tuple(self.records)
        if not records:
            raise ValueError("weight register needs at least one record")
        object.__setattr__(self, "records", records)
        order = tuple(str(r).strip() for r in self.revisions)
        if not order:
            order = tuple(dict.fromkeys(r.revision for r in records))
        if len(set(order)) != len(order):
            raise ValueError("revisions must be unique")
        object.__setattr__(self, "revisions", order)
        seen: set[tuple[str, str]] = set()
        for record in records:
            if record.revision not in order:
                raise ValueError(
                    f"item {record.item_id}: revision {record.revision!r} "
                    f"not in {list(order)}"
                )
            key = (record.item_id, record.revision)
            if key in seen:
                raise ValueError(
                    f"item {record.item_id} entered twice at revision {record.revision}"
                )
            seen.add(key)
            group_of(record.group_code, self.scheme)

    def items(self, revision: str | None = None) -> tuple[RegisterItem, ...]:
        """Current records at ``revision`` (latest by default), removed items
        dropped, in first-entry order."""
        target = self._index(revision)
        latest: dict[str, RegisterItem] = {}
        for record in self.records:
            index = self.revisions.index(record.revision)
            if index > target:
                continue
            held = latest.get(record.item_id)
            if held is None or self.revisions.index(held.revision) <= index:
                latest[record.item_id] = record
        return tuple(r for r in latest.values() if not r.removed)

    def _index(self, revision: str | None) -> int:
        if revision is None:
            return len(self.revisions) - 1
        if revision not in self.revisions:
            raise ValueError(f"revision {revision!r} not in {list(self.revisions)}")
        return self.revisions.index(revision)


# -- roll-up ---------------------------------------------------------------------


@dataclass(frozen=True)
class GroupRollup:
    """Sums for one group (or the total).

    ``vcg_m``/``lcg_m``/``tcg_m`` are centres of the margined weight;
    ``base_*`` are centres of the bare weight. Moments are of the margined
    weight [t*m].
    """

    group: str
    name: str
    count: int
    mass_t: float
    margin_t: float
    margined_t: float
    base_vcg_m: float
    base_lcg_m: float
    base_tcg_m: float
    vertical_moment_t_m: float
    longitudinal_moment_t_m: float
    transverse_moment_t_m: float
    vcg_m: float
    lcg_m: float
    tcg_m: float


@dataclass(frozen=True)
class Rollup:
    scheme: str
    revision: str
    policy: MarginPolicy
    groups: tuple[GroupRollup, ...]
    total: GroupRollup
    gyradius: CentroidalGyradiusResult
    """Radii of the margined weight about its own centre (kg, m, kg*m^2)."""

    def group(self, key: str) -> GroupRollup:
        for row in self.groups:
            if row.group == key:
                return row
        raise KeyError(key)


def _margined(item: RegisterItem, policy: MarginPolicy) -> tuple[float, float, float]:
    """(margin_t, margined_t, margined_vcg_m)."""
    margin = policy.for_status(item.status)
    added = item.mass_t * margin.weight_fraction
    return added, item.mass_t + added, item.vcg_m + margin.vcg_allowance_m


def _sum_group(
    key: str, name: str, items: Sequence[RegisterItem], policy: MarginPolicy
) -> GroupRollup:
    mass = math.fsum(i.mass_t for i in items)
    terms = [(_margined(i, policy), i) for i in items]
    margin = math.fsum(t[0] for t, _ in terms)
    margined = math.fsum(t[1] for t, _ in terms)
    mv = math.fsum(t[1] * t[2] for t, _ in terms)
    ml = math.fsum(t[1] * i.lcg_m for t, i in terms)
    mt = math.fsum(t[1] * i.tcg_m for t, i in terms)
    return GroupRollup(
        group=key,
        name=name,
        count=len(items),
        mass_t=mass,
        margin_t=margin,
        margined_t=margined,
        base_vcg_m=math.fsum(i.mass_t * i.vcg_m for i in items) / mass,
        base_lcg_m=math.fsum(i.mass_t * i.lcg_m for i in items) / mass,
        base_tcg_m=math.fsum(i.mass_t * i.tcg_m for i in items) / mass,
        vertical_moment_t_m=mv,
        longitudinal_moment_t_m=ml,
        transverse_moment_t_m=mt,
        vcg_m=mv / margined,
        lcg_m=ml / margined,
        tcg_m=mt / margined,
    )


def rollup(
    register: WeightRegister, policy: MarginPolicy, revision: str | None = None
) -> Rollup:
    """Roll the register up by group and in total at ``revision``."""
    items = register.items(revision)
    if not items:
        raise ValueError("no current items at this revision")
    names = SCHEMES[register.scheme]
    by_group: dict[str, list[RegisterItem]] = {}
    for item in items:
        by_group.setdefault(group_of(item.group_code, register.scheme), []).append(item)
    groups = tuple(
        _sum_group(key, names[key], by_group[key], policy)
        for key in names
        if key in by_group
    )
    total = _sum_group("total", "Total", items, policy)
    bodies = []
    for item in items:
        _, margined, vcg = _margined(item, policy)
        bodies.append(
            BodyInput(
                mass_kg=margined * 1000.0,
                centre_m=(item.lcg_m, item.tcg_m, vcg),
                length_m=item.length_m,
                breadth_m=item.breadth_m,
                height_m=item.height_m,
            )
        )
    label = register.revisions[register._index(revision)]
    return Rollup(
        scheme=register.scheme,
        revision=label,
        policy=policy,
        groups=groups,
        total=total,
        gyradius=gyradius_from_mass_distribution(bodies),
    )


# -- growth history --------------------------------------------------------------


@dataclass(frozen=True)
class GrowthRow:
    revision: str
    item_count: int
    mass_t: float
    margined_t: float
    vcg_m: float
    lcg_m: float
    tcg_m: float
    delta_mass_t: float
    delta_margined_t: float
    delta_vcg_m: float
    mass_by_status_t: Mapping[str, float] = field(default_factory=dict)


def growth_history(register: WeightRegister, policy: MarginPolicy) -> list[GrowthRow]:
    """Roll-up totals at every revision with the change from the previous one."""
    rows: list[GrowthRow] = []
    previous: GroupRollup | None = None
    for revision in register.revisions:
        items = register.items(revision)
        if not items:
            previous = None
            continue
        total = rollup(register, policy, revision).total
        by_status = {
            s.value: math.fsum(i.mass_t for i in items if i.status is s)
            for s in WeightStatus
        }
        rows.append(
            GrowthRow(
                revision=revision,
                item_count=total.count,
                mass_t=total.mass_t,
                margined_t=total.margined_t,
                vcg_m=total.vcg_m,
                lcg_m=total.lcg_m,
                tcg_m=total.tcg_m,
                delta_mass_t=total.mass_t - (previous.mass_t if previous else 0.0),
                delta_margined_t=total.margined_t
                - (previous.margined_t if previous else 0.0),
                delta_vcg_m=total.vcg_m - previous.vcg_m if previous else 0.0,
                mass_by_status_t=by_status,
            )
        )
        previous = total
    return rows


# -- lightship check -------------------------------------------------------------


@dataclass(frozen=True)
class LightshipComparison:
    """Register against a measured (inclined) lightship.

    The unaccounted centre is ``None`` when the unaccounted weight is below
    ``1e-9`` of the measured lightship (no meaningful moment balance).
    """

    register_t: float
    register_vcg_m: float
    register_lcg_m: float
    measured_t: float
    measured_vcg_m: float
    measured_lcg_m: float
    unaccounted_t: float
    unaccounted_fraction: float
    unaccounted_vcg_m: float | None
    unaccounted_lcg_m: float | None
    margins_included: bool


def compare_lightship(
    result: Rollup,
    measured: IncliningResult | ShipCondition,
    *,
    include_margins: bool = False,
) -> LightshipComparison:
    """Unaccounted weight and its centre: measured lightship minus register.

    By default the bare register (no margins) is compared, since margins
    are allowances, not weight aboard. ``measured`` is an
    ``IncliningResult`` (its ``lightship`` is used) or a ``ShipCondition``.
    """
    if not isinstance(include_margins, bool):
        raise ValueError("include_margins must be boolean")
    ship = getattr(measured, "lightship", measured)
    total = result.total
    if include_margins:
        w, vcg, lcg = total.margined_t, total.vcg_m, total.lcg_m
    else:
        w, vcg, lcg = total.mass_t, total.base_vcg_m, total.base_lcg_m
    w_m, vcg_m, lcg_m = ship.displacement_t, ship.vcg_m, ship.lcg_m
    if not (w_m > 0 and math.isfinite(vcg_m) and math.isfinite(lcg_m)):
        raise ValueError("measured lightship needs positive mass and finite centres")
    unaccounted = w_m - w
    if abs(unaccounted) <= 1e-9 * w_m:
        u_vcg = u_lcg = None
    else:
        u_vcg = (w_m * vcg_m - w * vcg) / unaccounted
        u_lcg = (w_m * lcg_m - w * lcg) / unaccounted
    return LightshipComparison(
        register_t=w,
        register_vcg_m=vcg,
        register_lcg_m=lcg,
        measured_t=w_m,
        measured_vcg_m=vcg_m,
        measured_lcg_m=lcg_m,
        unaccounted_t=unaccounted,
        unaccounted_fraction=unaccounted / w_m,
        unaccounted_vcg_m=u_vcg,
        unaccounted_lcg_m=u_lcg,
        margins_included=include_margins,
    )


# -- export to a loading condition -----------------------------------------------


#: Off-centre lightship [m] above which the dropped TCG is reported.
TCG_WARNING_M = 1e-3


def lightship_items(
    result: Rollup, *, by_group: bool = False, name: str = "lightship"
) -> list[WeightItem]:
    """Margined lightship as stability-screen weight items.

    ``WeightItem`` has no transverse position, so the TCG is dropped. A
    UserWarning gives its value when the lightship is off the centreline by
    more than 1 mm.
    """
    tcg_m = result.total.tcg_m
    if abs(tcg_m) > TCG_WARNING_M:
        warnings.warn(
            f"lightship TCG {tcg_m:.3f} m is not carried into the loading "
            "condition; the stability screen treats the ship as upright",
            UserWarning,
            stacklevel=2,
        )
    if not by_group:
        t = result.total
        return [WeightItem(name, t.margined_t, t.vcg_m, t.lcg_m, contents="solid")]
    return [
        WeightItem(
            f"{name} {result.scheme} {g.group} {g.name}",
            g.margined_t,
            g.vcg_m,
            g.lcg_m,
            contents="solid",
        )
        for g in result.groups
    ]


def to_loading_condition(
    result: Rollup,
    name: str,
    deadweight: Iterable[WeightItem] = (),
    *,
    by_group: bool = False,
) -> LoadingCondition:
    """Lightship from the roll-up plus deadweight items, summed by
    :func:`build_loading_condition`."""
    return build_loading_condition(
        name, [*lightship_items(result, by_group=by_group), *deadweight]
    )


def loading_condition_config(condition: LoadingCondition) -> dict[str, Any]:
    """The ``loading_condition`` mapping of a ``vessel_stability_screening``
    config for this condition.

    Lightship items are exported as solid. A deadweight item needs ``contents``
    or a free-surface moment; without either the screen is not evaluated.
    """
    items = []
    for item in condition.items:
        row: dict[str, Any] = {
            "name": item.name,
            "weight_t": item.weight_t,
            "vcg_m": item.vcg_m,
            "lcg_m": item.lcg_m,
        }
        if item.fsm_t_m:
            row["fsm_t_m"] = item.fsm_t_m
        if item.contents is not None:
            row["contents"] = item.contents
        items.append(row)
    return {"name": condition.name, "items": items}


# -- CSV / XLSX ------------------------------------------------------------------

REGISTER_COLUMNS = (
    "item_id",
    "description",
    "group_code",
    "status",
    "mass_t",
    "vcg_m",
    "lcg_m",
    "tcg_m",
    "revision",
    "removed",
    "length_m",
    "breadth_m",
    "height_m",
    "note",
)

ROLLUP_COLUMNS = (
    "group",
    "name",
    "count",
    "mass_t",
    "margin_t",
    "margined_t",
    "base_vcg_m",
    "base_lcg_m",
    "base_tcg_m",
    "vertical_moment_t_m",
    "longitudinal_moment_t_m",
    "transverse_moment_t_m",
    "vcg_m",
    "lcg_m",
    "tcg_m",
)

# NB-10: tcg_m is required like vcg_m/lcg_m; a blank TCG is not placed on the
# centreline, which would understate the transverse (list) moment.
_REQUIRED = ("item_id", "group_code", "mass_t", "vcg_m", "lcg_m", "tcg_m")
_TRUE = {"1", "true", "yes", "y"}
_FALSE = {"", "0", "false", "no", "n"}


def _record_row(record: RegisterItem) -> dict[str, Any]:
    return {
        "item_id": record.item_id,
        "description": record.description,
        "group_code": record.group_code,
        "status": record.status.value,
        "mass_t": record.mass_t,
        "vcg_m": record.vcg_m,
        "lcg_m": record.lcg_m,
        "tcg_m": record.tcg_m,
        "revision": record.revision,
        "removed": "yes" if record.removed else "",
        "length_m": record.length_m,
        "breadth_m": record.breadth_m,
        "height_m": record.height_m,
        "note": record.note,
    }


def _register_rows(register: WeightRegister) -> list[dict[str, Any]]:
    order = {rev: i for i, rev in enumerate(register.revisions)}
    records = sorted(
        enumerate(register.records), key=lambda p: (order[p[1].revision], p[0])
    )
    return [_record_row(r) for _, r in records]


def _parse_float(
    raw: Any, column: str, line: int, default: float | None = None
) -> float:
    if raw is None or (isinstance(raw, str) and not raw.strip()):
        if default is None:
            raise ValueError(f"row {line}: {column} is required")
        return default
    if isinstance(raw, (bool, np.bool_)):
        raise ValueError(f"row {line}: {column} must be numeric")
    try:
        return float(raw)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"row {line}: {column}={raw!r} is not a number") from exc


def _parse_bool(raw: Any, line: int) -> bool:
    if isinstance(raw, bool):
        return raw
    text = "" if raw is None else str(raw).strip().lower()
    if text in _TRUE:
        return True
    if text in _FALSE:
        return False
    raise ValueError(f"row {line}: removed={raw!r} is not yes/no")


def _text(raw: Any) -> str:
    if raw is None:
        return ""
    if isinstance(raw, float) and raw.is_integer():
        return str(int(raw))
    return str(raw).strip()


def _identifier(raw: Any) -> str:
    if isinstance(raw, Real) and not math.isfinite(raw):
        raise ValueError("item_id must be finite")
    return _text(raw)


def register_from_rows(
    rows: Iterable[Mapping[str, Any]],
    scheme: str,
    revisions: Sequence[str] = (),
    *,
    default_revision: str = "A",
) -> WeightRegister:
    """Build a register from column mappings (CSV/XLSX rows). Blank rows are
    skipped; row numbers in errors count the header as row 1."""
    records = []
    for line, row in enumerate(rows, start=2):
        if all(_text(v) == "" for v in row.values()):
            continue
        missing = [c for c in _REQUIRED if _text(row.get(c)) == ""]
        if missing and not _parse_bool(row.get("removed"), line):
            raise ValueError(f"row {line}: missing {missing}")
        records.append(
            RegisterItem(
                item_id=_identifier(row.get("item_id")),
                description=_text(row.get("description")),
                group_code=_text(row.get("group_code")),
                mass_t=_parse_float(row.get("mass_t"), "mass_t", line, 0.0)
                if _parse_bool(row.get("removed"), line)
                else _parse_float(row.get("mass_t"), "mass_t", line),
                vcg_m=_parse_float(row.get("vcg_m"), "vcg_m", line, 0.0),
                lcg_m=_parse_float(row.get("lcg_m"), "lcg_m", line, 0.0),
                tcg_m=_parse_float(row.get("tcg_m"), "tcg_m", line, 0.0),
                status=_text(row.get("status")) or WeightStatus.ESTIMATED.value,
                revision=_text(row.get("revision")) or default_revision,
                removed=_parse_bool(row.get("removed"), line),
                length_m=_parse_float(row.get("length_m"), "length_m", line, 0.0),
                breadth_m=_parse_float(row.get("breadth_m"), "breadth_m", line, 0.0),
                height_m=_parse_float(row.get("height_m"), "height_m", line, 0.0),
                note=_text(row.get("note")),
            )
        )
    return WeightRegister(scheme, tuple(records), tuple(revisions))


def write_register_csv(register: WeightRegister, path: str | Path) -> Path:
    path = Path(path)
    with path.open("w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=REGISTER_COLUMNS)
        writer.writeheader()
        writer.writerows(_register_rows(register))
    return path


def _check_header(header):
    seen = set()
    for name in header:
        if name in seen:
            raise ValueError(f"duplicate register column {name!r}")
        seen.add(name)


def read_register_csv(
    path: str | Path, scheme: str, revisions: Sequence[str] = ()
) -> WeightRegister:
    with Path(path).open(newline="", encoding="utf-8-sig") as handle:
        reader = csv.DictReader(handle)
        reader.fieldnames = [_text(h) for h in reader.fieldnames or []]
        _check_header(reader.fieldnames)
        rows = list(reader)
    return register_from_rows(rows, scheme, revisions)


def rollup_rows(result: Rollup) -> list[dict[str, Any]]:
    rows = []
    for row in (*result.groups, result.total):
        rows.append({c: getattr(row, c) for c in ROLLUP_COLUMNS})
    return rows


def write_rollup_csv(result: Rollup, path: str | Path) -> Path:
    path = Path(path)
    with path.open("w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=ROLLUP_COLUMNS)
        writer.writeheader()
        writer.writerows(rollup_rows(result))
    return path


def write_register_xlsx(
    register: WeightRegister, path: str | Path, result: Rollup | None = None
) -> Path:
    """Write a ``register`` sheet and, when given, a ``rollup`` sheet."""
    from openpyxl import Workbook

    path = Path(path)
    book = Workbook()
    sheet = book.active
    sheet.title = "register"
    sheet.append(list(REGISTER_COLUMNS))
    for row in _register_rows(register):
        sheet.append([row[c] for c in REGISTER_COLUMNS])
    if result is not None:
        roll = book.create_sheet("rollup")
        roll.append(list(ROLLUP_COLUMNS))
        for row in rollup_rows(result):
            roll.append([row[c] for c in ROLLUP_COLUMNS])
    book.save(path)
    return path


def read_register_xlsx(
    path: str | Path,
    scheme: str,
    revisions: Sequence[str] = (),
    *,
    sheet: str = "register",
) -> WeightRegister:
    from openpyxl import load_workbook

    book = load_workbook(Path(path), read_only=True, data_only=True)
    try:
        if sheet not in book.sheetnames:
            raise ValueError(f"sheet {sheet!r} not found in {book.sheetnames}")
        values = list(book[sheet].iter_rows(values_only=True))
    finally:
        book.close()
    if not values:
        raise ValueError(f"sheet {sheet!r} is empty")
    # data_only makes an uncached formula indistinguishable from a blank.
    formulas = load_workbook(Path(path), read_only=True, data_only=False)
    try:
        for cells, cached in zip(formulas[sheet].iter_rows(), values):
            for cell, value in zip(cells, cached):
                if cell.data_type == "f" and value is None:
                    raise ValueError(f"{cell.coordinate}: formula has no cached result")
    finally:
        formulas.close()
    header = [_text(h) for h in values[0]]
    _check_header(header)
    rows = [dict(zip(header, row)) for row in values[1:]]
    return register_from_rows(rows, scheme, revisions)
