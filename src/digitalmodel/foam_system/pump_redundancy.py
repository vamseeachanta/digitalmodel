"""Fire-water pump redundancy screen: independent full-capacity pump systems.

The check asks whether the fire-water supply has at least ``N`` mutually
independent pump systems, each able on its own to deliver a stated fraction of
the design fire-water demand at the required head. ``N`` and the fraction are
cited, edition-keyed criteria. The bundled historical values (two independent
100 % systems, NORSOK S-DP-001 Rev. 2, 1996, 11.5, as supplied in issue #3821)
are superseded and tests-only; current values are caller-supplied with their
own citation.

Model, per pump system *i* with deliverable flow ``Q_i`` at head ``H_i``:

    qualifies_i  <=>  f * Q_demand <= Q_i   and   H_demand <= H_i
    independent(i, j) <=> every declared common-mode category differs

Identifiers are matched with case and inner spacing ignored, so "Gen-1" and
"gen-1" name the same source; the spelling given is kept for display.

The result is the largest set of qualifying systems that are pairwise
independent; the requirement is met when its size is at least ``N``.

Independence is judged only from the common-mode categories the caller
declares (for example ``power``, ``driver``, ``fire_area``, ``suction``). Every
system must declare the same, non-empty set of categories, so a missing entry
is refused rather than read as independence. Physical separation, fire and
explosion rating of the pump rooms, start logic, diesel fuel endurance, ring
main sectioning and the parallel operation of several pumps inside one system
are not calculated. ``Q_i`` must be read from the pump curve or test record at
the required head and carries its own citation; it has no default.

Unit basis: NIST SP 811 (2008), appendix B.8 (gallon (U.S.), foot, hour);
conversion uses digitalmodel.units' shared Pint registry.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from itertools import combinations
import math
from pathlib import Path
from types import MappingProxyType
from typing import Any, Mapping, Sequence

import yaml

from digitalmodel.common.limits import within_limit
from digitalmodel.foam_system.sizing import Citation
from digitalmodel.units import ureg

LIBRARY_PATH = Path(__file__).resolve().parent / "data" / "fire_water_pump_criteria.yml"
SCHEMA_VERSION = 1
#: Brute-force independent-set search is exact; this bound keeps it cheap.
MAX_SYSTEMS = 16

_FLOW_UNITS = {
    "L/min": "liter / minute",
    "m3/h": "meter**3 / hour",
    "gpm": "gallon / minute",
}
_HEAD_UNITS = {"m": "meter", "ft": "foot"}


def _positive(value: Any, name: str) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number")
    value = float(value)
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and > 0")
    return value


def _text(value: Any, name: str) -> str:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{name} must be a non-empty string")
    return value.strip()


def _citation(value: Any, name: str) -> Citation:
    if not isinstance(value, Citation):
        raise ValueError(f"{name} must be a Citation")
    for part in ("standard", "edition", "clause"):
        _text(getattr(value, part), f"{name}.{part}")
    return value


def _mode_key(value: str) -> str:
    """Match key of a common-mode identifier: case and inner spacing ignored (F7, #7993)."""
    return "".join(value.split()).casefold()


def _flow_lpm(value: float, unit: str) -> float:
    if unit not in _FLOW_UNITS:
        raise ValueError(f"flow unit must be one of {sorted(_FLOW_UNITS)}")
    return ureg.Quantity(value, _FLOW_UNITS[unit]).to("liter / minute").magnitude


def _head_m(value: float, unit: str) -> float:
    if unit not in _HEAD_UNITS:
        raise ValueError(f"head unit must be one of {sorted(_HEAD_UNITS)}")
    return ureg.Quantity(value, _HEAD_UNITS[unit]).to("meter").magnitude


# -- criteria ----------------------------------------------------------------


@dataclass(frozen=True)
class PumpRedundancyCriteria:
    """Required count of independent systems and the capacity fraction of each.

    ``status="superseded"`` values are regression inputs and need explicit
    opt-in; ``status="project"`` identifies caller-supplied criteria, not
    verified compliance with a current standard.
    """

    standard: str
    edition: str
    status: str
    required_independent_systems: int
    capacity_fraction: float
    citation: Citation

    def __post_init__(self) -> None:
        _text(self.standard, "standard")
        _text(self.edition, "edition")
        if self.status not in ("superseded", "project"):
            raise ValueError("status must be 'superseded' or 'project'")
        n = self.required_independent_systems
        if type(n) is not int or n < 1:
            raise ValueError("required_independent_systems must be an integer >= 1")
        _positive(self.capacity_fraction, "capacity_fraction")
        _citation(self.citation, "citation")
        if (self.citation.standard, self.citation.edition) != (
            self.standard,
            self.edition,
        ):
            raise ValueError("citation standard and edition must match the criteria")

    def require(self, *, allow_test_criteria: bool = False) -> PumpRedundancyCriteria:
        """Refuse superseded (test-only) criteria unless explicitly opted in."""
        if type(allow_test_criteria) is not bool:
            raise ValueError("allow_test_criteria must be an explicit boolean")
        if self.status == "superseded" and not allow_test_criteria:
            raise ValueError(
                "superseded criteria are for tests only; explicit opt-in required"
            )
        return self


class _UniqueKeyLoader(yaml.SafeLoader):
    """Reject silent overwrites of edition names and criteria fields."""

    def construct_mapping(self, node, deep=False):
        self.flatten_mapping(node)
        mapping = {}
        for key_node, value_node in node.value:
            key = self.construct_object(key_node, deep=deep)
            try:
                if key in mapping:
                    raise ValueError(f"duplicate YAML key: {key!r}")
            except TypeError as exc:
                raise ValueError("YAML mapping keys must be scalar") from exc
            mapping[key] = self.construct_object(value_node, deep=deep)
        return mapping


_ROW_KEYS = {
    "standard",
    "edition",
    "status",
    "required_independent_systems",
    "capacity_fraction",
    "citation",
}
_CITATION_KEYS = {"standard", "edition", "clause", "note"}


def _row(name: str, row: Any) -> PumpRedundancyCriteria:
    if not isinstance(row, dict) or set(row) != _ROW_KEYS:
        raise ValueError(f"{name}: criteria row must have exactly {sorted(_ROW_KEYS)}")
    cite = row["citation"]
    if (
        not isinstance(cite, dict)
        or not {"standard", "edition", "clause"} <= set(cite)
        or not set(cite) <= _CITATION_KEYS
    ):
        raise ValueError(f"{name}: citation needs standard, edition and clause")
    return PumpRedundancyCriteria(
        standard=row["standard"],
        edition=row["edition"],
        status=row["status"],
        required_independent_systems=row["required_independent_systems"],
        capacity_fraction=row["capacity_fraction"],
        citation=Citation(**{k: str(v) for k, v in cite.items()}),
    )


def get_pump_criteria(key: str, path: Path | None = None) -> PumpRedundancyCriteria:
    """Load an exact edition key; no latest-edition fallback or inherited values."""
    payload = yaml.load(
        (LIBRARY_PATH if path is None else Path(path)).read_text(encoding="utf-8"),
        Loader=_UniqueKeyLoader,
    )
    if (
        not isinstance(payload, dict)
        or type(payload.get("schema_version")) is not int
        or payload["schema_version"] != SCHEMA_VERSION
    ):
        raise ValueError(f"criteria library schema_version must be {SCHEMA_VERSION}")
    editions = payload.get("editions")
    if not isinstance(editions, dict) or not editions:
        raise ValueError("criteria library editions must be a non-empty mapping")
    # Validate every row, including unselected ones, to reject a corrupt library.
    validated = {name: _row(name, row) for name, row in editions.items()}
    if key not in validated:
        raise ValueError(
            f"unknown criteria edition {key!r}; available: {sorted(validated)}"
        )
    return validated[key]


# -- inputs ------------------------------------------------------------------


@dataclass(frozen=True)
class FireWaterDemand:
    """Design fire-water flow [L/min] and head at the pump discharge [m]."""

    flow_lpm: float
    head_m: float
    citation: Citation

    def __post_init__(self) -> None:
        object.__setattr__(self, "flow_lpm", _positive(self.flow_lpm, "flow_lpm"))
        object.__setattr__(self, "head_m", _positive(self.head_m, "head_m"))
        _citation(self.citation, "demand citation")

    @classmethod
    def from_units(
        cls,
        *,
        flow: float,
        flow_unit: str,
        head: float,
        head_unit: str,
        citation: Citation,
    ) -> FireWaterDemand:
        """Explicit units: flow in L/min, m3/h or gpm (U.S.); head in m or ft."""
        flow = _positive(flow, "flow")
        head = _positive(head, "head")
        return cls(_flow_lpm(flow, flow_unit), _head_m(head, head_unit), citation)


@dataclass(frozen=True)
class FireWaterPumpSystem:
    """One pump system: deliverable flow at its stated head, and common modes.

    ``flow_lpm`` is the flow the system delivers at ``head_m`` (pump curve or
    test record, cited). ``common_mode`` maps each category (power, driver,
    fire_area, suction, ...) to the identifier of what the system relies on.
    """

    name: str
    flow_lpm: float
    head_m: float
    common_mode: Mapping[str, str]
    citation: Citation

    def __post_init__(self) -> None:
        _text(self.name, "name")
        object.__setattr__(self, "flow_lpm", _positive(self.flow_lpm, "flow_lpm"))
        object.__setattr__(self, "head_m", _positive(self.head_m, "head_m"))
        if not isinstance(self.common_mode, Mapping) or not self.common_mode:
            raise ValueError(f"{self.name}: common_mode must be a non-empty mapping")
        modes = {}
        for k, v in self.common_mode.items():
            category = _text(k, f"{self.name}: common_mode category")
            if category in modes:
                raise ValueError(f"{self.name}: duplicate common_mode category {category!r}")
            modes[category] = _text(v, f"{self.name}: common_mode[{k!r}]")
        object.__setattr__(self, "common_mode", MappingProxyType(modes))
        _citation(self.citation, f"{self.name} citation")

    @classmethod
    def from_units(
        cls,
        *,
        name: str,
        flow: float,
        flow_unit: str,
        head: float,
        head_unit: str,
        common_mode: Mapping[str, str],
        citation: Citation,
    ) -> FireWaterPumpSystem:
        """Explicit units: flow in L/min, m3/h or gpm (U.S.); head in m or ft."""
        flow = _positive(flow, "flow")
        head = _positive(head, "head")
        return cls(
            name,
            _flow_lpm(flow, flow_unit),
            _head_m(head, head_unit),
            common_mode,
            citation,
        )


def independent(a: FireWaterPumpSystem, b: FireWaterPumpSystem) -> bool:
    """True when the two systems differ in every declared common-mode category.

    Identifiers are compared with case and inner spacing ignored.
    """
    if set(a.common_mode) != set(b.common_mode):
        raise ValueError(
            f"{a.name} and {b.name} declare different common-mode categories"
        )
    return all(
        _mode_key(a.common_mode[k]) != _mode_key(b.common_mode[k]) for k in a.common_mode
    )


# -- result ------------------------------------------------------------------


@dataclass(frozen=True)
class PumpSystemCheck:
    name: str
    required_flow_lpm: float
    flow_lpm: float
    flow_ok: bool
    head_ok: bool

    @property
    def qualifies(self) -> bool:
        return self.flow_ok and self.head_ok

    @property
    def flow_margin_lpm(self) -> float:
        return self.flow_lpm - self.required_flow_lpm


@dataclass(frozen=True)
class PumpRedundancyResult:
    demand: FireWaterDemand
    criteria: PumpRedundancyCriteria
    systems: tuple[FireWaterPumpSystem, ...]
    checks: tuple[PumpSystemCheck, ...]
    independent_set: tuple[str, ...]
    common_mode_pairs: tuple[tuple[str, str, tuple[str, ...]], ...] = field(
        default_factory=tuple
    )

    @property
    def required_flow_lpm(self) -> float:
        """f * Q_demand [L/min] each counted system must deliver on its own."""
        return self.criteria.capacity_fraction * self.demand.flow_lpm

    @property
    def independent_count(self) -> int:
        return len(self.independent_set)

    @property
    def meets_requirement(self) -> bool:
        """At least N pairwise-independent qualifying systems; no wider acceptance."""
        return within_limit(
            self.criteria.required_independent_systems, self.independent_count
        )

    @property
    def shortfall(self) -> int:
        """Independent qualifying systems still needed (0 when met)."""
        return max(
            0, self.criteria.required_independent_systems - self.independent_count
        )


def screen_pump_redundancy(
    demand: FireWaterDemand,
    systems: Sequence[FireWaterPumpSystem],
    criteria: PumpRedundancyCriteria,
    *,
    allow_test_criteria: bool = False,
) -> PumpRedundancyResult:
    """Largest pairwise-independent set of systems with f*Q_demand <= Q_i, H_demand <= H_i.

    Pairs of qualifying systems that share a common mode are listed with the
    shared categories, so the reason a system is not counted is visible.
    """
    criteria.require(allow_test_criteria=allow_test_criteria)
    if not isinstance(demand, FireWaterDemand):
        raise ValueError("demand must be a FireWaterDemand")
    systems = tuple(systems)
    if not systems:
        raise ValueError("at least one pump system is required")
    if len(systems) > MAX_SYSTEMS:
        raise ValueError(f"at most {MAX_SYSTEMS} pump systems are screened")
    if not all(isinstance(s, FireWaterPumpSystem) for s in systems):
        raise ValueError("systems must be FireWaterPumpSystem instances")
    names = [s.name for s in systems]
    if len(set(names)) != len(names):
        raise ValueError("pump system names must be unique")
    categories = set(systems[0].common_mode)
    for s in systems[1:]:
        if set(s.common_mode) != categories:
            raise ValueError(
                f"{s.name} declares common-mode categories {sorted(s.common_mode)}; "
                f"expected {sorted(categories)} as for {systems[0].name}"
            )

    required = criteria.capacity_fraction * demand.flow_lpm
    checks = tuple(
        PumpSystemCheck(
            name=s.name,
            required_flow_lpm=required,
            flow_lpm=s.flow_lpm,
            flow_ok=within_limit(required, s.flow_lpm),
            head_ok=within_limit(demand.head_m, s.head_m),
        )
        for s in systems
    )
    qualifying = [s for s, c in zip(systems, checks) if c.qualifies]

    shared = []
    for a, b in combinations(qualifying, 2):
        common = tuple(
            sorted(
                k
                for k in categories
                if _mode_key(a.common_mode[k]) == _mode_key(b.common_mode[k])
            )
        )
        if common:
            shared.append((a.name, b.name, common))

    best: tuple[FireWaterPumpSystem, ...] = ()
    for size in range(len(qualifying), 0, -1):
        for group in combinations(qualifying, size):
            if all(independent(a, b) for a, b in combinations(group, 2)):
                best = group
                break
        if best:
            break

    return PumpRedundancyResult(
        demand=demand,
        criteria=criteria,
        systems=systems,
        checks=checks,
        independent_set=tuple(s.name for s in best),
        common_mode_pairs=tuple(shared),
    )
