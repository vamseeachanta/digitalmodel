# ABOUTME: Stranded/deferred barrels aggregate across fields as a low/high range (#894).
"""Aggregate stranded and deferred barrels across a set of fields.

For each field the stranded volume is the recovery gap times the oil in place::

    stranded = max(analog_recovery - observed_recovery, 0) * OOIP

computed once with the low analog recovery and once with the high one, so the
result is a range, never a point. A field whose observed recovery already
reaches the analog strands nothing (the gap is not allowed to go negative and
offset other fields).

``deferred_mmbbl`` holds production deferred by interventions not performed
(for example, from a rig-supply shortfall). It is reported apart from the
recovery gap and is not added to it, because the gap may already include it.

Value is stranded volume times a gross price range (no royalty, cost or
discounting): low volume at the low price, high volume at the high price.

Accepted domain: OOIP finite and > 0 (MMbbl); each recovery a fraction in
[0, 1] with analog low <= analog high; deferred volume finite and >= 0
(MMbbl); prices finite and >= 0 (USD/bbl) with low <= high. Booleans, None,
NaN, text, complex, time and masked values are refused for every input.
``observed_recovery`` is the expected ultimate recovery under the current
plan, not the volume recovered to date; recovered to date would count barrels
the current plan will still produce, and the stranded range would be too high.

``load_field_recoveries`` reads an integer only in plain decimal form (``1000``,
``-3``, as in the YAML 1.2 core schema) and a float only with a dot. YAML 1.1
base-60 forms (``1:30`` = 90, ``12:30:00`` = 45000), leading-zero octal
(``010`` = 8), ``0x``/``0b`` forms and base-60 floats stay text, so the
validators refuse them with a TypeError. Explicit numeric tags on these
forms raise ValueError during loading.

``reconcile_with_resource`` sets the stranded range beside a basin resource
range (for example a technically recoverable resource, TRR) and gives the share:
smallest share = stranded low / resource high, largest = stranded high /
resource low. The stranded volume is oil (MMbbl) while a resource is often
quoted in oil equivalent (MMboe); the share treats 1 bbl as 1 boe, so it is a
screening check, not a like-for-like ratio. Resource bounds must be finite and
> 0 (MMboe) with low <= high.

A result that overflows a float from finite inputs (a volume, value or share
of inf) raises ValueError.

Inputs are the caller's; this module holds no field data.
"""

from __future__ import annotations

import math
import re
from dataclasses import dataclass
from fractions import Fraction
from pathlib import Path

import numpy as np
import yaml

from digitalmodel.common.validate import in_range, non_negative, non_negative_values, positive

from ._yaml import UniqueKeyLoader

_INT_TAG = "tag:yaml.org,2002:int"
_FLOAT_TAG = "tag:yaml.org,2002:float"


class _DecimalSafeLoader(UniqueKeyLoader):
    """SafeLoader reading plain decimal integers and dotted floats, no YAML 1.1 forms."""


_DecimalSafeLoader.yaml_implicit_resolvers = {
    first: [(tag, rx) for tag, rx in pairs if tag not in (_INT_TAG, _FLOAT_TAG)]
    for first, pairs in yaml.SafeLoader.yaml_implicit_resolvers.items()
}
_DecimalSafeLoader.add_implicit_resolver(
    _INT_TAG, re.compile(r"^[-+]?(?:0|[1-9][0-9_]*)$"), list("-+0123456789")
)
# PyYAML's float pattern without its base-60 alternative.
_DecimalSafeLoader.add_implicit_resolver(
    _FLOAT_TAG,
    re.compile(
        r"""^(?:[-+]?(?:[0-9][0-9_]*)\.[0-9_]*(?:[eE][-+][0-9]+)?
        |\.[0-9][0-9_]*(?:[eE][-+][0-9]+)?
        |[-+]?\.(?:inf|Inf|INF)
        |\.(?:nan|NaN|NAN))$""",
        re.X,
    ),
    list("-+0123456789."),
)


def _construct_decimal(loader, node):
    # Explicit tags bypass implicit resolution. Require the same scalar spelling.
    if (not isinstance(node, yaml.ScalarNode)
            or loader.resolve(yaml.ScalarNode, node.value, (True, False)) != node.tag):
        raise ValueError(f"expected a decimal number at line {node.start_mark.line + 1}")
    return yaml.SafeLoader.yaml_constructors[node.tag](loader, node)


_DecimalSafeLoader.add_constructor(_INT_TAG, _construct_decimal)
_DecimalSafeLoader.add_constructor(_FLOAT_TAG, _construct_decimal)


def _load_yaml_text(stream):
    """Parse one YAML document with safe tags and YAML 1.2 core numbers."""
    return yaml.load(stream, Loader=_DecimalSafeLoader)  # noqa: S506


def _finite_result(name, value):
    """Refuse a result that overflowed from finite inputs (F1 of the #7104 report)."""
    if not math.isfinite(value):
        raise ValueError(f"{name} is not finite ({value}); the inputs overflow a float")
    return value


_REQUIRED = ("name", "ooip_mmbbl", "observed_recovery",
             "analog_recovery_low", "analog_recovery_high")


@dataclass(frozen=True)
class FieldRecovery:
    """One field's oil in place, observed recovery and analog recovery range."""

    name: str
    ooip_mmbbl: float
    observed_recovery: float
    analog_recovery_low: float
    analog_recovery_high: float
    deferred_mmbbl: float = 0.0

    def __post_init__(self) -> None:
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError(f"name must be non-empty text, got {self.name!r}")
        set_ = lambda k, v: object.__setattr__(self, k, v)  # noqa: E731
        set_("ooip_mmbbl", positive("ooip_mmbbl", self.ooip_mmbbl))
        for key in ("observed_recovery", "analog_recovery_low", "analog_recovery_high"):
            set_(key, in_range(key, getattr(self, key), 0.0, 1.0))
        set_("deferred_mmbbl", non_negative("deferred_mmbbl", self.deferred_mmbbl))
        if self.analog_recovery_low > self.analog_recovery_high:
            raise ValueError(
                f"{self.name}: analog_recovery_low {self.analog_recovery_low} "
                f"exceeds analog_recovery_high {self.analog_recovery_high}"
            )

    def stranded_range_mmbbl(self) -> tuple[float, float]:
        """Return (low, high) stranded volume in MMbbl."""
        gap = lambda r: max(r - self.observed_recovery, 0.0) * self.ooip_mmbbl  # noqa: E731
        return gap(self.analog_recovery_low), gap(self.analog_recovery_high)


@dataclass(frozen=True)
class StrandedBarrels:
    """Aggregate range; volumes in MMbbl, values in billion USD."""

    stranded_low_mmbbl: float
    stranded_high_mmbbl: float
    deferred_mmbbl: float
    value_low_busd: float
    value_high_busd: float
    per_field: dict[str, tuple[float, float]]


def aggregate_stranded_barrels(
    fields, price_low_usd_per_bbl, price_high_usd_per_bbl
) -> StrandedBarrels:
    """Sum the stranded range over ``fields`` and value it at a price range."""
    p_low = non_negative("price_low_usd_per_bbl", price_low_usd_per_bbl)
    p_high = non_negative("price_high_usd_per_bbl", price_high_usd_per_bbl)
    if p_low > p_high:
        raise ValueError(f"price_low_usd_per_bbl {p_low} exceeds price_high_usd_per_bbl {p_high}")
    fields = list(fields)
    if not fields:
        raise ValueError("fields must hold at least one FieldRecovery")
    per_field: dict[str, tuple[float, float]] = {}
    for f in fields:
        if not isinstance(f, FieldRecovery):
            raise TypeError(f"fields must hold FieldRecovery items, got {type(f).__name__}")
        if f.name in per_field:
            raise ValueError(f"duplicate field name {f.name!r}")
        per_field[f.name] = f.stranded_range_mmbbl()
    for name, (f_low, f_high) in per_field.items():
        _finite_result(f"{name} stranded_high_mmbbl", f_high)
    low = _finite_result("stranded_low_mmbbl", sum(v[0] for v in per_field.values()))
    high = _finite_result("stranded_high_mmbbl", sum(v[1] for v in per_field.values()))
    # MMbbl * USD/bbl = 1e6 USD; / 1e3 gives billion USD.
    return StrandedBarrels(
        stranded_low_mmbbl=low,
        stranded_high_mmbbl=high,
        deferred_mmbbl=_finite_result("deferred_mmbbl", sum(f.deferred_mmbbl for f in fields)),
        value_low_busd=_finite_result("value_low_busd", low * p_low / 1e3),
        value_high_busd=_finite_result("value_high_busd", high * p_high / 1e3),
        per_field=per_field,
    )


def load_field_recoveries(path: str | Path) -> list[FieldRecovery]:
    """Read a YAML file with a ``fields`` list of FieldRecovery mappings."""
    with open(path, encoding="utf-8") as fh:
        data = _load_yaml_text(fh)
    if not isinstance(data, dict) or not isinstance(data.get("fields"), list):
        raise ValueError(f"{path}: expected a top-level 'fields' list")
    out = []
    for i, row in enumerate(data["fields"]):
        if not isinstance(row, dict):
            raise ValueError(f"{path}: fields[{i}] must be a mapping")
        missing = [k for k in _REQUIRED if k not in row]
        if missing:
            raise ValueError(f"{path}: fields[{i}] lacks {', '.join(missing)}")
        out.append(FieldRecovery(**row))
    return out


@dataclass(frozen=True)
class InterventionDeferral:
    """Oil deferred through the scenario horizon and its gross value in billion USD."""

    deferred_low_mmbbl: float
    deferred_high_mmbbl: float
    value_low_busd: float
    value_high_busd: float


def intervention_deferral(
    wells_deferred_by_class, low_bbl_per_well, high_bbl_per_well,
    price_low_usd_per_bbl, price_high_usd_per_bbl,
) -> InterventionDeferral:
    """Value missed interventions separately from the ultimate recovery gap.

    Supply the nonempty class-by-year matrix of ``wells_deferred`` rows from
    one ``hp_modu_supply.run_scenario`` with common rig-days per well. Nested
    pressure classes share rigs, so the largest shortfall each year gives
    the minimum unmet well count. Fractional wells are allowed. Each year's
    demand must exclude repeat counts of earlier missed interventions.

    Each 1-D bbl/well series gives the incremental oil still deferred at the
    horizon per missed intervention in each year, net of catch-up. The same
    bounds apply to all classes. Prices are scalar USD/bbl. All inputs must
    be finite nonnegative reals with low <= high (relative tolerance 1e-9).
    Gross values exclude costs and discounting. These volumes may overlap
    both field deferrals and stranded oil and must be reported separately.
    """
    wells = non_negative_values("wells_deferred_by_class", wells_deferred_by_class)
    if wells.ndim != 2 or not wells.size:
        raise ValueError("wells_deferred_by_class must be a nonempty class-by-year matrix")
    missed = wells.max(axis=0)
    low = non_negative_values("low_bbl_per_well", low_bbl_per_well)
    high = non_negative_values("high_bbl_per_well", high_bbl_per_well)
    if low.shape != missed.shape or high.shape != missed.shape:
        raise ValueError("low_bbl_per_well and high_bbl_per_well need one value per year")
    for lo, hi in zip(low, high):
        if not math.isclose(lo, hi, rel_tol=1e-9) and lo > hi:
            raise ValueError("low_bbl_per_well exceeds high_bbl_per_well")
    p_low = non_negative("price_low_usd_per_bbl", price_low_usd_per_bbl)
    p_high = non_negative("price_high_usd_per_bbl", price_high_usd_per_bbl)
    if not math.isclose(p_low, p_high, rel_tol=1e-9) and p_low > p_high:
        raise ValueError("price_low_usd_per_bbl exceeds price_high_usd_per_bbl")

    # Clamp roundoff reversals without mutating caller arrays.
    with np.errstate(over="ignore"):
        lo_vol = float(np.sum(missed * (np.minimum(low, high) / 1e6)))
        hi_vol = float(np.sum(missed * (high / 1e6)))
    return InterventionDeferral(
        _finite_result("deferred_low_mmbbl", lo_vol),
        _finite_result("deferred_high_mmbbl", hi_vol),
        _finite_result("value_low_busd", lo_vol * (min(p_low, p_high) / 1e3)),
        _finite_result("value_high_busd", hi_vol * (p_high / 1e3)),
    )


@dataclass(frozen=True)
class ResourceCheck:
    """Stranded range as a share of a basin resource range (fractions)."""

    share_low: float
    share_high: float
    exceeds_resource: bool


def _volume_key(value):
    """Compare validated scalars without rounding exact volumes to binary64."""
    if isinstance(value, (np.ndarray, np.generic)):
        value = value.item()
    if isinstance(value, (float, np.floating)):
        return Fraction(*value.as_integer_ratio())
    return value


def reconcile_with_resource(
    result, resource_low_mmboe, resource_high_mmboe
) -> ResourceCheck:
    """Compare a StrandedBarrels range with a resource range in MMboe.

    ``exceeds_resource`` is True when the high stranded volume is above the
    low resource bound, a sign that the field inputs or the resource basis
    need review before the aggregate is quoted.

    Accepted domain: ``result`` is a StrandedBarrels whose stranded volumes
    are finite and >= 0 MMbbl with low <= high (a hand-built result is checked
    too); each resource bound is finite and > 0 MMboe with low <= high.
    Booleans, NaN, None, complex, dates, durations, masked entries and text
    are refused.
    """
    if not isinstance(result, StrandedBarrels):
        raise TypeError(f"result must be StrandedBarrels, got {type(result).__name__}")
    s_low = non_negative("stranded_low_mmbbl", result.stranded_low_mmbbl)
    s_high = non_negative("stranded_high_mmbbl", result.stranded_high_mmbbl)
    high_key = _volume_key(result.stranded_high_mmbbl)
    if _volume_key(result.stranded_low_mmbbl) > high_key:
        raise ValueError(f"stranded_low_mmbbl {s_low} exceeds stranded_high_mmbbl {s_high}")
    r_low = positive("resource_low_mmboe", resource_low_mmboe)
    r_high = positive("resource_high_mmboe", resource_high_mmboe)
    low_key = _volume_key(resource_low_mmboe)
    if low_key > _volume_key(resource_high_mmboe):
        raise ValueError(f"resource_low_mmboe {r_low} exceeds resource_high_mmboe {r_high}")
    return ResourceCheck(
        share_low=_finite_result("share_low", s_low / r_high),
        share_high=_finite_result("share_high", s_high / r_low),
        exceeds_resource=high_key > low_key,
    )
