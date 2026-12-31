# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Estimate the capital cost of an LNG export terminal from public projects.

Method (a reference-class cost model, fitted, not assumed):

1. Read the public reference class exported by worldenergydata
   (``worldenergydata.cost.lng_reference_class``, file
   ``lng_cost_reference_class.csv``): one row per project with a USD cost at
   FID, capacity, region, development type, concept, cost scope and the
   public BLS PPI escalation factor from the cost's money year to 2026.
2. Restate each FID cost in 2026 USD with that factor and take the unit cost
   ``c = cost / capacity`` in USD per tonne per annum (tpa).
3. Fit ordinary least squares on ``ln c`` with indicator factors for
   brownfield, floating, integrated-upstream scope, unknown scope,
   Australia and other regions (North America is the base), and
   ``ln(capacity / 10 mtpa)`` for scale. Each coefficient ``b`` is a cost
   multiplier ``exp(b)``; the scale term gives total cost proportional to
   ``capacity ** (1 + b_scale)``.
4. Predict a project's median unit cost as ``exp(x0 . b)`` with a prediction
   interval from Student's t on ``n - p`` degrees of freedom and variance
   ``s^2 (1 + x0' (X'X)^-1 x0)``.
5. Condition the sanction estimate on what happened after FID on completed
   projects: the empirical distribution of like-for-like cost growth
   (latest against FID cost, same currency and scope, operating projects).

Rows are excluded, with the reason recorded, when they have no USD FID cost,
an EPC-only scope (not comparable with whole-plant costs), or a blank
development type. Nothing is filled by assumption. Escalation uses one public
index path for all rows; it is a declared method choice, not a measured plant
cost index. Results are screening estimates (AACE Class 5 order of
accuracy) for comparison and teaching, not a budget.

Runnable example with the committed reference class::

    python -m digitalmodel.economics.lng_terminal_cost \
        --reference-class tests/field_development/data/lng_cost_reference_class.csv
"""

from __future__ import annotations

import argparse
import csv
import json
import math
from dataclasses import asdict, dataclass
from pathlib import Path
from typing import Iterable, Sequence

import numpy as np
from scipy import stats

__all__ = [
    "FACTORS",
    "AtCompletion",
    "Estimate",
    "OverrunReference",
    "ProjectSpec",
    "ReferenceProject",
    "UnitCostModel",
    "at_completion",
    "estimate",
    "factor_table",
    "fit_unit_cost_model",
    "load_reference_class",
    "overrun_reference",
    "sensitivity",
    "worked_example",
]

REFERENCE_CAPACITY_MTPA = 10.0
REGIONS = ("north_america", "australia", "other")
SCOPES = ("liquefaction_plant", "integrated_upstream", "unknown", "epc_only")
CONCEPTS = ("onshore", "nearshore", "floating")

# Factor name -> plain-language label. Order is the design-matrix order after
# the intercept.
FACTORS = {
    "brownfield": "Brownfield expansion (against greenfield)",
    "floating": "Floating unit (against onshore or nearshore)",
    "integrated_upstream": "Cost includes upstream wells and pipeline",
    "scope_unknown": "Cost scope not stated",
    "australia": "Australia (against North America)",
    "other_region": "Other regions (against North America)",
    "log_capacity": "Scale: ln(capacity / 10 mtpa)",
}


@dataclass(frozen=True)
class ReferenceProject:
    project_id: str
    name: str
    country: str
    region: str
    status: str
    fid_year: int | None
    capacity_mtpa: float
    development_type: str
    concept: str
    scope: str
    fid_cost_usd_mm: float | None
    latest_cost_usd_mm: float | None
    escalation_to_2026: float | None
    cost_growth_pct: float | None
    cost_growth_basis: str
    schedule_slip_months: int | None


@dataclass(frozen=True)
class ProjectSpec:
    """A project to estimate. Scope is the scope of cost the estimate covers."""

    name: str
    capacity_mtpa: float
    region: str = "north_america"
    brownfield: bool = False
    floating: bool = False
    scope: str = "liquefaction_plant"

    def __post_init__(self) -> None:
        if not (math.isfinite(self.capacity_mtpa) and self.capacity_mtpa > 0):
            raise ValueError("capacity_mtpa must be positive and finite")
        if self.region not in REGIONS:
            raise ValueError(f"region must be one of {REGIONS}")
        if self.scope not in ("liquefaction_plant", "integrated_upstream"):
            raise ValueError("scope must be liquefaction_plant or integrated_upstream")

    def row(self) -> np.ndarray:
        return np.array(
            [
                1.0,
                float(self.brownfield),
                float(self.floating),
                float(self.scope == "integrated_upstream"),
                0.0,
                float(self.region == "australia"),
                float(self.region == "other"),
                math.log(self.capacity_mtpa / REFERENCE_CAPACITY_MTPA),
            ]
        )


@dataclass(frozen=True)
class UnitCostModel:
    coefficients: dict[str, float]
    standard_errors: dict[str, float]
    covariance: list[list[float]]
    residual_sd: float
    r_squared: float
    n: int
    p: int
    used: tuple[str, ...]
    excluded: dict[str, str]
    residuals: dict[str, float]
    escalated: bool

    @property
    def base_usd_per_tpa(self) -> float:
        """Median 2026 USD per tpa: North America, greenfield, onshore, 10 mtpa."""
        return math.exp(self.coefficients["intercept"])

    def multipliers(self) -> dict[str, float]:
        return {k: math.exp(v) for k, v in self.coefficients.items() if k != "intercept"}

    def scale_exponent(self) -> float:
        """Exponent m in total cost proportional to capacity ** m."""
        return 1.0 + self.coefficients["log_capacity"]


@dataclass(frozen=True)
class Estimate:
    spec: ProjectSpec
    usd_per_tpa: float
    low_usd_per_tpa: float
    high_usd_per_tpa: float
    confidence: float
    total_usd_bn: float
    low_usd_bn: float
    high_usd_bn: float
    factor_multipliers: dict[str, float]


@dataclass(frozen=True)
class OverrunReference:
    """Like-for-like cost growth after FID on completed projects."""

    growth_pct: dict[str, float]
    quantiles: dict[str, float]
    mean_pct: float
    share_over_budget: float
    n: int
    subset: str


@dataclass(frozen=True)
class AtCompletion:
    sanction_usd_bn: float
    outcomes_usd_bn: dict[str, float]
    reference: str


def _num(value: str) -> float | None:
    value = value.strip()
    return float(value) if value else None


def _checked(row: dict, column: str, *, positive: bool) -> float | None:
    """Read a number; blank is None, NaN, infinity or (if positive) <= 0 is refused."""
    value = _num(row[column])
    if value is None:
        return None
    if not math.isfinite(value) or (positive and value <= 0):
        kind = "positive and finite" if positive else "finite"
        raise ValueError(f"{row['LNG_PROJECT_ID']}: {column} must be {kind}, got {value!r}")
    return value


def load_reference_class(path: str | Path) -> list[ReferenceProject]:
    """Read ``lng_cost_reference_class.csv`` from worldenergydata."""
    projects = []
    with Path(path).open(newline="", encoding="utf-8") as handle:
        for row in csv.DictReader(handle):
            region = row["REGION"]
            if region not in REGIONS:
                raise ValueError(f"{row['LNG_PROJECT_ID']}: unknown region {region!r}")
            scope = row["COST_SCOPE_CLASS"]
            if scope not in SCOPES:
                raise ValueError(f"{row['LNG_PROJECT_ID']}: unknown scope {scope!r}")
            capacity = _checked(row, "CAPACITY_MTPA", positive=True)
            if capacity is None:
                raise ValueError(f"{row['LNG_PROJECT_ID']}: CAPACITY_MTPA required")
            slip = _num(row["SCHEDULE_SLIP_MONTHS"])
            year = _num(row["FID_YEAR"])
            projects.append(
                ReferenceProject(
                    project_id=row["LNG_PROJECT_ID"],
                    name=row["LNG_PROJECT"],
                    country=row["COUNTRY"],
                    region=region,
                    status=row["STATUS"],
                    fid_year=int(year) if year is not None else None,
                    capacity_mtpa=capacity,
                    development_type=row["DEVELOPMENT_TYPE"],
                    concept=row["CONCEPT"],
                    scope=scope,
                    fid_cost_usd_mm=_checked(row, "FID_COST_USD_MM", positive=True),
                    latest_cost_usd_mm=_checked(row, "LATEST_COST_USD_MM", positive=True),
                    escalation_to_2026=_checked(row, "ESCALATION_TO_2026", positive=True),
                    cost_growth_pct=_checked(row, "COST_GROWTH_PCT", positive=False),
                    cost_growth_basis=row["COST_GROWTH_BASIS"],
                    schedule_slip_months=int(slip) if slip is not None else None,
                )
            )
    return projects


def _design_row(p: ReferenceProject) -> list[float]:
    return [
        1.0,
        float(p.development_type == "brownfield"),
        float(p.concept == "floating"),
        float(p.scope == "integrated_upstream"),
        float(p.scope == "unknown"),
        float(p.region == "australia"),
        float(p.region == "other"),
        math.log(p.capacity_mtpa / REFERENCE_CAPACITY_MTPA),
    ]


def _exclusion(p: ReferenceProject, escalate: bool) -> str | None:
    if p.fid_cost_usd_mm is None:
        return "no USD cost at FID"
    if p.scope == "epc_only":
        return "EPC contract only, not comparable with plant cost"
    if p.development_type not in ("greenfield", "brownfield"):
        return "development type not stated"
    if escalate and p.escalation_to_2026 is None:
        return "no escalation factor"
    return None


def fit_unit_cost_model(
    projects: Iterable[ReferenceProject], *, escalate: bool = True
) -> UnitCostModel:
    """Fit the log-linear unit cost model. See the module docstring."""
    rows, y, used, excluded = [], [], [], {}
    for p in projects:
        reason = _exclusion(p, escalate)
        if reason:
            excluded[p.project_id] = reason
            continue
        cost = p.fid_cost_usd_mm * (p.escalation_to_2026 if escalate else 1.0)
        rows.append(_design_row(p))
        y.append(math.log(cost / p.capacity_mtpa))  # USD mm / mtpa = USD per tpa
        used.append(p.project_id)
    x = np.array(rows, dtype=float)
    yv = np.array(y, dtype=float)
    n, k = x.shape if x.size else (0, 8)
    if n <= k:
        raise ValueError(f"need more than {k} usable projects, got {n}")
    present = x[:, 1:].any(axis=0)
    if not present.all():
        missing = [name for name, ok in zip(FACTORS, present) if not ok]
        raise ValueError(f"no project carries factor(s) {missing}")
    if np.linalg.matrix_rank(x) < k:
        raise ValueError("unit cost design matrix is rank deficient")
    xtx_inv = np.linalg.inv(x.T @ x)
    beta = xtx_inv @ x.T @ yv
    resid = yv - x @ beta
    s2 = float(resid @ resid) / (n - k)
    cov = s2 * xtx_inv
    names = ("intercept",) + tuple(FACTORS)
    total = float(((yv - yv.mean()) ** 2).sum())
    return UnitCostModel(
        coefficients={nm: float(b) for nm, b in zip(names, beta)},
        standard_errors={nm: float(se) for nm, se in zip(names, np.sqrt(np.diag(cov)))},
        covariance=cov.tolist(),
        residual_sd=math.sqrt(s2),
        r_squared=1.0 - float(resid @ resid) / total,
        n=n,
        p=k,
        used=tuple(used),
        excluded=excluded,
        residuals={pid: float(r) for pid, r in zip(used, resid)},
        escalated=escalate,
    )


def estimate(model: UnitCostModel, spec: ProjectSpec, confidence: float = 0.8) -> Estimate:
    """Median unit and total cost with a two-sided prediction interval."""
    if not 0 < confidence < 1:
        raise ValueError("confidence must be between 0 and 1")
    x0 = spec.row()
    names = ("intercept",) + tuple(FACTORS)
    beta = np.array([model.coefficients[nm] for nm in names])
    cov = np.array(model.covariance)
    centre = float(x0 @ beta)
    var = model.residual_sd**2 + float(x0 @ cov @ x0)
    t = float(stats.t.ppf(0.5 + confidence / 2, model.n - model.p))
    half = t * math.sqrt(var)
    unit, low, high = (math.exp(centre + d) for d in (0.0, -half, half))
    mtpa = spec.capacity_mtpa
    multipliers = {
        nm: math.exp(model.coefficients[nm] * xv)
        for nm, xv in zip(names[1:], x0[1:])
        if xv != 0.0
    }
    return Estimate(
        spec=spec,
        usd_per_tpa=unit,
        low_usd_per_tpa=low,
        high_usd_per_tpa=high,
        confidence=confidence,
        total_usd_bn=unit * mtpa / 1000.0,
        low_usd_bn=low * mtpa / 1000.0,
        high_usd_bn=high * mtpa / 1000.0,
        factor_multipliers=multipliers,
    )


def overrun_reference(
    projects: Iterable[ReferenceProject],
    *,
    regions: Sequence[str] = REGIONS,
    label: str = "all regions",
) -> OverrunReference:
    """Growth from FID to latest cost on completed projects, like for like only."""
    growth = {
        p.project_id: p.cost_growth_pct
        for p in projects
        if p.status == "operating"
        and p.region in regions
        and p.cost_growth_pct is not None
        and math.isfinite(p.cost_growth_pct)
        and p.cost_growth_basis in ("latest_vs_announced", "reported_on_budget")
    }
    if len(growth) < 3:
        raise ValueError(f"need at least 3 completed projects for {label}, got {len(growth)}")
    values = np.array(sorted(growth.values()))
    quantiles = {
        f"P{q}": float(np.quantile(values, q / 100.0)) for q in (10, 50, 80, 90)
    }
    return OverrunReference(
        growth_pct=growth,
        quantiles=quantiles,
        mean_pct=float(values.mean()),
        share_over_budget=float((values > 0).mean()),
        n=len(values),
        subset=label,
    )


def at_completion(sanction_usd_bn: float, reference: OverrunReference) -> AtCompletion:
    """Apply the reference-class growth quantiles to a sanction estimate."""
    return AtCompletion(
        sanction_usd_bn=sanction_usd_bn,
        outcomes_usd_bn={
            k: sanction_usd_bn * (1 + v / 100.0) for k, v in reference.quantiles.items()
        },
        reference=reference.subset,
    )


@dataclass(frozen=True)
class SensitivityBar:
    factor: str
    low_usd_bn: float
    high_usd_bn: float
    note: str = ""


def sensitivity(
    model: UnitCostModel,
    spec: ProjectSpec,
    *,
    confidence: float = 0.8,
    capacity_range: tuple[float, float] = (5.0, 20.0),
    overrun: OverrunReference | None = None,
    adders_usd_bn: dict[str, float] | None = None,
    support: dict[str, int] | None = None,
    min_support: int = 3,
    region_scope: dict[str, str] | None = None,
) -> list[SensitivityBar]:
    """Total cost when one factor changes at a time, ranked by swing.

    Factors that change the unit cost come from the fitted model; capacity is
    varied over ``capacity_range`` at the fitted scale exponent; the overrun
    bar spans the reference-class P10 to P90 growth; ``adders_usd_bn`` adds
    scope outside the plant (for example a feed pipeline) as a one-sided bar.

    ``support`` maps factor name to the number of fitted projects carrying it;
    a brownfield or floating bar is left out when its support is below
    ``min_support``. ``region_scope`` gives the cost scope to use when the
    region changes, so that a region is compared on the basis its projects
    reported (for example ``{"australia": "integrated_upstream"}``).
    """
    base = estimate(model, spec, confidence)
    bars: list[SensitivityBar] = []

    def total(**changes) -> float:
        return estimate(model, _replace(spec, **changes)).total_usd_bn

    lo_cap, hi_cap = capacity_range
    bars.append(
        SensitivityBar(
            "Capacity",
            total(capacity_mtpa=lo_cap),
            total(capacity_mtpa=hi_cap),
            f"{lo_cap:g} to {hi_cap:g} mtpa",
        )
    )
    region_scope = region_scope or {}
    for region in REGIONS:
        if region != spec.region:
            scope = region_scope.get(region, spec.scope)
            note = "cost including upstream, as reported there" if scope == "integrated_upstream" else ""
            bars.append(
                SensitivityBar(
                    f"Region: {region.replace('_', ' ')}",
                    base.total_usd_bn,
                    total(region=region, scope=scope),
                    note,
                )
            )
    for name, label in (("brownfield", "Brownfield"), ("floating", "Floating")):
        if support is not None and support.get(name, 0) < min_support:
            continue
        bars.append(SensitivityBar(label, base.total_usd_bn, total(**{name: not getattr(spec, name)})))
    bars.append(
        SensitivityBar(
            "Estimate uncertainty",
            base.low_usd_bn,
            base.high_usd_bn,
            f"{base.confidence:.0%} prediction interval",
        )
    )
    if overrun is not None:
        bars.append(
            SensitivityBar(
                "Overrun after FID",
                base.total_usd_bn * (1 + overrun.quantiles["P10"] / 100),
                base.total_usd_bn * (1 + overrun.quantiles["P90"] / 100),
                f"P10 to P90 of {overrun.subset}",
            )
        )
    for name, value in (adders_usd_bn or {}).items():
        bars.append(SensitivityBar(name, base.total_usd_bn, base.total_usd_bn + value))
    bars = [
        SensitivityBar(b.factor, *sorted((b.low_usd_bn, b.high_usd_bn)), b.note)
        for b in bars
    ]
    return sorted(bars, key=lambda b: b.high_usd_bn - b.low_usd_bn, reverse=True)


def factor_table(
    model: UnitCostModel, projects: Iterable[ReferenceProject], confidence: float = 0.8
) -> list[dict]:
    """Each factor's multiplier with its two-sided confidence range and support.

    Indicator factors give ``exp(b)``; the scale factor is reported as the
    multiplier on unit cost when capacity doubles, ``2 ** b``. ``projects``
    counts the fitted projects that carry the factor. ``range_excludes_one``
    is true when the range excludes 1 (a two-sided test at 1 - confidence);
    with few supporting projects that says little.
    """
    t = float(stats.t.ppf(0.5 + confidence / 2, model.n - model.p))
    by_id = {p.project_id: p for p in projects}
    used = [by_id[pid] for pid in model.used]
    rows = []
    for name in FACTORS:
        b, se = model.coefficients[name], model.standard_errors[name]
        if name == "log_capacity":
            f, n = (lambda v: 2.0**v), len(used)
        else:
            f = math.exp
            n = sum(1 for p in used if _design_row(p)[1 + list(FACTORS).index(name)] == 1.0)
        low, high = f(b - t * se), f(b + t * se)
        rows.append(
            {
                "factor": name,
                "label": FACTORS[name],
                "multiplier": f(b),
                "low": low,
                "high": high,
                "confidence": confidence,
                "projects": n,
                "range_excludes_one": bool(low > 1.0 or high < 1.0),
            }
        )
    return rows


def _replace(spec: ProjectSpec, **changes) -> ProjectSpec:
    values = asdict(spec)
    values.update(changes)
    return ProjectSpec(**values)


TYPICAL = ProjectSpec(name="Typical US Gulf Coast terminal, two 5 mtpa trains", capacity_mtpa=10.0)
VARIANTS = (
    ProjectSpec(name="Same plant as a brownfield expansion", capacity_mtpa=10.0, brownfield=True),
    ProjectSpec(name="One 5 mtpa train", capacity_mtpa=5.0),
    ProjectSpec(name="20 mtpa, four trains", capacity_mtpa=20.0),
    ProjectSpec(
        name="10 mtpa in Australia, cost including upstream (as reported there)",
        capacity_mtpa=10.0, region="australia", scope="integrated_upstream",
    ),
    ProjectSpec(
        name="10 mtpa elsewhere, cost including upstream (as reported there)",
        capacity_mtpa=10.0, region="other", scope="integrated_upstream",
    ),
)
# No floating variant: one fitted project carries the floating factor.
REGION_SCOPE = {"australia": "integrated_upstream", "other": "integrated_upstream"}


def worked_example(
    projects: list[ReferenceProject],
    *,
    pipeline_share: float | None = None,
    confidence: float = 0.8,
) -> dict:
    """Everything the article shows, as plain data.

    ``pipeline_share`` is a caller-cited ratio of feed pipeline to plant cost
    (for example 1.1 / 15.9 from one sanctioned project) for an adder bar.
    """
    model = fit_unit_cost_model(projects)
    nominal = fit_unit_cost_model(projects, escalate=False)
    typical = estimate(model, TYPICAL, confidence)
    overruns = {
        "all": overrun_reference(projects, label="all completed projects"),
        "north_america": overrun_reference(
            projects, regions=("north_america",), label="completed North American projects"
        ),
        "outside_north_america": overrun_reference(
            projects, regions=("australia", "other"), label="completed projects outside North America"
        ),
    }
    adders = {}
    if pipeline_share is not None:
        adders["Feed pipeline"] = typical.total_usd_bn * pipeline_share
    factors = factor_table(model, projects, confidence)
    region_key = "north_america" if TYPICAL.region == "north_america" else "outside_north_america"
    bars = sensitivity(
        model,
        TYPICAL,
        confidence=confidence,
        overrun=overruns[region_key],
        adders_usd_bn=adders,
        support={f["factor"]: f["projects"] for f in factors},
        region_scope=REGION_SCOPE,
    )

    def est(e: Estimate) -> dict:
        d = asdict(e)
        d["spec"] = asdict(e.spec)
        return d

    return {
        "method": "digitalmodel.economics.lng_terminal_cost",
        "basis": "2026 USD, FID costs escalated with the public BLS PPI blend; screening estimate",
        "model": {
            **{k: v for k, v in asdict(model).items() if k not in ("covariance",)},
            "base_usd_per_tpa": model.base_usd_per_tpa,
            "multipliers": model.multipliers(),
            "scale_exponent": model.scale_exponent(),
        },
        "factors": factors,
        "model_nominal": {
            "coefficients": nominal.coefficients,
            "residual_sd": nominal.residual_sd,
            "r_squared": nominal.r_squared,
            "n": nominal.n,
        },
        "typical": est(typical),
        "variants": [est(estimate(model, v, confidence)) for v in VARIANTS],
        "overrun": {k: asdict(v) for k, v in overruns.items()},
        "at_completion": {
            k: asdict(at_completion(typical.total_usd_bn, v)) for k, v in overruns.items()
        },
        "sensitivity": [asdict(b) for b in bars],
    }


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--reference-class", type=Path, required=True)
    parser.add_argument("--pipeline-share", type=float, default=None)
    parser.add_argument("--out", type=Path, default=None, help="write JSON here")
    args = parser.parse_args(argv)
    result = worked_example(
        load_reference_class(args.reference_class), pipeline_share=args.pipeline_share
    )
    text = json.dumps(result, indent=2, sort_keys=True)
    if args.out:
        args.out.write_text(text + "\n", encoding="utf-8")
    t = result["typical"]
    m = result["model"]
    print(
        f"n={m['n']} R2={m['r_squared']:.2f} sd={m['residual_sd']:.3f} "
        f"base={m['base_usd_per_tpa']:.0f} USD/tpa scale exponent={m['scale_exponent']:.2f}"
    )
    print(
        f"{t['spec']['name']}: USD {t['total_usd_bn']:.1f} bn "
        f"({t['low_usd_bn']:.1f} to {t['high_usd_bn']:.1f}, {t['confidence']:.0%})"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
