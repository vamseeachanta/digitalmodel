"""One-dimensional tolerance stack-up screen (screening).

Engine of the planned Deckhand MCP tool ``tolerance_stackup_1d``
(issue #8063, part of epic #8069).

Method
------
Each link of the chain is a dimension with ``nominal``, upper deviation
``plus`` and lower deviation ``minus`` (both magnitudes >= 0, in the user's
length unit) and a ``direction`` of +1 (adds to the gap) or -1 (subtracts).
The gap is ``sum(direction * dimension)``.

- Worst case: every link at the limit that widens (or narrows) the gap.
  ``max = sum(d * (nominal + plus))`` over d = +1 links plus
  ``sum(d * (nominal - minus))`` over d = -1 links; ``min`` the reverse.
- RSS (root-sum-square, statistical): each link is centred on the middle of its
  band, ``mean_i = nominal + (plus - minus) / 2``, with half-band
  ``t_i = (plus + minus) / 2``. The gap mean is ``sum(d_i * mean_i)`` and the
  RSS half-band ``sqrt(sum t_i^2)``. The gap standard deviation is
  ``sqrt(sum sigma_i^2)`` with ``sigma_i = t_i / k_i``: ``k_i`` = 3 for a normal
  link whose band is +/- 3 sigma (``sigma_level``, default 3), ``sqrt(3)`` for
  uniform and ``sqrt(6)`` for symmetric triangular. With every link normal at
  3 sigma the RSS half-band is 3 gap sigma. The normal-tail fraction out of
  specification uses the gap as normal (central limit assumption, stated).
- Monte Carlo: each link sampled from its stated distribution at a fixed seed;
  mean, standard deviation, percentiles (0.135 and 99.865 are the +/- 3 sigma
  points of a normal gap) and the counted fraction out of specification.
- Process capability, NIST/SEMATECH e-Handbook of Statistical Methods,
  section 6.1.6: ``Cp = (USL - LSL) / (6 sigma)``,
  ``Cpk = min(USL - mu, mu - LSL) / (3 sigma)``.

The worst-case and RSS expressions are the closed forms of the linear sum
(derived here). ASME Y14.5 concepts (datums, bonus tolerance from material
condition) are not modelled: give each link as its effective size tolerance.

Design-for-manufacture feature checks (issue #8063 item 2) are in
``dfm_check.cad_feature_feasibility_check``, not here.
"""

from __future__ import annotations

import math
from decimal import Decimal
from numbers import Real
from typing import Any, Mapping, Sequence

import numpy as np

__all__ = [
    "SCREENING_NOTICE",
    "METHODS",
    "DISTRIBUTIONS",
    "process_capability",
    "tolerance_stackup_1d",
]

SCREENING_NOTICE = (
    "Screening calculation only: a linear one-dimensional stack with "
    "independent links. Geometric tolerances, datum shifts and bonus tolerance "
    "are not modelled; a released design needs the drawing's own tolerance "
    "analysis."
)
METHODS = ("worst_case", "rss", "monte_carlo")
DISTRIBUTIONS = ("normal", "uniform", "triangular")
MAX_SAMPLES = 2_000_000
MIN_SAMPLES = 1_000
PERCENTILES = (0.135, 2.5, 50.0, 97.5, 99.865)

REFERENCES = [
    "NIST/SEMATECH e-Handbook of Statistical Methods, section 6.1.6 "
    "'What is Process Capability?': Cp, Cpk, Cpu, Cpl",
    "Worst-case and root-sum-square linear stack-up: closed form of the linear sum (derived here)",
    "Uniform sigma = half-band / sqrt(3); symmetric triangular sigma = half-band / sqrt(6)",
]


def _number(name: str, value: Any, *, minimum: float | None = None) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise TypeError(f"{name} must be a real number")
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite")
    if minimum is not None and value < minimum:
        raise ValueError(f"{name} must be >= {minimum}")
    return value


def process_capability(
    mean: float, sigma: float, lsl: float | None = None, usl: float | None = None
) -> dict[str, float | None]:
    """Cp, Cpk, Cpu and Cpl (NIST/SEMATECH e-Handbook 6.1.6).

    A one-sided specification gives only its own index; Cp needs both limits.
    Zero sigma returns ``None`` (capability not defined).
    """
    mu = _number("mean", mean)
    s = _number("sigma", sigma, minimum=0.0)
    lo = None if lsl is None else _number("lsl", lsl)
    hi = None if usl is None else _number("usl", usl)
    if lo is not None and hi is not None and hi <= lo:
        raise ValueError("upper specification must exceed the lower")
    if s == 0.0:
        return {"cp": None, "cpk": None, "cpu": None, "cpl": None}
    cpu = None if hi is None else (hi - mu) / (3.0 * s)
    cpl = None if lo is None else (mu - lo) / (3.0 * s)
    cp = None if (lo is None or hi is None) else (hi - lo) / (6.0 * s)
    sided = [c for c in (cpu, cpl) if c is not None]
    return {"cp": cp, "cpk": min(sided) if sided else None, "cpu": cpu, "cpl": cpl}


def _link(i: int, raw: Any, sigma_level: float) -> dict[str, Any]:
    if not isinstance(raw, Mapping):
        raise TypeError(f"link {i} must be a mapping")
    name = str(raw.get("name", f"link {i + 1}"))
    nominal = _number(f"{name} nominal", raw.get("nominal"))
    if "tol" in raw:
        if "plus" in raw or "minus" in raw:
            raise ValueError(f"{name} cannot combine tol with plus or minus")
        plus = minus = _number(f"{name} tol", raw["tol"], minimum=0.0)
    else:
        plus = _number(f"{name} plus", raw.get("plus"), minimum=0.0)
        minus = _number(f"{name} minus", raw.get("minus"), minimum=0.0)
    direction = raw.get("direction", 1)
    if isinstance(direction, (bool, np.bool_)) or direction not in (1, -1):
        raise ValueError(f"{name} direction must be +1 or -1")
    dist = str(raw.get("distribution", "normal")).strip().lower()
    if dist not in DISTRIBUTIONS:
        raise ValueError(f"{name} distribution must be one of {DISTRIBUTIONS}")
    half = (plus + minus) / 2.0
    if dist == "normal":
        k = _number(f"{name} sigma_level", raw.get("sigma_level", sigma_level))
        if k <= 0:
            raise ValueError(f"{name} sigma_level must be > 0")
    elif dist == "uniform":
        k = math.sqrt(3.0)
    else:
        k = math.sqrt(6.0)
    return {
        "name": name,
        "nominal": nominal,
        "plus": plus,
        "minus": minus,
        "direction": int(direction),
        "distribution": dist,
        "mean": nominal + (plus - minus) / 2.0,
        "half_band": half,
        "sigma": half / k,
    }


def _normal_out_of_spec(mu: float, s: float, lo: float | None, hi: float | None) -> float:
    if s == 0.0:
        out = (lo is not None and mu < lo) or (hi is not None and mu > hi)
        return 100.0 if out else 0.0
    frac = 0.0
    if lo is not None:
        frac += 0.5 * math.erfc((mu - lo) / (s * math.sqrt(2.0)))
    if hi is not None:
        frac += 0.5 * math.erfc((hi - mu) / (s * math.sqrt(2.0)))
    return 100.0 * frac


def _within(lo_v: float, hi_v: float, lo: float | None, hi: float | None) -> bool | None:
    if lo is None and hi is None:
        return None
    return (lo is None or lo_v >= lo) and (hi is None or hi_v <= hi)


def tolerance_stackup_1d(
    dimension_chain: Sequence[Mapping[str, Any]],
    method: str = "worst_case",
    samples: int = 100_000,
    lower_spec: float | None = None,
    upper_spec: float | None = None,
    sigma_level: float = 3.0,
    seed: int = 0,
) -> dict[str, Any]:
    """Stack a one-dimensional tolerance chain by worst case, RSS or Monte Carlo.

    ``dimension_chain`` is a sequence of mappings with ``nominal`` and either
    ``tol`` (symmetric) or ``plus`` and ``minus`` (deviation magnitudes), plus
    optional ``name``, ``direction`` (+1 or -1, default +1), ``distribution``
    (normal, uniform or triangular, default normal) and ``sigma_level`` (the
    band is +/- sigma_level sigma for a normal link). ``lower_spec`` and
    ``upper_spec`` are the gap's specification limits, either optional.
    Worst case and RSS are always returned; ``limits`` holds the chosen
    method's gap range, and Monte Carlo runs only when chosen.
    """
    if isinstance(dimension_chain, (str, bytes)) or not isinstance(dimension_chain, Sequence):
        raise TypeError("dimension_chain must be a sequence of mappings")
    if len(dimension_chain) == 0:
        raise ValueError("dimension_chain needs at least one link")
    method = str(method).strip().lower()
    if method not in METHODS:
        raise ValueError(f"method must be one of {METHODS}")
    k_default = _number("sigma_level", sigma_level)
    if k_default <= 0:
        raise ValueError("sigma_level must be > 0")
    lo = None if lower_spec is None else _number("lower_spec", lower_spec)
    hi = None if upper_spec is None else _number("upper_spec", upper_spec)
    if lo is not None and hi is not None and hi <= lo:
        raise ValueError("upper_spec must exceed lower_spec")

    links = [_link(i, raw, k_default) for i, raw in enumerate(dimension_chain)]
    # Sum drawing dimensions in decimal before comparing inclusive endpoints.
    centre = low = high = Decimal(0)
    for lk in links:
        d = lk["direction"]
        value = d * Decimal(str(lk["nominal"]))
        plus, minus = Decimal(str(lk["plus"])), Decimal(str(lk["minus"]))
        centre += value
        low += value - (minus if d > 0 else plus)
        high += value + (plus if d > 0 else minus)
    nominal, wc_min, wc_max = float(centre), float(low), float(high)
    worst = {"min": wc_min, "max": wc_max, "within_spec": _within(wc_min, wc_max, lo, hi)}

    mean = float((low + high) / 2)
    rss_half = math.sqrt(sum(lk["half_band"] ** 2 for lk in links))
    sigma = math.sqrt(sum(lk["sigma"] ** 2 for lk in links))
    rss = {
        "mean": mean,
        "half_band": rss_half,
        "min": mean - rss_half,
        "max": mean + rss_half,
        "sigma": sigma,
        "percent_out_of_spec": None if lo is None and hi is None
        else _normal_out_of_spec(mean, sigma, lo, hi),
        "capability": process_capability(mean, sigma, lo, hi),
    }
    # links that share a name are summed, so the shares always total 100 %
    contrib: dict[str, float] = {}
    for lk in links:
        share = 100.0 * lk["sigma"] ** 2 / sigma**2 if sigma > 0 else 0.0
        contrib[lk["name"]] = contrib.get(lk["name"], 0.0) + share

    warnings: list[str] = []
    if not math.isclose(rss_half, 3 * sigma, rel_tol=1e-14):
        warnings.append(
            "RSS limits use the half-bands; gap sigma uses each link's own distribution "
            "(the RSS band is then not 3 gap sigma)"
        )
    if lo is not None or hi is not None:
        warnings.append("RSS out-of-specification fraction takes the gap as normal")

    result: dict[str, Any] = {
        "method": method,
        "gap_nominal": nominal,
        "worst_case": worst,
        "rss": rss,
        "variance_contribution_percent": contrib,
        "links": links,
    }
    if method == "monte_carlo":
        n = samples
        if isinstance(n, bool) or not isinstance(n, int) or not MIN_SAMPLES <= n <= MAX_SAMPLES:
            raise ValueError(f"samples must be an integer in [{MIN_SAMPLES}, {MAX_SAMPLES}]")
        rng = np.random.default_rng(seed)
        gap = np.zeros(n)
        for lk in links:
            m, t = lk["mean"], lk["half_band"]
            if lk["distribution"] == "normal":
                x = rng.normal(m, lk["sigma"], n)
            elif lk["distribution"] == "uniform":
                x = rng.uniform(m - t, m + t, n)
            else:
                x = rng.triangular(m - t, m, m + t, n) if t > 0 else np.full(n, m)
            gap += lk["direction"] * x
        if low == high:
            gap.fill(mean)
        minimum, maximum = float(gap.min()), float(gap.max())
        if minimum == maximum:
            mc_mean, mc_std = minimum, 0.0
        else:
            mc_mean, mc_std = float(gap.mean()), float(gap.std(ddof=1))
        pct = {f"{p:g}": float(v) for p, v in zip(PERCENTILES, np.percentile(gap, PERCENTILES))}
        out = None
        if lo is not None or hi is not None:
            bad = np.zeros(n, dtype=bool)
            if lo is not None:
                bad |= gap < lo
            if hi is not None:
                bad |= gap > hi
            out = 100.0 * float(bad.mean())
        result["monte_carlo"] = {
            "samples": n,
            "seed": seed,
            "mean": mc_mean,
            "std": mc_std,
            "min": minimum,
            "max": maximum,
            "percentiles": pct,
            "percent_out_of_spec": out,
            "capability": process_capability(mc_mean, mc_std, lo, hi),
        }
        result["limits"] = {"min": pct["0.135"], "max": pct["99.865"]}
    elif method == "rss":
        result["limits"] = rss
    else:
        result["limits"] = worst
    result.update(
        {
            "specification": {"lower": lo, "upper": hi},
            "warnings": warnings,
            "not_established": [
                "design-for-manufacture feature checks: see dfm_check.cad_feature_feasibility_check",
            ],
            "screening_notice": SCREENING_NOTICE,
            "references": list(REFERENCES),
        }
    )
    return result
