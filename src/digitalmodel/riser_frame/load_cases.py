"""Riser load cases (operating, extreme, survival, accidental) and their sea states.

The cases live in ``data/riser_load_cases/data.json``: names and factor
identifiers in the sense of API STD 2RD and DNV-ST-F201, never factor values and
never standard text. A factor value comes from the caller (no citation getter
holds these factors at this revision); without one the frame reports the
dependent utilisation as not computed.

Sea states come from rows already held in the repository:

* ``wave_scatter``: the significant wave height at a stated non-exceedance
  probability of the Hs marginal of a counted scatter diagram (linear within the
  bin), with the most frequent Tp bin of that Hs bin (bin midpoint);
* ``regional_metocean``: Hs, Tp and surface current at a stated return period
  of a regional extremes row (no interpolation between return periods).
"""
from __future__ import annotations

import json
from dataclasses import dataclass, field
from functools import lru_cache
from pathlib import Path
from typing import Mapping

import numpy as np

from digitalmodel.common import validate

ROOT = Path(__file__).resolve().parents[3]
DATA = ROOT / "data" / "riser_load_cases"
WAVE_SCATTER = ROOT / "data" / "wave_scatter" / "data.json"
REGIONAL = ROOT / "data" / "regional_metocean" / "data.json"
CATEGORIES = ("operating", "extreme", "survival", "accidental")


@lru_cache(maxsize=1)
def catalogue() -> dict:
    """Load and validate data.json against schema.json; raise ValueError on a defect."""
    import jsonschema

    data = json.loads((DATA / "data.json").read_text(encoding="utf-8"))
    schema = json.loads((DATA / "schema.json").read_text(encoding="utf-8"))
    try:
        jsonschema.validate(data, schema)
    except jsonschema.ValidationError as exc:
        raise ValueError(f"riser load cases: {exc.message}") from exc
    ids = [case["id"] for case in data["load_cases"]]
    if len(set(ids)) != len(ids):
        raise ValueError("riser load cases: duplicate load case id")
    if sorted({case["category"] for case in data["load_cases"]}) != sorted(CATEGORIES):
        raise ValueError("riser load cases: every category needs one case")
    for case in data["load_cases"]:
        for standard in case["standards"]:
            for factor_id in standard["factor_ids"]:
                if factor_id not in data["factor_ids"]:
                    raise ValueError(f"riser load cases: unknown factor id {factor_id}")
    return data


def load_case(case_id: str) -> dict:
    for case in catalogue()["load_cases"]:
        if case["id"] == case_id:
            return case
    raise ValueError(f"unknown load case {case_id!r}")


def site(site_id: str) -> dict:
    for row in catalogue()["sites"]:
        if row["id"] == site_id:
            return row
    raise ValueError(f"unknown site {site_id!r}")


def check_factors(factors: Mapping[str, float] | None) -> dict[str, float]:
    """Refuse unknown factor ids and nonpositive, nonfinite or nonnumeric values."""
    known = catalogue()["factor_ids"]
    out: dict[str, float] = {}
    if factors is None:
        return out
    if not isinstance(factors, Mapping):
        raise TypeError("factors must be a mapping")
    for key, value in factors.items():
        if not isinstance(key, str) or key not in known:
            raise ValueError(f"unknown factor id {key!r}")
        try:
            out[key] = validate.positive(f"factor {key}", value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
    return out


def _record(path: Path, key: str, row_id: str) -> dict:
    for row in json.loads(path.read_text(encoding="utf-8"))[key]:
        if row["id"] == row_id:
            return row
    raise ValueError(f"{path.parent.name} has no row {row_id!r}")


def hs_at_non_exceedance(record: dict, probability: float) -> tuple[float, float]:
    """Use nonnegative Hs, positive Tp, nonnegative bin counts and probability in (0, 1)."""
    probability = validate.in_range("probability", probability, 0, 1, low_inclusive=False, high_inclusive=False)
    hs_edges = validate.non_negative_values("hs_edges_m", record["hs_edges_m"])
    tp_edges = validate.non_negative_values("tp_edges_s", record["tp_edges_s"])
    counts = validate.non_negative_values("counts", record["counts"])
    if (hs_edges.ndim != 1 or tp_edges.ndim != 1 or min(hs_edges.size, tp_edges.size) < 2
            or tp_edges[0] <= 0 or np.any(np.diff(hs_edges) <= 0) or np.any(np.diff(tp_edges) <= 0)
            or counts.shape != (hs_edges.size - 1, tp_edges.size - 1)):
        raise ValueError("need increasing Hs and positive Tp edges and a count per bin")
    totals = counts.sum(axis=1)
    total = validate.finite("total count", totals.sum())
    if total <= 0:
        raise ValueError(f"scatter row {record['id']} holds no counts")
    target, running = probability * total, 0.0
    for i, count in enumerate(totals):
        if count and running + count >= target:
            hs = hs_edges[i] + (target - running) / count * (hs_edges[i + 1] - hs_edges[i])
            j = int(np.argmax(counts[i]))
            return hs, (tp_edges[j] + tp_edges[j + 1]) / 2
        running += count
    raise ValueError("non-exceedance not reached")  # pragma: no cover - totals sum to total


@dataclass(frozen=True)
class SeaState:
    """Sea state of one load case at one site; None with a reason where not held."""

    load_case: str
    category: str
    event: str
    site: str
    hs_m: float | None
    tp_s: float | None
    current_m_s: float | None
    sources: tuple[str, ...]
    reasons: dict = field(default_factory=dict)

    @property
    def current_gap(self) -> str | None:
        """Only an explicit configuration rule permits a missing current."""
        if self.current_m_s is None and load_case(self.load_case)["metocean"]["current"]["source"] != "configuration":
            return self.reasons.get("surface_current_m_s", "required regional current is missing")
        return None


def sea_state(case_id: str, site_id: str) -> SeaState:
    """Use catalogue IDs and finite regional series (nonnegative Hs and current, positive Tp)."""
    if not isinstance(case_id, str) or not isinstance(site_id, str):
        raise TypeError("case_id and site_id must be catalogue IDs")
    case, where = load_case(case_id), site(site_id)
    values: dict[str, float | None] = {"hs_m": None, "tp_s": None, "current_m_s": None}
    sources, reasons = [where["label"]], {}
    for part in ("waves", "current"):
        rule = case["metocean"][part]
        if rule["source"] == "wave_scatter":
            record = _record(WAVE_SCATTER, "records", where["wave_scatter_id"])
            values["hs_m"], values["tp_s"] = hs_at_non_exceedance(record, rule["probability"])
            sources.append(f"data/wave_scatter {record['id']}, Hs at {rule['probability']:g} non-exceedance")
        elif rule["source"] == "regional_metocean":
            region = _record(REGIONAL, "regions", where["regional_metocean_id"])
            period = validate.positive("return period", rule["return_period_years"])
            periods = validate.non_negative_values("return periods", region["return_periods_years"])
            if periods.ndim != 1 or period not in periods:
                raise ValueError(f"region {region['id']} holds no {period:g}-year values")
            at = int(np.flatnonzero(periods == period)[0])
            names = ("hs_m", "tp_s") if part == "waves" else ("surface_current_m_s",)
            for name in names:
                series = region["extremes"].get(name)
                if series is None or len(series) <= at:
                    reasons[name] = f"region {region['id']} holds no {name}"
                    continue
                column = validate.non_negative_values(name, series)
                if column.ndim != 1:
                    raise ValueError(f"{name} must be a 1-D regional series")
                key = "current_m_s" if name == "surface_current_m_s" else name
                values[key] = validate.positive(name, column[at]) if name == "tp_s" else float(column[at])
            sources.append(f"data/regional_metocean {region['id']} {region['locator']}, {period:g}-year {part}")
        else:
            reasons["current_m_s"] = "configuration current used; no operating current profile is held"
    return SeaState(case["id"], case["category"], case["event"], where["id"], values["hs_m"],
                    values["tp_s"], values["current_m_s"], tuple(sources), reasons)


def design_case_factor_id(case_id: str) -> str:
    """The API STD 2RD design case factor identifier of a load case."""
    for standard in load_case(case_id)["standards"]:
        if standard["code_id"] == "API-STD-2RD":
            return standard["factor_ids"][0]
    raise ValueError(f"load case {case_id} names no API STD 2RD factor")
