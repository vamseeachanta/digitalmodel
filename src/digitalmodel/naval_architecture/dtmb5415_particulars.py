"""
ABOUTME: DTMB 5415 main particulars and test conditions from the SIMMAN 2008
geometry page (issue 7715), with the gaps that block a Holtrop-Mennen run.

Source: SIMMAN 2008, "US Navy Combatant, DTMB 5415, Geometry and Conditions",
http://www.simman2008.dk/5415/5415_geometry.htm (retrieved 2026-12-25, page
SHA-256 in the fixture). Values are held, with a provenance marker on every
field, in ``tests/fixtures/test_vectors/marine/dtmb5415_particulars.yaml``.

What this module does not establish:

* primary towing-tank readback (see dtmb5415_tank_comparison for the
  provisional INSEAN 2340 comparison using a secondary transcription);
* the Holtrop-Mennen inputs the page does not state: waterplane coefficient
  CWP, sonar-dome (bulb) transverse area ABT and its centre height hB,
  immersed transom area AT, and the stern-shape coefficient Cstern
  (J. Holtrop and G.G.J. Mennen, Int. Shipbuilding Progress 29 (335), 1982,
  pp. 166-167). The hull IGES on the same page defines the first four; the
  run recorded in ``dtmb5415_hull_integration.yaml`` integrates them
  (``integrated_hull_inputs``). Cstern is not established by it.

The page repeats the FORCE model speeds (0.86, 1.75, 2.57 m/s) and Fn for the
INSEAN (Lpp 5.719 m) and IIHR (Lpp 3.048 m) models. Fn on Lpp and the stated
speed cannot both hold for those rows; ``speed_fn_consistent`` reports it and
``speeds_from_froude`` gives the speeds implied by the stated Fn.
Standard gravity is assumed for these checks. The geometry page does not state g.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Dict, List

import yaml

#: Standard gravity [m/s^2], assumed for Froude calculations.
G = 9.80665

_FIXTURE = ("tests", "fixtures", "test_vectors", "marine",
            "dtmb5415_particulars.yaml")
_HULL_FIXTURE = "dtmb5415_hull_integration.yaml"

#: Holtrop-Mennen inputs the SIMMAN 2008 page does not state.
_HOLTROP_GAPS = {
    "cwp": "waterplane coefficient: not stated; integrated from the hull IGES (integrated_hull_inputs)",
    "abt_m2": "sonar-dome transverse area at the stem: not stated",
    "hb_m": "centre height of ABT above the keel: not stated",
    "at_m2": "immersed transom area at rest: not stated",
    "cstern": "stern-shape coefficient: a judgement of section shape, not stated",
    "tank_ct": "primary readback not established, only a secondary INSEAN series",
}


def _fixture_path() -> Path:
    here = Path(__file__).resolve()
    for parent in here.parents:
        cand = parent.joinpath(*_FIXTURE)
        if cand.is_file():
            return cand
    raise FileNotFoundError(
        "dtmb5415_particulars.yaml not found - requires a repo checkout with "
        "tests/fixtures/test_vectors/marine/"
    )


def load() -> Dict:
    """The fixture as stored, with provenance markers."""
    return yaml.safe_load(_fixture_path().read_text(encoding="utf-8"))


def condition(condition_id: str) -> Dict:
    """Stated values of one condition as a flat dict; gaps are ``None``."""
    rows = load()["conditions"]
    if condition_id not in rows:
        raise KeyError(f"unknown condition {condition_id!r}; one of {sorted(rows)}")
    return {k: f["value"] for k, f in rows[condition_id]["values"].items()}


def _speeds_m_s(row: Dict) -> List[float]:
    if "speeds_m_s" in row:
        return list(row["speeds_m_s"])
    return [u * 1852.0 / 3600.0 for u in row["speeds_kn"]]


def speed_fn_consistent(condition_id: str, abs_tol: float = 2e-3) -> bool:
    """True when every stated speed gives the stated Fn on Lpp within ``abs_tol``."""
    row = condition(condition_id)
    root = math.sqrt(G * row["lpp_m"])
    return all(abs(u / root - fn) <= abs_tol
               for u, fn in zip(_speeds_m_s(row), row["froude_numbers"]))


def speeds_from_froude(condition_id: str) -> List[float]:
    """Speeds [m/s] implied by the stated Fn on the condition's Lpp."""
    row = condition(condition_id)
    root = math.sqrt(G * row["lpp_m"])
    return [fn * root for fn in row["froude_numbers"]]


def prismatic_coefficient(condition_id: str = "full_scale") -> float | None:
    """Derived CP = CB / CM, or None if either coefficient is not established."""
    row = condition(condition_id)
    if row["cb"] is None or row["cm"] is None:
        return None
    return row["cb"] / row["cm"]


def holtrop_input_gaps() -> Dict[str, str]:
    """Holtrop-Mennen inputs that are not established for DTMB 5415."""
    return dict(_HOLTROP_GAPS)


def integrated_results() -> Dict:
    """INSEAN model geometry and scaled areas from the IGES reference run."""
    path = _fixture_path().with_name(_HULL_FIXTURE)
    return yaml.safe_load(path.read_text(encoding="utf-8"))["integration"]


def tank_records() -> tuple[Dict, List[Dict]]:
    """Source manifest and selected INSEAN 2340 runs, including repeats."""
    directory = _fixture_path().with_name("dtmb5415")
    sources = yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
    runs = yaml.safe_load((directory / "runs.yml").read_text(encoding="utf-8"))
    return sources, runs


def integrated_hull_inputs(condition_id: str = "full_scale") -> Dict:
    """CWP, ABT, hB and AT integrated from the SIMMAN 2008 hull IGES.

    The run is at the INSEAN model (scale 24.830, draft 0.248 m); full scale
    is that run scaled by 24.830 (areas by its square). ``abt_m2`` is 0: the
    still-water line meets the stem forward of the sonar-dome nose, so the
    section there has no immersed area, and ``hb_m`` is ``None``. Only the
    ``full_scale`` and ``insean_pmm_bare`` conditions are covered.
    """
    if condition_id not in ("full_scale", "insean_pmm_bare"):
        raise KeyError(
            f"{condition_id!r}: the integration is held at the INSEAN draft only; "
            "one of ['full_scale', 'insean_pmm_bare']"
        )
    integration = integrated_results()
    res = integration["results"]
    key = "full_scale" if condition_id == "full_scale" else "value"
    return {
        "cwp": res["cwp_on_stated_lwl_bwl"]["value"],
        "abt_m2": res["abt_m2_at_stem"][key],
        "hb_m": None,
        "at_m2": res["at_m2"][key],
        "provenance": "integrated",
        "iges_sha256": integration["iges_sha256"],
    }
