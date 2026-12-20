#!/usr/bin/env python3
# ABOUTME: GTM Demo 1 — DNV Freespan/VIV Analysis
# ABOUTME: Parametric screening: ~680 cases across pipelines and jumpers per DNV-RP-F105 (2006) Sec. 2.3
"""
GTM Demo 1: DNV Freespan / VIV Screening Analysis
====================================================

Screens free spans with the fatigue screening criteria of DNV-RP-F105, February 2006,
Sec. 2.3.3 (in-line) and 2.3.4 (cross-flow). The span limit is the one calculated by
digitalmodel.subsea.pipeline.free_span.SpanAllowableLength; the demo has no limit of its own:
  - 3 pipeline sizes (8", 12", 16") x 8 spans x 5 currents x 4 gap ratios = 480 cases
  - 1 jumper (8" rigid) x 8 spans x 5 currents x 5 gap ratios = 200 cases
  - Total: ~680 parametric cases

Produces:
  - 5 interactive Plotly charts
  - Branded HTML report via GTMReportBuilder
  - JSON results file with --from-cache support

Usage:
    cd digitalmodel
    PYTHONPATH=examples/demos/gtm:src uv run python \\
        examples/demos/gtm/demo_01_dnv_freespan_viv.py

    # Reuse cached results (skip recalculation):
    PYTHONPATH=examples/demos/gtm:src uv run python \\
        examples/demos/gtm/demo_01_dnv_freespan_viv.py --from-cache

    # Force recalculation even if cache exists:
    PYTHONPATH=examples/demos/gtm:src uv run python \\
        examples/demos/gtm/demo_01_dnv_freespan_viv.py --force
"""

from __future__ import annotations

import argparse
import json
import logging
import math
import re
import sys
import time
import warnings
from datetime import datetime, timezone
from numbers import Real
from pathlib import Path
from typing import Any, Dict, List, Optional, Tuple

# ---------------------------------------------------------------------------
# Imports — graceful handling
# ---------------------------------------------------------------------------
try:
    import numpy as np
    import pandas as pd
    import plotly.graph_objects as go
    from plotly.subplots import make_subplots
except ImportError as exc:
    print(f"[ERROR] Missing dependency: {exc}")
    print("        Install with: uv pip install numpy pandas plotly")
    sys.exit(1)

try:
    from report_template import GTMReportBuilder, COLORS, CHART_PALETTE
except ImportError:
    try:
        from examples.demos.gtm.report_template import GTMReportBuilder, COLORS, CHART_PALETTE
    except ImportError as exc:
        print(f"[ERROR] Cannot import report template: {exc}")
        print("        Ensure PYTHONPATH includes 'examples/demos/gtm' directory.")
        sys.exit(1)

try:
    from digitalmodel.subsea.pipeline.free_span import PipeSpanInput, SpanAllowableLength
    from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import (
        _added_mass_coefficient,
    )
except ImportError as exc:
    print(f"[ERROR] Cannot import digitalmodel: {exc}")
    print("        Ensure PYTHONPATH includes 'src'.")
    sys.exit(1)

# ---------------------------------------------------------------------------
# Logging
# ---------------------------------------------------------------------------
logging.basicConfig(
    level=logging.WARNING,
    format="%(levelname)s | %(name)s | %(message)s",
)
logger = logging.getLogger(__name__)

# ---------------------------------------------------------------------------
# Constants
# ---------------------------------------------------------------------------
SCRIPT_DIR = Path(__file__).resolve().parent
DATA_DIR = SCRIPT_DIR / "data"
OUTPUT_DIR = SCRIPT_DIR / "output"
RESULTS_DIR = SCRIPT_DIR / "results"
INPUTS_DIR = SCRIPT_DIR / "inputs"

# Committed default Sweep Config — the Baseline Run (reproduces today's exact 680-case
# matrix). Loaded only inside the recompute branch so --from-cache works without it (NBC-1).
DEFAULT_SWEEP_CONFIG_PATH = INPUTS_DIR / "demo_01_freespan.yml"

# Physical constants
SEAWATER_DENSITY = 1025.0       # kg/m3
GRAVITY = 9.80665               # m/s2
STEEL_DENSITY = 7850.0          # kg/m3
STEEL_YOUNGS_MODULUS = 207e9    # Pa
COATING_DENSITY = 950.0         # kg/m3
CONTENT_DENSITY = 800.0         # kg/m3 (oil-filled, conservative for freespan)

# Beam boundary condition coefficients
C_N_PINNED = math.pi**2         # sin(pi*x/L): omega = (pi/L)^2 * sqrt(EI/m)
C_N_FIXED = 22.373              # Fixed-fixed first mode
C_N_DEFAULT = C_N_PINNED        # Pinned supports give the lower frequency

CODE_REF = "DNV-RP-F105 (February 2006)"

# Factors of the screens, taken from the module that applies them.
GAMMA_IL = PipeSpanInput.gamma_IL           # Table 2-1
GAMMA_CF = PipeSpanInput.gamma_CF           # Table 2-1
GAMMA_ON_IL = PipeSpanInput.gamma_on_IL     # Table 2-2
GAMMA_ON_CF = PipeSpanInput.gamma_on_CF     # Table 2-2

# The module has no gap effect at and above e/D = 0.8 (Sec. 4.4.6 and 6.9.1), so any
# larger gap, mid-water included, is passed to it as one diameter.
GAP_RATIO_WITHOUT_SEABED_EFFECT = 1.0

# Parameter matrix — Pipelines
PIPELINE_SIZES = ["8in", "12in", "16in"]
PIPELINE_SPAN_LENGTHS_M = [10, 20, 30, 40, 50, 60, 70, 80]
CURRENT_VELOCITIES_MS = [0.2, 0.4, 0.6, 0.8, 1.0]
PIPELINE_GAP_RATIOS = [0.5, 1.0, 2.0, 5.0]

# Parameter matrix — Jumpers
JUMPER_SPAN_LENGTHS_M = [5, 10, 15, 20, 25, 30, 35, 40]
JUMPER_GAP_RATIOS = [0.5, 1.0, 2.0, 5.0, float("inf")]  # inf = mid-water

# Case contract: steel/exposed diameters and resolved support are explicit (audit 4274).
# The Results Store enriches the DataFrame with extra columns but MUST NOT mutate these dicts;
# a guard in main() asserts this set before save_results_json so a mutation regression fails loudly.
FROZEN_RESULT_KEYS = frozenset({
    "pipe_type", "nominal_size", "od_m", "wt_m", "span_m", "v_current_ms",
    "e_over_d", "f_n_hz", "v_r", "status", "max_allowable_span_m",
    "m_eff_kg_per_m", "case_id", "schedule",
    "od_exposed_m", "boundary_condition", "c_n", "max_allowable_span_status",
    "in_line_limit_m", "cross_flow_limit_m", "max_allowable_span_criterion",
})

# Default run identifier for the committed Baseline Run (the reference seed for the Store).
BASELINE_RUN_ID = "baseline"

# Allowed run_id character set. A run_id becomes a filesystem directory name under the Store
# (<base_dir>/parametric/demo_01/<run_id>/) and the per-run report dir, so it must be a single
# safe path segment: no separators, no "." / ".." traversal, no empty string (D1, path-traversal).
_RUN_ID_RE = re.compile(r"^[A-Za-z0-9._-]+$")


def validate_run_id(run_id: str) -> str:
    """Validate a run_id is a single safe path segment; return it unchanged if valid.

    Rejects empty string, ".", "..", and anything containing a character outside
    ``[A-Za-z0-9._-]`` (e.g. "/" or "\\" path separators). Raises ValueError with a clean
    message on rejection. "baseline" and ordinary names like "acme_q2" are accepted.
    """
    if not isinstance(run_id, str) or run_id in ("", ".", "..") or not _RUN_ID_RE.match(run_id):
        raise ValueError(
            f"invalid --run-id {run_id!r}: must match [A-Za-z0-9._-]+ and may not be "
            "'', '.', or '..' (it becomes a directory name in the Results Store)."
        )
    return run_id

# Demo identifier — the per-run report/store partition name (matches results_store.DEMO_ID).
DEMO_ID = "demo_01"

# Status labels. Either failure needs the fatigue analysis named in the clause.
STATUS_PASS = "PASS"                # both screens are fulfilled
STATUS_FAIL_IL = "FAIL_IL"          # Sec. 2.3.3 (in-line) is violated, Sec. 2.3.4 is not
STATUS_FAIL_CF = "FAIL_CF"          # Sec. 2.3.4 (cross-flow) is violated
STATUSES = (STATUS_PASS, STATUS_FAIL_IL, STATUS_FAIL_CF)
STATUS_NUMERIC = {status: code for code, status in enumerate(STATUSES)}
STATUS_COLORSCALE = [
    [0.0, COLORS["success"]],
    [0.5, "#ed8936"],
    [1.0, COLORS["danger"]],
]


# ---------------------------------------------------------------------------
# Data loaders
# ---------------------------------------------------------------------------

def _resolve_catalog_path(config_dir: Path, catalog_ref: str) -> Path:
    """Resolve a Sweep Config catalog reference to a concrete file path (FIX 2).

    An absolute ``catalog_ref`` is used as-is. A relative one is resolved against the yaml
    file's own directory (``config_dir``) so an ``--input`` yaml's catalogs take effect.
    The committed Baseline yaml (in inputs/) references ``data/pipelines.json`` while the
    catalog actually lives under ``SCRIPT_DIR/data`` (== DATA_DIR, a sibling of inputs/);
    if the yaml-relative path does not resolve to an existing file we fall back to
    ``DATA_DIR/<basename>`` so the Baseline run stays byte-identical.
    """
    ref = Path(catalog_ref)
    candidate = ref if ref.is_absolute() else (config_dir / ref)
    candidate = candidate.resolve()
    if candidate.is_file():
        return candidate
    fallback = DATA_DIR / ref.name
    return fallback.resolve()


def load_pipe_catalog(path: Optional[Path] = None) -> Tuple[Dict, List[Dict]]:
    """Load pipeline catalog from JSON. Returns (full_data, pipes_list).

    ``path`` is the resolved catalog file; when omitted it defaults to today's
    ``DATA_DIR/pipelines.json`` so the Baseline is unchanged.
    """
    if path is None:
        path = DATA_DIR / "pipelines.json"
    with open(path, "r") as f:
        data = json.load(f)
    return data, data["pipes"]


def load_jumper_catalog(path: Optional[Path] = None) -> Tuple[Dict, Dict]:
    """Load jumper catalog from JSON. Returns (full_data, common_properties).

    ``path`` is the resolved catalog file; when omitted it defaults to today's
    ``DATA_DIR/rigid_jumpers.json`` so the Baseline is unchanged.
    """
    if path is None:
        path = DATA_DIR / "rigid_jumpers.json"
    with open(path, "r") as f:
        data = json.load(f)
    return data, data["common_properties"]


def get_pipe_by_size(pipes: List[Dict], nominal_size: str) -> Optional[Dict]:
    """Find pipe entry by nominal size string, e.g. '8in'."""
    for pipe in pipes:
        if pipe["nominal_size"] == nominal_size:
            return pipe
    return None


def get_thickest_wt(pipe: Dict) -> Dict:
    """Return the thickest wall thickness entry for a pipe (most conservative for freespan)."""
    return max(pipe["wall_thicknesses"], key=lambda wt: wt["wt_m"])


def get_thinnest_wt(pipe: Dict) -> Dict:
    """Return the thinnest wall thickness entry for a pipe (worst case for VIV)."""
    return min(pipe["wall_thicknesses"], key=lambda wt: wt["wt_m"])


# ---------------------------------------------------------------------------
# Beam quantities of the coated pipe, and the DNV-RP-F105 screens of the module
# ---------------------------------------------------------------------------

def _require_finite(argument: str, value: float, *, positive: bool = False) -> None:
    """Reject nonnumeric, nonfinite and out-of-domain scalar inputs by name."""
    if (isinstance(value, bool) or not isinstance(value, Real)
            or not math.isfinite(value) or value < 0 or (positive and value == 0)):
        domain = "positive" if positive else "nonnegative"
        raise ValueError(f"{argument} must be a finite {domain} number")


def _validate_gap(e_over_d: float) -> None:
    """A zero gap is valid; a positive infinite gap denotes mid-water."""
    if isinstance(e_over_d, Real) and not isinstance(e_over_d, bool) and e_over_d == math.inf:
        return
    _require_finite("e_over_d", e_over_d)


def _boundary_condition_for_coefficient(c_n: float) -> str:
    """Resolve only coefficients defined here; other positive values are custom."""
    _require_finite("c_n", c_n, positive=True)
    if c_n == C_N_PINNED:
        return "pinned"
    if c_n == C_N_FIXED:
        return "fixed"
    return "custom"


def calc_second_moment_of_area(od_m: float, wt_m: float) -> float:
    """Second moment of area (I) for a hollow circular section [m4].

    I = pi/64 * (OD^4 - ID^4)
    """
    id_m = od_m - 2.0 * wt_m
    return math.pi / 64.0 * (od_m**4 - id_m**4)


def calc_mass_per_meter(
    od_m: float,
    wt_m: float,
    steel_density: float = STEEL_DENSITY,
    coating_thickness_m: float = 0.003,
    coating_density: float = COATING_DENSITY,
    content_density: float = CONTENT_DENSITY,
    e_over_d: float = GAP_RATIO_WITHOUT_SEABED_EFFECT,
) -> Dict[str, float]:
    """Calculate mass contributions per meter of pipe.

    Returns dict with steel, coating, content, added_mass, and effective total.
    ``od_m`` is steel OD; continuous coating defines the displaced-water diameter.
    Geometry and steel density must be positive, with 0 < wt_m < od_m/2.
    Coating thickness/density and content density may be zero. Invalid scalars
    raise ValueError naming the argument.
    """
    for name, value in (("od_m", od_m), ("wt_m", wt_m), ("steel_density", steel_density)):
        _require_finite(name, value, positive=True)
    for name, value in (("coating_thickness_m", coating_thickness_m),
                        ("coating_density", coating_density), ("content_density", content_density)):
        _require_finite(name, value)
    _validate_gap(e_over_d)
    if wt_m >= od_m / 2:
        raise ValueError("wt_m must be less than od_m / 2 for an open bore")
    id_m = od_m - 2.0 * wt_m

    try:
        # Steel mass
        a_steel = math.pi / 4.0 * (od_m**2 - id_m**2)
        m_steel = a_steel * steel_density

        # Coating mass
        od_coated = od_m + 2.0 * coating_thickness_m
        a_coating = math.pi / 4.0 * (od_coated**2 - od_m**2)
        m_coating = a_coating * coating_density

        # Content mass (inside pipe)
        a_bore = math.pi / 4.0 * id_m**2
        m_content = a_bore * content_density

        # Added mass (hydrodynamic, based on displaced water)
        a_displaced = math.pi / 4.0 * od_coated**2
        m_added = SEAWATER_DENSITY * a_displaced * _added_mass_coefficient(e_over_d)

        # Effective mass for vibration = structural + content + added
        m_eff = m_steel + m_coating + m_content + m_added

    except OverflowError as exc:
        raise ValueError("od_m, wt_m or coating_thickness_m exceed numerical range") from exc
    if not all(math.isfinite(m) and m >= 0 for m in (m_steel, m_coating, m_content, m_added, m_eff)) or m_steel <= 0:
        raise ValueError("od_m, wt_m, coating_thickness_m or densities produce unresolved mass")

    return {
        "m_steel": m_steel,
        "m_coating": m_coating,
        "m_content": m_content,
        "m_added": m_added,
        "m_eff": m_eff,
    }


def calc_natural_frequency(
    od_m: float,
    wt_m: float,
    span_m: float,
    content_density: float = CONTENT_DENSITY,
    coating_thickness_m: float = 0.003,
    c_n: float = C_N_DEFAULT,
    e_over_d: float = GAP_RATIO_WITHOUT_SEABED_EFFECT,
) -> float:
    """Natural frequency of a freespan [Hz].

    f_n = C_n / (2*pi) * sqrt(EI / (m_eff * L^4))

    Parameters
    ----------
    od_m : outer diameter [m]
    wt_m : wall thickness [m]
    span_m : span length [m]
    content_density : internal fluid density [kg/m3]
    coating_thickness_m : anti-corrosion coating thickness [m]
    c_n : boundary condition coefficient (pi squared pinned, 22.373 fixed)
    e_over_d : gap ratio, for the added mass near the seabed

    Returns
    -------
    Positive natural frequency in Hz. Invalid inputs raise ValueError by name.
    """
    _require_finite("span_m", span_m, positive=True)
    _require_finite("c_n", c_n, positive=True)
    masses = calc_mass_per_meter(
        od_m, wt_m,
        coating_thickness_m=coating_thickness_m,
        content_density=content_density,
        e_over_d=e_over_d,
    )
    m_eff = masses["m_eff"]
    try:
        ei = STEEL_YOUNGS_MODULUS * calc_second_moment_of_area(od_m, wt_m)
        f_n = c_n / (2.0 * math.pi) * math.sqrt(ei / m_eff) / span_m**2
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError("span_m, c_n or od_m exceed the frequency numerical range") from exc
    if not math.isfinite(f_n) or f_n <= 0:
        raise ValueError("span_m, c_n or od_m produce an unresolved natural frequency")
    return f_n


def calc_reduced_velocity(v_current: float, f_n: float, od_m: float) -> float:
    """Reduced velocity V_R = V / (f_n * D).

    Returns float('inf') if f_n or od_m is zero.
    """
    denom = f_n * od_m
    if denom <= 0:
        return float("inf")
    return v_current / denom


# Status notes for calc_max_allowable_span_status.
MAX_SPAN_STATUS_OK = "ok"
MAX_SPAN_STATUS_NO_CURRENT = "no_current"


def calc_max_allowable_span_status(
    od_m: float,
    wt_m: float,
    v_current: float,
    e_over_d: float = 1.0,
    content_density: float = CONTENT_DENSITY,
    coating_thickness_m: float = 0.003,
    c_n: float = C_N_DEFAULT,
) -> Dict[str, Any]:
    """Allowable span by the screens of DNV-RP-F105 (2006) Sec. 2.3.3 and 2.3.4.

    ``SpanAllowableLength`` solves both screens. The demo passes it the diameter with
    coating, which Sec. 2.3.3 defines as D, and the frequency of the coated pipe.
    ``v_current`` stands for the 100 year current at pipe level; waves are not included.

    Returns ``span_m`` (the smaller limit), ``in_line_m``, ``cross_flow_m``, ``criterion``
    and ``status``. Without current no screen applies: the spans are None and the status is
    ``no_current``. Invalid scalars raise ValueError by name. A current so high that a span
    of a tenth of a diameter fails raises the ValueError of the module.
    """
    _require_finite("v_current", v_current)
    _validate_gap(e_over_d)
    reference_span = 1.0
    f_reference = calc_natural_frequency(
        od_m, wt_m, reference_span, content_density, coating_thickness_m, c_n, e_over_d,
    )
    if v_current == 0:
        return {
            "span_m": None, "in_line_m": None, "cross_flow_m": None,
            "criterion": "none: no current", "status": MAX_SPAN_STATUS_NO_CURRENT,
        }
    od_exposed = od_m + 2 * coating_thickness_m
    limits = SpanAllowableLength(
        PipeSpanInput(
            od_m=od_exposed,
            wt_m=wt_m,
            span_length_m=reference_span,
            content_density_kgm3=content_density,
            current_velocity_ms=v_current,
            seabed_gap_m=min(e_over_d, GAP_RATIO_WITHOUT_SEABED_EFFECT) * od_exposed,
        ),
        submerged_weight_N_m=0.0,  # used by the scour span only
        external_frequencies=(f_reference, f_reference),
    ).limits()
    return {
        "span_m": limits.allowable_m,
        "in_line_m": limits.in_line_m,
        "cross_flow_m": limits.cross_flow_m,
        "criterion": limits.criterion,
        "status": MAX_SPAN_STATUS_OK,
    }


def calc_max_allowable_span(*args: Any, **kwargs: Any) -> Optional[float]:
    """``span_m`` of :func:`calc_max_allowable_span_status`; None without current."""
    return calc_max_allowable_span_status(*args, **kwargs)["span_m"]


def screen_span(span_m: float, limit: Dict[str, Any]) -> str:
    """Status of one span against the limits of ``calc_max_allowable_span_status``."""
    _require_finite("span_m", span_m, positive=True)
    if limit["status"] == MAX_SPAN_STATUS_NO_CURRENT:
        return STATUS_PASS
    if span_m > limit["cross_flow_m"]:
        return STATUS_FAIL_CF
    if span_m > limit["in_line_m"]:
        return STATUS_FAIL_IL
    return STATUS_PASS


def round_down_span(span_m: Optional[float]) -> Optional[float]:
    """Two decimals, downwards: a reported limit is never above the calculated one.

    None and infinity (the screen gives no limit) are both reported as None.
    """
    if span_m is None or math.isinf(span_m):
        return None
    return math.floor(span_m * 100.0) / 100.0


def _max_span_label(span_m: Optional[float]) -> str:
    return "n/a" if span_m is None else f"{round_down_span(span_m):.2f} m"


# ---------------------------------------------------------------------------
# Single case runner
# ---------------------------------------------------------------------------

def run_single_case(
    pipe_type: str,
    nominal_size: str,
    od_m: float,
    wt_m: float,
    span_m: float,
    v_current: float,
    e_over_d: float,
    content_density: float = CONTENT_DENSITY,
    coating_thickness_m: float = 0.003,
    c_n: float = C_N_DEFAULT,
) -> Dict[str, Any]:
    """Run freespan VIV screening for a single parametric case.

    ``c_n`` is the beam boundary-condition coefficient (resolved from the Sweep Config's
    ``boundary_condition`` label). Steel and exposed OD are separate fields; support
    and coefficient accompany every result. Invalid inputs raise ValueError by name.
    """
    for name, value in (("pipe_type", pipe_type), ("nominal_size", nominal_size)):
        if not isinstance(value, str) or not value.strip():
            raise ValueError(f"{name} must be a nonempty string")
    _require_finite("v_current", v_current)
    _validate_gap(e_over_d)
    support = _boundary_condition_for_coefficient(c_n)
    f_n = calc_natural_frequency(
        od_m, wt_m, span_m,
        content_density=content_density,
        coating_thickness_m=coating_thickness_m,
        c_n=c_n,
        e_over_d=e_over_d,
    )
    od_exposed = od_m + 2 * coating_thickness_m
    v_r = calc_reduced_velocity(v_current, f_n, od_exposed)
    limit = calc_max_allowable_span_status(
        od_m, wt_m, v_current,
        e_over_d=e_over_d,
        content_density=content_density,
        coating_thickness_m=coating_thickness_m,
        c_n=c_n,
    )
    status = screen_span(span_m, limit)

    # Effective mass for reference
    masses = calc_mass_per_meter(
        od_m, wt_m,
        coating_thickness_m=coating_thickness_m,
        content_density=content_density,
        e_over_d=e_over_d,
    )

    return {
        "pipe_type": pipe_type,
        "nominal_size": nominal_size,
        "od_m": od_m,
        "od_exposed_m": od_exposed,
        "boundary_condition": support,
        "c_n": c_n,
        "wt_m": wt_m,
        "span_m": span_m,
        "v_current_ms": v_current,
        "e_over_d": e_over_d if not math.isinf(e_over_d) else "inf",
        "f_n_hz": round(f_n, 4),
        "v_r": round(v_r, 3),
        "status": status,
        "in_line_limit_m": round_down_span(limit["in_line_m"]),
        "cross_flow_limit_m": round_down_span(limit["cross_flow_m"]),
        "max_allowable_span_m": round_down_span(limit["span_m"]),
        "max_allowable_span_criterion": limit["criterion"],
        "max_allowable_span_status": limit["status"],
        "m_eff_kg_per_m": round(masses["m_eff"], 2),
    }


# ---------------------------------------------------------------------------
# Parametric sweep
# ---------------------------------------------------------------------------

def _select_wt(pipe: Dict, wt_selection: str) -> Dict:
    """Resolve a wt_selection LABEL to a wall-thickness entry.

    Baseline uses "thinnest" (worst case for VIV) — identical to the pre-yaml run.
    """
    if wt_selection == "thinnest":
        return get_thinnest_wt(pipe)
    if wt_selection == "thickest":
        return get_thickest_wt(pipe)
    raise ValueError(
        f"wt_selection {wt_selection!r} not supported by run_parametric_sweep "
        "(expected 'thinnest' or 'thickest'; 'explicit' is a Phase-2 follow-up)."
    )


def _config_diverges_from_chart_defaults(config: "ResolvedSweepConfig") -> bool:
    """True if any promoted axis is multi-valued OR differs from the module default (FIX 3).

    Phase-1 charts/summary reflect the module defaults (CONTENT_DENSITY, thinnest
    WT, pinned c_n). If either sub-sweep promotes content_density, boundary_condition, or
    wt_selection to a multi-valued axis OR to a single non-default value, the charts/summary
    no longer reflect the config — main() warns. The Baseline (all three length-1 at the
    module defaults) does NOT diverge, so no warning fires and stdout stays identical.
    """
    for sub in (config.pipelines, config.jumpers):
        if list(sub.content_density_kg_m3) != [CONTENT_DENSITY]:
            return True
        if list(sub.boundary_condition_labels) != ["pinned"]:
            return True
        if list(sub.wt_selection) != ["thinnest"]:
            return True
    return False


def run_parametric_sweep(
    pipe_catalog: List[Dict],
    jumper_props: Dict,
    config: "ResolvedSweepConfig",
) -> Tuple[List[Dict], pd.DataFrame]:
    """Run full parametric sweep across pipelines and jumpers.

    The sweep axes come from the resolved Sweep Config (``config``), iterated as a
    cross-product. The nesting order preserves today's EXACT emission order (BD-4):
    the pipelines sub-sweep runs entirely before the jumpers sub-sweep, and within each
    sub-sweep the order is ``size -> span -> current -> gap``. The three promoted axes
    (content_density, boundary_condition coefficient, wt_selection) are iterated in the
    OUTERMOST positions; being length-1 in the Baseline they add zero iterations and do
    not perturb the PL-/JM- case numbering.

    Returns (results_list, results_dataframe).
    """
    # Phase-1: only cases[] is config-driven; charts/summary reflect module-default
    # constants (CONTENT_DENSITY, thinnest WT, pinned c_n). Full config-threading is a
    # Phase-2 follow-up (see docs/adr/0002). main() emits a runtime warning when the resolved
    # config diverges from those defaults so the chart/summary mismatch is not silent. Exported support metadata is per case.
    results: List[Dict[str, Any]] = []
    # Parallel lists collected in lock-step with `results` (one entry per appended case).
    # They enrich the DataFrame ONLY (not the JSON results dicts), promoting the three
    # outer axes (content density, boundary-condition LABEL, wt_selection) to df columns
    # for the Results Store. Support also accompanies each JSON case (audit 4274).
    enrich_content_density: List[float] = []
    enrich_boundary_condition: List[str] = []
    enrich_wt_selection: List[str] = []
    case_id = 0

    pl = config.pipelines
    jm = config.jumpers

    # --- Pipeline cases ---
    # Promoted axes (content_density / boundary-condition c_n / wt_selection) multiply in
    # as the outermost factors; length-1 in the Baseline => total == today's 480.
    total_pipeline = (
        len(pl.content_density_kg_m3) * len(pl.c_n_values) * len(pl.wt_selection)
        * len(pl.sizes) * len(pl.span_lengths_m)
        * len(pl.current_velocities_ms) * len(pl.gap_ratios)
    )
    print(f"  Pipeline cases: {total_pipeline}")

    for content_density in pl.content_density_kg_m3:
        for c_n, bc_label in zip(pl.c_n_values, pl.boundary_condition_labels):
            for wt_sel in pl.wt_selection:
                for size_name in pl.sizes:
                    pipe = get_pipe_by_size(pipe_catalog, size_name)
                    if pipe is None:
                        logger.warning("Pipe size %s not found in catalog, skipping", size_name)
                        continue

                    od_m = pipe["od_m"]
                    # Worst-case WT per the resolved wt_selection (Baseline: thinnest).
                    wt_entry = _select_wt(pipe, wt_sel)
                    wt_m = wt_entry["wt_m"]
                    coating_t = pipe["anti_corrosion_coating"]["thickness_m"]

                    for span_m in pl.span_lengths_m:
                        for v_curr in pl.current_velocities_ms:
                            for e_d in pl.gap_ratios:
                                case_id += 1
                                result = run_single_case(
                                    pipe_type="pipeline",
                                    nominal_size=size_name,
                                    od_m=od_m,
                                    wt_m=wt_m,
                                    span_m=span_m,
                                    v_current=v_curr,
                                    e_over_d=e_d,
                                    content_density=content_density,
                                    coating_thickness_m=coating_t,
                                    c_n=c_n,
                                )
                                result["case_id"] = f"PL-{case_id:04d}"
                                result["schedule"] = wt_entry["schedule_approx"]
                                results.append(result)
                                enrich_content_density.append(float(content_density))
                                enrich_boundary_condition.append(bc_label)
                                enrich_wt_selection.append(wt_sel)

    pipeline_count = case_id
    print(f"    Completed {pipeline_count} pipeline cases")

    # --- Jumper cases ---
    # The rigid jumper is single-bodied (common_properties); the `sizes` axis is length-1
    # and selects the same body each time. Promoted axes again outermost / length-1.
    total_jumper = (
        len(jm.content_density_kg_m3) * len(jm.c_n_values) * len(jm.wt_selection)
        * len(jm.sizes) * len(jm.span_lengths_m)
        * len(jm.current_velocities_ms) * len(jm.gap_ratios)
    )
    print(f"  Jumper cases: {total_jumper}")

    od_m_j = jumper_props["od_m"]
    wt_m_j = jumper_props["wt_m"]
    coating_t_j = jumper_props["anti_corrosion_coating"]["thickness_m"]

    for content_density in jm.content_density_kg_m3:
        for c_n, bc_label in zip(jm.c_n_values, jm.boundary_condition_labels):
            for _wt_sel in jm.wt_selection:
                for _size_name in jm.sizes:
                    for span_m in jm.span_lengths_m:
                        for v_curr in jm.current_velocities_ms:
                            for e_d in jm.gap_ratios:
                                case_id += 1
                                result = run_single_case(
                                    pipe_type="jumper",
                                    nominal_size="8in-jumper",
                                    od_m=od_m_j,
                                    wt_m=wt_m_j,
                                    span_m=span_m,
                                    v_current=v_curr,
                                    e_over_d=e_d,
                                    content_density=content_density,
                                    coating_thickness_m=coating_t_j,
                                    c_n=c_n,
                                )
                                result["case_id"] = f"JM-{case_id - pipeline_count:04d}"
                                result["schedule"] = "Sch 120 (jumper)"
                                results.append(result)
                                enrich_content_density.append(float(content_density))
                                enrich_boundary_condition.append(bc_label)
                                enrich_wt_selection.append(_wt_sel)

    jumper_count = case_id - pipeline_count
    print(f"    Completed {jumper_count} jumper cases")

    df = pd.DataFrame(results)
    # Enrich the DataFrame. These three promoted
    # axes are collected in lock-step with `results` above, so they align row-for-row.
    df["content_density_kg_m3"] = enrich_content_density
    df["boundary_condition"] = enrich_boundary_condition
    df["wt_selection"] = enrich_wt_selection
    return results, df


# ---------------------------------------------------------------------------
# Chart 1: Natural Frequency vs Span Length
# ---------------------------------------------------------------------------

def build_chart_1_frequency_vs_span(
    pipe_catalog: List[Dict],
    jumper_props: Dict,
) -> go.Figure:
    """Natural frequency vs span length for each pipe size + jumper overlay."""
    fig = go.Figure()

    spans = np.linspace(5, 100, 200)
    line_styles = ["solid", "dash", "dot", "dashdot"]

    for i, size_name in enumerate(PIPELINE_SIZES):
        pipe = get_pipe_by_size(pipe_catalog, size_name)
        if pipe is None:
            continue
        od_m = pipe["od_m"]
        wt_m = get_thinnest_wt(pipe)["wt_m"]
        coating_t = pipe["anti_corrosion_coating"]["thickness_m"]

        freqs = [
            calc_natural_frequency(od_m, wt_m, s, CONTENT_DENSITY, coating_t)
            for s in spans
        ]
        fig.add_trace(go.Scatter(
            x=spans, y=freqs,
            mode="lines",
            name=f'Pipeline {size_name} (WT={get_thinnest_wt(pipe)["wt_mm"]:.1f}mm)',
            line=dict(color=CHART_PALETTE[i], width=2.5),
            hovertemplate="Span: %{x:.0f} m<br>f_n: %{y:.3f} Hz<extra></extra>",
        ))

    # Jumper overlay (same OD as 8" pipeline but thicker wall)
    od_j = jumper_props["od_m"]
    wt_j = jumper_props["wt_m"]
    coat_j = jumper_props["anti_corrosion_coating"]["thickness_m"]
    freqs_j = [
        calc_natural_frequency(od_j, wt_j, s, CONTENT_DENSITY, coat_j)
        for s in spans
    ]
    fig.add_trace(go.Scatter(
        x=spans, y=freqs_j,
        mode="lines",
        name=f"Jumper 8in (WT={jumper_props['wt_mm']:.1f}mm)",
        line=dict(color=CHART_PALETTE[4], width=2.5, dash="dash"),
        hovertemplate="Span: %{x:.0f} m<br>f_n: %{y:.3f} Hz<extra></extra>",
    ))

    fig.update_layout(
        title="Natural Frequency vs Span Length",
        xaxis_title="Span Length (m)",
        yaxis_title="Natural Frequency (Hz)",
        yaxis_type="log",
        yaxis=dict(dtick=1, minor=dict(ticks="inside")),
        legend=dict(x=0.55, y=0.95),
        height=500,
    )

    return fig


# ---------------------------------------------------------------------------
# Chart 2: VIV Onset Screening Map (heatmap per pipe size)
# ---------------------------------------------------------------------------

def build_chart_2_viv_onset_map(
    pipe_catalog: List[Dict],
) -> go.Figure:
    """Heatmap of VIV screening status: span vs current for each pipe size.

    One subplot per pipe size, at e/D = 1.0 (typical).
    """
    if not isinstance(pipe_catalog, list) or not pipe_catalog:
        raise ValueError("pipe_catalog must be a nonempty list")
    n_sizes = len(PIPELINE_SIZES)
    fig = make_subplots(
        rows=1, cols=n_sizes,
        subplot_titles=[f"Pipeline {s}" for s in PIPELINE_SIZES],
        horizontal_spacing=0.08,
    )

    e_over_d = 1.0  # Typical gap ratio for screening map
    spans = np.array(PIPELINE_SPAN_LENGTHS_M, dtype=float)
    currents = np.array(CURRENT_VELOCITIES_MS, dtype=float)

    for col_idx, size_name in enumerate(PIPELINE_SIZES, 1):
        pipe = get_pipe_by_size(pipe_catalog, size_name)
        if pipe is None:
            continue
        od_m = pipe["od_m"]
        wt_m = get_thinnest_wt(pipe)["wt_m"]
        coating_t = pipe["anti_corrosion_coating"]["thickness_m"]

        # Build status matrix: rows=currents, cols=spans
        z = np.zeros((len(currents), len(spans)))
        text_matrix = [['' for _ in spans] for _ in currents]

        limits = [
            calc_max_allowable_span_status(
                od_m, wt_m, v_curr, e_over_d, CONTENT_DENSITY, coating_t)
            for v_curr in currents
        ]
        for j, span_m in enumerate(spans):
            for i, v_curr in enumerate(currents):
                f_n = calc_natural_frequency(od_m, wt_m, span_m, CONTENT_DENSITY, coating_t)
                v_r = calc_reduced_velocity(v_curr, f_n, od_m + 2 * coating_t)
                status = screen_span(span_m, limits[i])
                z[i, j] = STATUS_NUMERIC[status]
                text_matrix[i][j] = (
                    f"{status}<br>V_R={v_r:.1f}<br>Limit {_max_span_label(limits[i]['span_m'])}"
                )

        fig.add_trace(
            go.Heatmap(
                z=z,
                x=spans,
                y=currents,
                text=text_matrix,
                hovertemplate="Span: %{x} m<br>Current: %{y} m/s<br>%{text}<extra></extra>",
                colorscale=STATUS_COLORSCALE,
                zmin=0, zmax=len(STATUSES) - 1,
                showscale=(col_idx == n_sizes),
                colorbar=dict(
                    title="Status",
                    tickvals=list(STATUS_NUMERIC.values()),
                    ticktext=list(STATUSES),
                    len=0.6,
                ),
            ),
            row=1, col=col_idx,
        )

        fig.update_xaxes(title_text="Span (m)", row=1, col=col_idx)
        if col_idx == 1:
            fig.update_yaxes(title_text="Current (m/s)", row=1, col=col_idx)

    fig.update_layout(
        title=f"VIV Screening Map, DNV-RP-F105 (2006) Sec. 2.3 (e/D = {e_over_d})",
        height=450,
    )

    return fig


# ---------------------------------------------------------------------------
# Chart 3: Max Allowable Span Heatmap
# ---------------------------------------------------------------------------

def build_chart_3_max_span_heatmap(
    pipe_catalog: List[Dict],
    jumper_props: Dict,
) -> go.Figure:
    """Heatmap: pipe size vs current velocity, cell = max allowable span at e/D=1.0."""
    e_over_d = 1.0
    currents = np.array(CURRENT_VELOCITIES_MS, dtype=float)

    # Include pipeline sizes + jumper
    size_labels = [f"PL {s}" for s in PIPELINE_SIZES] + ["Jumper 8in"]
    n_rows = len(size_labels)
    n_cols = len(currents)

    z = np.zeros((n_rows, n_cols))
    text_matrix = [['' for _ in range(n_cols)] for _ in range(n_rows)]

    for row_i, size_name in enumerate(PIPELINE_SIZES):
        pipe = get_pipe_by_size(pipe_catalog, size_name)
        if pipe is None:
            continue
        od_m = pipe["od_m"]
        wt_m = get_thinnest_wt(pipe)["wt_m"]
        coating_t = pipe["anti_corrosion_coating"]["thickness_m"]

        for col_j, v_curr in enumerate(currents):
            max_span = calc_max_allowable_span(
                od_m, wt_m, v_curr, e_over_d, CONTENT_DENSITY, coating_t,
            )
            z[row_i, col_j] = np.nan if max_span is None else max_span
            text_matrix[row_i][col_j] = _max_span_label(max_span)

    # Jumper row
    row_j = len(PIPELINE_SIZES)
    od_j = jumper_props["od_m"]
    wt_j = jumper_props["wt_m"]
    coat_j = jumper_props["anti_corrosion_coating"]["thickness_m"]
    for col_j, v_curr in enumerate(currents):
        max_span = calc_max_allowable_span(
            od_j, wt_j, v_curr, e_over_d, CONTENT_DENSITY, coat_j,
        )
        z[row_j, col_j] = np.nan if max_span is None else max_span
        text_matrix[row_j][col_j] = _max_span_label(max_span)

    fig = go.Figure(data=go.Heatmap(
        z=z,
        x=[f"{v:.1f}" for v in currents],
        y=size_labels,
        text=text_matrix,
        texttemplate="%{text}",
        hovertemplate="Pipe: %{y}<br>Current: %{x} m/s<br>Max Span: %{text}<extra></extra>",
        colorscale="RdYlGn",
        reversescale=False,
        colorbar=dict(title="Max Span (m)"),
    ))

    fig.update_layout(
        title="Max Allowable Free Span, DNV-RP-F105 (2006) Sec. 2.3 (e/D = 1.0)",
        xaxis_title="Current Velocity (m/s)",
        yaxis_title="Pipe Size",
        height=400,
    )

    return fig


# ---------------------------------------------------------------------------
# Chart 4: Pass/Fail Matrix
# ---------------------------------------------------------------------------

def build_chart_4_pass_fail_matrix(df: pd.DataFrame) -> go.Figure:
    """Grid of screening results for pipelines at e/D = 1.0.

    X = span length, Y = current velocity. One subplot per pipe size.
    """
    # Filter to e/D = 1.0 and pipelines only
    mask = (df["pipe_type"] == "pipeline") & (df["e_over_d"] == 1.0)
    df_filt = df[mask].copy()
    # One cell holds one case, so a mixed-support sweep shows its first support only.
    supports = list(dict.fromkeys(df_filt["boundary_condition"]))
    support_note = ""
    if len(supports) > 1:
        df_filt = df_filt[df_filt["boundary_condition"] == supports[0]]
        support_note = f" ({supports[0]} support only)"

    n_sizes = len(PIPELINE_SIZES)
    fig = make_subplots(
        rows=1, cols=n_sizes,
        subplot_titles=[f"Pipeline {s}" for s in PIPELINE_SIZES],
        horizontal_spacing=0.08,
    )

    spans = sorted(df_filt["span_m"].unique())
    currents = sorted(df_filt["v_current_ms"].unique())

    for col_idx, size_name in enumerate(PIPELINE_SIZES, 1):
        subset = df_filt[df_filt["nominal_size"] == size_name]

        z = np.full((len(currents), len(spans)), np.nan)
        text_matrix = [['' for _ in spans] for _ in currents]

        for _, row in subset.iterrows():
            j = spans.index(row["span_m"])
            i = currents.index(row["v_current_ms"])
            z[i, j] = STATUS_NUMERIC[row["status"]]
            text_matrix[i][j] = f'{row["status"]}<br>V_R={row["v_r"]:.1f}'

        fig.add_trace(
            go.Heatmap(
                z=z,
                x=spans,
                y=currents,
                text=text_matrix,
                hovertemplate="Span: %{x} m<br>Current: %{y} m/s<br>%{text}<extra></extra>",
                colorscale=STATUS_COLORSCALE,
                zmin=0, zmax=len(STATUSES) - 1,
                showscale=(col_idx == n_sizes),
                colorbar=dict(
                    title="Status",
                    tickvals=list(STATUS_NUMERIC.values()),
                    ticktext=list(STATUSES),
                    len=0.6,
                ),
            ),
            row=1, col=col_idx,
        )

        fig.update_xaxes(title_text="Span (m)", row=1, col=col_idx)
        if col_idx == 1:
            fig.update_yaxes(title_text="Current (m/s)", row=1, col=col_idx)

    fig.update_layout(
        title=f"Pass/Fail Screening Matrix — Pipelines at e/D = 1.0{support_note}",
        height=450,
    )

    return fig


# ---------------------------------------------------------------------------
# Chart 5: Jumper vs Pipeline Comparison
# ---------------------------------------------------------------------------

def build_chart_5_jumper_vs_pipeline(
    pipe_catalog: List[Dict],
    jumper_props: Dict,
) -> go.Figure:
    """Span limit against current: 8" pipeline vs 8" jumper.

    Each point is the allowable span at that current. The jumper has the thicker wall.
    """
    if not isinstance(pipe_catalog, list) or not pipe_catalog:
        raise ValueError("pipe_catalog must be a nonempty list")
    if not isinstance(jumper_props, dict) or not jumper_props:
        raise ValueError("jumper_props must be a nonempty dictionary")
    fig = go.Figure()

    currents = np.linspace(0.1, 3.0, 59)
    e_over_d = 1.0

    def add_limit(label: str, body: Dict, wt: Dict, color: str, dash: str) -> None:
        coating_t = body["anti_corrosion_coating"]["thickness_m"]
        fig.add_trace(go.Scatter(
            x=[
                calc_max_allowable_span(
                    body["od_m"], wt["wt_m"], v, e_over_d, CONTENT_DENSITY, coating_t)
                for v in currents
            ],
            y=currents,
            mode="lines",
            name=f"{label} (WT={wt['wt_mm']:.1f}mm)",
            line=dict(color=color, width=2.5, dash=dash),
            hovertemplate="Max span: %{x:.1f} m<br>Current: %{y:.2f} m/s<extra></extra>",
        ))

    pipe_8 = get_pipe_by_size(pipe_catalog, "8in")
    if pipe_8 is not None:
        add_limit("Pipeline 8in", pipe_8, get_thinnest_wt(pipe_8), CHART_PALETTE[0], "solid")
    add_limit("Jumper 8in", jumper_props, jumper_props, CHART_PALETTE[4], "dash")

    # Add annotation
    fig.add_annotation(
        x=0.6, y=0.6, xref="paper", yref="paper",
        text="Right of a curve: a screen is violated<br>(fatigue analysis required)",
        showarrow=False,
        font=dict(size=11, color=COLORS["danger"]),
        bgcolor="rgba(255,255,255,0.85)",
        bordercolor=COLORS["danger"],
        borderwidth=1,
        borderpad=6,
    )

    fig.update_layout(
        title="Jumper vs Pipeline: Max Allowable Span at a Current (e/D = 1.0)",
        xaxis_title="Span Length (m)",
        yaxis_title="Current Velocity (m/s)",
        yaxis=dict(range=[0, 3.0]),
        legend=dict(x=0.55, y=0.95),
        height=500,
    )

    return fig


# ---------------------------------------------------------------------------
# Summary statistics
# ---------------------------------------------------------------------------

def build_summary_stats(df: pd.DataFrame) -> pd.DataFrame:
    """Build a summary table of screening results by pipe type and size."""
    rows = []

    for pipe_type in ["pipeline", "jumper"]:
        sub = df[df["pipe_type"] == pipe_type]
        for size in sub["nominal_size"].unique():
            ss = sub[sub["nominal_size"] == size]
            total = len(ss)
            counts = {status: int((ss["status"] == status).sum()) for status in STATUSES}
            rows.append({
                "Type": pipe_type.title(),
                "Size": size,
                "Cases": total,
                **counts,
                "Pass %": f"{counts[STATUS_PASS] / total * 100:.0f}%",
            })

    return pd.DataFrame(rows)


# ---------------------------------------------------------------------------
# Report builder
# ---------------------------------------------------------------------------

def build_report(
    fig1: go.Figure,
    fig2: go.Figure,
    fig3: go.Figure,
    fig4: go.Figure,
    fig5: go.Figure,
    summary_df: pd.DataFrame,
    results: List[Dict],
    total_cases: int,
    output_path: Optional[Path] = None,
) -> str:
    """Build the branded HTML report.

    ``output_path`` defaults (inside the signature) to the legacy Baseline location so the
    Baseline call stays byte-identical; a named Run passes a per-run path (BD per-run report).
    """
    if output_path is None:
        output_path = OUTPUT_DIR / "demo_01_freespan_report.html"
    report = GTMReportBuilder(
        title="DNV Freespan / VIV Screening Analysis",
        subtitle=f"~{total_cases} parametric cases across 3 pipe sizes and rigid jumpers",
        demo_id="demo_01",
        case_count=total_cases,
        code_refs=[
            "DNV-RP-F105 (February 2006) — Free Spanning Pipelines",
        ],
    )

    # Methodology
    methodology_html = """
    <p>Each span is checked against the fatigue screening criteria of
    <strong>DNV-RP-F105, February 2006</strong>. A span passes only when both the in-line
    screen and the cross-flow screen are fulfilled. The limits come from the
    <code>SpanAllowableLength</code> calculator of digitalmodel.</p>

    <h3>Screening Steps</h3>
    <ol>
        <li><strong>Natural frequency</strong>: simply supported beam with pinned ends,
            f<sub>n</sub> = C<sub>n</sub>/(2&pi;) &times; &radic;(EI / m<sub>eff</sub>L<sup>4</sup>).
            The added mass rises near the seabed (Sec. 6.9.1).</li>
        <li><strong>In-line screen, Sec. 2.3.3</strong>:
            f<sub>n</sub>/&gamma;<sub>IL</sub> &gt; U/(V<sub>R,onset,IL</sub> D) &times; (1 &minus; (L/D)/250),
            with &gamma;<sub>IL</sub> = 1.4 (Table 2-1) and
            V<sub>R,onset,IL</sub> = 1.0/1.1 (Sec. 4.3.5, Table 2-2)</li>
        <li><strong>Cross-flow screen, Sec. 2.3.4</strong>:
            f<sub>n</sub>/&gamma;<sub>CF</sub> &gt; U/(V<sub>R,onset,CF</sub> D),
            with &gamma;<sub>CF</sub> = 1.4 (Table 2-1) and
            V<sub>R,onset,CF</sub> = 3.0 &psi;/1.2 (Sec. 4.4.4, Table 2-2)</li>
        <li><strong>Seabed proximity</strong>: &psi; = (4 + 1.25 e/D)/5 for e/D &lt; 0.8
            (Sec. 4.4.6), which lowers the cross-flow onset</li>
        <li><strong>Allowable span</strong>: the smaller of the two span limits, rounded down</li>
    </ol>

    <h3>Parameter Matrix</h3>
    <ul>
        <li><strong>Pipelines:</strong> 8&quot;, 12&quot;, 16&quot; &times; 8 spans (10&ndash;80 m)
            &times; 5 currents (0.2&ndash;1.0 m/s) &times; 4 gap ratios = 480 cases</li>
        <li><strong>Jumpers:</strong> 8&quot; rigid &times; 8 spans (5&ndash;40 m)
            &times; 5 currents &times; 5 gap ratios (incl. mid-water) = 200 cases</li>
    </ul>

    <h3>Screening Results</h3>
    <ul>
        <li><span class="status-pass">PASS</span>: the span is within both limits</li>
        <li><span class="status-fail">FAIL_IL</span>: the in-line screen (Sec. 2.3.3) is violated.
            An in-line VIV fatigue analysis is required.</li>
        <li><span class="status-fail">FAIL_CF</span>: the cross-flow screen (Sec. 2.3.4) is violated.
            An in-line and cross-flow VIV fatigue analysis is required.</li>
    </ul>

    <h3>Not Included</h3>
    <p>The screens are calibrated to a fatigue life above 50 years. They are not a strength
    check: Sec. 2.3.1 requires the ULS criterion of Sec. 2.5 in every case, and it is not
    evaluated here. Waves are not included, so Sec. 2.3.6 (direct wave action) is not evaluated.</p>
    """
    report.add_methodology(methodology_html)

    # Summary table
    report.add_table(
        "Screening Results Summary",
        summary_df,
        subtitle="Pass % counts PASS only: both DNV-RP-F105 (2006) Sec. 2.3 screens are fulfilled.",
    )

    # Charts
    report.add_chart("freq_vs_span", fig1,
                     title="Chart 1: Natural Frequency vs Span Length",
                     subtitle="Log-scale frequency showing how longer spans reduce f_n. "
                              "Jumper's thicker wall gives higher frequency at same OD.")

    report.add_chart("viv_onset_map", fig2,
                     title="Chart 2: VIV Onset Screening Map",
                     subtitle="Span-current screening at e/D = 1.0. "
                              "Green = both screens fulfilled, orange = in-line screen violated, "
                              "red = cross-flow screen violated.")

    report.add_chart("max_span_heatmap", fig3,
                     title="Chart 3: Max Allowable Span Heatmap",
                     subtitle="Smaller of the in-line and cross-flow span limits at e/D = 1.0.")

    report.add_chart("pass_fail_matrix", fig4,
                     title="Chart 4: Pass/Fail Screening Matrix",
                     subtitle="Full parametric screening results for all pipeline sizes at e/D = 1.0.")

    report.add_chart("jumper_vs_pipeline", fig5,
                     title="Chart 5: Jumper vs Pipeline Comparison",
                     subtitle="Allowable span against current: 8in pipeline (Sch 40) vs 8in jumper (Sch 120). "
                              "The thicker jumper wall gives a longer limit.")

    # Live mode teaser
    report.add_live_mode_teaser(
        analysis_type="freespan VIV screening updates continuously with "
                      "measured current profiles from ADCPs and vessel-mounted sensors"
    )

    # Assumptions
    report.add_assumptions([
        "Pinned-pinned boundary conditions (rotational fixity at the supports would raise the frequency)",
        "Steady uniform current perpendicular to the pipe axis, taken as the 100 year current at pipe level",
        "No wave-induced velocity (current-only screening)",
        "Effective axial force = 0 (no temperature/pressure-induced axial load data)",
        "Added mass coefficient from DNV-RP-F105 (2006) Sec. 6.9.1: 1.0 for e/D of 0.8 and above, higher near the seabed",
        "Content density = 800 kg/m3 (oil-filled)",
        "Coating thickness from pipe catalog (3LPP or FBE)",
        "Thinnest catalog wall thickness per pipe size (lowest bending stiffness)",
        "No soil-pipe interaction stiffness modelled (free span only)",
        "First mode only, as the screens assume (Sec. 2.3.1)",
    ])

    # Build and save
    output_path.parent.mkdir(parents=True, exist_ok=True)
    html = report.build(output_path)
    print(f"  Report saved to: {output_path}")
    return html


# ---------------------------------------------------------------------------
# JSON results saver
# ---------------------------------------------------------------------------

def _resolved_case_supports(results: List[Dict]) -> Tuple[List[str], List[float]]:
    """Require resolved per-case provenance rather than infer a legacy support."""
    if not isinstance(results, list) or not results:
        raise ValueError("results must be a nonempty list of resolved cases")
    supports = set()
    coefficients = set()
    for index, row in enumerate(results):
        try:
            c_n = row["c_n"]
            support = _boundary_condition_for_coefficient(c_n)
            if row["boundary_condition"] != support:
                raise ValueError("boundary_condition does not match c_n")
            _require_finite("od_exposed_m", row["od_exposed_m"], positive=True)
        except (KeyError, TypeError, ValueError) as exc:
            raise ValueError(f"results[{index}] lacks valid resolved inputs: {exc}") from exc
        supports.add(support)
        coefficients.add(c_n)
    return sorted(supports), sorted(coefficients)


def save_results_json(
    results: List[Dict],
    summary_df: pd.DataFrame,
    total_cases: int,
) -> Path:
    """Save resolved case supports, with an explicit mixed-support run label.

    Empty/unresolved results and inconsistent total_cases raise ValueError.
    """
    supports, coefficients = _resolved_case_supports(results)
    if (isinstance(total_cases, bool) or not isinstance(total_cases, int)
            or total_cases != len(results)):
        raise ValueError("total_cases must equal the number of results")
    RESULTS_DIR.mkdir(parents=True, exist_ok=True)
    results_path = RESULTS_DIR / "demo_01_freespan_results.json"

    json_output = {
        "metadata": {
            "demo": "GTM Demo 1: DNV Freespan / VIV Screening Analysis",
            "code_ref": CODE_REF,
            "total_cases": total_cases,
            "pipeline_sizes": PIPELINE_SIZES,
            "pipeline_span_lengths_m": PIPELINE_SPAN_LENGTHS_M,
            "jumper_span_lengths_m": JUMPER_SPAN_LENGTHS_M,
            "current_velocities_ms": CURRENT_VELOCITIES_MS,
            "pipeline_gap_ratios": PIPELINE_GAP_RATIOS,
            "jumper_gap_ratios": [x if not math.isinf(x) else "inf" for x in JUMPER_GAP_RATIOS],
            "content_density_kg_m3": CONTENT_DENSITY,
            "steel_youngs_modulus_pa": STEEL_YOUNGS_MODULUS,
            "screens": "Sec. 2.3.3 (in-line) and Sec. 2.3.4 (cross-flow)",
            "gamma_il": GAMMA_IL,
            "gamma_cf": GAMMA_CF,
            "gamma_on_il": GAMMA_ON_IL,
            "gamma_on_cf": GAMMA_ON_CF,
            "uls_check": "not evaluated (Sec. 2.5)",
            "boundary_condition": supports[0] if len(coefficients) == 1 else "mixed",
            "c_n_values": coefficients,
            "timestamp": datetime.now(timezone.utc).isoformat(),
        },
        "summary": summary_df.to_dict(orient="records"),
        "cases": results,
    }

    with open(results_path, "w") as f:
        json.dump(json_output, f, indent=2, default=str)

    return results_path


def load_cached_results(results_path: Path) -> Tuple[List[Dict], pd.DataFrame]:
    """Load resolved results with span dispositions; older caches require recomputation."""
    try:
        with open(results_path, "r", encoding="utf-8") as f:
            data = json.load(f)
        cases = data["cases"]
        _resolved_case_supports(cases)
        if any("max_allowable_span_criterion" not in row or row["status"] not in STATUSES
               for row in cases):
            raise ValueError("results come from before the DNV-RP-F105 Sec. 2.3 screens")
    except (KeyError, TypeError, ValueError) as exc:
        raise ValueError("results_path cache lacks resolved inputs; recompute with --force") from exc
    df = pd.DataFrame(cases)

    # Restore e_over_d infinity for jumper mid-water cases
    df["e_over_d"] = df["e_over_d"].apply(
        lambda x: float("inf") if x == "inf" else float(x)
    )

    return cases, df


# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------

def parse_args() -> argparse.Namespace:
    """Parse command-line arguments."""
    parser = argparse.ArgumentParser(
        description="GTM Demo 1: DNV Freespan / VIV Screening Analysis",
    )
    parser.add_argument(
        "--from-cache",
        action="store_true",
        help="Load results from cached JSON instead of recomputing.",
    )
    parser.add_argument(
        "--force",
        action="store_true",
        help="Force recalculation even if cached results exist.",
    )
    parser.add_argument(
        "--input",
        type=Path,
        default=None,
        help="Path to a Sweep Config yaml (defaults to the committed "
             "inputs/demo_01_freespan.yml Baseline).",
    )
    parser.add_argument(
        "--run-id",
        type=str,
        default=BASELINE_RUN_ID,
        help="Run identifier for the Results Store + per-run report dir "
             f"(default '{BASELINE_RUN_ID}', the Baseline Run). A named run writes its report "
             "to output/parametric/demo_01/<run_id>/report.html and seeds <run_id> in the Store.",
    )
    return parser.parse_args()


# ---------------------------------------------------------------------------
# Results Store subcommands: `lookup` + `rebuild-db` (BD-1..BD-3, N2)
#
# These are dispatched by an argv-sniff at the TOP of main() / __main__ so they NEVER touch
# the existing sweep parser — the no-arg / --from-cache / --force / --input sweep path stays
# provably byte-identical. Each subcommand builds its OWN ArgumentParser over sys.argv[2:].
# ---------------------------------------------------------------------------

# Columns shown by `lookup`, in a clean operator-facing order.
_LOOKUP_DISPLAY_COLS = [
    "case_id", "pipe_type", "nominal_size", "span_m", "v_current_ms",
    "e_over_d", "f_n_hz", "v_r", "status", "in_line_limit_m", "cross_flow_limit_m",
    "max_allowable_span_m",
]


def lookup_main(argv: List[str]) -> int:
    """`lookup` subcommand: read-only filtered SELECT over the Results Store cache (BD-2/BD-3).

    Returns a process exit code (0 = ok, non-zero = error such as a missing db).
    """
    import sqlite3

    import results_store as rs

    parser = argparse.ArgumentParser(
        prog="demo_01_dnv_freespan_viv.py lookup",
        description="Look up cases in the demo_01 Results Store (read-only SQLite cache).",
    )
    parser.add_argument("--run-id", type=str, default=BASELINE_RUN_ID,
                        help=f"Run to query (default '{BASELINE_RUN_ID}').")
    parser.add_argument("--size", type=str, default=None,
                        help='Nominal size filter, INCLUDING the "in" suffix (e.g. "12in").')
    parser.add_argument("--current", type=float, default=None,
                        help="Current velocity filter in m/s (e.g. 0.6).")
    parser.add_argument("--gap", type=str, default=None,
                        help='Gap ratio e/D filter; finite (e.g. "1.0") or "inf" for mid-water.')
    parser.add_argument("--span", type=int, default=None, help="Span length filter in metres.")
    parser.add_argument("--status", type=str, default=None,
                        help="Status filter (PASS / FAIL_IL / FAIL_CF).")
    parser.add_argument("--base-dir", type=Path, default=RESULTS_DIR,
                        help="Store base dir (default the demo's results/ dir).")
    args = parser.parse_args(argv)

    # D1: validate run_id before using it (clean error + non-zero exit, no traceback).
    try:
        validate_run_id(args.run_id)
    except ValueError as exc:
        print(f"[ERROR] {exc}")
        return 2

    db_path = rs._db_path(args.base_dir)
    if not db_path.exists():
        # BD-3: do NOT create the db; clear, actionable message; non-zero exit.
        print(
            f"No results.db at {db_path} — run a sweep first "
            f"(e.g. `... --run-id {BASELINE_RUN_ID}`) or `... rebuild-db`."
        )
        return 1

    # BD-3: open strictly read-only via a file: URI so a query never mutates/creates the cache.
    conn = sqlite3.connect(f"file:{db_path}?mode=ro", uri=True)
    try:
        # Distinct message for an unknown run_id vs. a zero-row filter result.
        known_runs = [r[0] for r in conn.execute("SELECT run_id FROM runs ORDER BY run_id")]
        if args.run_id not in known_runs:
            available = ", ".join(known_runs) if known_runs else "(none)"
            print(f"run_id '{args.run_id}' not found; available: {available}")
            return 1

        # BD-2: build a parameterized WHERE, canonicalizing each filter to the STORED form.
        where = ["run_id = ?"]
        params: List[Any] = [args.run_id]
        if args.size is not None:
            where.append("nominal_size = ?")
            params.append(str(args.size))
        if args.current is not None:
            where.append("v_current_ms = ?")
            params.append(float(args.current))
        if args.gap is not None:
            where.append("e_over_d = ?")
            # D2: a bad --gap value (not a number or 'inf') gets a clean message + non-zero
            # exit, not a raw ValueError traceback.
            try:
                gap_token = rs._e_over_d_token(args.gap)  # "1.0"/"inf" canonical TEXT token
            except ValueError:
                print(f"invalid --gap value: {args.gap} (expected a number or 'inf')")
                return 2
            params.append(gap_token)
        if args.span is not None:
            where.append("span_m = ?")
            params.append(int(args.span))
        if args.status is not None:
            where.append("status = ?")
            params.append(str(args.status))

        cols = ", ".join(_LOOKUP_DISPLAY_COLS)
        sql = (
            f"SELECT {cols} FROM cases WHERE {' AND '.join(where)} "
            "ORDER BY pipe_type, nominal_size, span_m, v_current_ms, e_over_d"
        )
        rows = conn.execute(sql, params).fetchall()
    finally:
        conn.close()

    if not rows:
        print("0 cases match the given filters.")
        return 0

    # Clean fixed-width table.
    widths = [len(c) for c in _LOOKUP_DISPLAY_COLS]
    str_rows = [[("" if v is None else str(v)) for v in row] for row in rows]
    for r in str_rows:
        for i, cell in enumerate(r):
            widths[i] = max(widths[i], len(cell))
    header = "  ".join(c.ljust(widths[i]) for i, c in enumerate(_LOOKUP_DISPLAY_COLS))
    print(header)
    print("  ".join("-" * widths[i] for i in range(len(_LOOKUP_DISPLAY_COLS))))
    for r in str_rows:
        print("  ".join(cell.ljust(widths[i]) for i, cell in enumerate(r)))
    print(f"\n{len(rows)} case(s) matched.")
    return 0


def rebuild_main(argv: List[str]) -> int:
    """`rebuild-db` subcommand: regenerate the SQLite cache + index.csv from the text source (N2)."""
    import sqlite3

    import results_store as rs

    parser = argparse.ArgumentParser(
        prog="demo_01_dnv_freespan_viv.py rebuild-db",
        description="Rebuild the demo_01 Results Store SQLite cache + index.csv from "
                    "the per-run cases.csv / manifest.json text source of truth.",
    )
    parser.add_argument("--base-dir", type=Path, default=RESULTS_DIR,
                        help="Store base dir (default the demo's results/ dir).")
    args = parser.parse_args(argv)

    db_path = rs.rebuild_db(args.base_dir)
    print(f"Results Store rebuilt: {db_path}")
    conn = sqlite3.connect(f"file:{db_path}?mode=ro", uri=True)
    try:
        n_runs = conn.execute("SELECT COUNT(*) FROM runs").fetchone()[0]
        n_cases = conn.execute("SELECT COUNT(*) FROM cases").fetchone()[0]
        per_run = conn.execute(
            "SELECT run_id, COUNT(*) FROM cases GROUP BY run_id ORDER BY run_id"
        ).fetchall()
    finally:
        conn.close()
    print(f"  runs: {n_runs}   cases: {n_cases}")
    for run_id, n in per_run:
        print(f"    {run_id}: {n} cases")
    return 0


def main() -> None:
    """Run the full demo pipeline."""
    args = parse_args()

    # D1: validate run_id BEFORE any run dir / report path is built from it (path-traversal /
    # empty / collision guard). Clean error + non-zero exit, never a raw traceback.
    try:
        validate_run_id(args.run_id)
    except ValueError as exc:
        print(f"[ERROR] {exc}")
        sys.exit(2)

    # D4: --from-cache regenerates the Baseline report only; a named --run-id produces no
    # Results Store row in the cache branch (sweep_config is None). Warn, don't change behavior.
    if args.from_cache and args.run_id != BASELINE_RUN_ID:
        warnings.warn(
            f"--from-cache regenerates the baseline report only; --run-id '{args.run_id}' "
            "will not produce a Results Store row (run without --from-cache to compute a "
            "named run).",
            stacklevel=2,
        )

    start_time = time.time()

    print("=" * 60)
    print("  GTM Demo 1: DNV Freespan / VIV Screening Analysis")
    print(f"  {CODE_REF} Sec. 2.3 screening criteria")
    print("=" * 60)

    # Decide cache-vs-recompute up front (no printed output here, so order is unchanged).
    # The Sweep Config is loaded ONLY in the recompute branch so --from-cache works
    # without the yaml (NBC-1). When recomputing, the resolved catalog paths from the
    # config drive catalog loading (FIX 2); the cache branch keeps today's defaults.
    results_path = RESULTS_DIR / "demo_01_freespan_results.json"
    use_cache = args.from_cache and results_path.exists() and not args.force

    sweep_config = None
    pipe_catalog_path: Optional[Path] = None
    jumper_catalog_path: Optional[Path] = None
    if not use_cache:
        from sweep_config import load_sweep_config

        config_path = args.input or DEFAULT_SWEEP_CONFIG_PATH
        sweep_config = load_sweep_config(config_path)
        # Resolve relative catalog paths RELATIVE TO THE YAML FILE'S OWN DIRECTORY (not cwd),
        # so an --input yaml's catalogs take effect. The committed Baseline yaml lives in
        # inputs/ but references data/pipelines.json (which sits under SCRIPT_DIR/data, a
        # sibling of inputs/, == today's DATA_DIR). To keep the Baseline byte-identical, fall
        # back to DATA_DIR/<basename> when the yaml-relative path does not resolve to a file.
        config_dir = Path(config_path).resolve().parent
        pipe_catalog_path = _resolve_catalog_path(config_dir, sweep_config.pipelines_catalog)
        jumper_catalog_path = _resolve_catalog_path(config_dir, sweep_config.jumpers_catalog)

    # 1. Load input data
    print("\n[1/7] Loading input data...")
    pipe_data, pipe_catalog = load_pipe_catalog(pipe_catalog_path)
    print(f"  Loaded {len(pipe_catalog)} pipe sizes from pipelines.json")

    jumper_data, jumper_props = load_jumper_catalog(jumper_catalog_path)
    print(f"  Loaded jumper catalog: {jumper_props['nominal_size']} "
          f"(OD={jumper_props['od_mm']}mm, WT={jumper_props['wt_mm']}mm)")

    # Verify required pipe sizes exist
    for size in PIPELINE_SIZES:
        pipe = get_pipe_by_size(pipe_catalog, size)
        if pipe is None:
            print(f"  [WARN] Pipe size {size} not found in catalog!")
        else:
            wt = get_thinnest_wt(pipe)
            print(f"  {size}: OD={pipe['od_mm']}mm, WT={wt['wt_mm']}mm ({wt['schedule_approx']})")

    # 2. Run or load parametric sweep
    if use_cache:
        print("\n[2/7] Loading cached results...")
        try:
            results, df = load_cached_results(results_path)
        except ValueError as exc:
            print(f"[ERROR] {exc}")
            sys.exit(2)
        total_cases = len(results)
        print(f"  Loaded {total_cases} cached cases from {results_path.name}")
    else:
        print("\n[2/7] Running parametric sweep...")
        print(f"  Loaded sweep config: {config_path.name}")
        # Phase-1 honesty (FIX 3): only cases[] is config-driven. If the config promotes any
        # of content_density / boundary_condition / wt_selection beyond the chart defaults,
        # the charts/summary still reflect baseline defaults — warn so it is not
        # silent. The Baseline does NOT diverge, so this never fires for it (stdout identical).
        if _config_diverges_from_chart_defaults(sweep_config):
            warnings.warn(
                "Sweep config promotes content_density / boundary_condition / wt_selection "
                "beyond the chart defaults; charts/summary reflect baseline defaults — only "
                "the cases table reflects this config (Phase-1; see docs/adr/0002).",
                stacklevel=2,
            )
        results, df = run_parametric_sweep(pipe_catalog, jumper_props, sweep_config)
        total_cases = len(results)
        print(f"  Total cases: {total_cases}")

    # 3. Build summary statistics
    print("\n[3/7] Building summary statistics...")
    summary_df = build_summary_stats(df)
    print(summary_df.to_string(index=False))

    # Count key metrics
    counts = ", ".join(f"{int((df['status'] == status).sum())} {status}" for status in STATUSES)
    print(f"\n  Overall: {counts}")

    # 4. Build charts
    print("\n[4/7] Building charts...")

    print("  Chart 1: Natural Frequency vs Span Length...")
    fig1 = build_chart_1_frequency_vs_span(pipe_catalog, jumper_props)

    print("  Chart 2: VIV Onset Screening Map...")
    fig2 = build_chart_2_viv_onset_map(pipe_catalog)

    print("  Chart 3: Max Allowable Span Heatmap...")
    fig3 = build_chart_3_max_span_heatmap(pipe_catalog, jumper_props)

    print("  Chart 4: Pass/Fail Screening Matrix...")
    fig4 = build_chart_4_pass_fail_matrix(df)

    print("  Chart 5: Jumper vs Pipeline Comparison...")
    fig5 = build_chart_5_jumper_vs_pipeline(pipe_catalog, jumper_props)

    # 5. Build HTML report
    print("\n[5/7] Building HTML report...")
    # Baseline Run keeps the legacy output path (byte-identical); a named Run writes a per-run
    # report under output/parametric/demo_01/<run_id>/report.html.
    if args.run_id == BASELINE_RUN_ID:
        report_path: Optional[Path] = None  # build_report defaults to the legacy Baseline path
    else:
        report_path = OUTPUT_DIR / "parametric" / DEMO_ID / args.run_id / "report.html"
    build_report(fig1, fig2, fig3, fig4, fig5, summary_df, results, total_cases,
                 output_path=report_path)
    if report_path is not None:
        print(f"  Per-run report written to: {report_path}")

    # 6. Save JSON results
    print("\n[6/7] Saving JSON results...")
    # GUARD: the JSON cases[] must match the resolved-input contract. If df-enrichment (or any
    # future change) ever mutated a result dict, fail loudly here rather than silently break
    # the golden byte-identity.
    if results:
        actual_keys = set(results[0].keys())
        assert actual_keys == set(FROZEN_RESULT_KEYS), (
            "JSON result keys drifted from the resolved-input contract "
            f"(expected {sorted(FROZEN_RESULT_KEYS)}, got {sorted(actual_keys)})"
        )
    saved_path = save_results_json(results, summary_df, total_cases)
    print(f"  Results saved to: {saved_path}")

    # 6b. Results Store (SQLite + per-run CSV/manifest). RECOMPUTE branch only — the
    # --from-cache branch has no resolved config (sweep_config is None) to snapshot.
    if sweep_config is not None:
        from results_store import write_run

        run_dir = write_run(
            run_id=args.run_id,
            resolved_config=sweep_config,
            df=df,
            summary_df=summary_df,
            base_dir=RESULTS_DIR,
        )
        print(f"  Results Store updated: {run_dir}")

    # 7. Done
    elapsed = time.time() - start_time
    print(f"\n[7/7] Complete!")
    print(f"{'=' * 60}")
    print(f"  Total cases analysed:  {total_cases}")
    print(f"  HTML report:           output/demo_01_freespan_report.html")
    print(f"  JSON results:          results/demo_01_freespan_results.json")
    print(f"  Time elapsed:          {elapsed:.1f} seconds")
    print(f"{'=' * 60}")


if __name__ == "__main__":
    # Argv-sniff dispatch (BD-1): the `lookup` / `rebuild-db` subcommands are handled by their
    # OWN parsers over sys.argv[2:] and NEVER reach the sweep parser, so the no-arg / --from-cache
    # / --force / --input sweep path is provably untouched and byte-identical.
    if len(sys.argv) > 1 and sys.argv[1] == "lookup":
        sys.exit(lookup_main(sys.argv[2:]))
    elif len(sys.argv) > 1 and sys.argv[1] == "rebuild-db":
        sys.exit(rebuild_main(sys.argv[2:]))
    else:
        main()
