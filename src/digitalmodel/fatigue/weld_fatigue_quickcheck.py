"""
Weld-Fatigue S-N Quick-Check  (DNV-RP-C203 / BS 7608)

A self-contained, unit-testable quick-check for welded-joint fatigue:

    1. Take a stress-range histogram (one or many bins), a DNV-RP-C203
       weld detail class (D, E, F, F1, F3, G, ...) and an environment
       (air / seawater_cp / free_corrosion).
    2. Optionally apply the DNV-RP-C203 thickness correction
           S_corr = S * (t / t_ref)^k          (only when t > t_ref).
    3. Compute the allowable cycles for each bin from the bi-linear S-N
       curve  log10(N) = log10(a) - m * log10(S):

           N = a * S^(-m)        (a = 10^log_a,  m = slope)

    4. Accumulate Palmgren-Miner damage  D = sum(n_i / N_i).
    5. Scale one block of histogram cycles to the design life and report
       PASS / FAIL against the allowable damage (default 1.0).

This module is a thin orchestration layer over the already-validated
``digitalmodel.fatigue`` engine and does NOT re-implement the S-N math:

    * S-N class parameters  -> ``get_sn_curve`` (DNV-RP-C203 (2011)
      Tables 2-1 to 2-3), checked for the class and environment.
    * allowable cycles      -> the shared curve of ``fatigue.sn_library``
      (log a1 at and above the knee stress, the tabulated log a2 below it), so
      both segments give the table value (#5433). The one-knee pyLife curve
      lowers its knee cycles to stay below the tabulated second segment and is
      0.1534 % short on the first segment for D and F; it is not used here.
    * allowable cycles + Miner damage -> ``miner_damage``.
    * thickness correction            -> ``thickness_correction``.

S-N class parameters encoded in the engine (DNV-RP-C203, in air, N <= 1e7):

    Class   m (k_1)   log10(a1)   environment-CP log10(a1)
    -----   -------   ---------   ------------------------
    D       3.0       12.164      11.764
    E       3.0       12.010      11.610
    F       3.0       11.855      11.455
    F1      3.0       11.699      11.299
    F3      3.0       11.546      11.146
    G       3.0       11.398      10.998

(m = 3 up to the knee, m = 5 beyond it; the knee is at 1e7 cycles in air
and 1e6 cycles in seawater with CP. Free corrosion is single slope, m = 3.
Values: :mod:`digitalmodel.fatigue.c203_sn_tables`, verified against
DNV-RP-C203 (2011) Tables 2-1 to 2-3, #2165.)

References
----------
DNV-RP-C203 "Fatigue design of offshore steel structures":
  - Table 2-1  S-N curves in air.
  - Table 2-2  S-N curves in seawater with cathodic protection.
  - Table 2-3  Free corrosion.
  - Sec. 2.4   thickness effect  S = S0 * (t/t_ref)^k, t_ref = 25 mm.
BS 7608 uses the same N = a * S^(-m) form (different class names /
constants); the weld-class letters used here follow DNV-RP-C203.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Sequence

import numpy as np
import pandas as pd

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import non_negative, positive
from digitalmodel.common.workflow_inputs import refuse_unknown_keys
from . import c203_sn_tables as _c203
from .c203_editions import DNV_RP_C203_RESULT_EDITION, c203_label, c203_sn_table
from .sn_curves import get_sn_curve
from .sn_library import get_library_curve
from .damage import miner_damage, thickness_correction

# DNV-RP-C203 Sec. 2.4 default thickness-correction reference thickness.
_DEFAULT_T_REF = 25.0
# Thickness exponent k by weld class (DNV-RP-C203 Table 2-1, last column;
# verified against the 2011 edition, #2165). Used only when t > t_ref.
_THICKNESS_EXPONENT = {name: p.k for name, p in _c203.BILINEAR.items()}
_DEFAULT_K = 0.25
# Below this many allowable cycles the result carries a note (#6186).
_LOW_CYCLE_CAP_CYCLES = 1e5
# Keys run_from_config reads; any other key is refused, not ignored (#7048).
CONFIG_KEYS = frozenset({
    "weld_class", "environment", "thickness_mm", "t_ref_mm", "thickness_exponent",
    "design_life_years", "block_years", "allowable_damage", "histogram",
})
BIN_KEYS = frozenset({"stress_range", "cycles"})


@dataclass
class StressBin:
    """One bin of a stress-range histogram (per the design block)."""

    stress_range: float  # MPa, nominal/hot-spot stress range
    cycles: float  # applied cycle count in the histogram block


@dataclass
class WeldFatigueResult:
    """Outcome of a weld-fatigue S-N quick-check."""

    weld_class: str
    environment: str
    standard: str
    thickness_mm: float | None
    t_ref_mm: float
    thickness_exponent: float
    design_life_years: float
    block_years: float
    total_damage: float  # Miner damage over the design life
    allowable_damage: float
    life_factor: float  # allowable_damage / total_damage (>=1 -> PASS)
    pass_fail: str
    bins: pd.DataFrame  # per-bin stress, corrected stress, N, damage
    notes: list[str] = field(default_factory=list)

    @property
    def passed(self) -> bool:
        return self.pass_fail == "PASS"  # nosec B105 # Fatigue acceptance status, not a credential.


def weld_fatigue_quickcheck(
    histogram: Sequence[StressBin] | pd.DataFrame,
    weld_class: str,
    *,
    environment: str = "air",
    thickness_mm: float | None = None,
    t_ref_mm: float = _DEFAULT_T_REF,
    thickness_exponent: float | None = None,
    design_life_years: float = 25.0,
    block_years: float = 1.0,
    allowable_damage: float = 1.0,
) -> WeldFatigueResult:
    """
    Run a weld-fatigue S-N quick-check (DNV-RP-C203).

    The ``histogram`` represents the stress cycles accumulated over
    ``block_years`` (default: one year).  Damage for one block is
    extrapolated linearly to ``design_life_years`` and compared with
    ``allowable_damage`` (Palmgren-Miner, default limit 1.0).

    Parameters
    ----------
    histogram : sequence of StressBin or DataFrame
        Nonempty histogram with one positive stress_range (MPa) and one
        nonnegative cycle count per bin. Each cell is a finite real scalar
        or its decimal/scientific text representation. DataFrames must have
        exactly one column for each measurement.
    weld_class : str
        DNV-RP-C203 detail category, e.g. 'D', 'E', 'F', 'F1', 'F3', 'G'.
    environment : str
        'air', 'seawater_cp', or 'free_corrosion'.
    thickness_mm : float, optional
        Positive finite plate thickness.  If given and > ``t_ref_mm`` the
        DNV-RP-C203 thickness correction is applied to every stress
        range; otherwise no correction (factor capped at 1.0).
    t_ref_mm : float
        Positive finite reference thickness (default 25 mm, DNV-RP-C203 Sec. 2.4).
    thickness_exponent : float, optional
        Finite nonnegative override for the per-class thickness exponent k.
    design_life_years : float
        Positive finite fatigue design life (default 25 yr).
    block_years : float
        Positive finite calendar period represented by the histogram (default 1 yr).
    allowable_damage : float
        Positive finite Miner damage limit for PASS (default 1.0).

    Returns
    -------
    WeldFatigueResult
        ``notes`` warns when an occupied bin has fewer than 1e5 allowable
        cycles, where the C203 low-cycle cap is not applied.

    Raises
    ------
    ValueError
        Occupied bins below 10,000 allowable cycles after thickness
        correction fall outside the MCP high-cycle S-N screen.
    """
    # NaN or inf here made the thickness test (t > t_ref) False and so dropped
    # the thickness penalty, or drove the extrapolated damage to 0 or the
    # allowable damage to inf; each gave a false PASS.
    block_years = positive("block_years", block_years)
    design_life_years = positive("design_life_years", design_life_years)
    allowable_damage = positive("allowable_damage", allowable_damage)
    t_ref_mm = positive("t_ref_mm", t_ref_mm)
    if thickness_mm is not None:
        thickness_mm = positive("thickness_mm", thickness_mm)
    if thickness_exponent is not None:
        thickness_exponent = non_negative("thickness_exponent", thickness_exponent)
    if not isinstance(weld_class, str) or not isinstance(environment, str):
        raise ValueError("weld_class and environment must be strings")

    # Validate each cell before pandas can coerce types or drop nested values.
    if isinstance(histogram, pd.DataFrame):
        if any(list(histogram.columns).count(name) != 1 for name in BIN_KEYS):
            raise ValueError("histogram needs one 'stress_range' and one 'cycles' column")
        rows = histogram[["stress_range", "cycles"]].itertuples(index=False)
    else:
        rows = histogram
    measurements = {"stress_range": [], "cycles": []}
    for row in rows:
        for name, check in (("stress_range", positive), ("cycles", non_negative)):
            value = getattr(row, name, None)
            try:
                # YAML can supply scientific notation such as 1.0e5 as text.
                if isinstance(value, str) and "_" not in value:
                    value = float(value)
                measurements[name].append(check(name, value))
            except (TypeError, ValueError) as exc:
                raise ValueError(f"Invalid histogram {name}: {exc}") from exc
    if not measurements["cycles"]:
        raise ValueError("histogram is empty")

    notes: list[str] = []

    # --- thickness correction (DNV-RP-C203 Sec. 2.4) ------------------
    k = thickness_exponent
    if k is None:
        k = _THICKNESS_EXPONENT.get(weld_class.upper(), _DEFAULT_K)

    nominal = np.asarray(measurements["stress_range"])
    if thickness_mm is not None and thickness_mm > t_ref_mm:
        corrected = thickness_correction(nominal, thickness_mm, t_ref_mm, k)
        notes.append(
            f"thickness correction applied: t={thickness_mm} mm > "
            f"t_ref={t_ref_mm} mm, k={k}, factor={(thickness_mm / t_ref_mm) ** k:.4f}"
        )
    else:
        corrected = nominal.copy()
        if thickness_mm is not None:
            notes.append(
                f"no thickness correction (t={thickness_mm} mm <= "
                f"t_ref={t_ref_mm} mm)"
            )

    # --- allowable cycles + Miner damage for one block ----------------
    get_sn_curve(weld_class, environment)  # refuses an unknown class or environment
    sn_curve = get_library_curve(f"DNV-RP-C203:{weld_class.upper()}:{environment}")
    block = pd.DataFrame(
        {"stress_range": corrected, "cycles": measurements["cycles"]}
    )
    block = miner_damage(block, sn_curve)
    # MCP sn_fatigue_life validity floor on the thickness-corrected C203 curve.
    occupied = block["cycles"] > 0
    if (block.loc[occupied, "allowable_cycles"] < 10_000).any():
        raise ValueError("low-cycle fatigue outside S-N screen (fewer than 10,000 allowable cycles)")
    # Same warning as the MCP sn_fatigue_life tool (#6186). The C203 low-cycle
    # cap (Sec. 2.4.4, 2011) is not modelled below 1e5 cycles.
    if (block.loc[occupied, "allowable_cycles"] < _LOW_CYCLE_CAP_CYCLES).any():
        notes.append(
            "A stress range gives fewer than 1e5 allowable cycles. The low-cycle "
            "cap of DNV-RP-C203 in that range is not applied, so its damage may "
            "be understated."
        )
        if weld_class.upper() in ("B1", "B2") and environment == "free_corrosion":
            notes.append(
                "B1 and B2 below 1e5 cycles: the published curves cross (m = 3 "
                "free corrosion, m = 4 in air and with CP), so free corrosion can "
                "give more life than CP or air here."
            )
    block_damage = float(block.attrs["total_damage"])

    # --- extrapolate to design life -----------------------------------
    life_blocks = design_life_years / block_years
    total_damage = block_damage * life_blocks

    if total_damage > 0:
        life_factor = allowable_damage / total_damage
    else:
        life_factor = float("inf")
    pass_fail = "PASS" if within_limit(total_damage, allowable_damage) else "FAIL"

    bins = block.copy()
    bins.insert(0, "nominal_stress_range", nominal)
    bins = bins.rename(columns={"stress_range": "applied_stress_range"})

    return WeldFatigueResult(
        weld_class=weld_class.upper(),
        environment=environment,
        standard="DNV-RP-C203",
        thickness_mm=thickness_mm,
        t_ref_mm=t_ref_mm,
        thickness_exponent=k,
        design_life_years=design_life_years,
        block_years=block_years,
        total_damage=total_damage,
        allowable_damage=allowable_damage,
        life_factor=life_factor,
        pass_fail=pass_fail,
        bins=bins,
        notes=notes,
    )


# ----------------------------------------------------------------------
# YAML-driven runner + artifact emitters (for the demo / B4 GIF).
# ----------------------------------------------------------------------
def run_from_config(config: dict) -> WeldFatigueResult:
    """
    Run the quick-check from a parsed YAML/dict 'house contract'.

    Expected shape (see examples/manufacturing/weld_fatigue.yml)::

        weld_fatigue:
          weld_class: F
          environment: seawater_cp
          thickness_mm: 40
          design_life_years: 25
          block_years: 1.0
          histogram:
            - {stress_range: 90.0, cycles: 1.0e6}
            - {stress_range: 60.0, cycles: 3.0e6}

    Each row must supply both scalar measurements accepted by
    weld_fatigue_quickcheck. The same domains apply to its optional settings.

    A key outside ``CONFIG_KEYS`` in the block, or outside ``BIN_KEYS`` in a
    histogram row, raises ``ValueError`` naming it (#7048): a misspelled key
    such as ``design_life_yeras`` used to run on the default and PASS.
    """
    if not isinstance(config, dict):
        raise ValueError("weld_fatigue config must be a dictionary")
    cfg = config.get("weld_fatigue", config)
    if not isinstance(cfg, dict) or "histogram" not in cfg or "weld_class" not in cfg:
        raise ValueError("weld_fatigue requires a histogram and weld_class")
    refuse_unknown_keys("weld_fatigue", cfg, CONFIG_KEYS)
    bins = []
    for i, row in enumerate(cfg["histogram"]):
        refuse_unknown_keys(f"weld_fatigue.histogram[{i}]", row, BIN_KEYS)
        if not isinstance(row, dict) or not BIN_KEYS.issubset(row):
            raise ValueError(f"histogram[{i}] requires stress_range and cycles")
        bins.append(StressBin(row["stress_range"], row["cycles"]))
    return weld_fatigue_quickcheck(
        bins,
        weld_class=cfg["weld_class"],
        environment=cfg.get("environment", "air"),
        thickness_mm=cfg.get("thickness_mm"),
        t_ref_mm=cfg.get("t_ref_mm", _DEFAULT_T_REF),
        thickness_exponent=cfg.get("thickness_exponent"),
        design_life_years=cfg.get("design_life_years", 25.0),
        block_years=cfg.get("block_years", 1.0),
        allowable_damage=cfg.get("allowable_damage", 1.0),
    )


def result_to_csv(result: WeldFatigueResult) -> str:
    """Return the per-bin breakdown as CSV text."""
    df = result.bins.copy()
    df = df[
        [
            "nominal_stress_range",
            "applied_stress_range",
            "cycles",
            "allowable_cycles",
            "damage",
        ]
    ]
    return df.to_csv(index=False)


def result_to_html(result: WeldFatigueResult) -> str:
    """Return a short standalone HTML report (demo artifact)."""
    badge = "PASS" if result.passed else "FAIL"
    colour = "#1a7f37" if result.passed else "#cf222e"
    rows = result.bins.to_html(
        index=False,
        float_format=lambda x: f"{x:,.3f}" if abs(x) < 1e6 else f"{x:,.0f}",
        border=0,
    )
    notes = "".join(f"<li>{n}</li>" for n in result.notes) or "<li>none</li>"
    # Damage and life factor keep the digits that stop a fail reading as its
    # limit (1.0000 / 1.00, life factor 1.000) beside the FAIL badge (#5438).
    from digitalmodel.reporting.display import format_ratio

    damage_text = format_ratio(result.total_damage, 4, limit=result.allowable_damage)
    life_factor_text = format_ratio(result.life_factor, 3)
    return f"""<!doctype html>
<html lang="en"><head><meta charset="utf-8">
<title>Weld-Fatigue Quick-Check — {result.weld_class}</title>
<style>
 body{{font-family:system-ui,Arial,sans-serif;margin:2rem;color:#1f2328}}
 .badge{{display:inline-block;padding:.3rem .9rem;border-radius:.4rem;
   color:#fff;font-weight:700;background:{colour}}}
 table{{border-collapse:collapse;margin-top:1rem}}
 th,td{{border:1px solid #d0d7de;padding:.35rem .6rem;text-align:right}}
 th{{background:#f6f8fa}}
 .meta td{{text-align:left;border:none;padding:.15rem .6rem}}
</style></head><body>
<h1>Weld-Fatigue S-N Quick-Check</h1>
<p class="badge">{badge}</p>
<table class="meta">
 <tr><td><b>Standard</b></td><td>{result.standard}</td></tr>
 <tr><td><b>Weld class</b></td><td>{result.weld_class}</td></tr>
 <tr><td><b>Environment</b></td><td>{result.environment}</td></tr>
 <tr><td><b>Thickness</b></td><td>{result.thickness_mm} mm
     (t_ref {result.t_ref_mm} mm, k={result.thickness_exponent})</td></tr>
 <tr><td><b>Design life</b></td><td>{result.design_life_years} yr
     (block {result.block_years} yr)</td></tr>
 <tr><td><b>Total Miner damage</b></td>
     <td>{damage_text} / {result.allowable_damage:.2f} allowable</td></tr>
 <tr><td><b>Life factor</b></td><td>{life_factor_text}</td></tr>
</table>
<h2>Per-bin breakdown</h2>
{rows}
<h2>Notes</h2><ul>{notes}</ul>
<p style="color:#57606a;font-size:.85rem">
 S-N class parameters: {c203_label(DNV_RP_C203_RESULT_EDITION)} {c203_sn_table(result.environment, DNV_RP_C203_RESULT_EDITION)}. N = a·S<sup>-m</sup>.</p>
</body></html>"""


def result_to_dict(result: WeldFatigueResult) -> dict:
    """Return the result as plain JSON-ready values, with one record per bin."""
    payload = {
        key: getattr(result, key)
        for key in (
            "weld_class",
            "environment",
            "standard",
            "thickness_mm",
            "t_ref_mm",
            "thickness_exponent",
            "design_life_years",
            "block_years",
            "total_damage",
            "allowable_damage",
            "life_factor",
            "pass_fail",
        )
    }
    payload["bins"] = result.bins.to_dict(orient="records")
    payload["notes"] = list(result.notes)
    return payload


def router(cfg: dict) -> dict:
    """Engine arm for the ``weld_fatigue`` basename (#818).

    Runs :func:`run_from_config` on ``cfg["weld_fatigue"]`` and writes
    ``weld_fatigue_summary.json``, ``weld_fatigue_result.csv`` and
    ``weld_fatigue_result.html`` to ``<result folder>/weld_fatigue``. The result
    goes back in ``cfg["weld_fatigue"]["result"]``.
    """
    import json
    import pathlib

    settings = cfg["weld_fatigue"]
    result = run_from_config({"weld_fatigue": settings})

    analysis = cfg.get("Analysis") or {}
    if analysis.get("result_folder"):
        base = pathlib.Path(analysis["result_folder"])
    else:
        base = pathlib.Path(cfg.get("_config_dir_path") or pathlib.Path.cwd()) / "results"
    out_dir = base / "weld_fatigue"
    out_dir.mkdir(parents=True, exist_ok=True)

    payload = result_to_dict(result)
    summary_path = out_dir / "weld_fatigue_summary.json"
    summary_path.write_text(json.dumps(payload, indent=2), encoding="utf-8")
    (out_dir / "weld_fatigue_result.csv").write_text(result_to_csv(result), encoding="utf-8")
    (out_dir / "weld_fatigue_result.html").write_text(result_to_html(result), encoding="utf-8")

    cfg["weld_fatigue"] = {**settings, "result": payload, "summary_json": str(summary_path)}
    cfg["screening_status"] = "pass" if result.passed else "fail"
    return cfg


def main(argv: Sequence[str] | None = None) -> int:
    """CLI: ``python -m digitalmodel.fatigue.weld_fatigue_quickcheck cfg.yml``."""
    import argparse
    import pathlib

    import yaml

    parser = argparse.ArgumentParser(
        description="Weld-fatigue S-N quick-check (DNV-RP-C203)."
    )
    parser.add_argument("config", help="YAML config (house contract).")
    parser.add_argument(
        "--out-dir", default=None, help="Directory for CSV/HTML artifacts."
    )
    args = parser.parse_args(argv)

    cfg_path = pathlib.Path(args.config)
    config = yaml.safe_load(cfg_path.read_text())
    result = run_from_config(config)

    print(
        f"Weld class {result.weld_class} ({result.environment}) | "
        f"design life {result.design_life_years} yr | "
        f"Miner damage {result.total_damage:.4f} -> {result.pass_fail}"
    )

    out_dir = pathlib.Path(args.out_dir) if args.out_dir else cfg_path.parent
    out_dir.mkdir(parents=True, exist_ok=True)
    stem = cfg_path.stem
    (out_dir / f"{stem}_result.csv").write_text(result_to_csv(result))
    (out_dir / f"{stem}_result.html").write_text(result_to_html(result))
    print(f"artifacts: {out_dir / (stem + '_result.csv')}, "
          f"{out_dir / (stem + '_result.html')}")
    return 0


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(main())
