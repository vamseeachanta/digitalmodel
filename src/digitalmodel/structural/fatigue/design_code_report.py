# ABOUTME: Per-standard fatigue design-code HTML report generator (DNV-RP-C203, BS 7608, API RP 2A, IIW)
"""Design code-specific fatigue reporting."""

from __future__ import annotations

import json
import math
from collections.abc import Mapping
from pathlib import Path
from typing import Any, Dict, List, Optional, Union

import numpy as np
import pandas as pd

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import non_negative, non_negative_values, positive, real
from digitalmodel.fatigue.c203_sn_tables import CLASSES as DNV_CLASSES
from digitalmodel.reporting.display import NOT_EVALUATED, format_ratio, format_value, is_missing

from .damage_accumulation import _allowable
from .sn_curves import PowerLawSNCurve
from .worked_examples import ExampleResult

_DNV_ENVIRONMENTS = {
    "air": "Air",
    "seawater_cp": "Seawater + CP",
    "free_corrosion": "Free corrosion",
}
_DNV_LABELS = {
    "curve_class": DNV_CLASSES,
    "environment": (*_DNV_ENVIRONMENTS, *_DNV_ENVIRONMENTS.values()),
}

_SUPPORTED_STANDARDS: Dict[str, Dict[str, Any]] = {
    "DNV-RP-C203": {
        "methodology": "Offshore welded-joint fatigue based on DNV S-N classes with optional thickness/environment adjustments.",
        "scope": "Offshore structures, pipelines, risers, welded details in air, seawater+CP, and free-corrosion environments.",
        "default_curve": "not established",
        "environment": "not established",
        "references": [
            "DNV-RP-C203 S-N class framework; the curve constants in this module are "
            "not traced to a single DNV-RP-C203 edition (the library checked "
            "against the 2011 edition is digitalmodel.fatigue.sn_library)",
            "DNV-RP-C203 (2011) Table 2-1 / Table 2-2 / Table 2-3 "
            "(air / seawater+CP / free corrosion); the 2021 edition was not checked",
            "DNV-RP-C203 thickness correction using (t/tref)^k with tref=25 mm",
            "DNV-RP-C203 weld improvement guidance (grinding and hammer peening)",
        ],
    },
    "BS 7608": {
        "methodology": "Welded steel detail fatigue design using class-based S-N curves and Miner damage summation.",
        "scope": "Steel structures and welded details using classes B, C, D, E, F, F2, G, W in air or marine conditions.",
        "default_curve": "D",
        "environment": "Air",
        "references": [
            "BS 7608:2014+A1:2015 Guide to fatigue design and assessment of steel products",
            "BS 7608 class framework: B, C, D, E, F, F2, G, W",
        ],
    },
    "API RP 2A": {
        "methodology": "Fixed-platform fatigue assessment with API tubular-joint curve classes and Palmgren-Miner accumulation.",
        "scope": "Offshore fixed platforms and tubular joints using X and X′ class fatigue curves.",
        "default_curve": "X",
        "environment": "Marine",
        "references": [
            # X and X' are 21st-edition curves; the 22nd edition (2014) has
            # none (digitalmodel.fatigue.sn_library, #6021).
            "API RP 2A-WSD 21st Edition (December 2000), curves X and X′",
            "API RP 2A tubular-joint fatigue classes X and X′",
            "Efthymiou SCF equations for tubular joints",
        ],
    },
    "IIW": {
        "methodology": "IIW FAT-class design using stress-range category and optional stress-ratio (R-ratio) mean-stress treatment.",
        "scope": "Welded joints and structural details using FAT classes from FAT 36 to FAT 160.",
        "default_curve": "FAT 90",
        "environment": "Air",
        "references": [
            "IIW Recommendations for Fatigue Design of Welded Joints and Components, Doc. XIII-2460-13",
            "IIW FAT class system (FAT 36 to FAT 160)",
            "IIW mean stress effect handling via stress ratio (R-ratio) correction",
        ],
    },
}


def _normalize_standard(standard: str) -> str:
    text = standard.strip()
    if text in _SUPPORTED_STANDARDS:
        return text
    aliases = {
        "DNV": "DNV-RP-C203",
        "DNV RP C203": "DNV-RP-C203",
        "API": "API RP 2A",
        "API RP2A": "API RP 2A",
        "BS": "BS 7608",
    }
    key = text.upper().replace("-", " ")
    for alias, canonical in aliases.items():
        if key == alias.upper().replace("-", " "):
            return canonical
    raise ValueError(f"Unsupported standard: {standard}")


def _rows_to_histogram(rows: Union[pd.DataFrame, List[Dict[str, Any]], None]) -> pd.DataFrame:
    if isinstance(rows, pd.DataFrame):
        df = rows.copy()
    elif rows is None:
        df = pd.DataFrame(columns=["range", "count"])
    else:
        df = pd.DataFrame(rows)
    if "range" not in df.columns or "count" not in df.columns:
        return pd.DataFrame(columns=["range", "count"], dtype=float)
    df = df[["range", "count"]].copy()
    # A NaN row was dropped without a word, so the report understated damage (#6321).
    missing = df.index[df.isna().any(axis=1)].tolist()
    if missing:
        raise ValueError(f"histogram rows {missing} have a NaN range or count")
    for column in ("range", "count"):
        df[column] = non_negative_values(f"histogram {column}", df[column])
    return df[(df["range"] > 0) & (df["count"] > 0)].copy()


def _build_curve(payload: Dict[str, Any], standard: str) -> Optional[PowerLawSNCurve]:
    """Accept a power-law curve or positive finite A and m for a known standard.

    A class or one coefficient alone leaves the curve unknown. Even then,
    supplied slopes, intercepts and knee cycles must be finite and positive,
    the limit finite and nonnegative, and the cap positive (including +inf).
    """
    if "sn_curve" in payload:
        curve = payload["sn_curve"]
        if not isinstance(curve, PowerLawSNCurve):
            raise ValueError("sn_curve must be a PowerLawSNCurve")
        _check_curve(curve)
        return curve
    if "A" not in payload or "m" not in payload:
        for key in ("A", "m", "A2", "m2", "knee_cycles"):
            if key in payload:
                positive(key, payload[key])
        if "fatigue_limit" in payload:
            non_negative("fatigue_limit", payload["fatigue_limit"])
        if "cutoff_cycles" in payload and not real("cutoff_cycles", payload["cutoff_cycles"]) > 0:
            raise ValueError("cutoff_cycles must be positive")
        return None
    default_curve = _SUPPORTED_STANDARDS[standard]["default_curve"]
    curve_class = payload.get("curve_class", default_curve)
    fatigue_limit = payload.get("fatigue_limit", 0.0)
    # Keep the second segment and cap of a curve dictionary such as
    # StandardSNCurves.DNV_CURVES["D"]; dropping them understated damage.
    return PowerLawSNCurve(
        name=f"{standard}-{curve_class}",
        A=payload["A"],
        m=payload["m"],
        fatigue_limit=fatigue_limit,
        cutoff_cycles=payload.get("cutoff_cycles", 1e7),
        A2=payload.get("A2"),
        m2=payload.get("m2"),
        knee_cycles=payload.get("knee_cycles"),
    )


def _check_curve(curve: PowerLawSNCurve) -> None:
    """Refuse a curve whose damage cannot be trusted.

    Accepted domain: A, m > 0 and finite; fatigue_limit >= 0 and finite;
    cutoff_cycles > 0 (finite, or +inf for no cap); with a second segment,
    A2, m2 and knee_cycles > 0 and finite. Booleans, NaN, None, complex,
    timedelta, datetime and text are refused by digitalmodel.common.validate.
    """
    positive("A", curve.A)
    positive("m", curve.m)
    non_negative("fatigue_limit", curve.fatigue_limit)
    cutoff = curve.cutoff_cycles
    if not (isinstance(cutoff, float) and cutoff == math.inf):
        positive("cutoff_cycles", cutoff)
    if curve.m2 is not None:
        positive("A2", curve.A2)
        positive("m2", curve.m2)
        positive("knee_cycles", curve.knee_cycles)


def _checked_contributions(rows: Any) -> List[Dict[str, float]]:
    """Preserve missing results for display and reject impossible Miner inputs."""
    if rows is None:
        return []
    try:
        contributions = list(rows)
    except TypeError as exc:
        raise ValueError("damage_contributions must contain rows") from exc
    for row in contributions:
        if not isinstance(row, Mapping):
            raise ValueError("damage_contributions must contain mappings")
        for key in ("stress_range", "cycles_applied", "damage_increment"):
            if not is_missing(row.get(key)):
                non_negative(key, row[key])
        allowable = row.get("cycles_allowable")
        if not is_missing(allowable) and not (real("cycles_allowable", allowable) > 0):
            raise ValueError("cycles_allowable must be positive")
    return contributions


def _compute_contributions(
    histogram: pd.DataFrame,
    curve: PowerLawSNCurve,
    scf: float,
) -> List[Dict[str, float]]:
    total = 0.0
    contribs: List[Dict[str, float]] = []
    for _, row in histogram.iterrows():
        stress = float(row["range"]) * scf
        cycles = float(row["count"])
        if stress <= 0 or cycles <= 0:
            continue
        allowable = _allowable(curve, stress)
        if math.isinf(allowable):
            continue
        increment = cycles / allowable
        total += increment
        contribs.append(
            {
                "stress_range": stress,
                "cycles_applied": cycles,
                "cycles_allowable": allowable,
                "damage_increment": increment,
                "cumulative_damage": total,
            }
        )
    return contribs


def _recommendations_for_damage(damage: float) -> List[str]:
    """Advice for the design damage D x DFF, the value the PASS/FAIL status uses (#6321)."""
    if math.isnan(damage):
        return ["Damage is not evaluated; no recommendation is given."]
    if damage < 0.1:
        return [
            "Structure is in good condition.",
            "Continue normal operation.",
            "Maintain regular inspection schedule.",
        ]
    if damage < 0.5:
        return [
            "Increase inspection frequency.",
            "Monitor for crack initiation.",
            "Consider load reduction where practical.",
        ]
    if within_limit(damage, 1.0):
        return [
            "Detailed inspection is required.",
            "Perform non-destructive testing.",
            "Evaluate structural modifications.",
        ]
    return [
        "Immediate inspection is required.",
        "Apply load restrictions if operationally feasible.",
        "Prepare repair or replacement plan.",
    ]


def _infer_curve_class(curve_name: str, standard: str) -> str:
    if standard == "IIW" and "FAT" in curve_name.upper():
        idx = curve_name.upper().find("FAT")
        return curve_name[idx:].split("-")[0].strip()
    chunks = curve_name.replace("_", "-").split("-")
    return chunks[-1] if chunks else _SUPPORTED_STANDARDS[standard]["default_curve"]


class DesignCodeReport:
    """Generate design-code-specific fatigue report HTML."""

    def __init__(
        self,
        standard: str,
        result: Union[ExampleResult, Dict[str, Any]],
        title: Optional[str] = None,
        company: Optional[str] = None,
        project_ref: Optional[str] = None,
        revision: Optional[str] = None,
    ):
        self.standard = _normalize_standard(standard)
        self.meta = _SUPPORTED_STANDARDS[self.standard]
        self.title = title or f"{self.standard} Fatigue Design Report"
        self.company = company or "-"
        self.project_ref = project_ref or "-"
        self.revision = revision or "A"
        self.payload = self._normalize_result(result)

    def _normalize_result(self, result: Union[ExampleResult, Dict[str, Any]]) -> Dict[str, Any]:
        """Accept an example or report mapping with optional precomputed results.

        SCF and design life must be positive, DFF at least one, and histogram
        ranges and counts finite and nonnegative. Damage and life are nonnegative
        when known. Only uncorrected bins with a PowerLawSNCurve or both A and m
        can supply missing results. A null or empty breakdown stays unavailable.
        Optional DNV labels must name a C203 class and environment. The
        factory's class and environment take precedence over report labels.
        """
        payload = vars(result).copy() if isinstance(result, ExampleResult) else dict(result)
        histogram = _rows_to_histogram(payload.get("histogram"))
        payload["histogram"] = histogram
        for key, default in (("scf", 1.0), ("dff", 1.0), ("design_life_years", 20.0)):
            payload[key] = positive(key, payload.get(key, default))
        if payload["dff"] < 1:
            raise ValueError("dff must be at least 1")
        correction = payload.get("mean_stress_correction")
        if correction is not None and (
            not isinstance(correction, str)
            or correction.lower() not in ("goodman", "gerber", "soderberg")
        ):
            raise ValueError("Unknown mean_stress_correction")
        curve = _build_curve(payload, self.standard)
        if self.standard == "DNV-RP-C203":
            for key, choices in _DNV_LABELS.items():
                if key in payload and (
                    not isinstance(payload[key], str) or payload[key] not in choices
                ):
                    raise ValueError(f"Unknown DNV {key}")
            if curve is not None and curve._dnv_identity is not None:
                payload["curve_class"], payload["environment"] = curve._dnv_identity
            env = payload.get("environment", self.meta["environment"])
            payload["environment"] = _DNV_ENVIRONMENTS.get(env, env)
            payload.setdefault("curve_class", self.meta["default_curve"])
        payload["sn_curve"] = curve
        payload["references"] = list(payload.get("references", []))
        contributions = _checked_contributions(payload.get("damage_contributions"))
        damage = payload.get("damage", payload.get("total_damage"))
        # The report has only range and count. It cannot repeat a mean correction.
        if (
            curve is not None and correction is None and not histogram.empty
            and "damage_contributions" not in payload
        ):
            contributions = _compute_contributions(histogram, curve, payload["scf"])
            if "damage" not in payload and "total_damage" not in payload:
                damage = contributions[-1]["cumulative_damage"] if contributions else 0.0
        payload["damage_contributions"] = contributions
        damage = math.nan if damage is None else real("damage", damage)
        if damage < 0:
            raise ValueError("damage must be non-negative")
        payload["damage"] = damage
        if "life_years" in payload:
            life = real("life_years", payload["life_years"])
            if life < 0:
                raise ValueError("life_years must be non-negative")
            payload["life_years"] = life
        else:
            payload["life_years"] = math.inf if damage == 0 else payload["design_life_years"] / damage
        return payload

    def _sn_curve_table_html(self) -> str:
        """Show the normalized labels and checked power law, or an unavailable notice."""
        curve = self.payload["sn_curve"]
        if curve is None:
            return "<p><em>S-N curve unavailable. Supply a curve or both A and m.</em></p>"
        curve_class = self.payload.get("curve_class") or _infer_curve_class(
            curve.name or self.meta["default_curve"], self.standard
        )
        log_a = math.log10(curve.A)
        env = self.payload.get("environment", self.meta["environment"])
        return (
            "<table><thead><tr><th>Class</th><th>m-Slope</th><th>log(A)</th><th>CAFL (MPa)</th><th>Environment</th></tr></thead>"
            f"<tbody><tr><td>{curve_class}</td><td>{curve.m:.2f}</td><td>{log_a:.3f}</td><td>{curve.fatigue_limit:.2f}</td><td>{env}</td></tr></tbody></table>"
        )

    def _sn_chart_json(self) -> str:
        """Return JSON null without a curve. Plot only finite-life operating points.

        The normalized payload supplies a positive finite SCF and finite,
        positive ranges and counts. It lacks the means needed to apply a
        Goodman, Gerber or Soderberg correction to the operating points.
        """
        curve = self.payload["sn_curve"]
        if curve is None:
            return "null"
        hist = self.payload["histogram"]
        scf = self.payload["scf"]
        correction = self.payload.get("mean_stress_correction")
        n_arr = np.logspace(3, 9, 200)
        s_arr = curve.get_stress_range(n_arr)
        # Past a cycle cap with no fatigue limit the range is 0 (#6738).
        keep = s_arr > 0
        n_arr, s_arr = n_arr[keep], s_arr[keep]
        name = curve.name
        if self.standard == "DNV-RP-C203":
            name = f"Class {self.payload['curve_class']}, environment {self.payload['environment']}"
        line_trace = {"type": "scatter", "mode": "lines", "name": name, "x": n_arr.tolist(), "y": s_arr.tolist(), "line": {"color": "#1f4e79", "width": 2.5}}
        traces = [line_trace]
        title = "S-N Curve"
        if correction is not None:
            title += f" ({correction.capitalize()} correction, operating points unavailable)"
        elif not hist.empty:
            eff = hist["range"].to_numpy() * scf
            allowable = np.array([_allowable(curve, stress) for stress in eff])
            finite = np.isfinite(allowable)
            if finite.any():
                title += " with Operating Point Cloud"
                counts = hist["count"].to_numpy()[finite]
                sizes = 8 + 16 * (counts / max(float(counts.max()), 1.0))
                traces.append({
                    "type": "scatter", "mode": "markers", "name": "Operating points",
                    "x": allowable[finite].tolist(), "y": eff[finite].tolist(),
                    "marker": {"size": sizes.tolist(), "color": "#d9534f", "opacity": 0.72},
                })
        layout = {
            "title": title,
            "xaxis": {"title": "Allowable Cycles N", "type": "log"},
            "yaxis": {"title": "Stress Range Δσ (MPa)", "type": "log"},
            "height": 430,
            "template": "plotly_white",
        }
        return json.dumps({"data": traces, "layout": layout})

    def _damage_table_html(self) -> str:
        contribs = self.payload["damage_contributions"]
        if not contribs:
            return "<p><em>Damage contributions unavailable.</em></p>"
        rows = []

        def sort_range(item):
            stress = item.get("stress_range")
            return math.inf if is_missing(stress) else stress

        for item in sorted(contribs, key=sort_range):
            rows.append(
                "<tr>"
                # A missing entry reads "not evaluated", never 0 (#5438).
                f"<td>{format_value(item.get('stress_range'), '.2f')}</td>"
                f"<td>{format_value(item.get('cycles_applied'), '.3e')}</td>"
                f"<td>{format_value(item.get('cycles_allowable'), '.3e')}</td>"
                f"<td>{format_value(item.get('damage_increment'), '.6f')}</td>"
                "</tr>"
            )
        header = "<thead><tr><th>Stress Range (MPa)</th><th>ni</th><th>Ni</th><th>ni/Ni</th></tr></thead>"
        return f"<table>{header}<tbody>{''.join(rows)}</tbody></table>"

    def _summary_html(self) -> str:
        damage = float(self.payload["damage"])
        life_years = float(self.payload["life_years"])
        dff = float(self.payload["dff"])
        dff_damage = damage * dff
        # A missing damage reads NOT EVALUATED, not FAIL with "nan"; D×DFF keeps
        # the digits that stop a fail reading 1.0000 (#5438).
        if math.isnan(dff_damage):
            status, css = "NOT EVALUATED", "status-na"
        else:
            status = "PASS" if within_limit(dff_damage, 1.0) else "FAIL"
            css = "status-pass" if status == "PASS" else "status-fail"
        if math.isnan(life_years):
            life_text = NOT_EVALUATED
        else:
            life_text = "∞" if not np.isfinite(life_years) else f"{life_years:.2f}"
        return (
            "<div class='summary-box'>"
            f"<div><strong>Total Damage:</strong> {format_value(damage, '.6f')}</div>"
            f"<div><strong>Life (years):</strong> {life_text}</div>"
            f"<div><strong>DFF:</strong> {dff:.2f} (D×DFF={format_ratio(dff_damage, 4)})</div>"
            f"<div class='{css}'><strong>{status}</strong></div>"
            "</div>"
        )

    def _references_html(self) -> str:
        refs = self.meta["references"] + self.payload.get("references", [])
        unique_refs = list(dict.fromkeys(refs))
        body = "".join(f"<li>{item}</li>" for item in unique_refs)
        return f"<ul>{body}</ul>"

    def generate(self, output_path: Optional[str] = None) -> str:
        """Render the normalized report and optionally write it to a file path."""
        damage = float(self.payload["damage"])
        recs = _recommendations_for_damage(damage * float(self.payload["dff"]))
        recs_html = "".join(f"<li>{item}</li>" for item in recs)
        chart = ""
        if self.payload["sn_curve"] is not None:
            chart = _CHART_TEMPLATE.format(chart_json=self._sn_chart_json())
        html = _HTML_TEMPLATE.format(
            title=self.title,
            standard=self.standard,
            company=self.company,
            project_ref=self.project_ref,
            revision=self.revision,
            methodology=self.meta["methodology"],
            scope=self.meta["scope"],
            sn_table=self._sn_curve_table_html(),
            summary_box=self._summary_html(),
            damage_table=self._damage_table_html(),
            recommendations=f"<ul>{recs_html}</ul>",
            references=self._references_html(),
            chart=chart,
        )
        if output_path:
            Path(output_path).write_text(html, encoding="utf-8")
        return html


def generate_design_code_report(
    result: Union[ExampleResult, Dict[str, Any]],
    standard: str,
    output_path: Optional[str] = None,
    **kwargs: Any,
) -> str:
    """Convenience wrapper for ``DesignCodeReport``."""
    report = DesignCodeReport(standard=standard, result=result, **kwargs)
    return report.generate(output_path=output_path)


_CHART_TEMPLATE = """<h2>Interactive S-N Chart</h2>
  <div class=\"panel\"><div id=\"sn-chart\" style=\"height:430px;\"></div></div>

  <script src=\"https://cdn.plot.ly/plotly-2.27.0.min.js\"></script>
  <script>
    const chart = {chart_json};
    Plotly.newPlot('sn-chart', chart.data, chart.layout, {{responsive: true}});
  </script>
"""

_HTML_TEMPLATE = """<!DOCTYPE html>
<html lang=\"en\">
<head>
  <meta charset=\"UTF-8\" />
  <title>{title}</title>
  <style>
    body {{ font-family: Arial, sans-serif; margin: 24px; color: #1f2937; background: #f6f8fb; }}
    h1 {{ color: #0f2744; margin-bottom: 4px; }}
    h2 {{ color: #1f4e79; margin-top: 28px; }}
    .meta, .panel, table {{ background: #fff; border-radius: 8px; box-shadow: 0 1px 3px rgba(0,0,0,0.12); }}
    .meta, .panel {{ padding: 14px 16px; margin: 10px 0; }}
    table {{ border-collapse: collapse; width: 100%; margin-top: 8px; }}
    th, td {{ border: 1px solid #e5e7eb; padding: 8px 10px; font-size: 13px; text-align: left; }}
    th {{ background: #e9f0f8; }}
    .summary-box {{ display: grid; grid-template-columns: repeat(2, minmax(240px, 1fr)); gap: 8px; }}
    .status-pass {{ color: #1f7a3a; font-size: 1.05em; }}
    .status-fail {{ color: #c62828; font-size: 1.05em; }}
    .status-na {{ color: #555; font-size: 1.05em; }}
  </style>
</head>
<body>
  <h1>{title}</h1>
  <div class=\"meta\"><strong>Standard:</strong> {standard} | <strong>Company:</strong> {company} | <strong>Project:</strong> {project_ref} | <strong>Revision:</strong> {revision}</div>

  <h2>Methodology Summary</h2>
  <div class=\"panel\">{methodology}</div>

  <h2>Applicable Scope</h2>
  <div class=\"panel\">{scope}</div>

  <h2>S-N Curve Parameters</h2>
  {sn_table}

  <h2>Damage Calculation Methodology</h2>
  <div class=\"panel\">Palmgren-Miner linear accumulation is applied as D = Σ(ni/Ni), where ni is applied cycles and Ni is allowable cycles from the selected S-N curve.</div>

  {chart}

  <h2>Damage Breakdown</h2>
  {damage_table}

  <h2>Summary</h2>
  {summary_box}

  <h2>Recommendations</h2>
  <div class=\"panel\">{recommendations}</div>

  <h2>References</h2>
  <div class=\"panel\">{references}</div>

</body>
</html>
"""
