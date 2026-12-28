"""Calculation-report template: one-page answer and code spread, FEA capacity, working behind.

Every code_sensitivity module renders through this template; no calculation or approval is added.
"""
from __future__ import annotations

import base64
from dataclasses import dataclass
from html import escape
import math
from pathlib import Path
from typing import Any, Mapping

from digitalmodel.reporting import ReportRenderer
from .fea_capacity import FEA, CapacityRow, capacity_rows, fea_preparation
from .registry import REGISTRY


@dataclass(frozen=True)
class InputReference:
    """Inclusive numeric test envelope or discrete catalogue/test values, with evidence.

    A test envelope is not a design validity range or a standard-size catalogue.
    Catalogue values must use the input's units and carry a public source.
    """
    values: tuple[Any, ...]
    source: str
    catalogue: bool = False
    interval: bool = False

    def __post_init__(self):
        if not self.values or not self.source:
            raise ValueError("reference requires values and a source")
        if (self.interval or self.catalogue) and any(
            isinstance(v, bool) or not isinstance(v, (int, float)) or not math.isfinite(v)
            for v in self.values
        ):
            raise ValueError("numeric references require finite sizes/endpoints")
        if self.interval and (self.catalogue or len(self.values) != 2 or
                              self.values[0] > self.values[1]):
            raise ValueError("interval requires two ordered test endpoints")

    def assess(self, value):
        if value is None and self.interval:
            return True, "input not supplied, interval assessment not established"
        inside = (self.values[0] <= value <= self.values[1] if self.interval
                  else value in self.values)
        label = "catalogue sizes" if self.catalogue else "tested inputs"
        position = "within" if inside else "outside"

        def shown(v):
            return fmt_number(v) if isinstance(v, float) else str(v)

        if self.catalogue and isinstance(value, (int, float)):
            sizes = sorted(self.values)
            lower = [v for v in sizes if v < value]
            upper = [v for v in sizes if v > value]
            position = ("at listed size" if inside else
                        f"between {shown(lower[-1]) if lower else 'below catalogue'} and "
                        f"{shown(upper[0]) if upper else 'above catalogue'}")
        text = f"{position}; {label}: {', '.join(shown(v) for v in self.values)}"
        return not inside, text


_LIFT_SOURCE = "tests/code_sensitivity/test_lifting_codes.py"
_LIFT = {k: InputReference((v,), _LIFT_SOURCE) for k, v in {
    "operational_class": "R60", "num_slings": 1, "skew_load_factor": 1.0,
    "most_loaded_share": None, "sling_angle_deg": None, "padeye_use": "single_lift",
    "plate_thickness_mm": 50.0, "pin_diameter_mm": 80.0, "hole_diameter_mm": 82.0,
    "outer_radius_mm": 100.0, "yield_strength_mpa": 355.0,
}.items()}
_REFERENCES = {
    "lifting_padeye": {**_LIFT, "gross_mass_t": InputReference((40.0,), _LIFT_SOURCE),
                       "location": InputReference(("offshore",), _LIFT_SOURCE)},
    "lift_dynamic_factor": {**_LIFT,
        "gross_mass_t": InputReference((40.0, 300.0), _LIFT_SOURCE, interval=True),
        "location": InputReference(("offshore", "onshore", "inshore"), _LIFT_SOURCE)},
    "wind_basis": {k: InputReference(v, "tests/code_sensitivity/test_wind_basis.py", interval=len(v) == 2)
                   for k, v in {"speed_m_s": (30.0, 60 * 0.514444), "period_s": (30, 600),
                                "rho": (1.225,), "area_m2": (1.0, 3.0), "cf": (1.0, 2.0)}.items()},
    "berth_line_limit": {k: InputReference(v, "tests/code_sensitivity/test_berth_line_codes.py", interval=k == "tension_kn")
                         for k, v in {"tension_kn": (0.0, 784.5), "line_mbl_kn": (784.5,),
                                      "ship_design_mbl_kn": (640.0,), "material": ("synthetic", "wire"),
                                      "wet_nylon": (False, True), "pretension_percent_mbl": (7.5,)}.items()},
    "corroded_pipe_pressure": {k: InputReference(v, "tests/code_sensitivity/test_corroded_pipe_codes.py",
                                                 interval=len(v) == 2)
                               for k, v in {"outside_diameter_mm": (508.0,), "wall_thickness_mm": (12.7,),
                                            "defect_depth_mm": (5.08, 10.414), "defect_length_mm": (254.0,),
                                            "smys_mpa": (360.0,), "smts_mpa": (460.0,),
                                            "design_factor": (0.5, 0.72), "maop_mpa": (1.0, 11.45)}.items()},
    "tubular_column_compression": {k: InputReference(v, "tests/code_sensitivity/test_tubular_column_codes.py",
                                                     interval=len(v) == 2 and not isinstance(v[0], str))
                                   for k, v in {"outside_diameter_mm": (508.0,), "wall_thickness_mm": (8.0, 81.0),
                                                "effective_length_m": (12.0, 30.0),
                                                "yield_strength_mpa": (345, 355, 430, 440, 460),
                                                "youngs_modulus_mpa": (210_000.0,), "axial_force_kn": (2500.0, 15_000.0),
                                                "ec3_load_factor": (1.35, 1.5),
                                                "ec3_buckling_curve": ("auto", "a", "a0", "c"),
                                                "steel_grade": ("auto", "S460NH", "S460NLH"),
                                                "manufacturing_route": ("hot_finished", "cold_formed"),
                                                "ec3_gamma_m1": (1.0, 1.1)}.items()},
    "berthing_energy": {k: InputReference(v, "tests/code_sensitivity/test_berthing_energy_codes.py")
                        for k, v in {"displacement_t": (50_000.0,), "lbp_m": (175.0,), "beam_m": (30.0,),
                                     "draft_m": (11.0,), "ship_type": ("bulk",), "dwt_t": (40_000.0,),
                                     "water_depth_m": (13.2,), "contact_x_from_bow_m": (43.75,),
                                     "berthing_angle_deg": (0.0,), "navigation": ("b",), "structure": ("open",),
                                     "fender_deflection_m": (1.0,), "condition": ("moderate",), "tugs": (True,),
                                     "berthings_per_year": (100.0,), "consequence_class": ("B",),
                                     "cov_m": ("low",), "multiple_contact": (False,),
                                     "factor_position": ("smallest",),
                                     "fender_rated_energy_knm": (700.0, None)}.items()},
    "lift_point_tension": {k: InputReference(v, "tests/code_sensitivity/test_lift_point_codes.py",
                                             interval=k in ("gross_mass_t", "net_area_mm2"))
                           for k, v in {"gross_mass_t": (40.0, 300.0), "location": ("offshore", "onshore"),
                                        "operational_class": ("R60",), "net_area_mm2": (4000.0, 25_000.0),
                                        "yield_strength_mpa": (355.0,)}.items()},
    "towline_mbl": {k: InputReference(v, "tests/code_sensitivity/test_towline_codes.py",
                                      interval=k in ("bollard_pull_t", "dynamic_factor"))
                    for k, v in {"bollard_pull_t": (20.0, 100.0), "dynamic_factor": (1.0, 1.5),
                                 "selected_mbl_t": (140.0, None)}.items()},
    "splash_corrosion_allowance": {k: InputReference(v, "tests/code_sensitivity/test_splash_allowance_codes.py",
                                                     interval=k in ("design_life_yr", "coating_credit_yr"))
                                   for k, v in {"design_life_yr": (15.0, 25.0), "coating": ("thin", "thick"),
                                                "coating_credit_yr": (0.0, 5.0),
                                                "provided_allowance_mm": (10.0, None)}.items()},
    "bracelet_anode_mass": {k: InputReference(v, "tests/code_sensitivity/test_bracelet_anode_codes.py",
                                              interval=k in ("fluid_temperature_c", "field_joint_area_fraction"))
                            for k, v in {"outer_diameter_m": (0.3239,), "wall_thickness_m": (0.0159,),
                                         "length_m": (10_000.0,), "linepipe_coating": ("three_layer_fbe_pp",),
                                         "concrete_weight_coating": (False,), "field_joint_area_fraction": (0.0, 0.04),
                                         "field_joint_coating_2010": ("3C",), "field_joint_coating_2019": ("2C(2)",),
                                         "exposure": ("Non-Buried", "Buried"), "fluid_temperature_c": (20.0, 60.0),
                                         "design_life_years": (25.0,), "bracelet_net_mass_kg": (100.0,),
                                         "bracelet_length_m": (0.5,), "bracelet_thickness_m": (0.05,),
                                         "provided_net_mass_kg": (180.0, None)}.items()},
    "plate_longitudinal_buckling": {k: InputReference(v, "tests/code_sensitivity/test_plate_buckling_codes.py",
                                                      interval=k in ("breadth_mm", "applied_stress_mpa",
                                                                     "material_factor"))
                                    for k, v in {"breadth_mm": (450.0, 800.0), "thickness_mm": (15.0,),
                                                 "yield_strength_mpa": (355.0,), "youngs_modulus_mpa": (210_000.0,),
                                                 "poissons_ratio": (0.3,), "applied_stress_mpa": (200.0, 300.0),
                                                 "material_factor": (1.0, 1.15)}.items()},
}


@dataclass(frozen=True)
class Figure:
    """A picture for the report: generated SVG markup or PNG bytes, with a caption.

    ``svg`` is inserted as markup and must come from a trusted generator; ``png`` is embedded
    as a data URI. ``link`` is the id of the table the caption links to.
    """
    caption: str
    svg: str = ""
    png: bytes = b""
    alt: str = ""
    link: str = ""

    def __post_init__(self):
        if bool(self.svg) == bool(self.png):
            raise ValueError("a figure needs exactly one of svg or png")
        if not self.caption:
            raise ValueError("a figure needs a caption")


@dataclass(frozen=True)
class FeaDetail:
    """Solved-FEA evidence for page 2: comparison, mesh convergence, contour, findings, limits.

    Tables are (headers, *rows) tuples of text. ``headline`` replaces the page-1 FEA line.
    """
    headline: str
    method: str
    comparison: tuple[tuple[str, ...], ...]
    comparison_caption: str
    convergence: tuple[tuple[str, ...], ...]
    convergence_caption: str
    findings: tuple[str, ...]
    limits: tuple[str, ...]
    contour: Figure | None = None
    # r4: elastic-plastic ladder table, its pictures and the utilisation chart beside the side table
    plastic: tuple[tuple[str, ...], ...] = ()
    plastic_caption: str = ""
    plastic_figures: tuple[Figure, ...] = ()
    spread_chart: Figure | None = None
    limits_title: str = "Limits of the linear model"


def _figure(fig, css="figure"):
    if fig.svg:
        body = fig.svg
    else:
        data = base64.b64encode(fig.png).decode("ascii")
        body = f'<img src="data:image/png;base64,{data}" alt="{_esc(fig.alt or fig.caption)}">'
    caption = (f'<a href="#{_esc(fig.link)}">{_esc(fig.caption)}</a>' if fig.link else _esc(fig.caption))
    return f'<figure class="{css}">{body}<figcaption class="caption">{caption}</figcaption></figure>'


def _detail(detail):
    out = [f'<p>{_esc(detail.method)}</p>', '<h2>Codes and FEA, check by check</h2>',
           _table(detail.comparison[0], detail.comparison[1:]).replace('<table>', '<table id="fea-comparison">', 1),
           f'<p class="caption">{_esc(detail.comparison_caption)}</p>',
           '<h2>Mesh convergence</h2>',
           _table(detail.convergence[0], detail.convergence[1:]).replace('<table>', '<table id="fea-convergence">', 1),
           f'<p class="caption">{_esc(detail.convergence_caption)}</p>']
    if detail.plastic:
        out += ['<h2>Elastic-plastic solve: limit load</h2>',
                _table(detail.plastic[0], detail.plastic[1:]).replace('<table>', '<table id="fea-plastic">', 1),
                f'<p class="caption">{_esc(detail.plastic_caption)}</p>']
        out += [_figure(f, "figure contour") for f in detail.plastic_figures]
    if detail.contour:
        out.append(_figure(detail.contour, "figure contour"))
    out += ['<h2>What the FEA shows that the codes do not</h2>',
            '<ul>' + ''.join(f'<li>{_esc(f)}</li>' for f in detail.findings) + '</ul>',
            f'<h2>{_esc(detail.limits_title)}</h2>',
            '<ul>' + ''.join(f'<li>{_esc(f)}</li>' for f in detail.limits) + '</ul>']
    return out


def input_assessments(result, references=None):
    """Flag outside evidenced coverage; flag absent coverage separately as unestablished.

    Inclusive endpoints are ordinary. Discrete values require exact membership.
    Individual input coverage does not establish coverage of every combination.
    Caller references override built-ins, never infer standard sizes from tests.
    """
    unknown = set(references or {}) - set(result["inputs"])
    if unknown:
        raise ValueError(f"references for unknown inputs: {sorted(unknown)}")
    refs = {**_REFERENCES.get(result["module"], {}), **(references or {})}
    rows = []
    for name, value in result["inputs"].items():
        ref = refs.get(name)
        if ref is None:
            unusual, reason = True, "coverage not established; test range/catalogue missing"
        else:
            unusual, reason = ref.assess(value)
        rows.append({"name": name, "value": value, "unusual": unusual,
                     "reason": reason, "source": ref.source if ref else "not established",
                     "standard_sizes": "supplied catalogue" if ref and ref.catalogue else "not established"})
    return rows


def _esc(value):
    return escape(str(value), quote=True)


SIGNIFICANT_FIGURES = 4  # fleet-ops reporting/WRITING.md section 8: at most 4 significant figures
_MOST_DIGITS = 12


def _significant(value: float, digits: int) -> str:
    magnitude = math.floor(math.log10(abs(value)))
    text = f"{value:.{max(digits - 1 - magnitude, 0)}f}"
    if "." in text:
        text = text.rstrip("0").rstrip(".")
    return "0" if text in ("-0", "") else text


def fmt_number(value, digits: int = SIGNIFICANT_FIGURES) -> str:
    """Report number style: ``digits`` significant figures, never an exponent, no trailing zeros.

    Whole numbers longer than ``digits`` keep every integer digit (2064417.6987 reads 2064418);
    integers, text and booleans are shown as they are; ``None`` reads "not established".
    A value that is not 1 never prints as 1: digits are added, up to 12 significant figures, until
    it differs, so a ratio is never rounded onto its limit (1.00004 reads 1.00004, not 1). A value
    within about 1e-11 of 1, such as 1 + 1e-12, still reads 1.
    Values used for verdicts are never rounded: this is display only.
    """
    if value is None:
        return "not established"
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return str(value)
    if isinstance(value, int) or not math.isfinite(value):
        return str(value)
    if value == 0.0:
        return "0"
    text = _significant(value, digits)
    while text == "1" and value != 1.0 and digits < _MOST_DIGITS:
        digits += 1
        text = _significant(value, digits)
    return text


def _num(value):
    return fmt_number(value)


def _table(headers, rows):
    return ('<table><thead><tr>' + ''.join(f'<th>{_esc(h)}</th>' for h in headers) +
            '</tr></thead><tbody>' + ''.join('<tr>' + ''.join(f'<td>{_esc(c)}</td>' for c in row) +
            '</tr>' for row in rows) + '</tbody></table>')


def _verdict(value):
    return "PASS" if value is True else "FAIL" if value is False else "verdict not established"


_CSS = """
@page { size: A4; margin: 12mm; }
* { box-sizing: border-box; }
body { font: 10pt Arial, sans-serif; color: #172b3a; margin: 0; }
.container { max-width: 186mm; margin: auto; }
h1 { font-size: 16pt; margin: 0 0 3mm; }
h2 { font-size: 11pt; margin: 3mm 0 1mm; }
p { margin: 1.5mm 0; }
table { border-collapse: collapse; width: 100%; table-layout: fixed; font-size: 8pt; }
th, td { border: 1px solid #bac6cc; padding: 1mm; text-align: left; overflow-wrap: anywhere; }
th { background: #edf3f6; }
.inputs { display: grid; grid-template-columns: 1fr 1fr; gap: 1mm 3mm; font-size: 8pt; }
.input { border-bottom: 1px solid #cdd6db; padding: 1mm; }
.unusual { background: #fff0c2; border-left: 3px solid #a96900; }
.signoff { margin-top: 3mm; break-inside: avoid; }
.signoff td { height: 10mm; }
.capacity, .appendix { break-before: page; page-break-before: always; }
.meta { color: #4d6371; margin-top: 0; }
.answer { border-left: 3px solid #0072b2; background: #eef6fb; padding: 1.5mm 2mm; }
pre { font-size: 6.5pt; white-space: pre-wrap; }
td.pass { background: #d5f0e6; color: #00573f; font-weight: bold; }
td.fail { background: #fbe0d3; color: #8a3200; font-weight: bold; }
.caption { font-size: 8pt; color: #4d6371; margin-top: 0.5mm; }
.working { margin-top: 6mm; }
tr { break-inside: avoid; }
@media print {
  .summary { break-inside: avoid; page-break-inside: avoid; }
  body { font-size: 9pt; }
}
"""


# Added only when a page uses a picture, FEA detail or improvements, so other pages are unchanged.
_CSS_PARTS = """
.front-row { display: grid; grid-template-columns: 1fr 82mm; gap: 3mm; align-items: start; }
.figure { margin: 0; }
.figure svg, .figure img { width: 100%; height: auto; display: block; }
.contour { max-width: 120mm; margin: 2mm auto; }
.improve { break-before: page; page-break-before: always; }
"""


def _fea_rows(result, fea):
    rows = capacity_rows(result["module"]) if fea is None else tuple(fea)
    if any(not isinstance(r, CapacityRow) for r in rows):
        raise TypeError("fea rows must be CapacityRow instances")
    return rows


def _fea_line(rows):
    fea = [r for r in rows if r.kind == FEA]
    if not fea:
        return "FEA capacity: no FEA method is registered for this module; code capacity only."
    solved = [r for r in fea if r.established]
    if not solved:
        return (f"FEA capacity: not established ({len(fea)} methods listed on page 2, none solved); "
                "the code values are the only capacity basis in this issue.")
    return f"FEA capacity: {len(solved)} of {len(fea)} methods established; see page 2."


def _answer(result, chosen, conclusion, fea_line):
    unit = _unit_text(result["unit"])
    others = [r for r in result["codes"] if r is not chosen and r["comparable"] and r["available"]]
    quantity = result["quantity"][:1].upper() + result["quantity"][1:]
    text = f'{quantity}: {chosen["code"]} gives {_num(chosen["value"])}{unit}, {_verdict(chosen["verdict"])}. '
    if others:
        text += ("Other comparable codes: " + "; ".join(
            f'{r["code"]} {_num(r["value"])}{unit}, {_verdict(r["verdict"])}' for r in others) + ". ")
    return text + conclusion + " " + fea_line


def _unit_text(unit):
    return "" if unit in ("", "-") else f" {unit}"


_VERDICT_CLASS = {True: "pass", False: "fail"}


def _side_table(rows):
    """Kind, basis, value, verdict, ratio, status; verdict cells coloured PASS/FAIL."""
    widths = (14, 26, 12, 10, 10, 28)
    head = ('<table class="side"><colgroup>' + ''.join(f'<col style="width:{w}%">' for w in widths) +
            '</colgroup><thead><tr>' + ''.join(f'<th>{_esc(h)}</th>' for h in rows[0]) + '</tr></thead><tbody>')
    body = []
    for kind, basis, value, verdict, ratio, status in rows[1:]:
        css = _VERDICT_CLASS.get(verdict, "")
        body.append(f'<tr><td>{_esc(kind)}</td><td>{_esc(basis)}</td><td>{_esc(value)}</td>'
                    f'<td class="{css}">{_esc(_verdict(verdict) if verdict is not None else "—")}</td>'
                    f'<td>{_esc(ratio)}</td><td>{_esc(status)}</td></tr>')
    return head + ''.join(body) + '</tbody></table>'


def _capacity_section(result, chosen, rows, preparation, detail, solved):
    unit = result["unit"]
    side = [("Kind", "Basis", f"Value ({unit})", "Verdict", "Ratio to chosen", "Status / evidence")]
    side += [("Code in digitalmodel", r["code"], _num(r["value"]), r["verdict"], _num(r["ratio_to_chosen"]),
              "chosen code" if r is chosen else ("comparable" if r["comparable"] else r["reason"]))
             for r in result["codes"]]
    for row in rows:
        ratio = (row.value / chosen["value"]) if row.established and chosen["value"] else None
        side.append((row.kind, row.basis, _num(row.value), row.verdict,
                     _num(ratio) if row.established else "—", row.evidence if row.established else row.status))
    out = ['<section class="capacity"><h1>Capacity: codes and FEA side by side</h1>',
           f'<p>{_esc(result["quantity"][:1].upper() + result["quantity"][1:])}. Code values are those of page 1. '
           'An FEA or other value appears only with the evidence that produced it; '
           'otherwise the row names what is missing.</p>']
    if detail and detail.spread_chart:
        out.append(_figure(detail.spread_chart, "figure contour"))
    out.append(_side_table(side))
    if detail:
        out += _detail(detail)
    if any(r.kind == FEA and not r.established for r in rows):
        out.append('<p class="caption">FEA rows without a value have no solved FE model. The digitalmodel FE '
                   'chains that solve need MAPDL (licensed) or CalculiX; the table does not average or rank '
                   'the bases.</p>')
    if not rows:
        out.append('<p>No FEA or other capacity method is registered for this module. Supply '
                   '<code>CapacityRow</code> entries to add a solved FE result.</p>')
    else:
        out += ['<h2>Methods</h2>',
                _table(("Basis", "Method", "Acceptance (values with clause)", "digitalmodel tool"),
                       [(r.basis, r.method, r.acceptance, r.tool) for r in rows]),
                '<p class="caption">Acceptance values are given with their clause only; confirm them against '
                'the edition applied.</p>']
    out += ['<h2>How an FEA capacity enters this report</h2>',
            '<p>Solve the case in any FE program (ANSYS, CalculiX, SACS or other) with the inputs of '
            'page 1, the method and acceptance values above and a mesh-convergence ladder. Pass the result as '
            '<code>CapacityRow(..., value=..., verdict=..., evidence="program, version, run, file hash")</code> '
            'in <code>render_report(result, fea=[...])</code>. The value is reported beside the code values; '
            'the report does not choose between them.</p>']
    if preparation:
        out.append(f'<p>FE input prepared for this case: {_esc(preparation.filename)} '
                   f'(SHA-256 {_esc(preparation.sha256)}), written by {_esc(preparation.tool)}. '
                   + ('It is in the appendix and was solved for the matching rows above.</p>' if solved else
                      'It is in the appendix. It has not been solved.</p>'))
    out.append('</section>')
    return out


def render_report(result: Mapping[str, Any], *, references=None, fea=None, revision=None,
                  picture=None, fea_detail=None, preparation=None, improvements=()) -> str:
    """Render the calculation-report template for any code_sensitivity result.

    Page 1: the answer, inputs, code spread, conclusion, FEA status and blank sign-off.
    Page 2: capacity by the codes and by FEA side by side, with the FEA methods.
    Appendix: full working, input evidence, exclusions and any prepared FE input.

    ``fea`` replaces the module's registered ``CapacityRow`` entries (``None`` keeps them,
    ``()`` lists none). ``revision`` labels the issue, for example ``"r2"``.
    ``picture`` (a ``Figure``) goes on page 1 beside the inputs; ``fea_detail`` (a ``FeaDetail``)
    adds the solved-FEA comparison, convergence and contour to page 2; ``preparation`` replaces
    the module's prepared FE input; ``improvements`` adds a continual-improvement section.
    Sign-off fields are always empty; there is intentionally no author/date API.
    Print at A4, 100%, with browser headers/footers disabled.
    """
    entry = REGISTRY[result["module"]]
    chosen = next(r for r in result["codes"] if r["code"] == result["chosen_code"])
    assessments = input_assessments(result, references)
    rows = _fea_rows(result, fea)
    preparation = preparation or fea_preparation(result)
    conclusion = ("Comparable codes change the verdict." if result["verdict_changes"] else
                  "No comparable verdict changes." if chosen["verdict"] is not None else
                  "Capacity and acceptance verdict are not established.")
    fea_line = fea_detail.headline if fea_detail else _fea_line(rows)
    label = f"Calculation report {revision}" if revision else "Calculation report"
    front = ['<section class="summary">', f'<h1>{_esc(result["title"])}</h1>',
             f'<p class="meta">{_esc(label)} · code spread · module {_esc(result["module"])}</p>',
             f'<p class="answer"><b>Answer.</b> {_esc(_answer(result, chosen, conclusion, fea_line))}</p>',
             *(['<div class="front-row"><div>'] if picture else []),
             '<h2>Inputs</h2><div class="inputs">']
    for a in assessments:
        name = a["name"]
        value = f'{a["value"]:.3f}' if 'thickness' in name and entry.input_units.get(name) in ('mm', 'in') else (fmt_number(a["value"]) if isinstance(a["value"], float) else str(a["value"]))
        flag = "UNUSUAL — " if a["unusual"] else ""
        front.append(f'<div class="input {"unusual" if a["unusual"] else ""}">'
                     f'<b>{_esc(name)}: {_esc(value)} {_esc(entry.input_units.get(name, ""))}</b><br>'
                     f'{_esc(flag + a["reason"])}</div>')
    front += ['</div><p>Flags concern evidenced coverage, not validity. Standard sizes: '
              'see input evidence in appendix; test values are not catalogue sizes.</p>',
              *([f'</div>{_figure(picture)}</div>'] if picture else []),
              '<h2>Chosen code</h2>',
              f'<p><b>{_esc(chosen["code"])}: {_num(chosen["value"])}{_esc(_unit_text(result["unit"]))} '
              f'— {_verdict(chosen["verdict"])}</b><br>{_esc(result["quantity"])}</p>',
              f'<p>Basis: {_esc(chosen["basis"])}</p>', '<h2>Other codes</h2>']
    others = []
    for r in result["codes"]:
        if r is chosen:
            continue
        cause = (r["reason"] if not r["comparable"] else r["main_cause"] or
                 ("cause not separable" if r["cause_not_separable"] else "no differing factor exposed"))
        others.append((r["code"], _num(r["value"]), _num(r["ratio_to_chosen"]), cause))
    front.append(_table(("Code", f'Value ({result["unit"]})', "Ratio to chosen", "Differing step / exclusion"), others))
    front += [f'<p><b>Conclusion: {_esc(conclusion)}</b></p>',
              f'<p><b>{_esc(fea_line)}</b></p>',
              '<p>Capacity by FEA is on page 2; scope exclusions, warnings and full working follow. '
              'This comparison does not select a code.</p>',
              '<div class="signoff"><h2>Sign-off</h2>',
              _table(("Prepared", "Checked", "Approved", "Date"), [("", "", "", "")]),
              '</div></section>']
    solved = preparation is not None and any(
        r.kind == FEA and r.established and r.deck_sha256 == preparation.sha256 for r in rows)
    capacity = _capacity_section(result, chosen, rows, preparation, fea_detail, solved)
    if improvements:
        capacity += ['<section class="improve"><h1>Continual improvement</h1>',
                     '<p>Long-term items for the method, the tools and the template; none changes '
                     'the values of this issue.</p>',
                     '<ol>' + ''.join(f'<li>{_esc(i)}</li>' for i in improvements) + '</ol></section>']
    appendix = ['<section class="appendix"><h1>Appendix — full working</h1>',
                '<h2>Where the spread comes from</h2>', f'<p>{_esc(result["note"])}</p>',
                '<h2>Input evidence and standard sizes</h2>',
                '<p>Rule: outside an inclusive test interval or absent from discrete test/catalogue values '
                'is unusual. Missing evidence is flagged as not established. Coverage of individual '
                'inputs does not establish every combination.</p>',
                _table(("Input", "Evidence", "Standard sizes"),
                       [(a["name"], a["source"], a["standard_sizes"]) for a in assessments])]
    for r in result["codes"]:
        appendix += [f'<div class="working"><h2>{_esc(r["code"])}</h2>',
                     f'<p>{_esc(r["basis"])}; {_esc(r["safety_format"])}<br>'
                     f'Function: {_esc(r["function"])}</p>',
                     f'<p>Value: {_num(r["value"])} {_esc(result["unit"])}; '
                     f'{_verdict(r["verdict"])}; ratio to chosen: {_num(r["ratio_to_chosen"])}</p>',
                     _table(("Step", "Kind", "Value", "Unit"),
                            [(k, v["kind"], _num(v["value"]), v["unit"]) for k, v in r["steps"].items()]),
                     _table(("Difference", "Chosen", "This code", "Ratio"),
                            [(d["step"], _num(d["chosen"]), _num(d["this_code"]), _num(d["ratio"]))
                             for d in r["differences"]]),
                     f'<p>Availability: {_esc(r["available"])}; comparable: {_esc(r["comparable"])}; '
                     f'exclusion: {_esc(r["reason"] or "none")}</p>',
                     *[f'<p>{_esc(note)}</p>' for note in r["notes"]], '</div>']
    appendix += ['<h2>Exclusions</h2>', _table(("Code", "Reason"),
                 [(r["code"], r["reason"]) for r in result["not_comparable"]])]
    if preparation:
        appendix += [f'<h2>{"FE input (solved)" if solved else "Prepared FE input (not solved)"}</h2>',
                     f'<p>{_esc(preparation.filename)}, SHA-256 {_esc(preparation.sha256)}, '
                     f'from {_esc(preparation.tool)}.</p>',
                     '<ul>' + ''.join(f'<li>{_esc(a)}</li>' for a in preparation.assumptions) + '</ul>',
                     f'<details><summary>Show {_esc(preparation.filename)}</summary>'
                     f'<pre>{_esc(preparation.text)}</pre></details>']
    appendix.append('</section>')
    css = _CSS + _CSS_PARTS if (picture or fea_detail or improvements) else _CSS
    return ReportRenderer().render_html(front + capacity + appendix, title=_esc(result["title"]), css=css)


def write_report(result, path, *, references=None, fea=None, revision=None, **parts) -> Path:
    """Write one self-contained UTF-8/LF HTML file, without sidecars.

    ``parts`` are the optional ``render_report`` keywords (picture, fea_detail, preparation,
    improvements).
    """
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(render_report(result, references=references, fea=fea, revision=revision, **parts),
                    encoding="utf-8", newline="\n")
    return path
