"""One-page code comparison with working behind it; no calculation or approval added."""
from __future__ import annotations

from dataclasses import dataclass
from html import escape
import math
from pathlib import Path
from typing import Any, Mapping

from digitalmodel.reporting import ReportRenderer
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
        inside = (self.values[0] <= value <= self.values[1] if self.interval
                  else value in self.values)
        label = "catalogue sizes" if self.catalogue else "tested inputs"
        position = "within" if inside else "outside"
        if self.catalogue and isinstance(value, (int, float)):
            sizes = sorted(self.values)
            lower = [v for v in sizes if v < value]
            upper = [v for v in sizes if v > value]
            position = ("at listed size" if inside else
                        f"between {lower[-1] if lower else 'below catalogue'} and "
                        f"{upper[0] if upper else 'above catalogue'}")
        text = f"{position}; {label}: {', '.join(map(str, self.values))}"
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
}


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


def _num(value):
    return "not established" if value is None else f"{value:.5g}"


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
.appendix { break-before: page; page-break-before: always; }
.working { margin-top: 6mm; }
tr { break-inside: avoid; }
@media print {
  .summary { break-inside: avoid; page-break-inside: avoid; }
  body { font-size: 9pt; }
}
"""


def render_report(result: Mapping[str, Any], *, references=None) -> str:
    """Render a code_sensitivity result, preserving all reported steps and caveats.

    Sign-off fields are always empty; there is intentionally no author/date API.
    Print at A4, 100%, with browser headers/footers disabled.
    """
    entry = REGISTRY[result["module"]]
    chosen = next(r for r in result["codes"] if r["code"] == result["chosen_code"])
    assessments = input_assessments(result, references)
    front = ['<section class="summary"><h1>Code comparison</h1>',
             f'<p>{_esc(result["title"])}</p><h2>Inputs</h2><div class="inputs">']
    for a in assessments:
        name = a["name"]
        value = f'{a["value"]:.3f}' if 'thickness' in name and entry.input_units.get(name) in ('mm', 'in') else str(a["value"])
        flag = "UNUSUAL — " if a["unusual"] else ""
        front.append(f'<div class="input {"unusual" if a["unusual"] else ""}">'
                     f'<b>{_esc(name)}: {_esc(value)} {_esc(entry.input_units.get(name, ""))}</b><br>'
                     f'{_esc(flag + a["reason"])}</div>')
    front += ['</div><p>Flags concern evidenced coverage, not validity. Standard sizes: '
              'see input evidence in appendix; test values are not catalogue sizes.</p>',
              '<h2>Chosen code</h2>',
              f'<p><b>{_esc(chosen["code"])}: {_num(chosen["value"])} {_esc(result["unit"])} '
              f'— {_verdict(chosen["verdict"])}</b><br>{_esc(result["quantity"])}</p>',
              f'<p>Basis: {_esc(chosen["basis"])}</p>', '<h2>Other codes</h2>']
    rows = []
    for r in result["codes"]:
        if r is chosen:
            continue
        cause = (r["reason"] if not r["comparable"] else r["main_cause"] or
                 ("cause not separable" if r["cause_not_separable"] else "no differing factor exposed"))
        rows.append((r["code"], _num(r["value"]), _num(r["ratio_to_chosen"]), cause))
    front.append(_table(("Code", f'Value ({result["unit"]})', "Ratio to chosen", "Differing step / exclusion"), rows))
    conclusion = ("Comparable codes change the verdict." if result["verdict_changes"] else
                  "No comparable verdict changes." if chosen["verdict"] is not None else
                  "Capacity and acceptance verdict are not established.")
    front += [f'<p><b>Conclusion: {_esc(conclusion)}</b></p>',
              '<p>Scope exclusions, warnings and full working follow. This comparison does not select a code.</p>',
              '<div class="signoff"><h2>Sign-off</h2>',
              _table(("Prepared", "Checked", "Approved", "Date"), [("", "", "", "")]),
              '</div></section>']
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
                            [(k, v["kind"], repr(v["value"]), v["unit"]) for k, v in r["steps"].items()]),
                     _table(("Difference", "Chosen", "This code", "Ratio"),
                            [(d["step"], repr(d["chosen"]), repr(d["this_code"]), _num(d["ratio"]))
                             for d in r["differences"]]),
                     f'<p>Availability: {_esc(r["available"])}; comparable: {_esc(r["comparable"])}; '
                     f'exclusion: {_esc(r["reason"] or "none")}</p>',
                     *[f'<p>{_esc(note)}</p>' for note in r["notes"]], '</div>']
    appendix += ['<h2>Exclusions</h2>', _table(("Code", "Reason"),
                 [(r["code"], r["reason"]) for r in result["not_comparable"]]), '</section>']
    return ReportRenderer().render_html(front + appendix, title=_esc(result["title"]), css=_CSS)


def write_report(result, path, *, references=None) -> Path:
    """Write one self-contained UTF-8/LF HTML file, without sidecars."""
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(render_report(result, references=references), encoding="utf-8", newline="\n")
    return path
