#!/usr/bin/env python
"""Build the drag-anchor holding-capacity explorer.

Runs the geotechnical drag-anchor engine over anchor types and seabed soils
across an anchor-weight sweep, then writes a self-contained interactive HTML
dashboard (data embedded as JSON) plus the raw study JSON.

Outputs:
    docs/api/structural/anchor-holding-explorer.html
    docs/api/structural/anchor-holding-explorer.json

Run:
    python scripts/capabilities/build_anchor_holding_explorer.py
"""
from __future__ import annotations

import json
import warnings
from pathlib import Path

warnings.filterwarnings("ignore")

from digitalmodel.geotechnical.anchors import (
    DRAG_ANCHOR_POWER_LAW,
    DRAG_ANCHOR_SOIL_GROUP,
    drag_anchor_capacity,
)

_REPO = Path(__file__).resolve().parents[2]
_OUT_DIR = _REPO / "docs" / "api" / "structural"

_SOILS = ["sand", "soft_clay", "stiff_clay"]
_ANCHORS = ["stevpris_mk3", "stevpris_mk5", "bruce_cast", "bruce_ffts"]
# 50 .. 425 kN: each curve retains its own plotted limit.
_WEIGHT_KN = [round(50.0 + 25.0 * i, 0) for i in range(0, 16)]


def build_study() -> dict:
    series = {}
    for s in _SOILS:
        for a in _ANCHORS:
            if DRAG_ANCHOR_POWER_LAW[a][DRAG_ANCHOR_SOIL_GROUP[s]] is None:
                continue  # the handbook publishes no value for this pair
            pts = []
            for w in _WEIGHT_KN:
                r = drag_anchor_capacity(anchor_weight_kn=w, soil_type=s, anchor_type=a)
                curve = DRAG_ANCHOR_POWER_LAW[a][DRAG_ANCHOR_SOIL_GROUP[s]]
                beyond = w > curve.max_weight_kn
                pts.append({"w": w, "h": None if beyond else round(r.holding_capacity_kn, 0),
                            "e": None if beyond else round(r.efficiency, 1),
                            "notes": r.notes})
            series[f"{s}|{a}"] = pts
    return {
        "meta": {
            "soils": _SOILS, "anchors": _ANCHORS,
            "weight_kn": _WEIGHT_KN,
            "standard": "NAVFAC SP-2209-OCN, Equation 7-2 and Table 7.5-1",
            "corrected": "2026-12-10",
            "labels": {"soft_clay": "soft clay", "stiff_clay": "stiff clay", "sand": "sand",
                       "stevpris_mk3": "Stevpris MK3", "stevpris_mk5": "Stevpris MK5",
                       "bruce_cast": "Bruce cast", "bruce_ffts": "Bruce FFTS"},
        },
        "series": series,
    }


# Core tokens come from ../_assets/brand.css; keeping only page-local tokens
# prevents regeneration from undoing the #1474/#1485/#1487 migration.
_HTML = """<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Drag-anchor holding-capacity explorer | digitalmodel</title>
<link rel="stylesheet" href="../_assets/brand.css">
<style>
 :root{--soft:#f4f8fc}
 *{box-sizing:border-box;margin:0;padding:0}
 body{font-family:-apple-system,"Segoe UI",Roboto,Arial,sans-serif;background:var(--bg);
      color:var(--ink);line-height:1.5;padding:26px 20px 60px;max-width:1080px;margin:0 auto}
 h1{font-size:23px;color:var(--navy);letter-spacing:-.3px}
 .sub{color:var(--muted);font-size:14px;margin:6px 0 18px;max-width:780px}
 .spec{display:flex;flex-wrap:wrap;gap:8px;margin-bottom:20px}
 .spec span{font-size:12px;font-weight:600;color:var(--muted);background:#fff;
            border:1px solid var(--line);border-radius:20px;padding:4px 11px}
 .spec b{color:var(--navy)}
 .panel{background:var(--panel);border:1px solid var(--line);border-radius:14px;
        padding:18px 20px;margin-bottom:18px;box-shadow:0 1px 2px rgba(16,40,80,.04)}
 .ctrl{display:flex;align-items:center;gap:14px;flex-wrap:wrap;margin-bottom:12px}
 .ctrl label{font-weight:700;color:var(--navy);font-size:13.5px}
 select{font:inherit;font-size:13px;padding:5px 9px;border:1px solid var(--line);
        border-radius:8px;background:#fff;color:var(--ink)}
 input[type=range]{flex:1;min-width:220px;accent-color:var(--teal)}
 .wval{font-family:ui-monospace,Menlo,monospace;font-weight:700;color:var(--teal);font-size:16px;min-width:80px}
 .row{display:grid;grid-template-columns:130px 1fr 190px;align-items:center;gap:10px;margin:9px 0}
 .row .name{font-size:12.5px;font-weight:700;color:var(--ink);text-align:right}
 .track{position:relative;background:var(--soft);border:1px solid var(--line);border-radius:7px;height:26px;overflow:hidden}
 .fill{position:absolute;top:0;left:0;height:100%;border-radius:6px 0 0 6px;
       background:linear-gradient(90deg,var(--teal),var(--navy));transition:width .12s}
 .uval{font-family:ui-monospace,Menlo,monospace;font-size:13px;font-weight:700;text-align:right;color:var(--navy)}
 .foot{color:var(--muted);font-size:12.5px;margin-top:8px}.foot a{color:var(--teal)}
 .cap{font-size:12px;color:var(--muted);margin:2px 0 8px}
 .fix{border-left:4px solid var(--teal);font-size:13.5px}
 .fix h2{font-size:15px;color:var(--navy);margin-bottom:4px}
 .none{font-size:12.5px;color:var(--muted)}
</style></head><body>
<h1>Drag-anchor holding capacity: explorer</h1>
<p class="sub">Ultimate holding capacity of drag anchors from the US Navy <i>Handbook for Marine
Geotechnical Engineering</i> (NAVFAC SP-2209-OCN, February 2012). Pick a seabed soil and drag the
anchor weight (in air) to compare anchor models. Every value comes from
<code>drag_anchor_capacity</code>. No factor of safety is included.</p>
<div class="panel fix" id="correction">
<h2>Corrected on 10 December 2026</h2>
<p>Earlier versions of this page multiplied the anchor weight by one fixed number. In sand and soft
clay that gave too much capacity for most of these anchors, and the error grew with anchor weight.
In stiff clay, the old Bruce values were mostly too low. For example, a 200 kN Stevpris in soft clay was shown holding 6,000 kN. The corrected value is
{mk3} kN for the MK3 model and {mk5} kN for the MK5. The page now uses the published Navy curves,
names the exact anchor model, and omits bars beyond each curve's plotted limit. The old page
also named the wrong DNV document: DNV-RP-E302 is for plate anchors, and DNV-RP-E301 is the one
for drag (fluke) anchors. Please do not use values saved from the old page.</p>
</div>
<div class="spec" id="spec"></div>

<div class="panel">
  <div class="ctrl">
    <label>Seabed soil</label><select id="soil"></select>
    <label for="w">Anchor weight</label>
    <input type="range" id="w" min="0" max="0" step="1">
    <span class="wval" id="wval"></span>
  </div>
  <div class="cap">Ultimate holding capacity by anchor model (bar = kN); ratio = holding / weight at this weight.</div>
  <div id="bars"></div>
  <div class="cap">The handbook uses one set of curves for sand and for very stiff to hard clay, so
  those two choices give the same values. For the Bruce cast anchor, the handbook draws a dashed
  line above about 85 kN in soft clay, and its sand curve stops at about 90 kN: heavier values are
  less certain.</div>
</div>

<p class="foot">Built by <code>scripts/capabilities/build_anchor_holding_explorer.py</code> from
<code>src/digitalmodel/geotechnical/anchors.py</code>. Regenerate to refresh.
<a href="https://github.com/vamseeachanta/digitalmodel/blob/main/src/digitalmodel/geotechnical/anchors.py">engine source &rarr;</a></p>

<script>
const DATA = {data};
const M = DATA.meta, W = M.weight_kn, LAB = M.labels;
const lab = k => LAB[k] || k;
const spec = document.getElementById('spec');
spec.innerHTML = [['Source', M.standard], ['Anchor models', M.anchors.length],
  ['Soils', M.soils.length], ['Weight range', W[0]+' to '+W[W.length-1]+' kN']]
  .map(([k,v])=>`<span><b>${k}</b> ${v}</span>`).join('');
const selS = document.getElementById('soil');
M.soils.forEach(s=>selS.add(new Option(lab(s), s)));
const slider = document.getElementById('w');
slider.max = W.length-1;

function maxH(){ let mx=0; for(const k in DATA.series) for(const p of DATA.series[k]) if(p.h>mx) mx=p.h; return mx; }
const MX = maxH();

function render(){
  const s = selS.value, idx = +slider.value, w = W[idx];
  document.getElementById('wval').textContent = w.toLocaleString()+' kN';
  document.getElementById('bars').innerHTML = M.anchors.map(a=>{
    const key = s+'|'+a, ser = DATA.series[key];
    if(!ser) return `<div class="row"><div class="name">${lab(a)}</div>
      <div class="none">no published value in this soil</div><div></div></div>`;
    const p = ser[idx];
    if(p.h === null) return `<div class="row"><div class="name">${lab(a)}</div>
      <div class="none">beyond published curve</div><div class="foot">${p.notes.join('; ')}</div></div>`;
    const pct = (p.h/MX*100).toFixed(1);
    return `<div class="row"><div class="name">${lab(a)}</div>
      <div class="track"><div class="fill" style="width:${pct}%"></div></div>
      <div class="uval">${p.h.toLocaleString()} kN, ratio ${p.e}<div class="foot">${p.notes.join('; ')}</div></div></div>`;
  }).join('');
}
selS.value = M.soils.includes('soft_clay') ? 'soft_clay' : M.soils[0];
let start = W.indexOf(200.0); if(start<0) start = Math.floor(W.length/2);
slider.value = start; render();
[selS, slider].forEach(el=>el.addEventListener('input', render));
</script>
</body></html>
"""


def main() -> None:
    _OUT_DIR.mkdir(parents=True, exist_ok=True)
    study = build_study()
    at_200_kn = {
        model: next(p["h"] for p in study["series"][f"soft_clay|{model}"] if p["w"] == 200.0)
        for model in ("stevpris_mk3", "stevpris_mk5")
    }
    (_OUT_DIR / "anchor-holding-explorer.json").write_text(
        json.dumps(study, indent=2) + "\n", encoding="utf-8", newline="\n")
    html = (_HTML.replace("{mk3}", f"{at_200_kn['stevpris_mk3']:,.0f}")
            .replace("{mk5}", f"{at_200_kn['stevpris_mk5']:,.0f}")
            .replace("{data}", json.dumps(study, separators=(",", ":"))))
    (_OUT_DIR / "anchor-holding-explorer.html").write_text(
        html, encoding="utf-8", newline="\n")
    n = sum(len(v) for v in study["series"].values())
    print(f"wrote {(_OUT_DIR / 'anchor-holding-explorer.html').relative_to(_REPO)} "
          f"({len(study['series'])} soil/anchor combos, {n} points)")


if __name__ == "__main__":
    main()
