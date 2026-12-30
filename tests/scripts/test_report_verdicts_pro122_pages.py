"""Reader-facing verdicts of the byte-pinned generated pages (PRO-122, after #5445).

The explorer and monitor page scripts run in node against the committed data with one probe cell or
track point replaced: a missing value, a value just over its limit, or a campaign
duration without a computed placement. A missing value must read "not evaluated"
and never take a pass colour; a value that rounds onto its limit must carry the
digits that separate it from the limit; a thickness carries three decimals.
The two module reports whose manifests bind the builder source show a factor
beside its minimum with the digits that separate the two.
"""
from __future__ import annotations

import copy
import importlib.util
import json
import re
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

REPO = Path(__file__).resolve().parents[2]
EXPLORER = "scripts/drilling_riser/build_operability_explorer.py"
MONITOR = "scripts/drilling_riser/build_operability_monitor.py"
RISER = "scripts/ffs/build_riser_joint_explorer.py"

needs_node = pytest.mark.skipif(shutil.which("node") is None, reason="node not installed")

# Minimal browser: elements remember what the page writes, canvas fills are
# recorded by position, Plotly calls are recorded. Colours are fixed tokens.
_STUB = r"""
const __COLORS = {'--operable':'#2a78d6','--inoperable':'#e34948','--mid':'#f0efec',
  '--surface':'#fcfcfb','--muted':'#898781','--escalate':'#fab219','--good':'#2a8a4a',
  '--serious':'#e34948','--warn':'#c98a00','--grid':'#e1e0d9','--ink2':'#52514e',
  '--dot':'#0b0b0b'};
const __els = {}, __fills = [], __plots = [];
function __ctx(){ const c = {fillStyle:'', fillRect(x,y,w,h){ __fills.push({x,y,style:c.fillStyle}); }};
  return new Proxy(c, {get(t,k){ return k in t ? t[k] : () => {}; }, set(t,k,v){ t[k]=v; return true; }}); }
function __el(id){ if(!__els[id]) { let html = ''; __els[id] = {id, textContent:'', value:'',
  hidden:true, style:{}, dataset:{}, clientWidth:720, max:0, setAttribute(){}, addEventListener(){},
  appendChild(){}, getContext: () => __ctx(), getBoundingClientRect: () => ({left:0, top:0, width:720}),
  get innerHTML(){ return html; },
  set innerHTML(v){ html = v; const o = v.match(/<option>([^<]*)<\/option>/);  // a select shows its first option
    if(o && this.value === '') this.value = o[1]; }}; }
  return __els[id]; }
const document = {getElementById: __el, documentElement: {}, querySelectorAll: () => [],
  createElement: () => __el('__created' + Object.keys(__els).length)};
const window = {devicePixelRatio: 1, addEventListener(){}};
function getComputedStyle(){ return {getPropertyValue: v => __COLORS[v] || '#000000'}; }
function setInterval(){ return 0; } function clearInterval(){}
const Plotly = {newPlot: (id, traces) => __plots.push({id, traces})};
"""


def _load(relative: str):
    name = "pro122_" + Path(relative).stem
    spec = importlib.util.spec_from_file_location(name, REPO / relative)
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def _page_script(html: str) -> str:
    """The inline page script (the one without ``src``)."""
    return re.search(r"<script>\n(.*?)</script>", html, re.S).group(1)


def _run(html: str, probe: str, prelude: str = "") -> dict:
    script = _STUB + prelude + "\n" + _page_script(html) + "\n" + probe
    out = subprocess.run(["node", "-e", script], capture_output=True, text=True,
                         check=True, timeout=60).stdout
    return json.loads(out.strip().splitlines()[-1])


# --- drilling-riser operability explorer ------------------------------------
def _explorer_html(cells):
    """Committed explorer data with cells {(i, j): (uc, light)} of the first config replaced."""
    build = _load(EXPLORER)
    data = json.loads(build._JSON.read_text())
    token = next(iter(data["configs"]))
    grid = data["configs"][token]
    for (i, j), (uc, light) in cells.items():
        grid["uc"][i][j], grid["light"][i][j] = uc, light
    return build.render_html(data), data


_EXPLORER_PROBE = r"""
const __t = buildTable();
function __fill(i, j){ const c = cells.find(c => c.i === i && c.j === j);
  return __fills.filter(f => f.x === c.x && f.y === c.y).map(f => f.style).pop(); }
document.getElementById('inoff').value = String(OFF[0]);
document.getElementById('incur').value = String(CUR[0]);
document.getElementById('screenbtn').onclick();
console.log(JSON.stringify({table: __t, verdict: document.getElementById('verdict').innerHTML,
  fill01: __fill(0, 1), fill02: __fill(0, 2), fill03: __fill(0, 3)}));
"""


@needs_node
def test_operability_explorer_missing_and_just_over_limit_utilisation():
    html, _ = _explorer_html({
        (0, 0): (None, "ESCALATE"),       # the screen escalates without a value
        (0, 1): (1.0004, "INOPERABLE"),   # rounds to 1.000 at three decimals
        (0, 2): (None, "INOPERABLE"),     # missing value outside an escalation
        (0, 3): (0.9, "INOPERABLE"),      # failing light below the 1.0 ramp midpoint
    })
    shown = _run(html, _EXPLORER_PROBE)  # main threw on null: uc.toFixed(3)
    cells = re.findall(r"<td[^>]*>(.*?)</td>", shown["table"])
    committed = json.loads(_load(EXPLORER)._JSON.read_text())
    rows, cols = len(committed["offset_pct"]), len(committed["current_speed_mps"])
    first = cells[(rows - 1) * cols:(rows - 1) * cols + 4]  # row i = 0 is printed last
    assert first[0] == "not evaluated<br>ESCALATE"
    assert first[1] == "1.0004<br>INOPERABLE"
    assert first[2] == "not evaluated<br>INOPERABLE"
    assert "utilisation <b>not evaluated</b>" in shown["verdict"]
    operable = "rgb(42,120,214)"
    assert shown["fill02"] != operable and shown["fill02"] == "#fcfcfb"
    assert shown["fill03"] == "rgb(240,239,236)"  # never toward the operable colour
    assert shown["fill01"].startswith("rgb(") and shown["fill01"] != operable


@needs_node
def test_operability_explorer_committed_cells_display_unchanged():
    """Every committed cell still shows its three-decimal value (no null, none rounds to 1.000)."""
    html, data = _explorer_html({})
    shown = _run(html, "console.log(JSON.stringify({t: TOKENS.map(k => (setConfig(k), buildTable()))}));")
    expected = []
    for token in data["configs"]:
        grid = data["configs"][token]
        for i in reversed(range(len(data["offset_pct"]))):
            for j in range(len(data["current_speed_mps"])):
                expected.append(f'{grid["uc"][i][j]:.3f}<br>{grid["light"][i][j]}')
    got = [c for t in shown["t"] for c in re.findall(r"<td[^>]*>(.*?)</td>", t)]
    assert got == expected


# --- drilling-riser operability monitor -------------------------------------
def _monitor_shown(**point):
    build = _load(MONITOR)
    data = json.loads(build._JSON.read_text())
    data["track"] = [dict(copy.deepcopy(data["track"][0]), **point)]
    probe = ("console.log(JSON.stringify({opv: __el('opv').textContent, fjv: __el('fjv').innerHTML,"
             " fjbar: __el('fjbar').style.background, fjsub: __el('fjsub').innerHTML,"
             " dosub: __el('dosub').innerHTML}));")
    return _run(build.render_html(data), probe)


@needs_node
def test_operability_monitor_margin_just_past_the_limit_is_not_zero():
    shown = _monitor_shown(operability_uc=1.004, light="INOPERABLE")
    assert shown["opv"] == "-0.004"  # main: -0.00 beside INOPERABLE
    shown = _monitor_shown(operability_uc=0.996, light="OPERABLE")
    assert shown["opv"] == "+0.004"
    shown = _monitor_shown(flexjoint_uc=1.0004)
    assert shown["fjv"].startswith("1.0004 ")


@needs_node
def test_operability_monitor_missing_values_read_not_evaluated():
    shown = _monitor_shown(operability_uc=None, light="ESCALATE", flexjoint_uc=None,
                           measured_angle_deg=None, time_to_limit_s=120.0,
                           point_of_disconnect_m=None, lead_time_margin_s=None)
    assert shown["opv"] == "not evaluated"  # main: an em dash
    assert shown["fjv"] == "not evaluated"  # main threw: null.toFixed
    assert shown["fjbar"] == "#898781"      # not the pass colour
    assert shown["fjsub"].startswith("measured not measured")
    assert shown["dosub"] == "disconnect by not evaluated &middot; EDS lead not evaluated"


# --- riser-joint acceptance explorer -----------------------------------------
def _riser_html(mutate=None):
    build = _load(RISER)
    page = (REPO / "docs/api/ffs/riser-joint-acceptance-explorer.html").read_text(encoding="utf-8")
    data = json.loads(re.search(r"const DATA = (.*?);\n", page).group(1))
    if mutate:
        mutate(data)
    return build._TEMPLATE.replace("__DATA__", json.dumps(data, separators=(",", ":")))


def _verdict(html, joint="J01", depth="5000", duration="3"):
    probe = (f"$('joint').value='{joint}'; $('wdep').value='{depth}'; $('dur').value='{duration}';"
             " verdict(); console.log(JSON.stringify({v: $('verdict').innerHTML}));")
    # the static <select> of campaign water depth has 5000 selected
    text = _run(html, probe, prelude="__el('wdep').value = '5000';")["v"]
    return re.sub(r"\s+", " ", text)


@needs_node
def test_riser_joint_zero_year_campaign_is_not_the_one_year_placement():
    shown = _verdict(_riser_html(), duration="0")
    assert '<span class="v NOT_EVALUATED">NOT EVALUATED</span>' in shown
    assert "no string placement is computed for a 0 yr campaign (computed: 1, 3, 5 yr)" in shown
    assert "not collapse-qualified" not in shown  # main showed the 1 yr REPAIR reason


@needs_node
def test_riser_joint_panel_without_reason_or_zone_and_wall_digits():
    def no_reason(data):
        data["placements"]["J01|5000|3"]["reason"] = ""

    shown = _verdict(_riser_html(no_reason))
    assert "eligible zones: none" in shown  # main: "eligible zones: —"
    assert "—" not in shown
    assert "measured min wall 15.024 mm" in shown
    assert "<td>3.46 yr</td>" in shown and "2,133.7 ft" in shown


@needs_node
def test_riser_joint_missing_placement_values_read_not_evaluated():
    def missing(data):
        data["placements"]["J01|5000|3"].update(verdict=None, min_life_years=None,
                                                acceptable_depth_ft=None)

    shown = _verdict(_riser_html(missing))
    assert '<span class="v NOT_EVALUATED">NOT EVALUATED</span>' in shown
    assert "<td>not evaluated</td>" in shown  # remaining life
    assert "<td>not evaluated (evacuated basis)</td>" in shown


# --- module reports bound by a source-digest manifest -----------------------
def test_well_tubulars_design_factor_beside_its_minimum_gains_digits():
    build = _load("scripts/reports/build_well_tubulars_module_report.py")
    assert build.df_text(1.0996, 1.10) == "1.0996"  # main: 1.100 beside passes False
    assert build.df_text(1.815, 1.25) == "1.815"
    assert build.df_text(1.0996) == "1.100"  # no minimum beside it: three decimals


def test_mooring_safety_factor_beside_the_required_factor_gains_digits():
    build = _load("scripts/reports/build_mooring_analysis_module_report.py")
    assert build.factor_text(1.66996, 1.67) == "1.66996"  # main: 1.6700 beside passes False
    assert build.factor_text(1.57538689649, 2.0) == "1.5754"
    row = {"mbl_kn": 1000.0, "case": "intact", "n_results": 4, "load_increase_factor": 1.0,
           "max_tension_kn": 598.814, "safety_factor": 1.66996, "required_factor": 1.67,
           "passes": False, "strength_factor_basis": "probe"}
    data = json.loads((REPO / "docs/reports/modules/mooring_analysis/results.json").read_text())
    data["screens"][2] = row  # the intact screen that fails
    page = build.render(data)
    assert "<td>1.66996</td><td>1.67</td><td>False</td>" in page


# --- capability explorers (registered generators) ---------------------------
def _js_function(relative: str, name: str) -> str:
    """One formatter function of a builder's page template, as written."""
    text = (REPO / relative).read_text(encoding="utf-8")
    match = re.search(rf"^( *)function {name}\(.*?^\1\}}\n", text, re.S | re.M)
    assert match, f"{relative} has no {name} formatter"
    return match.group(0)


def _node(script: str) -> str:
    return subprocess.run(["node", "-e", script], capture_output=True, text=True,
                          check=True, timeout=30).stdout.strip()


@needs_node
def test_wall_thickness_explorer_utilisation_digits_and_no_passing_wall():
    relative = "scripts/capabilities/build_wall_thickness_explorer.py"
    text = (REPO / relative).read_text(encoding="utf-8")
    assert "${p.u.toFixed(3)}" not in text  # main: 1.0004 read 1.000 in red
    assert text.count("${fmtU(p.u)}") == 2
    assert "&mdash;':mw" not in text and "'none up to '+W[W.length-1]" in text
    shown = _node(_js_function(relative, "fmtU")
                  + "console.log([fmtU(1.0004), fmtU(0.9996), fmtU(1), fmtU(0.5), fmtU(null)].join('|'));")
    assert shown == "1.0004|0.9996|1.000|0.500|not evaluated"


@needs_node
def test_viv_explorer_unknown_status_is_not_safe_and_sf_digits():
    relative = "scripts/capabilities/build_viv_explorer.py"
    text = (REPO / relative).read_text(encoding="utf-8")
    assert "(CLS[p.status]||'safe')" not in text  # main: an unknown status took the safe colour
    assert "st.textContent = CLS[p.status] ? p.status : 'not evaluated'" in text
    assert "(CLS[p.status]||'na')" in text and ".na{" in text
    shown = _node(_js_function(relative, "fmtSF")
                  + "console.log([fmtSF(1.003), fmtSF(0.996), fmtSF(25.08), fmtSF(null), fmtSF(Infinity)].join('|'));")
    assert shown == "1.003|0.996|25.08|not evaluated|unbounded"  # main: 1.00 and 1.00


@needs_node
def test_casing_explorer_design_factor_beside_its_minimum_gains_digits():
    relative = "scripts/capabilities/build_casing_design_explorer.py"
    text = (REPO / relative).read_text(encoding="utf-8")
    assert "c.min_design_factor.toFixed(" not in text  # main: 1.0996 read 1.10 against 1.10
    assert "fmtDF(c.min_design_factor, c.required_design_factor, 3)" in text
    assert "fmtDF(c.min_design_factor, c.required_design_factor, 2)" in text
    shown = _node(_js_function(relative, "fmtDF")
                  + "console.log([fmtDF(1.0996, 1.1, 2), fmtDF(1.0996, 1.1, 3), fmtDF(1.2751, 1.25, 2),"
                    " fmtDF(1.1, 1.1, 2), fmtDF(null, 1.1, 2)].join('|'));")
    assert shown == "1.0996|1.0996|1.28|1.10|not evaluated"


# --- report generators with digest manifests ---------------------------------
def test_riser_pipe_comparison_percentage_beside_the_limit_gains_digits():
    build = _load("scripts/reporting/build_riser_pipe_comparison.py")
    assert build._percentage(1.0004) == "100.04"  # main: 100.0 beside "above"
    assert build._percentage(0.9996) == "99.96"
    assert build._percentage(0.978) == "97.8"
    assert build._percentage(1.0) == "100.0"
    assert build._percentage(float("inf")) == "unbounded"


def test_pipeline_ffs_rsf_beside_its_allowable_gains_digits():
    build = _load("scripts/reporting/build_pipeline_ffs_report.py")
    assert build.number_beside(0.89996, 0.9) == "0.89996"  # main: 0.9000 beside RSFa 0.9
    assert build.number_beside(0.8854, 0.9) == "0.8854"
    assert build.number_beside(0.9, 0.9) == "0.9"
    assert build.number_beside(None, 0.9) == "not applicable"


# --- worked-configuration writer (outputs pinned by --check) -----------------
def test_worked_configuration_violation_never_reads_as_its_limit():
    report = _load("scripts/riser_capability/worked_configuration_report.py")
    data = json.loads((REPO / "docs/domains/risers/worked-configurations/scr-slwr-results.json")
                      .read_text(encoding="utf-8"))
    case = data["cases"][0]
    check = case["constraint_envelope"]["static_von_mises_utilisation"]
    check.update(computed=0.6700004, margin=-0.0000004, status="violation")  # .6g reads 0.67
    tables = report.result_tables(case)
    assert "| 0.6700004 |" in tables  # main: | 0.67 | beside violation and limit <= 0.67
    assert "computed 0.6700004, limit <= 0.67" in report.render_report(data)
    assert report.beside_limit(0.318359, 0.67, "pass") == "0.318359"
    assert report.beside_limit(None, 0.67, "violation") == "not established"


def test_riser_explorer_uses_measured_stations_and_withholds_incomplete_placement():
    data = _load(RISER).build_tables()
    # Minima in the headerless ds8 fixtures, depths for evacuated X80 at 21.25 in OD.
    for joint, wall, depth in (("J01", 15.024, 2133.7), ("J02", 15.348, 2265.4),
                               ("J03", 16.549, 2791.3)):
        assert data["joints"][joint]["wt_min_mm"] == wall
        assert data["placements"][joint + "|5000|3"]["acceptable_depth_ft"] == depth
    placement = data["placements"]["J03|5000|3"]
    assert placement["measured_stations_verdict"] == "RESTRICTED"
    assert placement["verdict"] == "NOT_EVALUATED"
    assert not placement["zones"]
    assert data["placements"]["J02|5000|3"]["verdict"] == "REPAIR"
