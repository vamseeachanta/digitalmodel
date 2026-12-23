# ABOUTME: Tests the issue #1915 wall-thickness 3D explorer renderer.
# ABOUTME: Verifies the public page builder embeds a compact, usable study slice.

import importlib.util
import json
import shutil
import subprocess
import sys
from pathlib import Path

import pytest


REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPT = (
    REPO_ROOT
    / "scripts"
    / "capabilities"
    / "build_wall_thickness_3d_page.py"
)


def _load_module():
    spec = importlib.util.spec_from_file_location(
        "build_wall_thickness_3d_page",
        SCRIPT,
    )
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def _study():
    walls = [8.0 + 0.5 * index for index in range(7)]
    tensions = [100.0 * index for index in range(7)]
    moments = [10.0 * index for index in range(7)]
    codes = ["DNV-ST-F101", "API-RP-1111"]
    rows = []
    for code in codes:
        for wall_index, wall in enumerate(walls):
            for tension_index, tension in enumerate(tensions):
                for moment_index, moment in enumerate(moments):
                    utilisation = 0.5 + 0.1 * (
                        wall_index + tension_index + moment_index
                    )
                    rows.append(
                        {
                            "code": code,
                            "wall_thickness_mm": wall,
                            "effective_tension_n": tension,
                            "bending_moment_nm": moment,
                            "utilisation": utilisation,
                            "governing_check": (
                                "burst"
                                if (tension_index + moment_index) % 2
                                else "collapse"
                            ),
                        }
                    )
    return {
        "meta": {
            "geometry": {
                "outer_diameter_m": 0.3239,
                "fabrication_tolerance_fraction": 0.125,
            },
            "material": {
                "grade": "X65",
                "smys_pa": 448.0e6,
                "smts_pa": 530.9e6,
            },
            "pressures": {
                "internal_pa": 20.0e6,
                "external_pa": 10.0e6,
            },
            "safety_class": "medium",
            "grid": {
                "wall_thickness_mm": {"values": walls},
                "effective_tension_n": {"values": tensions},
                "bending_moment_nm": {"values": moments},
                "design_codes": codes,
                "row_count": len(rows),
            },
        },
        "rows": rows,
    }


def _embedded_payload(page):
    opening = '<script id="study-data" type="application/json">'
    payload = page.split(opening, 1)[1].split("</script>", 1)[0]
    return payload, json.loads(payload)


def test_build_page_embeds_a_downsampled_slice_for_every_code():
    renderer = _load_module()

    page = renderer.build_page(_study())

    raw_payload, payload = _embedded_payload(page)
    assert payload["m"]["c"] == ["DNV-ST-F101", "API-RP-1111"]
    assert payload["m"]["w"] == [8.0, 9.0, 10.0, 11.0]
    assert payload["m"]["t"] == [0, 300, 600]
    assert payload["m"]["b"] == [0, 30, 60]
    assert payload["m"]["p"] == 2 * 4 * 3 * 3
    assert all(len(slices) == 4 for slices in payload["s"].values())
    assert all(
        len(values) == 9
        for slices in payload["s"].values()
        for values, _governing in slices
    )
    first_values, first_governing = payload["s"]["DNV-ST-F101"][0]
    assert first_values == [
        5000,
        8000,
        11000,
        8000,
        11000,
        14000,
        11000,
        14000,
        17000,
    ]
    assert payload["g"] == ["burst", "collapse"]
    assert first_governing == [1, 0, 1, 0, 1, 0, 1, 0, 1]
    assert payload["m"]["z"] == len(raw_payload.encode("utf-8"))
    assert payload["m"]["z"] < 400_000


def test_page_has_accessible_controls_and_an_automatic_2d_fallback():
    renderer = _load_module()

    page = renderer.build_page(_study())

    assert '<label for="code">' in page
    assert '<select id="code">' in page
    assert '<label for="wall">' in page
    assert '<input id="wall" type="range"' in page
    assert '<canvas id="fallback" role="img"' in page
    assert 'type:"heatmap"' in page
    assert 'type:"contour"' in page
    assert 'getContext("webgl"' in page
    assert "plotly-3.6.0.min.js" in page
    assert "plotly-latest" not in page
    assert "overflow-x:hidden" in page
    assert 'href="../../examples/wall-thickness-load-example.html"' in page


def test_default_view_marks_the_dnv_acceptance_boundary():
    renderer = _load_module()

    page = renderer.build_page(_study())

    assert 'M.c.includes("DNV-ST-F101")' in page
    assert "M.w.indexOf(20)" in page
    assert "z:[1,1,1,1]" in page
    assert "Utilisation = 1.0" in page


def test_fallback_stays_sized_and_plot_updates_are_serialised():
    renderer = _load_module()

    page = renderer.build_page(_study())

    assert 'canvas.parentElement.getBoundingClientRect()' in page
    assert "while(pendingPlot)" in page
    assert 'plot.style.visibility="hidden"' in page
    assert "a.u===level&&b.u===level" in page


def test_build_page_rejects_an_embedded_payload_at_the_size_limit():
    renderer = _load_module()
    study = _study()
    oversized_name = "governing_" + "x" * 400_000
    for row in study["rows"]:
        row["governing_check"] = oversized_name

    with pytest.raises(ValueError, match="embedded JSON"):
        renderer.build_page(study)


def test_main_reads_the_full_study_path_and_writes_the_explorer(
    tmp_path,
    capsys,
):
    renderer = _load_module()
    source = tmp_path / "wall-thickness-3d.json"
    output = tmp_path / "wall-thickness-3d-explorer.html"
    source.write_text(json.dumps(_study()), encoding="utf-8")
    renderer._REPO = tmp_path
    renderer._SOURCE = source
    renderer._OUTPUT = output

    renderer.main()

    assert output.read_text(encoding="utf-8").startswith("<!DOCTYPE html>")
    assert "sidecar JSON bytes" in capsys.readouterr().out


def test_main_writes_a_fetched_bounded_sidecar(tmp_path, capsys):
    renderer = _load_module()
    renderer._REPO = tmp_path
    renderer._SOURCE = tmp_path / "full.json"
    renderer._OUTPUT = tmp_path / "explorer.html"
    renderer._SOURCE.write_text(json.dumps(_study()), encoding="utf-8")
    renderer.main()
    page = renderer._OUTPUT.read_text(encoding="utf-8")
    sidecar = renderer._OUTPUT.with_suffix(".json")
    raw = sidecar.read_bytes()
    data = json.loads(raw)
    assert 'fetch("explorer.json"' in page
    assert '<script id="study-data"' not in page
    assert data["m"]["z"] == len(raw) < 400_000
    assert data["m"]["p"] == 72
    assert data["m"]["qualification"]["status"] == "NOT_EVALUATED"
    assert "embedded JSON bytes" not in capsys.readouterr().out
    assert "400 kB" in page
    assert "Data could not be loaded" in page


def _tree_digest(root):
    return {
        str(path.relative_to(root)): path.read_bytes()
        for path in sorted(root.rglob("*"))
        if path.is_file()
    }


@pytest.mark.parametrize(
    "output_name",
    ["full.html", "FULL.html", "sub/../full.html", "explorer.json", "explorer.JSON"],
)
def test_main_refuses_destinations_that_alias_before_writing(tmp_path, output_name):
    # #2315: the sidecar is output.with_suffix(".json"). A page named after the
    # study would overwrite the study; a .json page would be its own sidecar.
    renderer = _load_module()
    source = tmp_path / "full.json"
    source.write_text(json.dumps(_study()), encoding="utf-8")
    (tmp_path / "sub").mkdir()
    before = _tree_digest(tmp_path)
    with pytest.raises(ValueError):
        renderer.main(["--source", str(source), "--output", str(tmp_path / output_name)])
    assert _tree_digest(tmp_path) == before


def test_main_refuses_a_hard_linked_sidecar(tmp_path):
    renderer = _load_module()
    source = tmp_path / "full.json"
    source.write_text(json.dumps(_study()), encoding="utf-8")
    try:
        (tmp_path / "explorer.json").hardlink_to(source)
    except OSError:
        pytest.skip("hard links unavailable on this filesystem")
    before = _tree_digest(tmp_path)
    with pytest.raises(ValueError, match="same file"):
        renderer.main(["--source", str(source), "--output", str(tmp_path / "explorer.html")])
    assert _tree_digest(tmp_path) == before


@pytest.mark.parametrize(
    "output_parts",
    [("explorer",), ("v1.2.html", "explorer.html"), ("pages", "nested", "explorer.html")],
)
def test_main_keeps_sidecar_beside_page_and_link_resolvable(tmp_path, capsys, output_parts):
    # Extensionless pages, directory names containing suffix text and a page in
    # another directory from the source all keep a distinct, resolvable sidecar.
    renderer = _load_module()
    source = tmp_path / "data" / "full.json"
    source.parent.mkdir()
    source.write_text(json.dumps(_study()), encoding="utf-8")
    source_bytes = source.read_bytes()
    output = tmp_path.joinpath(*output_parts)
    renderer.main(["--source", str(source), "--output", str(output)])
    page = output.read_text(encoding="utf-8")
    sidecar = output.parent / (output.stem + ".json")
    assert sidecar.is_file() and sidecar != output
    assert f'fetch("{sidecar.name}"' in page
    assert json.loads(sidecar.read_bytes())["m"]["p"] == 72
    assert source.read_bytes() == source_bytes
    capsys.readouterr()


@pytest.mark.parametrize("data_url", ["https://example.invalid/a.json", "../a.json", "a</script>.json"])
def test_external_contract_rejects_nonlocal_urls(data_url):
    with pytest.raises(ValueError, match="sidecar"):
        _load_module().build_page(_study(), data_url=data_url)


def test_snapshot_has_an_explicit_row_cap(monkeypatch):
    renderer = _load_module()
    monkeypatch.setattr(renderer, "_MAX_DISPLAY_POINTS", 1)
    def unexpected_packing(*args):
        pytest.fail("point cap must be checked before allocation")
    monkeypatch.setattr(renderer, "_pack_rows", unexpected_packing)
    with pytest.raises(ValueError, match="point cap"):
        renderer.build_page(_study())


@pytest.mark.parametrize("webgl", [False, True])
@pytest.mark.parametrize("external", [False, True])
def test_viewer_executes_at_mobile_width_without_plotly(tmp_path, webgl, external):
    """Run shipped JavaScript with a 375 px canvas and no external library.

    The viewport is the issue's mobile acceptance width. Canvas calls are
    recorded rather than rendered; finite coordinates and working wall/code
    controls are checked without starting a browser or requiring WebGL.
    """
    node = shutil.which("node")
    if node is None:
        pytest.skip("Node is unavailable")
    page = _load_module().build_page(_study())
    raw, _payload = _embedded_payload(page)
    if external:
        page = _load_module().build_page(_study(), data_url="data.json")
    script = page.rsplit("<script>", 1)[1].split("</script>", 1)[0]
    harness = r"""
const assert = require('node:assert/strict');
const calls = [];
const context = new Proxy({}, {get:(_target, name)=>(...args)=>{
  args.filter(x=>typeof x==='number').forEach(x=>assert(Number.isFinite(x)));
  calls.push(name);
}, set:()=>true});
const elements = new Map();
function element(id){if(!elements.has(id))elements.set(id, {
 value:'0',style:{},textContent:'',innerHTML:'',max:0,
 parentElement:{getBoundingClientRect:()=>({width:375,height:390})},
 setAttribute(){},addEventListener(event,fn){this.oninput=fn;},add(option){this.value=option.value;},
 getContext:()=>context
});return elements.get(id);}
global.document={getElementById:element,documentElement:{},createElement:()=>({getContext:()=>WEBGL})};
global.window={WebGLRenderingContext:WEBGL,addEventListener(){}};
global.devicePixelRatio=1;
global.getComputedStyle=()=>({getPropertyValue:()=> '#222'});
global.Option=function(text,value){this.text=text;this.value=value;};
element('study-data').textContent=RAW;
global.fetch=()=>Promise.resolve({ok:true,json:()=>Promise.resolve(JSON.parse(element('study-data').textContent))});
""".replace("WEBGL", "true" if webgl else "false").replace("RAW", json.dumps(raw))
    trailer = r"""
setImmediate(()=>{
assert(calls.includes('fillRect'));
assert.match(element('wall-value').textContent, /mm/);
assert.match(element('summary').innerHTML, /Range/);
assert.match(element('mode').textContent, /2D/);
assert(element('fallback').width<=375);
element('wall').value='0';element('wall').oninput();
assert.equal(element('wall-value').textContent,'8.0 mm');
element('code').value='API-RP-1111';element('code').oninput();
assert.match(element('summary').innerHTML,/Range/);
});
"""
    target = tmp_path / "viewer.cjs"
    target.write_text(harness + script + trailer, encoding="utf-8")
    result = subprocess.run([node, str(target)], capture_output=True, text=True, check=False)
    assert result.returncode == 0, result.stderr


def test_capability_card_links_to_the_delivered_load_explorer():
    cards = json.loads((REPO_ROOT / "docs/capability-map/capability-cards.json").read_text())
    card = next(card for card in cards if card["id"] == "wall-thickness-load-explorer")
    assert card["link"] == "docs/api/structural/wall-thickness-3d-explorer.html"
    assert "tension" in card["summary"].lower()
    assert "assumed" in card["summary"].lower()


def test_worked_example_records_inputs_method_answer_and_limits():
    example = REPO_ROOT / "docs/examples/wall-thickness-load-example.html"
    text = example.read_text(encoding="utf-8")
    for phrase in ("Revision history", "Inputs", "Method", "Answer", "NOT_EVALUATED", "assumed, based on previous experience"):
        assert phrase in text


def test_worked_example_identifies_assumed_strength_conversion_basis():
    text = (REPO_ROOT / "docs/examples/wall-thickness-load-example.html").read_text()
    assert "rounded ksi conversions" in text
    assert "65 ksi" in text and "77 ksi" in text
    assert "not asserted as API 5L tabulated minima" in text
    assert "API 5L X65 PSL1 is assumed" not in text


def test_worked_example_links_stay_inside_the_docs_site():
    from html.parser import HTMLParser

    class Links(HTMLParser):
        def handle_starttag(self, tag, attrs):
            if tag == "a":
                href = dict(attrs).get("href", "")
                assert not href.startswith("../../")

    text = (REPO_ROOT / "docs/examples/wall-thickness-load-example.html").read_text()
    Links().feed(text)
    assert "ApiStd2rdStrategy" in text
    assert "test_wall_thickness_3d.py" in text


@pytest.mark.parametrize(
    "axis,values",
    [
        ("wall_thickness_mm", [0, 1]),
        ("wall_thickness_mm", [8, 8]),
        ("effective_tension_n", [0, float("nan")]),
        ("effective_tension_n", [0, float("inf")]),
        ("effective_tension_n", [0, True]),
        ("effective_tension_n", [0]),
        ("bending_moment_nm", [1, 0]),
        ("bending_moment_nm", [-1, 0]),
        ("bending_moment_nm", ["0", "1"]),
    ],
)
def test_renderer_rejects_invalid_axes_before_sampling(axis, values):
    """Invalid synthetic transport inputs; no engineering limits are asserted."""
    study = _study()
    study["meta"]["grid"][axis]["values"] = values
    with pytest.raises(ValueError, match=axis):
        _load_module().build_page(study)


def test_compact_contract_preserves_fractional_nonuniform_load_coordinates():
    """Index remapping only: sub-unit synthetic axes must not round to zero."""
    study = _study()
    for axis, column in (("effective_tension_n", "t"), ("bending_moment_nm", "b")):
        old = study["meta"]["grid"][axis]["values"]
        new = [index**2 / 100 for index in range(len(old))]
        mapping = dict(zip(old, new))
        study["meta"]["grid"][axis]["values"] = new
        for row in study["rows"]:
            row[axis] = mapping[row[axis]]
        payload = _load_module()._payload(study)
        assert payload["m"][column] == [0, 0.09, 0.36]


def test_renderer_checks_the_full_source_grid_not_only_displayed_rows():
    """A missing unsampled row must not be hidden by display decimation."""
    study = _study()
    del study["rows"][1]
    with pytest.raises(ValueError, match="source grid"):
        _load_module().build_page(study)


def test_renderer_rejects_duplicate_unsampled_rows():
    study = _study()
    study["rows"][1] = study["rows"][2]
    with pytest.raises(ValueError, match="duplicate"):
        _load_module().build_page(study)


def test_renderer_rejects_rows_outside_declared_axes():
    study = _study()
    study["rows"][1]["effective_tension_n"] = -1
    with pytest.raises(ValueError, match="outside"):
        _load_module().build_page(study)


@pytest.mark.parametrize("plotly_mode", ["absent", "success", "reject", "context-loss"])
@pytest.mark.parametrize("nonuniform", [False, True])
def test_mobile_point_readout_and_view_choice_execute(tmp_path, plotly_mode, nonuniform):
    """Independent synthetic grid: u = 0.5 + 0.1*(wall_i+tension_i+moment_i).

    At wall index zero and the last load indices (6, 6), u = 1.7 and
    collapse governs by the synthetic parity rule in _study. No engineering
    acceptance equation is evaluated. Canvas and Plotly are instrumented
    directly; initialized layout state exercises react for view changes.
    No browser or external script is started.

    For nonuniform axes the sampled tensions are (0.1, 1.0, 3.7) MN and
    moments (0.1, 1.0, 3.7) kN m. Along the bottom edge, u changes from
    0.8 to 1.1: u=1 occurs at T=1+(1-0.8)/(1.1-0.8)*(3.7-1)=2.8 MN.
    This independently checks interpolation in physical coordinates.
    """
    node = shutil.which("node")
    if node is None:
        pytest.skip("Node is unavailable")
    study = _study()
    if nonuniform:
        for axis, scale in (("effective_tension_n", 100_000), ("bending_moment_nm", 100)):
            old = study["meta"]["grid"][axis]["values"]
            new = [(index**2 + 1) * scale for index in range(len(old))]
            mapping = dict(zip(old, new))
            study["meta"]["grid"][axis]["values"] = new
            for row in study["rows"]:
                row[axis] = mapping[row[axis]]
    page = _load_module().build_page(study)
    raw, _ = _embedded_payload(page)
    script = page.rsplit("<script>", 1)[1].split("</script>", 1)[0]
    harness = r"""
const assert = require('node:assert/strict');
const elements=new Map(), plots=[], events={}, contextEvents={}, labels=[];
const context=new Proxy({}, {get:(_,name)=>(...args)=>{
 args.filter(v=>typeof v==='number').forEach(v=>assert(Number.isFinite(v)));
 if(name==='fillText')labels.push(args[0]);
}, set:()=>true});
function element(id){if(!elements.has(id))elements.set(id,{
 value:'0',style:{},textContent:'',innerHTML:'',dataset:{},max:0,
 parentElement:{getBoundingClientRect:()=>({width:375,height:390})},
 setAttribute(){},addEventListener(event,fn){this[event]=fn;},
 add(option){this.value=option.value;},getContext:()=>context,
 querySelectorAll:()=>[{dataset:{},addEventListener:(name,fn)=>contextEvents[name]=fn}]
});return elements.get(id);}
global.document={getElementById:element,documentElement:{},createElement:()=>({getContext:()=>true})};
global.window={WebGLRenderingContext:true,addEventListener:(name,fn)=>events[name]=fn};
global.devicePixelRatio=1;global.getComputedStyle=()=>({getPropertyValue:()=> '#222'});
global.Option=function(text,value){this.text=text;this.value=value;};
element('study-data').textContent=RAW;element('view').value='auto';
const mode=MODE;
const nonuniform=NONUNIFORM;
if(mode!=='absent')global.Plotly={newPlot:async (target,traces,layout)=>{
 plots.push({method:'newPlot',traces,layout});if(mode==='reject')throw Error('library failure');
 target._fullLayout=layout;
},react:async(target,traces,layout)=>{
 assert(target._fullLayout);plots.push({method:'react',traces,layout});
 target._fullLayout=layout;
}};
window.Plotly=global.Plotly;
""".replace("RAW", json.dumps(raw)).replace("MODE", json.dumps(plotly_mode)).replace("NONUNIFORM", json.dumps(nonuniform))
    trailer = r"""
setImmediate(()=>{
 element('wall').value='0';element('wall').input();
 element('tension').value=element('tension').max;element('tension').input();
 element('moment').value=element('moment').max;element('moment').input();
 assert.equal(element('point-utilisation').textContent,'170.0%');
 assert.equal(element('point-governing').textContent,'Collapse');
 assert.match(element('point-caption').textContent,/DNV-ST-F101/);
 assert.equal(element('tension').max,2);assert.equal(element('moment').max,2);
 assert(labels.includes(nonuniform?'3.7':'0.1'));
 assert.equal(element('point-tension').textContent,nonuniform?'3700.0':'0.6');
 assert.equal(element('point-moment').textContent,nonuniform?'3.7':'0.1');
 const viewUpdateStart=plots.length;
 element('view').value='2d';element('view').change();
 setImmediate(()=>{
  if(mode==='absent'||mode==='reject'){
   assert.equal(element('fallback').style.display,'block');
  }else{
   const viewUpdates=plots.slice(viewUpdateStart);
   assert(viewUpdates.length>0);
   assert(viewUpdates.every(p=>p.method==='react'));
   assert.equal(plots.filter(p=>p.method==='newPlot').length,1);
   assert(plots.some(p=>p.traces.some(t=>t.type==='mesh3d')));
   assert(plots.at(-1).traces.some(t=>t.type==='heatmap'));
   if(nonuniform){
    const heatmap=plots.at(-1).traces.find(t=>t.type==='heatmap');
    assert.deepEqual(heatmap.x,[0.1,1,3.7]);assert.deepEqual(heatmap.y,[0.1,1,3.7]);
    const mesh=plots.filter(p=>p.traces.some(t=>t.type==='mesh3d')).at(-1);
    const line=mesh.traces.find(t=>t.type==='scatter3d');
    assert(line.x.some((x,i)=>Math.abs(x-2.8)<1e-12&&line.y[i]===0.1));
   }
   if(mode==='context-loss'){
    element('view').value='auto';element('view').change();
    setImmediate(()=>{
     assert.equal(plots.at(-1).method,'react');
     assert(plots.at(-1).traces.some(t=>t.type==='mesh3d'));
     contextEvents.webglcontextlost({preventDefault(){}});
     setImmediate(()=>{
      assert.equal(plots.at(-1).method,'react');
      assert.equal(plots.filter(p=>p.method==='newPlot').length,1);
      assert(plots.at(-1).traces.some(t=>t.type==='heatmap'));
     });
    });
   }
  }
 });
});
"""
    target = tmp_path / "readout.cjs"
    target.write_text(harness + script + trailer, encoding="utf-8")
    result = subprocess.run([node, str(target)], capture_output=True, text=True, check=False)
    assert result.returncode == 0, result.stderr


def test_shipped_snapshot_corners_match_the_independent_worked_example():
    """Use the hand calculation in test_wall_thickness_3d.py's corner test.

    At D=0.3239 m, t=0.018 m, SMYS=448 MPa and the assumed pressure case,
    API STD 2RD (2013), Method 1 as inherited in api_std_2rd.py gives:
    u(0,0)=0.3969873846 (collapse), u(Tmax,0)=0.7727464725,
    u(0,Mmax)=0.7727467879, u(Tmax,Mmax)=1.5454932604 (combined).
    The full derivation and unqualified factors are in the referenced test
    docstring and docs/examples/wall-thickness-load-example.html.
    Comparison tolerance is half the compact contract's output quantum plus
    half the full study's six-decimal quantum, not a design acceptance limit.
    """
    raw = (REPO_ROOT / "docs/api/structural/wall-thickness-3d-explorer.json").read_bytes()
    payload = json.loads(raw)
    meta = payload["m"]
    assert meta["z"] == len(raw) < 400_000
    assert meta["p"] == 22_869
    wall_index = meta["w"].index(18)
    values, checks = payload["s"]["API-STD-2RD"][wall_index]
    width = len(meta["b"])
    corners = [0, (len(meta["t"]) - 1) * width, width - 1, len(values) - 1]
    expected = [0.3969873846, 0.7727464725, 0.7727467879, 1.5454932604]
    for index, utilisation, check in zip(corners, expected, ["collapse"] + ["combined"] * 3):
        assert values[index] / meta["q"] == pytest.approx(
            utilisation, abs=0.5 / meta["q"] + 0.5e-6
        )
        assert payload["g"][checks[index]] == check


def test_shipped_page_matches_the_generator_template():
    """The fetched page depends on the template and sidecar name, not grid size."""
    page = REPO_ROOT / "docs/api/structural/wall-thickness-3d-explorer.html"
    expected = _load_module().build_page(_study(), data_url=page.with_suffix(".json").name)
    assert page.read_text(encoding="utf-8") == expected
