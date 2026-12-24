"""Figure 9 and its picker: design basis by intent and service type, and the picker's handlers run.

The picker test runs the shipped CHOOSER_JS in Node against a small DOM built from the
generated widget and figure, so each click and key press goes through the real handlers.
"""
import json
import re
import shutil
import subprocess
from html.parser import HTMLParser
from pathlib import Path

import pytest

from digitalmodel.wind.mooring_figures import (
    CHOICE_GROUPS, CHOICES, CHOOSER_JS, GROUP_INTENT, INTENTS, NEXT_STEPS, SCREENING_NOTE, choose_chart, choose_widget,
)
from digitalmodel.wind.mooring_html import render_html

DOCS = Path("docs/domains/wind")


def _page() -> str:
    return (DOCS/"mooring-wind-basis.md").read_text(encoding="utf-8")


def _leaf(leaf_id):
    return next(c for c in CHOICES if c[0] == leaf_id)


def _sentences(text):
    return [s for s in re.split(r"(?<=[.;])\s+", " ".join(text.split())) if s]


# ------------------------------------------------------------- 1. naval service types and step 5

def test_naval_choice_follows_the_service_type():
    """UFC 4-159-03 3-2.6: types I and II may be quasi-static; types III and IV are dynamic, case by case."""
    naval = [c for c in CHOICES if c[3] == "UFC 4-159-03"]
    assert len(naval) == 2, [c[2] for c in naval]
    steady = next(c for c in naval if "I and II" in c[2])
    dynamic = next(c for c in naval if "III and IV" in c[2])
    assert "held steady" in steady[4] and "quasi-static" in steady[4]
    assert "dynamic" in dynamic[4] and "steady" not in dynamic[4]
    assert "3-2.6" in steady[5] and "3-2.6" in dynamic[5]
    assert "whatever the ship size" in dynamic[6] and "govern" in dynamic[6]


def test_step_5_applies_the_governing_checks_of_the_selected_design():
    page = _page()
    steps = page[page.index("## How to choose a code"):page.index("![How to choose a code]")]
    step5 = steps[steps.index("5. **"):]
    # The old rule made the steady value govern every design.
    assert "The steady value of the governing code is\n   the design basis." not in step5
    assert "governing checks" in step5
    assert "types III and IV" in step5 and "dynamic results are the design" in " ".join(step5.split())
    assert "steady check is a comparison only" in " ".join(step5.split())
    assert "governing checks" in NEXT_STEPS[2] and "dynamic" in NEXT_STEPS[2]
    # Table 12 carries the naval dynamic row.
    assert re.search(r"^\| Naval berth, service types III and IV \|.*3-2\.6", page, re.M)


# ------------------------------------------------------------- 2. wind sheltering is not diffraction

def test_wind_sheltering_is_not_taken_from_diffraction():
    page = _page()
    row = re.search(r"^\| Bodies moored close together.*$", page, re.M)[0]
    step1 = page[page.index("1. **Set the design intent"):page.index("2. **Take the code")]
    texts = {"table 12 row": row, "step 1": step1, "project intent": INTENTS["project"][3],
             **{f"leaf {c[0]}": c[6] for c in CHOICES}}
    for name, text in texts.items():
        for s in _sentences(text):
            if "diffraction" in s and re.search(r"shield|shelter", s):
                assert re.search(r"\b(not|never|no)\b", s), f"{name}: shielding attributed to diffraction: {s}"
    assert "aerodynamic" in row and "H103 2.3.5" in row
    assert "lowers the downstream" not in row  # no unconditional reduction promised
    assert "aerodynamic" in INTENTS["project"][3] and "aerodynamic" in _leaf("pianc")[6]


def _sheltering_texts():
    page = _page()
    item12 = page[page.index("12. Add a project-specific berth case"):]
    return {
        "table 12 row": re.search(r"^\| Bodies moored close together.*$", page, re.M)[0],
        "step 1": page[page.index("1. **Set the design intent"):page.index("2. **Take the code")],
        "table 14 row": re.search(r"^\| (?:Wind s|S)heltering between bodies moored close together.*$", page, re.M)[0],
        "improvement 12": item12.split("\n\n")[0],
        "project intent": INTENTS["project"][3],
        "leaf pianc": _leaf("pianc")[6],
    }


def test_current_sheltering_needs_current_evidence():
    """UFC 4-159-03 (2020) 4-5.1 and 4-6: current force rests on water velocity, draft, clearance and
    current drag, and multiple-ship results come separately for wind and current. Wind-tunnel or
    aerodynamic data credit wind sheltering only."""
    for name, text in _sheltering_texts().items():
        flat = " ".join(text.split())
        assert "wind and current sheltering" not in flat.lower(), f"{name}: one criterion for both loads"
        # The wind-only evidence case: aerodynamic data alone give no current reduction.
        assert "wind data alone give no current reduction" in flat, name
        assert re.search(r"current data|current model", flat), name
        for s in _sentences(flat):
            if re.search(r"aerodynamic|wind tunnel", s) and "current" in s:
                assert re.search(r"\bno current\b|\bnot\b", s), f"{name}: current credit from wind data: {s}"


def test_hypothetical_wind_multiplier_is_not_carried_to_current():
    """The second reader's repro: a 0.8 wind multiplier on a 100 kN current force would give 80 kN."""
    wind_multiplier, current_kN = 0.8, 100.0
    assert current_kN*wind_multiplier == pytest.approx(80.0)
    assert current_kN - current_kN*wind_multiplier == pytest.approx(20.0)  # the unsupported reduction
    row = " ".join(_sheltering_texts()["table 12 row"].split())
    assert "load each body in full with the load that lacks it" in row


def test_proximity_alone_is_not_a_dynamic_mandate():
    """UFC 3-2.6 asks that specialised tools be considered for nested ships; H103 2.3.5 describes a
    coupled method. Neither makes proximity alone require a dynamic analysis."""
    page = _page()
    steps = page[page.index("## How to choose a code"):page.index("![How to choose a code]")]
    step1 = steps[steps.index("1. **Set"):steps.index("2. **Take")]
    step5 = steps[steps.index("5. **"):]
    for name, text in {"step 1": step1, "step 5": step5, "project intent": INTENTS["project"][3]}.items():
        flat = " ".join(text.split())
        for clause in re.findall(r"(?:requires|require) (?:one|a dynamic analysis) \(([^)]*)\)", flat):
            assert "close together" not in clause, f"{name}: proximity listed as a code requirement: {clause}"
        assert "this study's choice" in flat, name
    row = " ".join(re.search(r"^\| Bodies moored close together.*$", page, re.M)[0].split())
    assert "this study's choice" in row and "specialised tools" in row
    # Naval types I and II: the steady check only where the case suits it.
    ufc = _leaf("ufc")
    for text in (ufc[6], step1, step5, re.search(r"^\| Ship at a standard berth, steady check.*$", page, re.M)[0]):
        flat = " ".join(text.split())
        assert "Table 3-9" in flat and "Table 3-10" in flat, flat[:80]
    assert "where suitable" in ufc[4]
    assert "Tables 3-9 and 3-10" in ufc[5] or ("Table 3-9" in ufc[5] and "Table 3-10" in ufc[5])


def test_example_is_a_wind_only_screen():
    page = _page()
    assert "wind-only" in SCREENING_NOTE and "no mooring response" in SCREENING_NOTE
    assert "wind-only" in page[page.index("1. **Set the design intent"):page.index("2. **Take the code")]
    assert "609.8 N at MEG4's own 1.28 kg/m3" in page
    assert 0.5*1.28*(60*1852/3600)**2 == pytest.approx(609.761, abs=1e-3)
    assert 0.5*1.225*(60*1852/3600)**2 == pytest.approx(583.560, abs=1e-3)


# ------------------------------------------------------------- HTML: Step 1 sublist renders as a list

def test_indented_sublist_renders_as_a_nested_list(tmp_path):
    md = "# T\n\n1. **A.** one\n   - **B** two\n     more\n   - **C** three\n2. **D.** four\n"
    html = render_html(md, {"codes": [], "fields": {}}, tmp_path)
    assert ("<ol><li><strong>A.</strong> one<ul><li><strong>B</strong> two more</li>"
            "<li><strong>C</strong> three</li></ul></li><li><strong>D.</strong> four</li></ol>") in html
    page = (DOCS/"mooring-wind-basis.html").read_text(encoding="utf-8")
    assert "- *Standard" not in page and " - **Standard" not in page
    assert "<ul><li><strong>Standard design</strong>" in page


# ------------------------------------------------------------- 3. the picker handlers, run in Node

class _Tree(HTMLParser):
    """Elements with attributes, parent and raw inner HTML, enough for the picker's DOM calls."""

    VOID = {"br", "img", "input", "meta", "link", "hr"}

    def __init__(self, text):
        super().__init__(convert_charrefs=True)
        self.text, self.nodes, self.stack = text, [], []
        self.starts = [0]
        for line in text.splitlines(keepends=True):
            self.starts.append(self.starts[-1] + len(line))
        self.feed(text)

    def _at(self):
        line, col = self.getpos()
        return self.starts[line - 1] + col

    def handle_starttag(self, tag, attrs):
        start = self._at() + len(self.get_starttag_text())
        node = {"tag": tag, "attrs": dict(attrs), "parent": self.stack[-1] if self.stack else -1, "s": start, "e": start}
        self.nodes.append(node)
        if tag not in self.VOID:
            self.stack.append(len(self.nodes) - 1)

    def handle_startendtag(self, tag, attrs):
        start = self._at() + len(self.get_starttag_text())
        self.nodes.append({"tag": tag, "attrs": dict(attrs), "parent": self.stack[-1] if self.stack else -1,
                           "s": start, "e": start})

    def handle_endtag(self, tag):
        while self.stack:
            idx = self.stack.pop()
            if self.nodes[idx]["tag"] == tag:
                self.nodes[idx]["e"] = self._at()
                break

    def records(self):
        return [{"tag": n["tag"], "attrs": n["attrs"], "parent": n["parent"], "inner": self.text[n["s"]:n["e"]]}
                for n in self.nodes]


DOM = r"""
const N = JSON.parse(require('fs').readFileSync(process.argv[2], 'utf8'));
const els = [];
class El {
  constructor(n){this.tag=n.tag;this.attrs={};for(const k in n.attrs)this.attrs[k]=n.attrs[k]===null?'':n.attrs[k];
    this.p=n.parent;this._inner=n.inner;this.on={};}
  get parentNode(){return this.p<0?null:els[this.p];}
  getAttribute(k){return k in this.attrs?this.attrs[k]:null;}
  setAttribute(k,v){this.attrs[k]=String(v);}
  hasAttribute(k){return k in this.attrs;}
  get hidden(){return 'hidden' in this.attrs;}
  set hidden(v){if(v)this.attrs.hidden='';else delete this.attrs.hidden;}
  get innerHTML(){return this._inner;}
  set innerHTML(v){this._inner=String(v);}
  get classList(){const el=this,l=()=>(el.attrs['class']||'').split(/\s+/).filter(Boolean),w=x=>{el.attrs['class']=x.join(' ');};
    return {contains:x=>l().includes(x),add:x=>{if(!l().includes(x))w(l().concat([x]));},remove:x=>w(l().filter(y=>y!==x)),
      toggle:(x,f)=>{const want=f===undefined?!l().includes(x):!!f;if(want&&!l().includes(x))w(l().concat([x]));
        if(!want)w(l().filter(y=>y!==x));return want;}};}
  addEventListener(t,f){(this.on[t]=this.on[t]||[]).push(f);}
  fire(t,ev){let stopped=false;const e=Object.assign({preventDefault(){stopped=true;}},ev||{});(this.on[t]||[]).forEach(f=>f(e));return stopped;}
  querySelectorAll(s){return select(s,this);}
  querySelector(s){return select(s,this)[0]||null;}
}
N.forEach(n=>els.push(new El(n)));
function compound(c){const m=c.match(/^([a-z]+)?((?:\.[\w-]+)*)((?:\[[\w-]+(?:="[^"]*")?\])*)$/);if(!m)throw new Error('selector '+c);
  const cls=(m[2].match(/\.[\w-]+/g)||[]).map(x=>x.slice(1));
  const at=(m[3].match(/\[[\w-]+(?:="[^"]*")?\]/g)||[]).map(x=>{const k=x.match(/^\[([\w-]+)(?:="([^"]*)")?\]$/);return [k[1],k[2]];});
  return el=>(!m[1]||el.tag===m[1])&&cls.every(x=>el.classList.contains(x))&&at.every(([k,v])=>v===undefined?el.hasAttribute(k):el.getAttribute(k)===v);}
function inside(el,root){for(let p=el.parentNode;p;p=p.parentNode)if(p===root)return true;return false;}
function select(s,root){const parts=s.trim().split(/\s+/).map(compound);
  return els.filter(el=>{if(root&&!inside(el,root))return false;if(!parts[parts.length-1](el))return false;
    let p=el.parentNode;for(let k=parts.length-2;k>=0;k--){while(p&&!parts[k](p))p=p.parentNode;if(!p)return false;p=p.parentNode;}return true;});}
global.document={getElementById:id=>els.find(e=>e.attrs.id===id)||null,querySelectorAll:s=>select(s,null),querySelector:s=>select(s,null)[0]||null};
"""

SCENARIO = r"""
const $ = id=>document.getElementById(id), ans=$('chooser-answer'), first=ans.innerHTML;
const q = s=>document.querySelector(s), qa = s=>document.querySelectorAll(s);
function check(cond, what){if(!cond){console.error('FAIL: '+what);process.exit(1);}}
const pressed = a=>qa('.pick['+a+']').filter(b=>b.getAttribute('aria-pressed')==='true').map(b=>b.getAttribute(a));
const shown = a=>qa('.pick['+a+']').filter(b=>!b.hidden).map(b=>b.getAttribute(a));
const lit = ()=>qa('svg .leaf').filter(g=>g.classList.contains('on')).map(g=>g.getAttribute('data-leaf'));
const dim = ()=>qa('svg .leaf').filter(g=>g.classList.contains('off')).length;
const is = id=>ans.innerHTML===$(id).innerHTML;
const click = s=>q(s).fire('click');
const svgLeaf = id=>q('svg .leaf[data-leaf="'+id+'"]');
const same = (a,b)=>JSON.stringify(a)===JSON.stringify(b);
const G = JSON.parse(process.argv[3]);
function initial(where){
  check(same(pressed('data-intent'),[])&&same(pressed('data-group'),[])&&same(pressed('data-leaf'),[]), where+': nothing pressed');
  check(same(shown('data-group'),[])&&same(shown('data-leaf'),[]), where+': no group or case offered before the intent');
  check(ans.innerHTML===first&&same(lit(),[])&&dim()===0, where+': first answer, no highlight');}
// Shortcuts in the figure cannot commit a case before the intent is set (click or keyboard).
svgLeaf('meg4').fire('click');
check(!is('choice-meg4'), 'an SVG case was committed before the design intent was set');
check(same(lit(),[])&&same(pressed('data-leaf'),[]), 'no highlight or selection before the intent');
check(is('chooser-hold-standard'), 'the answer names the intent the case needs');
check(svgLeaf('pianc').fire('keydown',{key:'Enter'}), 'Enter on a figure box is handled');
check(!is('choice-pianc')&&is('chooser-hold-project'), 'keyboard shortcut is held until the intent is set');
// Initial state (after the shortcut attempts nothing is selected).
$('chooser-reset').fire('click'); initial('load');
// Standard: intent, group, case.
click('.pick[data-intent="standard"]');
check(is('intent-standard')&&same(pressed('data-intent'),['standard']), 'standard intent shows what it needs');
check(same(shown('data-group'),G.standard)&&same(shown('data-leaf'),[]), 'standard intent offers only its groups');
click('.pick[data-group="standard"]');
check(is('chooser-group-standard')&&same(shown('data-leaf'),['meg4','pianc-static']), 'standard group offers its cases');
click('.pick[data-leaf="meg4"]');
check(is('choice-meg4')&&same(pressed('data-leaf'),['meg4'])&&same(lit(),['meg4']), 'MEG4 committed and highlighted');
// Switch standard -> project: answer, selection and highlight clear.
click('.pick[data-intent="project"]');
check(is('intent-project'), 'changing the intent replaces the answer');
check(same(pressed('data-leaf'),[])&&same(pressed('data-group'),[]), 'the previous case is no longer pressed');
check(same(lit(),[])&&dim()===0, 'the previous highlight is cleared');
check(same(shown('data-group'),G.project)&&same(shown('data-leaf'),[]), 'project intent offers only its groups');
// A figure box of the other intent is held, not committed.
svgLeaf('meg4').fire('click');
check(is('chooser-hold-standard')&&same(lit(),[])&&same(pressed('data-leaf'),[]), 'a standard case is held under the project intent');
// Project berth case, then a group change clears it.
click('.pick[data-group="berth"]'); click('.pick[data-leaf="pianc"]');
check(is('choice-pianc')&&same(lit(),['pianc']), 'berth case committed');
click('.pick[data-group="offshore"]');
check(is('chooser-group-offshore')&&same(pressed('data-leaf'),[])&&same(lit(),[]), 'a group change clears the berth case');
check(same(shown('data-leaf'),G.leaves.offshore), 'offshore group offers only its cases');
// Keyboard on a figure box under the right intent commits it and moves the group.
check(svgLeaf('ufc-dynamic').fire('keydown',{key:' '}), 'Space on a figure box is handled');
check(is('choice-ufc-dynamic')&&same(pressed('data-group'),['berth'])&&same(lit(),['ufc-dynamic']), 'keyboard commits the naval dynamic case');
check(/dynamic/.test(ans.innerHTML)&&!/held steady/.test(ans.innerHTML), 'types III and IV answer is dynamic');
check(svgLeaf('ufc').fire('keydown',{key:'Enter'})&&is('choice-ufc')&&/held steady/.test(ans.innerHTML), 'types I and II answer is the steady check');
// Switch project -> standard clears the naval case.
click('.pick[data-intent="standard"]');
check(is('intent-standard')&&same(pressed('data-leaf'),[])&&same(lit(),[]), 'switching back clears the project case');
// Start again restores the initial state.
click('.pick[data-group="standard"]'); click('.pick[data-leaf="pianc-static"]');
$('chooser-reset').fire('click'); initial('reset');
console.log('OK');
"""


def test_picker_handlers_commit_a_case_only_under_an_explicit_intent(tmp_path):
    node = shutil.which("node")
    if node is None:
        pytest.skip("Node is unavailable")
    page = f'<div id="page">{choose_chart()}{choose_widget(9)}</div>'
    nodes = _Tree(page).records()
    (tmp_path/"dom.json").write_text(json.dumps(nodes), encoding="utf-8")
    groups = {i: [k for k in CHOICE_GROUPS if GROUP_INTENT[k] == i] for i in INTENTS}
    groups["leaves"] = {k: [c[0] for c in CHOICES if c[1] == k] for k in CHOICE_GROUPS}
    script = tmp_path/"picker.js"
    script.write_text(DOM + CHOOSER_JS + SCENARIO, encoding="utf-8")
    run = subprocess.run([node, str(script), str(tmp_path/"dom.json"), json.dumps(groups)],
                         capture_output=True, text=True, timeout=60)
    assert run.returncode == 0, run.stderr.strip() or run.stdout
    assert run.stdout.strip() == "OK"


def test_figure_height_follows_the_leaf_count():
    svg = choose_chart()
    assert len(CHOICES) == 12
    assert f'height="{92 + 12*62 + 150}"' in svg
    assert 'data-leaf="ufc-dynamic" data-intent="project"' in svg
