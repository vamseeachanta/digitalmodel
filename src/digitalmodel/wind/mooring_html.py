"""Self-contained HTML edition of the mooring wind basis page.

The page is a rendering of the Markdown file, so there is one text to maintain.
Code names in table cells carry a tip built from the same method records as the
printed method tables; nothing appears only in a tip.
"""
from __future__ import annotations

import re
from html import escape
from pathlib import Path

from digitalmodel.wind.mooring_codes import EVIDENCE, cell
from digitalmodel.wind.mathml import EQ_CSS
from digitalmodel.wind.mooring_animation import ANIMATION_CSS, ANIMATION_JS
from digitalmodel.wind.mooring_figures import CHOOSER_CSS, CHOOSER_JS

CSS = """
:root{--ink:#1b1b1b;--line:#b8b8b8;--soft:#f3f3f3}
body{font:16px/1.5 system-ui,"Segoe UI",Arial,sans-serif;color:var(--ink);background:#fff;margin:0}
main{max-width:1240px;margin:0 auto;padding:24px 20px 64px}
h1{font-size:1.8rem;line-height:1.2;margin:.2em 0 .6em}h2{font-size:1.3rem;margin:2em 0 .5em;border-bottom:2px solid var(--ink)}
p,li{max-width:80ch}a{color:#0b4f8a}
.wide{overflow-x:auto;margin:1em 0}table{border-collapse:collapse;font-size:.9rem;min-width:50%}
th,td{border:1px solid var(--line);padding:6px 9px;vertical-align:top;text-align:left}th{background:var(--soft)}
td:first-child{white-space:nowrap}td.n,th.n{text-align:right;font-variant-numeric:tabular-nums;white-space:nowrap}
pre{background:var(--soft);padding:12px;overflow-x:auto}code{font-size:.92em;overflow-wrap:anywhere}
figure{margin:1.2em 0;overflow-x:auto}svg{max-width:100%;height:auto}
.tip{border:0;border-bottom:1px dotted var(--ink);background:none;padding:0;font:inherit;color:inherit;text-align:left;cursor:help}
.tip:focus-visible{outline:3px solid #0b4f8a;outline-offset:2px}
#tip{position:fixed;z-index:9;max-width:min(440px,92vw);background:#fff;border:1px solid var(--ink);box-shadow:0 4px 18px #0004;padding:10px 14px;font-size:.88rem}
#tip[hidden]{display:none}#tip dl{margin:.4em 0 0}#tip dt{font-weight:600;margin-top:.4em}#tip dd{margin:0}
figcaption,.cap{font-size:.95rem}
@media print{main{max-width:none;padding:0}body{font-size:10pt}.wide,figure{overflow:visible}table{font-size:7.5pt}tr,figure{break-inside:avoid}.tip{border:0}#tip{display:none}}
"""

JS = """
(function(){var box=document.getElementById('tip'),now=null;
function show(b){now=b;box.innerHTML=document.getElementById(b.getAttribute('aria-describedby')).innerHTML;box.hidden=false;
var r=b.getBoundingClientRect(),h=box.offsetHeight,w=box.offsetWidth;
box.style.left=Math.max(8,Math.min(r.left,innerWidth-w-8))+'px';
box.style.top=(r.bottom+h+12<innerHeight?r.bottom+6:Math.max(8,r.top-h-6))+'px';}
function hide(){now=null;box.hidden=true;}
document.querySelectorAll('.tip').forEach(function(b){b.addEventListener('mouseenter',function(){show(b)});
b.addEventListener('focus',function(){show(b)});b.addEventListener('mouseleave',hide);b.addEventListener('blur',hide);
b.addEventListener('click',function(){show(b)});});
document.addEventListener('keydown',function(e){if(e.key==='Escape')hide();});addEventListener('scroll',function(){if(now)hide();},true);})();
"""

CSS += CHOOSER_CSS
JS += CHOOSER_JS


def _inline(text: str) -> str:
    """Code spans, links and bold; everything else is escaped."""
    parts = re.split(r"(`[^`]+`|\[[^\]]+\]\([^)\s]+\)|\*\*[^*]+\*\*)", text)
    out = []
    for part in parts:
        link = re.fullmatch(r"\[([^\]]+)\]\(([^)\s]+)\)", part)
        if link:
            out.append(f'<a href="{escape(link[2])}">{escape(link[1])}</a>')
        elif re.fullmatch(r"`[^`]+`", part):
            out.append(f"<code>{escape(part[1:-1])}</code>")
        elif re.fullmatch(r"\*\*[^*]+\*\*", part):
            out.append(f"<strong>{escape(part[2:-2])}</strong>")
        else:
            out.append(escape(part))
    return "".join(out)


STACK_CSS = """
table.stack td:first-child{white-space:normal}table.stack td{overflow-wrap:anywhere}
@media (max-width:700px){table.stack,table.stack tbody,table.stack tr,table.stack td{display:block;width:auto}
table.stack{min-width:0;border:0}table.stack thead{position:absolute;width:1px;height:1px;overflow:hidden;clip:rect(0 0 0 0)}
table.stack tr{border:1px solid var(--line);margin:0 0 10px}table.stack td{border:0;border-top:1px solid var(--soft)}
table.stack td:first-child{font-weight:600;background:var(--soft);border-top:0}
table.stack td:not(:first-child)::before{content:attr(data-label) ": ";font-weight:600}}
"""


def _table(lines: list[str], tips: dict[str, str], anchor: str = "", stack: bool = False) -> str:
    """A Markdown table as HTML.

    With ``stack``, a table of text columns wraps every cell and, on a narrow
    screen, shows each row as one block with its column names, so a basis and its
    source are read together without scrolling sideways.
    """
    split = lambda line: [c.strip() for c in line.strip().strip("|").split("|")]
    head, align, *body = map(split, lines)
    number = [a.endswith(":") for a in align]
    stack = stack and not any(number)

    def row(cells, tag):
        out = []
        for i, text in enumerate(cells):
            html = _inline(text)
            if tag == "td" and i == 0 and text in tips:
                html = f'<button type="button" class="tip" aria-describedby="tip-{tips[text]}">{html}</button>'
            label = f' data-label="{escape(head[i])}"' if stack and tag == "td" else ""
            out.append(f'<{tag}{" class=n" if number[i] else ""}{label}>{html}</{tag}>')
        return "<tr>" + "".join(out) + "</tr>"

    cls = ' class="stack"' if stack else ""
    return (f'<div class="wide"{anchor}><table{cls}><thead>' + row(head, "th") + "</thead><tbody>"
            + "\n".join(row(r, "td") for r in body) + "</tbody></table></div>")


def _caption_id(lines: list[str], i: int, kind: str) -> str:
    """Anchor from the caption that follows a table or figure ("Table 3." gives table-3)."""
    while i < len(lines) and (not lines[i].strip() or lines[i].startswith("<!--")):
        i += 1
    found = re.match(rf"{kind} (\d+)\.", lines[i]) if i < len(lines) else None
    return f' id="{kind.lower()}-{found[1]}"' if found else ""


def _blocks(text: str, base: Path, tips: dict[str, str], widgets: dict[str, str] | None = None,
            maths: dict[str, str] | None = None, stack: bool = False) -> list[str]:
    out, lines, i = [], text.splitlines(), 0
    widgets, maths = widgets or {}, maths or {}
    while i < len(lines):
        line = lines[i]
        widget = re.fullmatch(r"<!-- widget:([a-z-]+) -->", line.strip())
        if widget and widget[1] in widgets:
            out.append(widgets[widget[1]])
            i += 1
            continue
        if not line.strip() or line.startswith("<!--"):
            i += 1
            continue
        start = i
        if line.startswith("```"):
            i += 1
            while not lines[i].startswith("```"):
                i += 1
            body = "\n".join(lines[start+1:i])
            if line.strip() == "```math" and body in maths:
                out.append(maths[body])  # MathML from the same formula as the LaTeX fence
            else:
                out.append("<pre><code>" + escape(body) + "</code></pre>")
            i += 1
        elif heading := re.match(r"(#+) (.*)", line):
            level = len(heading[1])
            slug = re.sub(r"[^a-z0-9 -]", "", heading[2].lower()).replace(" ", "-")
            out.append(f'<h{level} id="{slug}">{_inline(heading[2])}</h{level}>')
            i += 1
        elif image := re.fullmatch(r"!\[([^\]]*)\]\(([^)]+\.svg)\)", line):
            svg = (base/image[2]).read_text(encoding="utf-8")
            size = re.search(r'width="(\d+)" height="(\d+)"', svg)
            # Each drawing keeps its own text style: scope it to that drawing.
            name = Path(image[2]).stem
            svg = svg.replace("<svg ", f'<svg id="{name}" viewBox="0 0 {size[1]} {size[2]}" ', 1)
            svg = re.sub(r"<style>(.*?)</style>", lambda m: "<style>" + re.sub(
                r"([^{}]+)\{", lambda r: ",".join(f"#{name} {x.strip()}" for x in r[1].split(",")) + "{", m[1]) + "</style>", svg)
            i += 1
            out.append(f'<figure{_caption_id(lines, i, "Figure")} aria-label="{escape(image[1])}">{svg}</figure>')
        elif line.startswith("|"):
            while i < len(lines) and lines[i].startswith("|"):
                i += 1
            out.append(_table(lines[start:i], tips, _caption_id(lines, i, "Table"), stack))
        elif marker := re.match(r"(- |\d+\. )", line):
            # Each item is [text, sub-items]; an indented "- " line opens a sub-item of the item above.
            ordered, items = marker[1] != "- ", []
            while i < len(lines) and lines[i].strip() and not lines[i].startswith("<!--"):
                item = re.match(r"(- |\d+\. )(.*)", lines[i])
                sub = re.match(r" {2,}- (.*)", lines[i])
                if item:
                    items.append([item[2], []])
                elif sub:
                    items[-1][1].append(sub[1])
                elif items[-1][1]:
                    items[-1][1][-1] += " " + lines[i].strip()
                else:
                    items[-1][0] += " " + lines[i].strip()
                i += 1
            tag = "ol" if ordered else "ul"
            out.append(f"<{tag}>" + "".join(
                f"<li>{_inline(x)}" + ("<ul>" + "".join(f"<li>{_inline(s)}</li>" for s in subs) + "</ul>" if subs else "")
                + "</li>" for x, subs in items) + f"</{tag}>")
        else:
            while i < len(lines) and lines[i].strip() and not re.match(r"(<!--|\||```|#+ |!\[)", lines[i]):
                i += 1
            out.append("<p>" + _inline(" ".join(x.strip() for x in lines[start:i])) + "</p>")
    return out


def tip_targets(methods: dict) -> dict[str, str]:
    """Table labels that carry a tip, by method record."""
    return {label: r["id"] for r in methods["codes"] for label in [r["code"], *r["rows"]]}


def render_html(markdown: str, methods: dict, base: Path, footer: str = "", widgets: dict[str, str] | None = None,
                maths: dict[str, str] | None = None, stack: bool = False) -> str:
    """Render the page. Links stay relative to the Markdown file's folder.

    ``maths`` maps the LaTeX of a ``math`` fence to its MathML; other fences print as code.
    ``stack`` wraps text-only tables and stacks their rows on a narrow screen.
    """
    title = re.search(r"^# (.*)$", markdown, re.M)[1]
    tips = "\n".join(
        f'<div id="tip-{r["id"]}"><strong>{escape(r["code"])}</strong>, {escape(r["edition"])}<dl>'
        + "".join(f"<dt>{escape(methods['fields'][k])}</dt><dd>{escape(cell(r, k))}</dd>"
                  for k in ("mooring", "speed", "steady", "dynamic"))
        + f"</dl><p>How it is known: {escape(EVIDENCE[r['evidence']])}.</p></div>" for r in methods["codes"])
    body = "\n".join(_blocks(markdown, base, tip_targets(methods), widgets, maths, stack))
    # Styles and script for the animation and formulas only where the page carries them.
    animated = "wind-animation" in (widgets or {})
    css = CSS + (ANIMATION_CSS if animated else "") + (EQ_CSS if maths else "") + (STACK_CSS if stack else "")
    js = JS + (ANIMATION_JS if animated else "")
    return (f'<!DOCTYPE html>\n<html lang="en"><head><meta charset="utf-8">'
            f'<meta name="viewport" content="width=device-width,initial-scale=1"><title>{escape(title)}</title>'
            f"<style>{css}</style></head><body><main>\n{body}\n{footer}\n</main>\n"
            f'<div hidden>\n{tips}\n</div><div id="tip" role="tooltip" hidden></div><script>{js}</script></body></html>\n')
