"""Formulas written once, printed as LaTeX for the Markdown page and as MathML for the HTML page.

No external renderer: the HTML edition carries MathML, which browsers draw
natively; the Markdown page carries a ``math`` fence, which GitHub draws.
Each node holds both forms, so the two editions cannot drift apart.
"""
from __future__ import annotations

from dataclasses import dataclass
from html import escape


@dataclass(frozen=True)
class Node:
    tex: str
    mml: str


def _wrap(x) -> Node:
    if isinstance(x, Node):
        return x
    if isinstance(x, (int, float)):
        return mn(x)
    return mi(str(x))


def mi(name: str, tex: str | None = None) -> Node:
    """Identifier: one letter is italic, a word upright."""
    t = tex if tex is not None else (name if len(name) == 1 else rf"\mathrm{{{name}}}")
    variant = "" if len(name) == 1 else ' mathvariant="normal"'
    return Node(t, f"<mi{variant}>{escape(name)}</mi>")


def mn(value) -> Node:
    text = value if isinstance(value, str) else f"{value:g}"
    return Node(text, f"<mn>{escape(text)}</mn>")


def mo(symbol: str, tex: str | None = None) -> Node:
    return Node(tex if tex is not None else symbol, f"<mo>{escape(symbol)}</mo>")


def text(words: str) -> Node:
    """Upright words; edge spaces become no-break spaces, which MathML keeps."""
    kept = words[:len(words)-len(words.lstrip())].replace(" ", "\u00a0") + words.strip() + \
        words[len(words.rstrip()):].replace(" ", "\u00a0")
    return Node(rf"\text{{{words}}}", f"<mtext>{escape(kept)}</mtext>")


def row(*parts) -> Node:
    nodes = [_wrap(p) for p in parts]
    return Node(" ".join(n.tex for n in nodes), "<mrow>" + "".join(n.mml for n in nodes) + "</mrow>")


def frac(top, bottom) -> Node:
    a, b = _wrap(top), _wrap(bottom)
    return Node(rf"\frac{{{a.tex}}}{{{b.tex}}}", f"<mfrac>{a.mml}{b.mml}</mfrac>")


def sub(base, index) -> Node:
    a, b = _wrap(base), _wrap(index)
    return Node(f"{a.tex}_{{{b.tex}}}", f"<msub>{a.mml}{b.mml}</msub>")


def sup(base, power) -> Node:
    a, b = _wrap(base), _wrap(power)
    return Node(f"{{{a.tex}}}^{{{b.tex}}}", f"<msup>{a.mml}{b.mml}</msup>")


def paren(*parts, left="(", right=")") -> Node:
    inner = row(*parts)
    tl, tr = {"(": r"\left(", "[": r"\left["}[left], {")": r"\right)", "]": r"\right]"}[right]
    return Node(f"{tl} {inner.tex} {tr}", f"<mrow><mo>{left}</mo>{inner.mml}<mo>{right}</mo></mrow>")


def ln(*parts) -> Node:
    return row(Node(r"\ln", '<mi mathvariant="normal">ln</mi>'), mo("\u2061", ""), paren(*parts))


def sqrt(*parts) -> Node:
    inner = row(*parts)
    return Node(rf"\sqrt{{{inner.tex}}}", f"<msqrt>{inner.mml}</msqrt>")


def overline(base) -> Node:
    a = _wrap(base)
    return Node(rf"\overline{{{a.tex}}}", f'<mover accent="true">{a.mml}<mo>\u00af</mo></mover>')


def maximum(under, body) -> Node:
    a, b = _wrap(under), _wrap(body)
    return Node(rf"\max_{{{a.tex}}} {b.tex}", f'<mrow><munder><mo movablelimits="false">max</mo>{a.mml}</munder>{b.mml}</mrow>')


EQ_CSS = """
.eq{overflow-x:auto;margin:.8em 0 .6em;padding:6px 12px;border-left:3px solid #0072B2;background:#f6f9fc;max-width:1120px}
.eq math{margin:.35em 0;font-size:1.08em;text-align:left}
"""

GAP = Node(r"\qquad", '<mspace width="2em"/>')
EQ, TIMES, MINUS, PLUS = mo("="), mo("\u00d7", r"\times"), mo("\u2212", "-"), mo("+")
RHO, TAU = mi("\u03c1", r"\rho"), mi("\u03c4", r"\tau")
HALF = frac(1, 2)


def math_fence(rows: list[Node]) -> str:
    """Markdown ``math`` fence: one left-aligned line per row."""
    if len(rows) == 1:
        return f"```math\n{rows[0].tex}\n```"
    body = (r" \\" + "\n").join(f"& {r.tex}" for r in rows)
    return "```math\n" + r"\begin{aligned}" + "\n" + body + "\n" + r"\end{aligned}" + "\n```"


def math_block(rows: list[Node], label: str) -> str:
    """Display MathML, one line per row, in a group named for assistive technology."""
    body = "".join(f'<math display="block">{r.mml}</math>' for r in rows)
    return f'<div class="eq" role="group" aria-label="{escape(label)}">{body}</div>'
