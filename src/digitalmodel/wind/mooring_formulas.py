"""Formulas behind the ratio tables of the mooring wind basis page.

Every coefficient comes from the register and every worked number from the
same functions that fill the tables, so a formula cannot disagree with its
table. Each block is a ``math`` fence for the Markdown page (LaTeX) with its
MathML for the HTML edition, and a plain list of the symbols.
"""
from __future__ import annotations

from digitalmodel.wind.mathml import (
    EQ, GAP, HALF, MINUS, PLUS, RHO, TAU, Node, frac, ln, math_block, math_fence, maximum, mi, mn, mo, overline,
    paren, row, sub, sup, text,
)
from digitalmodel.wind.mooring import KNOT, _froya, comparison, gust_ratios, period_mixup, turbulence
from digitalmodel.wind.sources import load_register

# Symbols, each written once.
U0 = sub("U", 0)
IU = sub("I", "u")
T0 = sub("t", 0)
CF, AREA = sub("C", "f"), mi("A")


def _s(name, index):
    """Upright subscript label such as F with '1 h'."""
    return sub(name, text(index))


F1H, V1H = _s("F", "1 h"), _s("V", "1 h")
FT, VT = sub("F", "t"), sub("V", "t")


def G(arg="t") -> Node:
    """Gust factor G(t): speed on period t over the hourly mean."""
    return row("G", paren(arg))


def _n(value: float, digits: int) -> Node:
    return mn(f"{value:.{digits}f}")


def _coefficients():
    reg = load_register()
    return reg["froya.dnv.coefficients"], reg["froya.iso.coefficients"]


def _iu(i0, i1, height=None):
    parts = [mn(f"{i0:g}"), paren(1, PLUS, mn(f"{i1:g}"), U0)]
    return row(*parts, *(height or []))


def basis_formula() -> list[Node]:
    """Basis and method: the 10 m conversion and the force."""
    dnv, _ = _coefficients()
    c = dnv.require()
    return [
        row(IU, EQ, _iu(c["i0"], c["i1"])),
        row("U", paren("t"), EQ, U0, paren(1, MINUS, mn(f"{c['a']:g}"), IU, ln(frac("t", T0)), left="[", right="]"),
            GAP, T0, EQ, mn(f"{c['t_ref']:g}"), text("\u2009s")),
        row("F", EQ, HALF, RHO, sup(row("U", paren("t")), 2), CF, AREA),
    ]


def ratio_formula() -> list[Node]:
    """Short-mean force over hourly force, and the gust factor G(t) of each basis in Table 8."""
    c = _coefficients()[0].require()
    reg = load_register()
    api = reg["gust.api2sk.older_api"].require()
    z, H = mi("z"), mi("H")
    height = [sup(paren(frac(z, H)), row(MINUS, mn(f"{c['i2']:g}")))]
    rows = [
        row(frac(FT, F1H), EQ, frac(row(HALF, RHO, sup(VT, 2), CF, AREA), row(HALF, RHO, sup(V1H, 2), CF, AREA)),
            EQ, sup(paren(frac(VT, V1H)), 2), EQ, sup(G(), 2)),
        row("U", paren("t", mo(","), z), EQ, U0, paren(1, PLUS, "C", ln(frac(z, H)), left="[", right="]"),
            paren(1, MINUS, mn(f"{c['a']:g}"), sub("I", "u"), paren(z), ln(frac("t", T0)), left="[", right="]")),
        row("C", EQ, mn(f"{c['c0']:g}"), sup(paren(1, PLUS, mn(f"{c['c1']:g}"), U0), mn(f"{c['c2']:g}")), GAP,
            sub("I", "u"), paren(z), EQ, _iu(c["i0"], c["i1"], height)),
        row(text("at "), z, EQ, H, EQ, mn(f"{c['z_ref']:g}"), text("\u2009m:"), GAP, G(), EQ, frac(row("U", paren("t")), U0), EQ,
            1, MINUS, mn(f"{c['a']:g}"), IU, ln(frac("t", T0))),
        row(text("UFC Figure 3-5:"), GAP, G(), EQ, frac(sub("r", row("t", mo("/"), text("30 s"))), sub("r", text("1 h/30 s")))),
        row(text("older API:"), GAP, G(), EQ, 1, PLUS,
            paren(mn(f"{api['g3']:g}"), PLUS, mn(f"{api['n']:g}"), ln(frac(text("3 s"), "t")), left="[", right="]"),
            mn(f"{api['i0']:g}"), sup(paren(frac(z, text(f"{api['zs']:g} m"))), row(MINUS, mn(f"{-api['exponent']:g}")))),
    ]
    return rows


def ratio_example() -> dict:
    """Worked number for the 60 kn hourly-mean row of Table 8."""
    c = _coefficients()[0].require()
    row60 = next(r for r in gust_ratios() if r["speed_kn"] == 60)
    u0 = 60*KNOT
    return dict(u0=u0, iu=c["i0"]*(1+c["i1"]*u0), g3=row60["r3"], f3=row60["r3"]**2,
                g30=row60["r30"], f30=row60["r30"]**2)


def mixup_formula() -> list[Node]:
    tq, tn = sub("t", "q"), sub("t", text("need"))
    vq, vn = sub("V", "q"), sub("V", text("need"))
    return [
        row(vq, EQ, U0, G(tq), GAP, text("(solved for "), U0, text("; "), IU, text(" depends on "), U0, text(")")),
        row(frac(sub("F", text("need")), sub("F", "q")), EQ, sup(paren(frac(vn, vq)), 2), EQ,
            sup(paren(frac(G(tn), G(tq))), 2)),
    ]


def mixup_example() -> dict:
    hour = next(r for r in period_mixup() if r["given"] == "1 h")
    g30 = _froya().speed(hour["U0_m_s"], 30, 10)/hour["U0_m_s"]
    return dict(u0=hour["U0_m_s"], g30=g30, ratio=hour["ratio"]["30 s"])


def peak_formula() -> list[Node]:
    vbar = row(sub(overline("V"), "t"), paren(TAU))
    sigma = sub(mi("\u03c3", r"\sigma"), "V")
    return [
        row(vbar, EQ, frac(1, "n"), row(Node(r"\sum_{k=0}^{n-1}", '<munderover><mo>\u2211</mo><mrow><mi>k</mi><mo>=</mo><mn>0</mn></mrow>'
                                             '<mrow><mi>n</mi><mo>\u2212</mo><mn>1</mn></mrow></munderover>')),
            "V", paren(TAU, PLUS, "k", mi("\u0394", r"\Delta"), "t"), GAP, "n", EQ, frac("t", row(mi("\u0394", r"\Delta"), "t"))),
        row(frac(sub("F", row(text("max,\u2009"), "t")), F1H), EQ, sup(paren(frac(maximum(TAU, vbar), U0)), 2)),
        row(frac(overline("F"), row("F", paren(U0))), EQ, frac(overline(sup("V", 2)), sup(U0, 2)), EQ, 1, PLUS,
            sup(sub("I", text("u,rec")), 2), GAP, sub("I", text("u,rec")), EQ, frac(sigma, U0)),
        row(frac(sub("F", text("peak")), sub("F", text("30 s"))), EQ, frac(row(maximum("k", row(HALF, RHO, sup(sub("V", "k"), 2))), CF, AREA),
                                                                         row(HALF, RHO, sup(paren(U0, G(text("30 s"))), 2), CF, AREA))),
    ]


def peak_example() -> dict:
    record = turbulence()["record"]
    return dict(iu=record, mean_ratio=1+record**2)


def spread_formula() -> list[Node]:
    kc, vc = sub("k", "c"), sub("V", row(sub("t", "c")))
    return [
        row(frac(sub("F", "c"), sub("F", text("MEG4"))), MINUS, 1, EQ,
            sup(paren(frac(row(kc, vc), _s("V", "30 s"))), 2), MINUS, 1, GAP, vc, EQ, U0, G(sub("t", "c"))),
    ]


def spread_example() -> dict:
    rows = {r["code"]: r for r in comparison()}
    reg = load_register()
    return dict(k_bs=reg["mooring.bs.factor"].require(),
                api=(rows["API RP 2SK (2005) Method 1"]["U_m_s"]/rows["OCIMF MEG4 (2018)"]["U_m_s"])**2 - 1,
                ufc_hour=reg["mooring.ufc.ratios"].require()["hour_over_30_non_hurricane"])


def _block(rows: list[Node], notes: list[str]) -> str:
    return math_fence(rows) + "\n\n" + "\n".join(f"- {n}" for n in notes)


def parts() -> dict[str, str]:
    """Generated Markdown blocks, by name."""
    dnv, iso = _coefficients()
    ex, mx, pk, sp = ratio_example(), mixup_example(), peak_example(), spread_example()
    api = load_register()["gust.api2sk.older_api"]
    return {
        "formula-basis": _block(basis_formula(), [
            f"U0: hourly mean speed at 10 m in m/s; t: averaging period in s; Iu: turbulence intensity at 10 m "
            f"(DNV-RP-C205 {dnv.source.locator}; ISO 19901-1 {iso.source.locator})."]),
        "formula-ratios": _block(ratio_formula(), [
            "Force follows the square of the speed, so density, coefficient and area cancel: the force ratio is the "
            "gust factor G(t) squared.",
            f"Offshore formula, the NPD (Froya) form: DNV-RP-C205 {dnv.source.locator} with height; ISO 19901-1 "
            f"{iso.source.locator}, confirmed here at 10 m only. U0 is the hourly mean at H = 10 m in m/s, t the "
            "averaging period in s, t0 = 3600 s, z the height in m.",
            f"Worked, hourly mean 60 kn = {ex['u0']:.3f} m/s: Iu = {ex['iu']:.4f}, G(3 s) = {ex['g3']:.3f}, "
            f"so the force ratio is {ex['g3']:.3f}^2 = {ex['f3']:.2f}; G(30 s) = {ex['g30']:.3f} gives {ex['f30']:.2f} (Table 8).",
            "UFC 4-159-03 (2016) Figure 3-5 gives r, the speed over the 30 s speed, for each period; dividing by r for one "
            "hour gives G(t). ASCE 7-02 Commentary Figure C6-2, p298, gives G(t) directly as a curve.",
            f"Older API gust factor: API RP 2SK {api.source.locator}, for t up to {api.require()['t_max']:g} s; "
            "independent of the wind speed."]),
        "formula-mixup": _block(mixup_formula(), [
            "V_q: the quoted 60 kn; t_q: the period it is quoted on; t_need: the period the check needs. Same density, "
            "coefficient and area, 10 m, offshore formula G(t) as above Table 8.",
            f"Worked, 1 h row and 30 s column: U0 = {mx['u0']:.3f} m/s, G(30 s) = {mx['g30']:.3f}, ratio "
            f"{mx['g30']:.3f}^2 = {mx['ratio']:.2f}."]),
        "formula-peaks": _block(peak_formula(), [
            "V(tau): the simulated record, sampled every dt = 0.5 s; the running mean uses complete windows only.",
            "Records / hourly mean (Table 10): the largest running mean of each record, squared, over U0 squared. "
            "The one-hour row is the mean of the sampled force over the force of the mean speed.",
            f"Worked: the record's turbulence intensity is {pk['iu']:.4f} (Table 11), so the mean force is "
            f"1 + {pk['iu']:.4f}^2 = {pk['mean_ratio']:.4f} times the force of the hourly mean: the 1.02 of Table 10.",
            "peak_over_steady (Table 9): the largest sampled force over the steady 30 s force."]),
        "formula-spread": _block(spread_formula(), [
            f"k_c: the code's speed factor, {sp['k_bs']:g} for BS 6349-1 on the 3 s gust (34 p100), 1 otherwise; "
            "t_c: the code's averaging period. UFC takes V_c = U0 / r(1 h/30 s) from Figure 3-5.",
            f"Worked, API RP 2SK Method 1: (V_1min / V_30s)^2 - 1 = {sp['api']*100:+.1f} % (Table 13)."]),
    }


def mathml() -> dict[str, str]:
    """HTML for each Markdown ``math`` fence, keyed by the fence's LaTeX."""
    labels = {"formula-basis": "Gust conversion and force", "formula-ratios": "Force ratio and gust factor",
              "formula-mixup": "Period mix-up ratio", "formula-peaks": "Largest mean and mean force",
              "formula-spread": "Spread against the governing code"}
    out = {}
    for key, rows in (("formula-basis", basis_formula()), ("formula-ratios", ratio_formula()),
                      ("formula-mixup", mixup_formula()), ("formula-peaks", peak_formula()),
                      ("formula-spread", spread_formula())):
        fence = math_fence(rows)
        out[fence.split("\n", 1)[1].rsplit("\n", 1)[0]] = math_block(rows, labels[key])
    return out
