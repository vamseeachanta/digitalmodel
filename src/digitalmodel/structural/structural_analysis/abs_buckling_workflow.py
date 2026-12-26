"""ABS (2024) 3-2-A4/9.1 buckling check of one longitudinal and its plate.

Workflow W5 step 1: wraps :mod:`.abs_panel_buckling` into mode utilisations
(working / allowable) and a one-page Markdown report. Inputs in mm and MPa,
net scantlings as in that module. Scantling checks are a later step.
"""

from dataclasses import dataclass, replace

from digitalmodel.common.limits import display_round, within_limit
from digitalmodel.common.validate import in_range, non_negative, positive

from .abs_panel_buckling import (
    PanelBuckling,
    flange_complies,
    flange_ratio,
    longitudinal_buckling,
)
from .models import MaterialProperties
from .panel_buckling import StiffenedPanelGeometry

NOTICE = "Screening result. Verify with a qualified engineer before use."


@dataclass(frozen=True)
class ModeCheck:
    mode: str
    clause: str
    working_mpa: float
    allowable_mpa: float
    utilisation: float
    passes: bool


@dataclass(frozen=True)
class PanelCheck:
    """Mode checks; ``flange_complies`` is None when no as-built flange is given.

    ``flange_ratio`` is b_f/t_f of 3-2-A4/3.3.3 when a thickness is given;
    ``section_type`` tells a flat bar (no flange rule) from a tee or angle.
    """

    buckling: PanelBuckling
    modes: tuple[ModeCheck, ...]
    flange_complies: bool | None
    flange_ratio: float | None = None
    section_type: str = "tee"

    def __post_init__(self) -> None:
        if not self.modes:
            raise ValueError("modes must hold at least one ModeCheck")

    @property
    def governing(self) -> ModeCheck:
        return max(self.modes, key=lambda m: m.utilisation)

    @property
    def passes(self) -> bool:
        return all(m.passes for m in self.modes) and self.flange_complies is not False


def _validated(
    panel: StiffenedPanelGeometry, material: MaterialProperties
) -> tuple[StiffenedPanelGeometry, MaterialProperties]:
    """Copies of ``panel`` and ``material`` holding the checked numbers as floats.

    A Decimal or Fraction passes the checks but the wrapped module computes in
    float, so the floats are passed on (after-merge read of #6842, NOTE 4).
    """
    st = panel.stiffener
    stiffener = replace(
        st,
        **{n: positive(n, getattr(st, n)) for n in ("web_height", "web_thickness", "spacing")},
        **{n: non_negative(n, getattr(st, n)) for n in ("flange_width", "flange_thickness")},
    )
    names = ("plate_length", "plate_thickness", "torsional_restraint_spacing")
    panel = replace(panel, stiffener=stiffener,
                    **{n: positive(n, getattr(panel, n)) for n in names})
    names = ("yield_strength", "ultimate_strength", "youngs_modulus", "density")
    material = replace(
        material,
        **{n: positive(n, getattr(material, n)) for n in names},
        poissons_ratio=in_range("poissons_ratio", material.poissons_ratio, -1, 0.5,
                                low_inclusive=False),
    )
    return panel, material


def abs_panel_check(
    panel: StiffenedPanelGeometry,
    material: MaterialProperties,
    *,
    compression_mpa: float,
    shear_mpa: float,
    stress_ratio: float = 1.0,
    as_built_flange_thickness: float | None = None,
) -> PanelCheck:
    """ABS (2024) 3-2-A4/9.1: each working stress against its allowable.

    Domain: compression_mpa and shear_mpa finite and >= 0 (3-2-A4/7.1 working
    stresses); stress_ratio in [0, 1]; as_built_flange_thickness None or > 0
    (tee or angle only); every geometry and material number a finite real,
    positive except flange width and thickness (>= 0). Booleans are refused.
    The 3-2-A4/7.1 minimum working compression is not applied here: the caller
    passes the working stress after raising it to that minimum where it governs,
    so zero load gives utilisation 0.
    """
    compression = non_negative("compression_mpa", compression_mpa)
    shear = non_negative("shear_mpa", shear_mpa)
    ratio = in_range("stress_ratio", stress_ratio, 0, 1)
    panel, material = _validated(panel, material)
    flange = ratio_bt = None
    if as_built_flange_thickness is not None:
        thickness = positive("as_built_flange_thickness", as_built_flange_thickness)
        ratio_bt = flange_ratio(panel.stiffener, as_built_thickness=thickness)
        flange = flange_complies(panel.stiffener, as_built_thickness=thickness)

    result = longitudinal_buckling(
        panel, material, compression_mpa=compression, stress_ratio=ratio
    )
    rows = (
        ("plate compression", "3-2-A4/3.1.1, 5.1", compression, result.plate.compression),
        ("plate shear", "3-2-A4/3.1.2, 5.3", shear, result.plate.shear),
        ("stiffener column", "3-2-A4/3.3.1, 5.1", compression, result.column),
        ("stiffener torsion", "3-2-A4/3.3.2, 5.1", compression, result.torsion),
        ("stiffener web", "3-2-A4/3.3.3, 5.1", compression, result.web),
    )
    modes = tuple(
        ModeCheck(name, clause, working, stress.allowable, working / stress.allowable,
                  within_limit(working, stress.allowable))
        for name, clause, working, stress in rows
    )
    return PanelCheck(result, modes, flange, ratio_bt, panel.stiffener.section_type)


def _flange_phrase(check: PanelCheck) -> str:
    """The 3-2-A4/3.3.3 failure, with b_f/t_f when known."""
    if check.flange_ratio is None:
        value = "b_f/t_f above 15"
    else:
        value = f"b_f/t_f = {display_round(check.flange_ratio, 1, 15)} against 15"
    return f"flange width-to-thickness {value} (ABS 2024 3-2-A4/3.3.3)"


def _verdict_line(check: PanelCheck) -> str:
    """Names the check that decides the verdict: a mode, the flange, or both."""
    gov = check.governing
    u = display_round(gov.utilisation, 3, 1.0)
    mode = (f"governing mode {gov.mode}, utilisation {u} against 1.0 "
            f"(ABS 2024 3-2-A4/9.1, {gov.clause})")
    modes_pass = all(m.passes for m in check.modes)
    if check.flange_complies is False:
        if modes_pass:
            return (f"**FAIL**: {_flange_phrase(check)}; every buckling mode passes, "
                    f"{mode}.")
        return f"**FAIL**: {mode}, and {_flange_phrase(check)}."
    if not modes_pass:
        return f"**FAIL**: {mode}."
    if check.flange_complies is None and check.section_type != "flatbar":
        return f"**PASS** (flange check not established): {mode}."
    return f"**PASS**: {mode}."


def render_report(check: PanelCheck, *, title: str) -> str:
    """One-page Markdown report: verdict first, then the mode table."""
    lines = [
        f"# {title}",
        "",
        _verdict_line(check),
        "",
        "| Mode | Clause | Working (MPa) | Allowable (MPa) | Utilisation | Result |",
        "|---|---|---|---|---|---|",
    ]
    for m in check.modes:
        lines.append(
            f"| {m.mode} | {m.clause} | {m.working_mpa:.1f} | {m.allowable_mpa:.1f} | "
            f"{display_round(m.utilisation, 3, 1.0)} | {'PASS' if m.passes else 'FAIL'} |"
        )
    lines += [
        "",
        "Table 1. Buckling modes; allowable is critical stress / beta, beta = 1.1 "
        "for the longitudinal (3-2-A4/9.1).",
        "",
    ]
    if check.section_type == "flatbar":
        lines.append("Flange width-to-thickness (3-2-A4/3.3.3): not applicable (flat bar).")
    elif check.flange_complies is None:
        lines.append("Flange width-to-thickness (3-2-A4/3.3.3): not established; "
                     "no as-built flange thickness given.")
    elif check.flange_complies:
        lines.append("Flange width-to-thickness (3-2-A4/3.3.3): meets the limit of 15.")
    else:
        shown = ("" if check.flange_ratio is None
                 else f"b_f/t_f = {display_round(check.flange_ratio, 1, 15)}, ")
        lines.append(f"Flange width-to-thickness (3-2-A4/3.3.3): {shown}"
                     "exceeds the limit of 15.")
    lines += ["", NOTICE, ""]
    return "\n".join(lines)
