"""ABS (2024) 3-2-A4/9.1 buckling check of one longitudinal and its plate.

Workflow W5 step 1: wraps :mod:`.abs_panel_buckling` into mode utilisations
(working / allowable) and a one-page Markdown report. Inputs in mm and MPa,
net scantlings as in that module. Scantling checks are a later step.
"""

from dataclasses import dataclass

from digitalmodel.common.limits import display_round, within_limit
from digitalmodel.common.validate import in_range, non_negative, positive

from .abs_panel_buckling import PanelBuckling, flange_complies, longitudinal_buckling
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
    """Mode checks; ``flange_complies`` is None when no as-built flange is given."""

    buckling: PanelBuckling
    modes: tuple[ModeCheck, ...]
    flange_complies: bool | None

    @property
    def governing(self) -> ModeCheck:
        return max(self.modes, key=lambda m: m.utilisation)

    @property
    def passes(self) -> bool:
        return all(m.passes for m in self.modes) and self.flange_complies is not False


def _validate_inputs(panel: StiffenedPanelGeometry, material: MaterialProperties) -> None:
    st = panel.stiffener
    for name in ("plate_length", "plate_thickness", "torsional_restraint_spacing"):
        positive(name, getattr(panel, name))
    for name in ("web_height", "web_thickness", "spacing"):
        positive(name, getattr(st, name))
    for name in ("flange_width", "flange_thickness"):
        non_negative(name, getattr(st, name))
    for name in ("yield_strength", "ultimate_strength", "youngs_modulus", "density"):
        positive(name, getattr(material, name))
    in_range("poissons_ratio", material.poissons_ratio, -1, 0.5, low_inclusive=False)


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
    """
    compression = non_negative("compression_mpa", compression_mpa)
    shear = non_negative("shear_mpa", shear_mpa)
    ratio = in_range("stress_ratio", stress_ratio, 0, 1)
    _validate_inputs(panel, material)
    flange = None
    if as_built_flange_thickness is not None:
        thickness = positive("as_built_flange_thickness", as_built_flange_thickness)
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
    return PanelCheck(result, modes, flange)


def render_report(check: PanelCheck, *, title: str) -> str:
    """One-page Markdown report: verdict first, then the mode table."""
    gov = check.governing
    verdict = "PASS" if check.passes else "FAIL"
    u = display_round(gov.utilisation, 3, 1.0)
    lines = [
        f"# {title}",
        "",
        f"**{verdict}**: governing mode {gov.mode}, utilisation {u} against 1.0 "
        f"(ABS 2024 3-2-A4/9.1, {gov.clause}).",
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
    if check.flange_complies is None:
        lines.append("Flange width-to-thickness (3-2-A4/3.3.3): not established; "
                     "no as-built flange thickness given.")
    else:
        word = "meets" if check.flange_complies else "exceeds"
        lines.append(f"Flange width-to-thickness (3-2-A4/3.3.3): {word} the limit of 15.")
    lines += ["", NOTICE, ""]
    return "\n".join(lines)
