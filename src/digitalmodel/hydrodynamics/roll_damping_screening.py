"""Input-file-driven viscous roll damping screening of a barge hull.

Runs the sharp-bilge barge route of
:func:`digitalmodel.hydrodynamics.roll_damping_components.barge_roll_damping`
(Chakrabarti 2001 eq. 35 eddy part plus skin friction, and bilge keels where
given) at the roll natural frequency of the stated mass, and the screening
studies a project document needs, all from one YAML input:

* the base case;
* an amplitude sweep;
* a full-factorial sensitivity grid over KG, kxx, roll amplitude and the added
  inertia fraction A44 / I44;
* named cases, each a set of overrides of the base (single-variable cases,
  bilge keels, bilge radius);
* the rounded-bilge alternative: the sectional Ikeda eddy formula
  (:func:`~digitalmodel.hydrodynamics.roll_damping_components.eddy_damping_section`)
  over a list of bilge radii, at the base amplitude and frequency;
* targets: the roll amplitude at which the base damping equals a target
  percentage of critical, the B44 that
  the target implies on the base inertia, and the kxx that gives a target roll
  period, with that case and its amplitude sweep.

Quantities in the input are SI numbers, or strings with a unit (``"275 ft"``),
or, in a case or grid entry, ``{factor: f}`` relative to the base value in the
base value's own unit. See
``examples/hydrodynamics/roll_damping/generic_barge_screening.yml`` for the
schema. The input may also carry a ``report`` section with figure definitions;
:mod:`digitalmodel.hydrodynamics.roll_damping_report` builds a note from the
results, the input and a Markdown text.

Usage::

    python -m digitalmodel.hydrodynamics.roll_damping_screening input.yml \\
        --out results.json [--citation-root <wiki clone>] \\
        [--note note.md --html note.html]

``gm: box`` (also the default) assumes a rectangular waterplane and KB = T/2;
BM uses the stated displaced volume. These assumptions are recorded in
``hull.gm_basis``. A specified GM is used without those assumptions.
Calculator warnings are recorded with their category and message for each
reported case, sweep value and rounded section, including CLI JSON output.

Every damping result resolves its citations fail-closed against the knowledge
base (``--citation-root``; without it the citation resolver's search order,
``LLM_WIKI_PATH`` first).
"""

from __future__ import annotations

import argparse
import hashlib
import itertools
import json
import math
import warnings
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Mapping, Optional

import yaml

from digitalmodel.hydrodynamics import roll_damping_components as rc
from digitalmodel.hydrodynamics.diffraction.roll_damping import critical_damping

SCHEMA = "roll_damping_screening/1"
RESULTS_SCHEMA = "roll_damping_screening.results/1"

LENGTH_UNITS = {"m": 1.0, "ft": 0.3048, "in": 0.0254, "mm": 0.001}

#: Parameters a case, the grid or a target may change, with their kind.
VARIABLES = {
    "kg": "length",
    "kxx": "length",
    "added_inertia_fraction": "number",
    "roll_amplitude_deg": "number",
    "bilge_keel_breadth": "length",
    "bilge_keel_length": "length",
    "bilge_radius": "length",
}

_SECTIONS = {
    "schema", "title", "environment", "hull", "mass", "appendages", "base",
    "amplitude_sweep_deg", "sensitivity_grid", "cases", "rounded_bilge_sectional",
    "targets", "report", "sources",
}


class ScreeningInputError(ValueError):
    """The screening input is incomplete or inconsistent."""


@dataclass(frozen=True)
class Quantity:
    """A value in a stated unit; ``si`` is the value in SI units."""

    value: float
    unit: str = "m"

    @property
    def si(self) -> float:
        return self.value * LENGTH_UNITS[self.unit]

    def label(self) -> str:
        return f"{self.value:g} {self.unit}"


def _number(name: str, raw: Any) -> float:
    if isinstance(raw, bool) or not isinstance(raw, (int, float)):
        raise ScreeningInputError(f"{name}: expected a number, got {raw!r}")
    if not math.isfinite(raw):
        raise ScreeningInputError(f"{name}: not finite ({raw!r})")
    return raw


def _positive_number(name: str, raw: Any) -> float:
    value = _number(name, raw)
    if value <= 0:
        raise ScreeningInputError(f"{name}: must be positive, got {value!r}")
    return value


def _warning_messages(caught) -> list[str]:
    return [f"{item.category.__name__}: {item.message}" for item in caught]


def parse_length(name: str, raw: Any, base: Optional[Quantity] = None) -> Quantity:
    """Parse ``12.5`` (m), ``"41 ft"`` or, given ``base``, ``{factor: f}``."""
    if isinstance(raw, Mapping):
        if set(raw) != {"factor"} or base is None:
            raise ScreeningInputError(f"{name}: only {{factor: f}} relative to the base is allowed")
        return Quantity(base.value * _number(f"{name}.factor", raw["factor"]), base.unit)
    if isinstance(raw, str):
        parts = raw.split()
        if len(parts) != 2 or parts[1] not in LENGTH_UNITS:
            raise ScreeningInputError(
                f"{name}: expected '<number> <unit>' with unit in {sorted(LENGTH_UNITS)}, got {raw!r}")
        try:
            return Quantity(float(parts[0]), parts[1])
        except ValueError:
            raise ScreeningInputError(f"{name}: bad number in {raw!r}") from None
    return Quantity(_number(name, raw), "m")


def parse_value(name: str, raw: Any, base: Any = None) -> Any:
    """Parse a variable value; lengths become :class:`Quantity`, others numbers."""
    if VARIABLES.get(name) == "length":
        return parse_length(name, raw, base)
    if isinstance(raw, Mapping):
        if set(raw) != {"factor"} or base is None:
            raise ScreeningInputError(f"{name}: only {{factor: f}} relative to the base is allowed")
        return base * _number(f"{name}.factor", raw["factor"])
    return _number(name, raw)


def _check_keys(where: str, given: Mapping, allowed: set) -> None:
    unknown = set(given) - set(allowed)
    if unknown:
        raise ScreeningInputError(f"{where}: unknown keys {sorted(unknown)}; allowed {sorted(allowed)}")


# --------------------------------------------------------------------------
# Input
# --------------------------------------------------------------------------
@dataclass(frozen=True)
class Hull:
    rho: float
    nu: float
    g: float
    length: Quantity
    beam: Quantity
    draft: Quantity
    block_coefficient: float
    kg0: Quantity
    gm0: float  # GM at kg0, m
    gm_basis: str

    @property
    def displaced_volume(self) -> float:
        return self.block_coefficient * self.length.si * self.beam.si * self.draft.si


def load_input(path: Path) -> dict:
    """Read and check a screening input file."""
    data = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    if not isinstance(data, Mapping):
        raise ScreeningInputError(f"{path}: expected a mapping at the top level")
    _check_keys("input", data, _SECTIONS)
    if data.get("schema") != SCHEMA:
        raise ScreeningInputError(f"input schema must be {SCHEMA!r}, got {data.get('schema')!r}")
    for key in ("hull", "mass"):
        if key not in data:
            raise ScreeningInputError(f"input: missing section {key!r}")
    return dict(data)


def calculation_input_digest(data: Mapping) -> str:
    """Identify the calculation inputs independently of YAML layout and report styling."""
    inputs = {key: value for key, value in data.items() if key not in {"report", "title", "sources"}}
    encoded = json.dumps(inputs, sort_keys=True, separators=(",", ":"), allow_nan=False)
    return hashlib.sha256(encoded.encode("utf-8")).hexdigest()


def build_hull(data: Mapping) -> tuple[Hull, dict]:
    """Return the hull and the base values of the variables."""
    env = data.get("environment", {}) or {}
    _check_keys("environment", env, {"rho", "nu", "g"})
    hull = data["hull"]
    _check_keys("hull", hull, {"length", "beam", "draft", "displaced_volume", "block_coefficient"})
    mass = data["mass"]
    _check_keys("mass", mass, {"kg", "gm", "kxx", "added_inertia_fraction"})
    app = data.get("appendages", {}) or {}
    _check_keys("appendages", app, {"bilge_keel_breadth", "bilge_keel_length", "bilge_radius"})
    base_in = data.get("base", {}) or {}
    _check_keys("base", base_in, {"roll_amplitude_deg"})

    try:
        length = parse_length("hull.length", hull["length"])
        beam = parse_length("hull.beam", hull["beam"])
        draft = parse_length("hull.draft", hull["draft"])
        kg = parse_length("mass.kg", mass["kg"])
        kxx = parse_length("mass.kxx", mass["kxx"])
        added = _number("mass.added_inertia_fraction", mass["added_inertia_fraction"])
    except KeyError as exc:
        raise ScreeningInputError(f"input: missing {exc.args[0]!r}") from None
    for name, quantity in (("length", length), ("beam", beam), ("draft", draft)):
        _positive_number(f"hull.{name}", quantity.si)
    if ("displaced_volume" in hull) == ("block_coefficient" in hull):
        raise ScreeningInputError("hull: give exactly one of displaced_volume (m3) and block_coefficient")
    if "displaced_volume" in hull:
        cb = _positive_number("hull.displaced_volume", hull["displaced_volume"]) / (length.si * beam.si * draft.si)
    else:
        cb = _positive_number("hull.block_coefficient", hull["block_coefficient"])
    if cb > 1:
        field = "displaced_volume" if "displaced_volume" in hull else "block_coefficient"
        raise ScreeningInputError(f"hull.{field}: implied block_coefficient must be at most 1")
    gm_raw = mass.get("gm", "box")
    if gm_raw == "box":
        t, b = draft.si, beam.si
        volume = cb * length.si * b * t
        gm0 = t / 2.0 + length.si * b**3 / (12.0 * volume) - kg.si
        gm_basis = "rectangular waterplane BM = L*B^3/(12*V); assumed KB = T/2"
    else:
        gm0 = parse_length("mass.gm", gm_raw).si
        gm_basis = "specified GM at base KG"
    if not math.isfinite(gm0) or gm0 <= 0:
        raise ScreeningInputError(f"mass: GM at the base KG must be positive, got {gm0!r} m")

    h = Hull(
        rho=_positive_number("environment.rho", env.get("rho", 1025.0)),
        nu=_positive_number("environment.nu", env.get("nu", 1.19e-6)),
        g=_positive_number("environment.g", env.get("g", rc.STANDARD_GRAVITY)),
        length=length, beam=beam, draft=draft, block_coefficient=cb, kg0=kg, gm0=gm0, gm_basis=gm_basis,
    )
    base = dict(
        kg=kg,
        kxx=kxx,
        added_inertia_fraction=added,
        roll_amplitude_deg=_positive_number("base.roll_amplitude_deg", base_in.get("roll_amplitude_deg", 10.0)),
        bilge_keel_breadth=parse_length("appendages.bilge_keel_breadth", app.get("bilge_keel_breadth", 0.0)),
        bilge_keel_length=_keel_length("appendages.bilge_keel_length", app.get("bilge_keel_length", 0.0), h),
        bilge_radius=parse_length("appendages.bilge_radius", app.get("bilge_radius", 0.0)),
    )
    return h, base


def _keel_length(name: str, raw: Any, hull: Hull, base: Optional[Quantity] = None) -> Quantity:
    if isinstance(raw, Mapping) and set(raw) == {"fraction_of_length"}:
        fraction = _number(f"{name}.fraction_of_length", raw["fraction_of_length"])
        length = Quantity(fraction * hull.length.si, "m")
    else:
        length = parse_length(name, raw, base)
    if not 0 <= length.si <= hull.length.si:
        raise ScreeningInputError(f"{name}: {length.label()} is outside [0, {hull.length.si:g}] m")
    return length


def apply_overrides(where: str, base: dict, overrides: Mapping, hull: Hull) -> dict:
    """Return ``base`` with ``overrides`` applied (each relative to the base value)."""
    if not isinstance(overrides, Mapping):
        raise ScreeningInputError(f"{where}: expected a mapping of overrides")
    _check_keys(where, overrides, set(VARIABLES))
    out = dict(base)
    for key, raw in overrides.items():
        if key == "bilge_keel_length":
            out[key] = _keel_length(f"{where}.{key}", raw, hull, base[key])
        else:
            out[key] = parse_value(key, raw, base[key])
    return out


# --------------------------------------------------------------------------
# Calculation
# --------------------------------------------------------------------------
def _state(hull: Hull, p: Mapping) -> dict:
    vol = hull.block_coefficient * hull.length.si * hull.beam.si * hull.draft.si
    m = hull.rho * vol
    gm = hull.gm0 - (p["kg"].si - hull.kg0.si)
    kxx = p["kxx"].si
    if not math.isfinite(kxx) or kxx <= 0:
        raise ScreeningInputError(f"kxx must be finite and positive, got {kxx!r} m")
    fraction = _number("added_inertia_fraction", p["added_inertia_fraction"])
    if fraction <= -1:
        raise ScreeningInputError("added_inertia_fraction: must be greater than -1")
    amplitude = _positive_number("roll_amplitude_deg", p["roll_amplitude_deg"])
    if amplitude >= math.degrees(rc.MAX_AMPLITUDE):
        raise ScreeningInputError("roll_amplitude_deg: must be below 45 degrees")
    inertia = m * kxx ** 2
    added = p["added_inertia_fraction"] * inertia
    stiff = hull.rho * hull.g * vol * gm
    if gm <= 0:
        raise ScreeningInputError(f"GM is not positive ({gm!r} m) at KG {p['kg'].label()}")
    wn = math.sqrt(stiff / (inertia + added))
    return dict(vol=vol, m=m, gm=gm, inertia=inertia, added=added, stiff=stiff, wn=wn)


def run_case(hull: Hull, p: Mapping, citation_root: Optional[Path] = None) -> dict:
    """Viscous roll damping of one case at its roll natural frequency."""
    s = _state(hull, p)
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        parts = rc.barge_roll_damping(
            rho=hull.rho, nu=hull.nu, length=hull.length.si, beam=hull.beam.si, draft=hull.draft.si,
            kg=p["kg"].si, amplitude=math.radians(p["roll_amplitude_deg"]), omega=s["wn"],
            block_coefficient=hull.block_coefficient, bilge_keel_breadth=p["bilge_keel_breadth"].si,
            bilge_keel_length=p["bilge_keel_length"].si, bilge_radius=p["bilge_radius"].si,
            gravity=hull.g, citation_root=citation_root,
        )
    crit = critical_damping(s["stiff"], s["inertia"], s["added"])
    return dict(
        pct_critical=100 * parts.total / crit,
        eddy_pct=100 * parts.eddy / crit,
        friction_pct=100 * parts.friction / crit,
        bilge_keel_pct=100 * parts.bilge_keel / crit,
        B44_MNms=parts.total / 1e6,
        components_MNms=dict(friction=parts.friction / 1e6, eddy=parts.eddy / 1e6,
                             bilge_keel=parts.bilge_keel / 1e6),
        critical_MNms=crit / 1e6,
        Tn_s=2 * math.pi / s["wn"],
        wn_rad_s=s["wn"],
        GM_m=s["gm"],
        inputs=describe(p),
        flags=list(parts.flags),
        warnings=_warning_messages(caught),
    )


def describe(p: Mapping) -> dict:
    """The case variables as stated (unit strings) and in SI."""
    out = {}
    for key in VARIABLES:
        v = p[key]
        if isinstance(v, Quantity):
            out[key] = v.label()
            out[f"{key}_m"] = v.si
        else:
            out[key] = v
    return out


def _sweep(hull, p, amplitudes, citation_root) -> dict:
    values, flags, messages = {}, {}, {}
    for amplitude in amplitudes:
        key = str(float(amplitude)).removesuffix(".0")
        case = run_case(hull, dict(p, roll_amplitude_deg=amplitude), citation_root)
        values[key] = case["pct_critical"]
        flags[key] = case["flags"]
        messages[key] = case["warnings"]
    return {"amplitude_sweep": values, "amplitude_sweep_flags": flags,
            "amplitude_sweep_warnings": messages}


def _target_amplitude(hull, p, target, reference_pct, citation_root) -> float:
    """Bisect the total-damping response on the calculator's open amplitude interval."""
    reference = p["roll_amplitude_deg"]
    if reference_pct == target:
        return reference
    lower, upper = (0.0, reference) if target < reference_pct else (reference, math.degrees(rc.MAX_AMPLITUDE))
    for _ in range(64):
        amplitude = (lower + upper) / 2
        if amplitude == lower or amplitude == upper:
            break
        try:
            case = run_case(hull, dict(p, roll_amplitude_deg=amplitude), citation_root)
        except rc.OutsideEmpiricalDomainError:
            # The keel formula may cease to be dissipative before the angular limit.
            if amplitude > reference:
                upper = amplitude
            else:
                lower = amplitude
            continue
        damping = case["pct_critical"]
        if math.isclose(damping, target, rel_tol=1e-12):
            return amplitude
        if damping < target:
            lower = amplitude
        else:
            upper = amplitude
    raise ScreeningInputError(f"targets.damping_pct: {target:g}% is unreachable over the supported amplitudes")


def screening(data: Mapping, citation_root: Optional[Path] = None) -> dict:
    """Run every study the input asks for and return the results mapping."""
    _check_keys("input", data, _SECTIONS)
    hull, base = build_hull(data)
    out: dict[str, Any] = {"schema": RESULTS_SCHEMA, "title": data.get("title", ""),
                           "calculation_input_sha256": calculation_input_digest(data)}
    out["hull"] = dict(
        length_m=hull.length.si, beam_m=hull.beam.si, draft_m=hull.draft.si,
        block_coefficient=hull.block_coefficient, displaced_volume_m3=hull.displaced_volume,
        B_over_T=hull.beam.si / hull.draft.si, kg0_m=hull.kg0.si, gm0_m=hull.gm0,
        rho=hull.rho, nu=hull.nu, g=hull.g, gm_basis=hull.gm_basis,
    )
    b = out["base"] = run_case(hull, base, citation_root)

    amps = [_number("amplitude_sweep_deg", a) for a in data.get("amplitude_sweep_deg", []) or []]
    if amps:
        out.update(_sweep(hull, base, amps, citation_root))

    grid_in = data.get("sensitivity_grid")
    if grid_in:
        _check_keys("sensitivity_grid", grid_in, set(VARIABLES))
        axes = [(k, [parse_value(k, v, base[k]) if k != "bilge_keel_length"
                     else _keel_length(f"sensitivity_grid.{k}", v, hull, base[k]) for v in vals])
                for k, vals in grid_in.items()]
        grid = []
        for combo in itertools.product(*[vals for _, vals in axes]):
            p = dict(base, **{k: v for (k, _), v in zip(axes, combo)})
            r = run_case(hull, p, citation_root)
            grid.append(dict(inputs=r["inputs"], pct_critical=r["pct_critical"], Tn_s=r["Tn_s"],
                             flags=r["flags"], warnings=r["warnings"]))
        out["grid"] = grid
        out["grid_range_pct"] = [min(g["pct_critical"] for g in grid), max(g["pct_critical"] for g in grid)]
        out["grid_Tn_range_s"] = [min(g["Tn_s"] for g in grid), max(g["Tn_s"] for g in grid)]

    cases = data.get("cases") or {}
    if cases:
        out["cases"] = {name: run_case(hull, apply_overrides(f"cases.{name}", base, ov, hull), citation_root)
                        for name, ov in cases.items()}

    rb = data.get("rounded_bilge_sectional")
    if rb:
        _check_keys("rounded_bilge_sectional", rb, {"bilge_radii"})
        s = _state(hull, base)
        crit = critical_damping(s["stiff"], s["inertia"], s["added"])
        L, B, T = hull.length.si, hull.beam.si, hull.draft.si
        og = T - base["kg"].si
        amp = math.radians(base["roll_amplitude_deg"])
        sect, messages = {}, {}
        for raw in rb["bilge_radii"]:
            r = parse_length("rounded_bilge_sectional.bilge_radii", raw)
            sigma = 1 - (4 - math.pi) * r.si**2 / (2 * B * T)
            with warnings.catch_warnings(record=True) as caught:
                warnings.simplefilter("always")
                sect[r.label()] = 100 * L * rc.eddy_damping_section(
                    hull.rho, B, T, sigma, og, r.si, amp, s["wn"]) / crit
            messages[r.label()] = _warning_messages(caught)
        out["rounded_bilge_sectional_pct"] = sect
        out["rounded_bilge_sectional_warnings"] = messages
        out["rounded_bilge_sectional_basis"] = (
            "midship sectional eddy damping times full length; assumes a prismatic hull; "
            "for block_coefficient < 1 this may overstate eddy damping")

    targets = data.get("targets") or {}
    _check_keys("targets", targets, {"damping_pct", "roll_period_s"})
    target = targets.get("damping_pct")
    if target is not None:
        target = _number("targets.damping_pct", target)
        amplitude = _target_amplitude(hull, base, target, b["pct_critical"], citation_root)
        target_case = run_case(hull, dict(base, roll_amplitude_deg=amplitude), citation_root)
        out["target_damping"] = dict(
            damping_pct=target,
            amplitude_deg=amplitude,
            flags=target_case["flags"],
            warnings=target_case["warnings"],
            B44_MNms=target / 100 * b["critical_MNms"],
            basis="amplitude: total viscous damping solved at the base inertia; "
                  "B44: target percentage of the base critical damping",
        )
    period = targets.get("roll_period_s")
    if period is not None:
        period = _number("targets.roll_period_s", period)
        if period <= 0:
            raise ScreeningInputError(f"targets.roll_period_s must be positive, got {period!r} s")
        s = _state(hull, base)
        unit = base["kxx"].unit
        k = math.sqrt(s["stiff"] * (period / (2 * math.pi)) ** 2
                      / ((1 + base["added_inertia_fraction"]) * s["m"])) / LENGTH_UNITS[unit]
        p = dict(base, kxx=Quantity(k, unit))
        case = run_case(hull, p, citation_root)
        if target is not None:
            solved = _target_amplitude(hull, p, target, case["pct_critical"], citation_root)
            case["amplitude_for_target_deg"] = solved
            case["amplitude_for_target_flags"] = run_case(
                hull, dict(p, roll_amplitude_deg=solved), citation_root)["flags"]
        tp = dict(roll_period_s=period, kxx=k, kxx_unit=unit, kxx_m=p["kxx"].si,
                  kxx_over_B=p["kxx"].si / hull.beam.si, case=case)
        if amps:
            tp.update(_sweep(hull, p, amps, citation_root))
        out["target_roll_period"] = tp
    return out


# --------------------------------------------------------------------------
# CLI
# --------------------------------------------------------------------------
def main(argv: Optional[list[str]] = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("input", type=Path, help="screening input YAML")
    ap.add_argument("--out", type=Path, required=True, help="results JSON to write")
    ap.add_argument("--citation-root", type=Path, default=None,
                    help="knowledge-base clone that resolves the calculator's citations")
    ap.add_argument("--note", type=Path, default=None, help="note Markdown with {{FIG:name}} markers")
    ap.add_argument("--html", type=Path, default=None, help="self-contained HTML of the note to write")
    args = ap.parse_args(argv)
    if (args.note is None) != (args.html is None):
        ap.error("--note and --html go together")
    data = load_input(args.input)
    res = screening(data, args.citation_root)
    args.out.write_text(json.dumps(res, indent=1) + "\n", encoding="utf-8", newline="\n")
    print(f"wrote {args.out}: base {res['base']['pct_critical']:.2f} % of critical, "
          f"T_n {res['base']['Tn_s']:.2f} s")
    if args.note is not None:
        from digitalmodel.hydrodynamics import roll_damping_report as rr

        rr.build_note(data, res, args.note, args.html)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
