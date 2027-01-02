"""Lookup tables: pipeline thermal expansion, restrained axial force and end expansion.

P14 module 15. Every cell calls the repository code; the only arithmetic added
here is the unit conversion, the wall from D/t, the bore area and the
elastic-limit flag described below.

**Functions called per cell.**

* :class:`~digitalmodel.subsea.pipeline.global_buckling.PipeSection`
  ``from_dimensions`` (steel area A_s) and ``fully_restrained_thermal_force``
  (E A_s alpha dT);
* :func:`~digitalmodel.subsea.pipeline.global_buckling.effective_driving_force`,
  the fully restrained effective axial force
  S_fr = E A_s alpha dT + dp_i A_i (1 - 2 nu) - H, positive in compression and
  clipped at zero;
* :func:`~digitalmodel.subsea.pipeline.global_buckling.friction_force_per_length`
  (f_a = mu_a W) and
  :func:`~digitalmodel.subsea.pipeline.global_buckling.anchor_length`
  (L_a = S_fr / f_a from a free end with no end tension);
* :func:`~digitalmodel.subsea.pipeline.global_buckling.feed_in_per_buckle` with
  P_b = 0. Its balance is two sides of S_fr^2 / (2 f_a E A_s); the end
  expansion of a free end of a long line is one side, so the table reports
  half of it. The module has no end-expansion function of its own.
* :func:`~digitalmodel.subsea.pipeline.thermal_expansion.free_thermal_expansion`
  over the anchor length (alpha dT L_a), the function the Deckhand tool
  ``thermal_growth`` ports. With no pressure, end expansion is half of it.

**Main table** (:func:`build_main_table`). Axes: temperature rise
``delta_t_k`` 0 to 200 K, internal pressure rise ``delta_p_mpa`` 0 to 50 MPa,
outer diameter ``od_m`` 0.1143 to 1.219 m, ``d_over_t`` 10 to 60 (the wall is
od / (D/t), so every node is a valid section), SMYS ``smys_mpa`` 245 to
555 MPa (API 5L B to X80 at the base nodes), axial friction ``axial_friction``
0.1 to 1.0 and submerged weight ``submerged_weight_n_m`` 100 to 10,000 N/m.
No residual lay tension.

**Scaled table** (:func:`build_scaled_table`). The D^2- and friction-free
columns (see below) depend on temperature, pressure and D/t only, so a dense
three-axis table holds them: ``delta_t_k`` 0 to 200 K, ``delta_p_mpa`` 0 to
50 MPa and ``d_over_t`` 10 to 60, refined until neighbouring cells differ by
less than 0.25 MN/m^2 in S_fr / D^2, 500 N/m^2 in end expansion f_a / D^2 and
1 MPa in von Mises stress, or the 60,000-cell cap. Use it for values.

**Lay tension table** (:func:`build_lay_table`). Axes ``delta_t_k``,
``delta_p_mpa`` and residual lay tension ``lay_tension_mn`` 0 to 20 MN for one
pipe (0.508 m, D/t 20, X65, mu_a 0.5, W 2,000 N/m). It holds the one non-linear
point of the model: the clip of S_fr at zero once H exceeds the thermal and
pressure terms.

**Elastic-limit flag** ``elastic``. The module has no yield check, and grade
enters only here. The longitudinal wall stress is
sigma_L = (dp A_i - S_signed) / A_s, where S_signed = E A_s alpha dT +
dp A_i (1 - 2 nu) - H is the effective force before the clip at zero: a lay
tension above the thermal and pressure terms puts the wall in tension even
where S_fr is clipped (``effective_force_signed_mn``). The Lame stresses for
internal pressure are checked at both wall surfaces: at the outer surface hoop
sigma_h = 2 dp A_i / A_s and radial 0 (``von_mises_outer_mpa``), at the bore
hoop dp (D^2 + d^2) / (D^2 - d^2) and radial -dp (``von_mises_bore_mpa``).
``von_mises_mpa`` is the larger of the two, and ``elastic`` is True when it is
not above SMYS. Where it is False the linear-elastic model is outside its
range; the table has no plasticity model, so force, expansion and stress
there are not valid results. It is a validity flag, not a design-code check.

**Scale-free columns.** L_a f_a = S_fr and end expansion times f_a is
S_fr^2 / (2 E A_s), so neither depends on friction or weight; at fixed D/t,
both scale exactly with D^2. ``restrained_force_per_od2_mn_m2`` (S_fr / D^2)
and ``end_expansion_x_fa_per_od2_n_m2`` (end expansion f_a / D^2) depend on
temperature, pressure and D/t only. Interpolate those and multiply by D^2
(L_a in m is 1e6 S_fr in MN over mu_a W in N/m; end expansion in m is the
N/m^2 column times D^2 over mu_a W): interpolating the raw force or expansion across the
coarse diameter, friction and weight axes is much less accurate.

Material constants E = 207 GPa, nu = 0.3 and alpha = 1.17e-5 per K are
assumed typical C-Mn steel values (alpha is the module default).
"""

from __future__ import annotations

import math
from numbers import Integral
from typing import Mapping, Optional, Sequence

from digitalmodel.common import validate
from digitalmodel.lookup.invariants import MaxJump, Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep
from digitalmodel.materials import grades
from digitalmodel.subsea.pipeline.global_buckling import (
    PipeSection,
    anchor_length,
    effective_driving_force,
    feed_in_per_buckle,
    friction_force_per_length,
)
from digitalmodel.subsea.pipeline.thermal_expansion import free_thermal_expansion

__all__ = [
    "ALPHA_PER_K",
    "E_PA",
    "NU",
    "GRADES",
    "MAIN_AXES",
    "LAY_AXES",
    "LAY_PIPE",
    "KNOWN_CAUSES",
    "thermal_cell",
    "lay_cell",
    "SCALED_AXES",
    "SCALED_FIXED",
    "scaled_cell",
    "build_main_table",
    "build_scaled_table",
    "build_lay_table",
    "main_invariants",
    "scaled_invariants",
    "lay_invariants",
    "lookup_thermal",
    "range_probes",
]

E_PA = 207e9
NU = 0.3
ALPHA_PER_K = 1.17e-5
GRADES = ("B", "X42", "X52", "X60", "X65", "X70", "X80")

MAIN_AXES = {
    "delta_t_k": [0.0, 25.0, 50.0, 100.0, 150.0, 200.0],
    "delta_p_mpa": [0.0, 10.0, 20.0, 35.0, 50.0],
    "od_m": [0.1143, 0.3239, 0.6096, 1.219],
    "d_over_t": [10.0, 20.0, 35.0, 60.0],
    "smys_mpa": [grades.smys_mpa(g) for g in GRADES],
    "axial_friction": [0.1, 0.3, 1.0],
    "submerged_weight_n_m": [100.0, 1_000.0, 10_000.0],
}
MAIN_SCALE = {"od_m": "log", "d_over_t": "log", "axial_friction": "log", "submerged_weight_n_m": "log"}
MAIN_FLAGS = ("elastic",)
MAIN_TOL = {"von_mises_ratio": 0.1}
MAIN_MAX_CELLS = 300_000

SCALED_AXES = {
    "delta_t_k": [0.0, 10.0, 25.0, 50.0, 75.0, 100.0, 150.0, 200.0],
    "delta_p_mpa": [0.0, 5.0, 10.0, 20.0, 35.0, 50.0],
    "d_over_t": [10.0, 12.0, 15.0, 20.0, 25.0, 30.0, 40.0, 50.0, 60.0],
}
SCALED_COLUMNS = ("restrained_force_per_od2_mn_m2", "end_expansion_x_fa_per_od2_n_m2",
                  "hoop_stress_mpa", "longitudinal_stress_mpa", "von_mises_mpa")
SCALED_TOL = {"restrained_force_per_od2_mn_m2": 0.25, "end_expansion_x_fa_per_od2_n_m2": 500.0,
              "von_mises_mpa": 1.0}
SCALED_MAX_CELLS = 60_000
# Any diameter, friction and weight give the same scaled columns; these are the ones used.
SCALED_FIXED = {"od_m": 1.0, "smys_mpa": 450.0, "axial_friction": 1.0, "submerged_weight_n_m": 1.0}

LAY_PIPE = {"od_m": 0.508, "d_over_t": 20.0, "smys_mpa": 450.0, "axial_friction": 0.5,
            "submerged_weight_n_m": 2_000.0}
LAY_AXES = {
    "delta_t_k": [0.0, 10.0, 25.0, 50.0, 100.0, 150.0, 200.0],
    "delta_p_mpa": [0.0, 10.0, 25.0, 50.0],
    "lay_tension_mn": [0.0, 0.5, 1.0, 2.0, 5.0, 10.0, 20.0],
}
LAY_FLAGS = ("in_compression", "elastic")
LAY_TOL = {"restrained_force_mn": 0.25}
LAY_MAX_CELLS = 20_000

OUTPUTS = (
    "wt_m",
    "steel_area_m2",
    "bore_area_m2",
    "thermal_force_mn",
    "restrained_force_mn",
    "friction_n_m",
    "anchor_length_m",
    "end_expansion_m",
    "end_expansion_x_fa_n",
    "restrained_force_per_od2_mn_m2",
    "end_expansion_x_fa_per_od2_n_m2",
    "free_growth_anchor_m",
    "effective_force_signed_mn",
    "hoop_stress_mpa",
    "hoop_stress_bore_mpa",
    "longitudinal_stress_mpa",
    "von_mises_outer_mpa",
    "von_mises_bore_mpa",
    "von_mises_mpa",
    "von_mises_ratio",
)

# Historical probe issues resolved by #6397. Omitted bore area is now inferred.
KNOWN_CAUSES: dict = {
    ("PipeSection.fully_restrained_thermal_force", "temperature_rise_K=True"): 6352,
    ("effective_driving_force", "temperature_rise_K=True"): 6352,
    ("PipeSection.from_dimensions", "submerged_weight_N_m=True"): 6352,
    ("PipeSection.from_dimensions", "thermal_expansion_per_K=True"): 6352,
    ("friction_force_per_length", "axial_friction=True"): 6352,
    ("anchor_length", "restrained_force_N=True"): 6352,
    ("feed_in_per_buckle", "post_buckle_force_N=True"): 6352,
    ("effective_driving_force", "internal_pressure_pa=1e7, internal_area_m2 omitted"): 6353,
    ("effective_driving_force", "internal_area_m2=10 (larger than the 0.3239 m pipe)"): 6353,
    ("anchor_length", "restrained_force_N=1e300, friction_N_m=1e-300"): 6354,
    ("feed_in_per_buckle", "restrained_force_N=1e300, friction 1e-10, E A = 1"): 6354,
    ("friction_force_per_length", "submerged_weight_N_m=1e-200, axial_friction=1e-200"): 6354,
}


def thermal_cell(
    delta_t_k: float,
    delta_p_mpa: float,
    od_m: float,
    d_over_t: float,
    smys_mpa: float,
    axial_friction: float,
    submerged_weight_n_m: float,
    lay_tension_mn: float = 0.0,
) -> dict:
    """One cell: the module chain at one point (SI, forces in MN, stresses in MPa)."""
    od = validate.positive("od_m", od_m)
    dt_ratio = validate.positive("d_over_t", d_over_t)
    if dt_ratio <= 2.0:
        raise ValueError(f"d_over_t must exceed 2, got {d_over_t!r}")
    smys = validate.positive("smys_mpa", smys_mpa)
    dp = validate.non_negative("delta_p_mpa", delta_p_mpa) * 1e6
    dt = validate.non_negative("delta_t_k", delta_t_k)
    lay_mn = validate.non_negative("lay_tension_mn", lay_tension_mn)
    mu = validate.positive("axial_friction", axial_friction)
    w = validate.positive("submerged_weight_n_m", submerged_weight_n_m)
    wt = od / dt_ratio
    try:
        pipe = PipeSection.from_dimensions(
            e_modulus_pa=E_PA, od_m=od, wt_m=wt, submerged_weight_N_m=w,
            thermal_expansion_per_K=ALPHA_PER_K,
        )
    except OverflowError as exc:
        raise ValueError("od_m is too large for section properties") from exc
    a_s = pipe.area_m2
    a_i = math.pi / 4.0 * (od - 2.0 * wt) ** 2
    thermal = pipe.fully_restrained_thermal_force(dt)
    # Elastic-limit flag. The wall stress uses the signed effective force: the
    # module clips S_fr at zero (a compression-only buckling force), but a lay
    # tension above the thermal and pressure terms still stresses the wall.
    # With H = 0 the call below equals s_fr; it is never negative because
    # dT >= 0, dp >= 0 and nu = 0.3 < 0.5.
    no_lay = effective_driving_force(
        pipe, temperature_rise_K=dt, internal_pressure_pa=dp, internal_area_m2=a_i,
        poisson_ratio=NU,
    )
    # Preserve exact balance when the reported force in MN is used as H.
    lay = no_lay if lay_mn == no_lay / 1e6 else lay_mn * 1e6
    s_fr = effective_driving_force(
        pipe, temperature_rise_K=dt, internal_pressure_pa=dp, internal_area_m2=a_i,
        poisson_ratio=NU, residual_lay_tension_N=lay,
    )
    f_a = friction_force_per_length(w, mu)
    l_a = anchor_length(s_fr, f_a)
    end = 0.5 * feed_in_per_buckle(s_fr, 0.0, f_a, E_PA, a_s)
    free = free_thermal_expansion(l_a, ALPHA_PER_K, dt)
    signed = no_lay - lay
    longitudinal = (dp * a_i - signed) / a_s
    # Lame stresses for internal pressure: outer surface (radial 0) and bore (radial -dp)
    hoop = 2.0 * dp * a_i / a_s
    hoop_bore = hoop + dp
    # Lamé principal stresses are A ± B and longitudinal, with A = hoop/2
    # and B = A (outside) or A + dp (bore). Avoid squaring extreme loads.
    mean = hoop / 2
    vm_outer = math.hypot(longitudinal - mean, math.sqrt(3) * mean)
    vm_bore = math.hypot(longitudinal - mean, math.sqrt(3) * (mean + dp))
    vm = max(vm_outer, vm_bore)
    ratio = validate.finite("von_mises_ratio for smys_mpa", vm / 1e6 / smys)
    if vm and not ratio:
        raise ValueError("von_mises_ratio underflow for smys_mpa")
    return {
        "wt_m": wt,
        "steel_area_m2": a_s,
        "bore_area_m2": a_i,
        "thermal_force_mn": thermal / 1e6,
        "restrained_force_mn": s_fr / 1e6,
        "friction_n_m": f_a,
        "anchor_length_m": l_a,
        "end_expansion_m": end,
        "end_expansion_x_fa_n": end * f_a,
        "restrained_force_per_od2_mn_m2": s_fr / 1e6 / (od * od),
        "end_expansion_x_fa_per_od2_n_m2": end * f_a / (od * od),
        "free_growth_anchor_m": free,
        "effective_force_signed_mn": signed / 1e6,
        "hoop_stress_mpa": hoop / 1e6,
        "hoop_stress_bore_mpa": hoop_bore / 1e6,
        "longitudinal_stress_mpa": longitudinal / 1e6,
        "von_mises_outer_mpa": vm_outer / 1e6,
        "von_mises_bore_mpa": vm_bore / 1e6,
        "von_mises_mpa": vm / 1e6,
        "von_mises_ratio": ratio,
        "elastic": vm / 1e6 <= smys,
        "in_compression": s_fr > 0.0,
    }


def lay_cell(delta_t_k: float, delta_p_mpa: float, lay_tension_mn: float, **pipe) -> dict:
    """One cell of the lay tension table: :func:`thermal_cell` for the fixed pipe."""
    return thermal_cell(delta_t_k, delta_p_mpa, lay_tension_mn=lay_tension_mn,
                        **{**LAY_PIPE, **pipe})


def _main_cell(**point) -> dict:
    out = thermal_cell(**point)
    out.pop("in_compression")
    return out


def _checked_grid(grid, default, refine, max_cells):
    """Check the requested sweep before the shared builder converts values to float."""
    if not isinstance(refine, bool):
        raise TypeError("refine must be boolean")
    if isinstance(max_cells, bool) or not isinstance(max_cells, Integral) or max_cells < 1:
        raise ValueError("max_cells must be a positive integer")
    if grid is None:
        grid = default
    if not isinstance(grid, Mapping) or grid.keys() != default.keys():
        raise ValueError(f"grid must contain exactly these axes: {list(default)}")
    for axis, values in grid.items():
        if isinstance(values, (str, bytes, bytearray)):
            raise ValueError(f"{axis} needs a sequence of numeric nodes")
    return {axis: [validate.finite(axis, v) for v in values] for axis, values in grid.items()}


def build_main_table(grid: Optional[Mapping[str, Sequence[float]]] = None, *,
                     refine: bool = True, max_cells: int = MAIN_MAX_CELLS) -> Table:
    """Sweep the main table (no lay tension)."""
    table = sweep(
        _main_cell, _checked_grid(grid, MAIN_AXES, refine, max_cells),
        flags=MAIN_FLAGS, refine_tol=MAIN_TOL, refine=refine,
        axis_scale=MAIN_SCALE, max_cells=max_cells, max_passes=6,
    )
    table.meta["function"] = "digitalmodel.lookup.thermal_expansion.thermal_cell"
    return table


def scaled_cell(delta_t_k: float, delta_p_mpa: float, d_over_t: float) -> dict:
    """One cell of the scaled table: the D^2- and friction-free columns of :func:`thermal_cell`."""
    out = thermal_cell(delta_t_k, delta_p_mpa, d_over_t=d_over_t, **SCALED_FIXED)
    return {c: out[c] for c in SCALED_COLUMNS}


def build_scaled_table(grid: Optional[Mapping[str, Sequence[float]]] = None, *,
                       refine: bool = True, max_cells: int = SCALED_MAX_CELLS) -> Table:
    """Sweep the dense scaled table (temperature, pressure and D/t only)."""
    table = sweep(
        scaled_cell, _checked_grid(grid, SCALED_AXES, refine, max_cells),
        refine_tol=SCALED_TOL, refine=refine,
        axis_scale={"d_over_t": "log"}, max_cells=max_cells, max_passes=8,
    )
    table.meta["function"] = "digitalmodel.lookup.thermal_expansion.scaled_cell"
    return table


def scaled_invariants() -> list:
    """The declared invariants of the scaled table."""
    out = [NoNaN()]
    for axis in ("delta_t_k", "delta_p_mpa"):
        out += [Monotone(o, axis, "non_decreasing")
                for o in ("restrained_force_per_od2_mn_m2", "end_expansion_x_fa_per_od2_n_m2",
                          "von_mises_mpa")]
    out.append(Monotone("hoop_stress_mpa", "delta_p_mpa", "non_decreasing"))
    out.append(Monotone("hoop_stress_mpa", "d_over_t", "non_decreasing"))
    return out


def build_lay_table(grid: Optional[Mapping[str, Sequence[float]]] = None, *,
                    refine: bool = True, max_cells: int = LAY_MAX_CELLS) -> Table:
    """Sweep the lay tension table for the fixed pipe :data:`LAY_PIPE`."""
    table = sweep(
        lay_cell, _checked_grid(grid, LAY_AXES, refine, max_cells),
        flags=LAY_FLAGS, refine_tol=LAY_TOL, refine=refine,
        max_cells=max_cells, max_passes=6,
    )
    table.meta["function"] = "digitalmodel.lookup.thermal_expansion.lay_cell"
    table.meta["pipe"] = dict(LAY_PIPE)
    return table


def _rel_equal(a: float, b: float, rel: float = 1e-12) -> bool:
    return math.isfinite(a) and math.isfinite(b) and math.isclose(a, b, rel_tol=rel)


def _identities() -> list:
    return [
        RowRule(
            "anchor length times friction equals S_fr",
            lambda r: _rel_equal(r["anchor_length_m"] * r["friction_n_m"],
                                 r["restrained_force_mn"] * 1e6),
            lambda r: f"L_a f_a {r['anchor_length_m'] * r['friction_n_m']:.9g} N, "
                      f"S_fr {r['restrained_force_mn'] * 1e6:.9g} N",
        ),
        RowRule(
            "end expansion is half the free growth over L_a when dp = 0 and H = 0",
            lambda r: r["delta_p_mpa"] != 0.0 or r.get("lay_tension_mn", 0.0) != 0.0
            or _rel_equal(r["end_expansion_m"], 0.5 * r["free_growth_anchor_m"]),
            lambda r: f"end {r['end_expansion_m']:.9g}, free/2 {0.5 * r['free_growth_anchor_m']:.9g}",
        ),
        RowRule(
            "S_fr not negative",
            lambda r: r["restrained_force_mn"] >= 0.0,
            lambda r: f"S_fr {r['restrained_force_mn']:.6g} MN",
        ),
    ]


def main_invariants() -> list:
    """The declared invariants of the main table."""
    out = [NoNaN()]
    rising = ("restrained_force_mn", "anchor_length_m", "end_expansion_m",
              "free_growth_anchor_m", "von_mises_ratio")
    for axis in ("delta_t_k", "delta_p_mpa"):
        out += [Monotone(o, axis, "non_decreasing") for o in rising]
        out.append(Monotone("elastic", axis, "non_increasing"))
    for axis in ("axial_friction", "submerged_weight_n_m"):
        out += [Monotone(o, axis, "non_increasing")
                for o in ("anchor_length_m", "end_expansion_m", "free_growth_anchor_m")]
        out.append(MaxJump("restrained_force_mn", axis, 0.0,
                           name=f"restrained_force_mn independent of {axis}"))
        # equal along the axis to rounding: neither rises nor falls by more than 1e-12
        out += [Monotone("end_expansion_x_fa_n", axis, d, rel_tol=1e-12,
                         name=f"end_expansion_x_fa_n independent of {axis} ({d})")
                for d in ("non_increasing", "non_decreasing")]
    out.append(MaxJump("restrained_force_mn", "smys_mpa", 0.0,
                       name="restrained_force_mn independent of smys_mpa"))
    out += [Monotone(o, "od_m", "non_decreasing")
            for o in ("restrained_force_mn", "anchor_length_m", "end_expansion_m")]
    # at fixed D/t, S_fr and end expansion times f_a scale exactly with D^2
    out += [Monotone(o, "od_m", d, rel_tol=1e-10, name=f"{o} independent of od_m ({d})")
            for o in ("restrained_force_per_od2_mn_m2", "end_expansion_x_fa_per_od2_n_m2")
            for d in ("non_increasing", "non_decreasing")]
    out.append(Monotone("elastic", "smys_mpa", "non_decreasing"))
    out.append(Monotone("elastic", "d_over_t", "non_increasing"))
    return out + _identities()


def lay_invariants() -> list:
    """The declared invariants of the lay tension table."""
    out = [NoNaN()]
    for axis in ("delta_t_k", "delta_p_mpa"):
        out += [Monotone(o, axis, "non_decreasing")
                for o in ("restrained_force_mn", "anchor_length_m", "end_expansion_m")]
    out += [Monotone(o, "lay_tension_mn", "non_increasing")
            for o in ("restrained_force_mn", "anchor_length_m", "end_expansion_m")]
    out.append(Monotone("in_compression", "lay_tension_mn", "non_increasing"))
    out.append(Monotone("in_compression", "delta_t_k", "non_decreasing"))
    return out + _identities()


def lookup_thermal(table: Table, outputs: Optional[Sequence[str]] = None, **point) -> LookupResult:
    """Interpolate ``outputs`` at ``point``; NaN, infinite and boolean inputs are refused.

    Unknown or repeated output names are refused before interpolation.

    ``trusted`` is False outside the grid or across an ``elastic`` (or
    ``in_compression``) edge; call :func:`thermal_cell` directly there.
    """
    if outputs is not None:
        if isinstance(outputs, str):
            raise TypeError("outputs must be a sequence of column names, not a string")
        outputs = list(outputs)
        unknown = [o for o in outputs if o not in table.outputs]
        if unknown:
            raise KeyError(f"{unknown} are not outputs of this table: {table.outputs}")
        repeated = sorted({o for o in outputs if outputs.count(o) > 1})
        if repeated:
            raise ValueError(f"outputs {repeated} are requested more than once")
        if not outputs:
            raise ValueError("outputs is empty; pass None for every output")
    clean = {}
    for axis in table.inputs:
        if axis not in point:
            raise KeyError(f"point lacks swept input {axis!r}")
        clean[axis] = validate.finite(axis, point[axis])
    extra = sorted(set(point) - set(table.inputs))
    if extra:
        raise KeyError(f"{extra} are not swept inputs of this table: {table.inputs}")
    return lookup(table, clean, outputs)


def range_probes() -> list:
    """Unusual inputs to the module functions the table calls, and what each returns."""
    pipe = PipeSection.from_dimensions(e_modulus_pa=E_PA, od_m=0.3239, wt_m=0.0159,
                                       submerged_weight_N_m=900.0)
    bore = math.pi / 4.0 * (0.3239 - 2 * 0.0159) ** 2
    cases = [
        ("PipeSection.fully_restrained_thermal_force", "temperature_rise_K=True",
         lambda: pipe.fully_restrained_thermal_force(True)),
        ("effective_driving_force", "temperature_rise_K=True",
         lambda: effective_driving_force(pipe, temperature_rise_K=True)),
        ("effective_driving_force", "internal_pressure_pa=True",
         lambda: effective_driving_force(pipe, temperature_rise_K=50.0, internal_pressure_pa=True,
                                         internal_area_m2=bore)),
        ("PipeSection.from_dimensions", "submerged_weight_N_m=True",
         lambda: PipeSection.from_dimensions(e_modulus_pa=E_PA, od_m=0.3239, wt_m=0.0159,
                                             submerged_weight_N_m=True).submerged_weight_N_m),
        ("PipeSection.from_dimensions", "thermal_expansion_per_K=True",
         lambda: PipeSection.from_dimensions(e_modulus_pa=E_PA, od_m=0.3239, wt_m=0.0159,
                                             submerged_weight_N_m=900.0,
                                             thermal_expansion_per_K=True).thermal_expansion_per_K),
        ("friction_force_per_length", "axial_friction=True",
         lambda: friction_force_per_length(900.0, True)),
        ("anchor_length", "restrained_force_N=True", lambda: anchor_length(True, 450.0)),
        ("feed_in_per_buckle", "post_buckle_force_N=True",
         lambda: feed_in_per_buckle(1e6, True, 450.0, E_PA, 0.015)),
        ("effective_driving_force", "internal_pressure_pa=1e7, internal_area_m2 omitted",
         lambda: effective_driving_force(pipe, temperature_rise_K=50.0, internal_pressure_pa=1e7)),
        ("effective_driving_force", "internal_area_m2=10 (larger than the 0.3239 m pipe)",
         lambda: effective_driving_force(pipe, temperature_rise_K=50.0, internal_pressure_pa=1e7,
                                         internal_area_m2=10.0)),
        ("anchor_length", "restrained_force_N=1e300, friction_N_m=1e-300",
         lambda: anchor_length(1e300, 1e-300)),
        ("feed_in_per_buckle", "restrained_force_N=1e300, friction 1e-10, E A = 1",
         lambda: feed_in_per_buckle(1e300, 0.0, 1e-10, 1.0, 1.0)),
        ("friction_force_per_length", "submerged_weight_N_m=1e-200, axial_friction=1e-200",
         lambda: friction_force_per_length(1e-200, 1e-200)),
    ]
    out = []
    for function, case, call in cases:
        try:
            value = call()
            shown = value if isinstance(value, bool) else float(value)
            if not isinstance(shown, bool) and not math.isfinite(shown):
                shown = repr(shown)  # keep summary.json strict JSON
            result = {"returns": shown, "type": type(value).__name__}
        except Exception as exc:  # noqa: BLE001 - the probe records any refusal
            result = {"raises": type(exc).__name__, "message": str(exc)}
        out.append({"function": function, "input": case, **result})
    return out
