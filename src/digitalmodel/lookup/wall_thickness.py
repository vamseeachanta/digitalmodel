"""Worked lookup table: pipeline wall thickness for pressure containment.

Each cell calls the code functions as they are; no formula is repeated here.

* ASME B31.4 and B31.8: :func:`digitalmodel.process_piping.b31_wall_thickness.compare_b31_wall_thickness`,
  the function behind the Deckhand ``pipe_wall_thickness`` tool. Inputs are
  swept in MPa and mm and converted to Pa and m for the call. The mill
  tolerance is 0 (B31.4 and B31.8 do not deduct it in that function).
* DNV pressure containment: :func:`digitalmodel.subsea.pipeline.pipeline_pressure.dnv_wall_thickness`
  (sizing) with :func:`~digitalmodel.subsea.pipeline.pipeline_pressure.dnv_maop`
  and :func:`~digitalmodel.subsea.pipeline.pipeline_pressure.dnv_pressure_containment_check`
  at the sized wall as a round trip. ``dnv_maop`` is behind the Deckhand
  ``pipe_pressure_containment_dnv`` tool. ``dnv_wall_thickness`` has no
  temperature input, so the derating is passed as a material with SMYS and
  SMTS both lowered by it; the module's burst strength
  ``min((SMYS - f) a_U, (SMTS - f) a_U / 1.15)`` is the same either way, and the
  round trip calls ``dnv_maop`` with ``temp_derating`` on the undrated
  material. External pressure is 0 (no credit), as in the Deckhand tool.

The invariants are the expectations of a required wall:

1. it rises (does not fall) with design pressure and outside diameter;
2. it falls (does not rise) with SMYS, the design factor F, the joint factor
   E and the temperature derating factor T (a smaller F is a stricter
   location class), and with SMTS/SMYS for DNV;
3. it rises with the DNV temperature derating and fabrication tolerance, and
   a stricter DNV safety class never needs less wall;
4. the corrosion allowance adds exactly its value (DNV: exactly
   ``t_corr / (1 - fab_tol)`` to the nominal wall, because the module applies
   the fabrication tolerance to the whole nominal wall);
5. a refusal (B31 thin-wall screen, nominal wall >= D/6) does not switch off
   again as the input makes the case more severe;
6. DNV only: no wall at or above D/2 is returned (``dnv_wall_thickness``
   refuses it, ``half_D`` True), the refusal does not switch off as the case
   gets more severe, and the module's own MAOP and containment check at the
   sized wall give back the design pressure (MAOP / p_d = 1, utilisation = 1).
   The round trip runs only where a wall was returned; refused rows are
   skips, counted by :func:`round_trip_skipped` and not as passes.
"""

from __future__ import annotations

import math
from typing import Any, Mapping, Optional, Sequence

from digitalmodel.common.validate import finite
from digitalmodel.lookup.invariants import Invariant, Monotone, RowRule, Violation
from digitalmodel.lookup.table import Table, _num, sweep
from digitalmodel.process_piping.b31_wall_thickness import (
    B31WallCase,
    GasPipeline,
    LiquidPipeline,
    compare_b31_wall_thickness,
)
from digitalmodel.subsea.pipeline.pipeline_pressure import (
    GAMMA_INC,
    PipeMaterial,
    dnv_maop,
    dnv_pressure_containment_check,
    dnv_wall_thickness,
)

__all__ = [
    "CODES",
    "DNV_CLASSES",
    "b31_cell",
    "dnv_cell",
    "base_grid",
    "build_table",
    "build_all",
    "wall_invariants",
    "ClassOrdering",
    "check_class_ordering",
    "ROUND_TRIP",
    "round_trip_skipped",
]

#: Codes covered, in table order.
CODES = ("b31_4", "b31_8", "dnv")
#: DNV safety classes, mildest first.
DNV_CLASSES = ("low", "normal", "high")

#: Ulps of the nominal wall allowed in the "adds exactly" checks.
EXACT_ULPS = 4.0
#: Relative tolerance on the DNV round trip (MAOP / p_d and utilisation).
ROUND_TRIP_REL = 1e-9

_B31_SCREEN = "outside this thin-wall screen"
#: Text of the ``dnv_wall_thickness`` refusal of a wall at or above D/2 (#6209).
_DNV_HALF_D = "reaches D/2"


def _finite(**values: Any) -> dict:
    """Float of every value via :func:`digitalmodel.common.validate.finite`.

    Accepts Python and NumPy real scalars (int, float, int32, float32, ...),
    Decimal, Fraction and 0-d integer/float arrays. Raises TypeError for bool
    (Python or NumPy), complex, timedelta, strings, None and non-0-d arrays,
    and ValueError for NaN and inf.
    """
    return {name: finite(name, value) for name, value in values.items()}


# ---------------------------------------------------------------------------
# B31.4 and B31.8 cells
# ---------------------------------------------------------------------------
def b31_cell(
    p_mpa: float,
    d_mm: float,
    smys_mpa: float,
    design_factor: float,
    joint_factor: float = 1.0,
    temperature_factor: float = 1.0,
    ca_mm: float = 0.0,
    *,
    code: str = "b31_8",
) -> dict:
    """One cell: ``compare_b31_wall_thickness`` with one code block.

    ``temperature_factor`` is used by B31.8 only and must be 1 for B31.4.
    A case the function refuses for its thin-wall screen (nominal wall at or
    above D/6) gives NaN walls and ``refused`` True; any other refusal raises.
    """
    v = _finite(p_mpa=p_mpa, d_mm=d_mm, smys_mpa=smys_mpa, design_factor=design_factor,
                joint_factor=joint_factor, temperature_factor=temperature_factor, ca_mm=ca_mm)
    if code == "b31_4":
        if v["temperature_factor"] != 1.0:
            raise ValueError("B31.4 has no temperature derating factor; pass 1.0")
        blocks = {"b31_4": LiquidPipeline(v["design_factor"], v["joint_factor"])}
    elif code == "b31_8":
        blocks = {"b31_8": GasPipeline(v["design_factor"], v["joint_factor"],
                                       v["temperature_factor"])}
    else:
        raise ValueError(f"code must be 'b31_4' or 'b31_8', got {code!r}")
    d_m, ca_m = v["d_mm"] / 1e3, v["ca_mm"] / 1e3
    case = B31WallCase(
        pressure_pa=v["p_mpa"] * 1e6,
        outside_diameter_m=d_m,
        corrosion_allowance_m=ca_m,
        mill_tolerance_fraction=0.0,
        smys_pa=v["smys_mpa"] * 1e6,
        **blocks,
    )
    try:
        r = compare_b31_wall_thickness(case).results[0]
    except ValueError as exc:
        if _B31_SCREEN not in str(exc):
            raise
        nan = math.nan
        return {"t_mm": nan, "nominal_mm": nan, "t_over_D": nan, "ca_residual_m": nan,
                "refused": True, "refused_num": 1.0}
    t, nominal = r.pressure_design_thickness_m, r.nominal_thickness_m
    return {
        "t_mm": t * 1e3,
        "nominal_mm": nominal * 1e3,
        "t_over_D": nominal / d_m,
        # Exactly 0 when the allowance is added as given (up to one rounding).
        "ca_residual_m": (nominal - t) - ca_m,
        "refused": False,
        "refused_num": 0.0,
    }


# ---------------------------------------------------------------------------
# DNV cells
# ---------------------------------------------------------------------------
def dnv_cell(
    p_mpa: float,
    d_mm: float,
    smys_mpa: float,
    uts_ratio: float,
    derating_mpa: float = 0.0,
    ca_mm: float = 0.0,
    fab_pct: float = 0.0,
    *,
    safety_class: str = "normal",
) -> dict:
    """One cell: ``dnv_wall_thickness`` and the round trip through ``dnv_maop``.

    ``uts_ratio`` is SMTS/SMYS. ``dnv_wall_thickness`` refuses a wall at or
    above D/2; that cell gives NaN outputs and ``half_D`` True, as a B31
    thin-wall refusal gives ``refused`` True. Any other refusal raises.
    """
    v = _finite(p_mpa=p_mpa, d_mm=d_mm, smys_mpa=smys_mpa, uts_ratio=uts_ratio,
                derating_mpa=derating_mpa, ca_mm=ca_mm, fab_pct=fab_pct)
    for name in ("p_mpa", "d_mm", "smys_mpa"):
        # Refused here as well, with the swept name in the message.
        if not v[name] > 0.0:
            raise ValueError(f"{name} must be > 0, got {v[name]!r}")
    p, d_m, ca_m, fab = v["p_mpa"], v["d_mm"] / 1e3, v["ca_mm"] / 1e3, v["fab_pct"]
    smys = v["smys_mpa"]
    smts = smys * v["uts_ratio"]
    f_temp = v["derating_mpa"]
    if not f_temp < smys:
        raise ValueError("derating_mpa must be below smys_mpa")
    mat = PipeMaterial("swept", smys, smts)
    derated = PipeMaterial("derated", smys - f_temp, smts - f_temp)
    nan = math.nan
    try:
        t = dnv_wall_thickness(p, 0.0, d_m, derated, safety_class, t_corr=ca_m,
                               fab_tol_pct=fab)
    except ValueError as exc:
        if _DNV_HALF_D not in str(exc):
            raise
        return {"t_mm": nan, "t_over_D": nan, "ca_residual_m": nan, "maop_ratio": nan,
                "check_utilisation": nan, "half_D": True, "half_D_num": 1.0}
    # The bare wall is never larger, so it is never refused when t is not.
    t_bare = dnv_wall_thickness(p, 0.0, d_m, derated, safety_class, t_corr=0.0,
                                fab_tol_pct=fab)
    # Kept as a guard: a returned wall at or above D/2 is the break of invariant 7.
    half_d = not t < d_m / 2.0
    row = {
        "t_mm": t * 1e3,
        "t_over_D": t / d_m,
        # Exactly 0 when the allowance adds t_corr / (1 - fab) (up to rounding).
        "ca_residual_m": (t - t_bare) - ca_m / (1.0 - fab / 100.0),
        "maop_ratio": nan,
        "check_utilisation": nan,
        "half_D": half_d,
        "half_D_num": 1.0 if half_d else 0.0,
    }
    if not half_d:
        kw = {"t_fab_neg": fab, "t_corr": ca_m, "temp_derating": f_temp}
        row["maop_ratio"] = dnv_maop(d_m, t, mat, safety_class, **kw) / p
        row["check_utilisation"] = dnv_pressure_containment_check(
            GAMMA_INC * p, d_m, t, mat, safety_class, **kw
        )["utilization"]
    return row


# ---------------------------------------------------------------------------
# Grids
# ---------------------------------------------------------------------------
#: Design pressure, MPa (Deckhand: 0 < p <= 100 for B31, <= 200 for DNV).
P_B31 = [0.1, 0.5, 1.0, 2.0, 5.0, 10.0, 20.0, 50.0, 100.0]
P_DNV = [0.5, 1.0, 2.0, 5.0, 10.0, 20.0, 50.0, 100.0, 200.0]
#: Outside diameter, mm (Deckhand: 10 to 2500 mm).
D_MM = [10.0, 50.0, 168.3, 508.0, 1016.0, 2500.0]
D_MM_DNV = [10.0, 50.0, 273.1, 1016.0, 2500.0]
#: SMYS, MPa (Deckhand B31: 100 to 1000).
SMYS_B31 = [100.0, 241.0, 448.0, 552.0, 1000.0]
SMYS_DNV = [245.0, 415.0, 555.0, 690.0]
#: Corrosion allowance, mm (Deckhand B31: 0 to 25).
CA_MM = [0.0, 3.0, 25.0]
#: B31.8 design factor F: 49 CFR 192.111 classes 4, 3, 2, 1 (0.40, 0.50, 0.60,
#: 0.72) and 0.80 (49 CFR 192.620 Class 1 alternative; the B31.8 Class 1
#: Division 1 value is the module's upper bound).
F_B31_8 = [0.40, 0.50, 0.60, 0.72, 0.80]
#: B31.8 temperature derating factor T: 49 CFR 192.115, 250 to 450 deg F.
T_B31_8 = [0.867, 0.900, 0.933, 0.967, 1.000]
#: B31.4 design factor F: 49 CFR 195.106(a) values 0.54, 0.60 and 0.72.
F_B31_4 = [0.54, 0.60, 0.72]
#: Longitudinal joint factor E: 49 CFR 195.106(e)(1) (liquid; the B31.4 block uses it) and
#: 192.113(a) (gas), both 0.60, 0.80 and 1.00.
E_B31 = [0.60, 0.80, 1.00]
#: DNV: SMTS/SMYS. min((SMYS - f), (SMTS - f)/1.15) switches term where
#: SMTS/SMYS = 1.15 - 0.15 f/SMYS, so 1.15 is the switch only at zero derating
#: (SMYS 245 MPa, f 90 MPa: 1.094898).
UTS_RATIO = [1.0, 1.15, 1.25, 1.5]
#: DNV temperature derating of SMYS and SMTS, MPa.
DERATING_MPA = [0.0, 30.0, 90.0]
#: DNV negative fabrication tolerance, % of nominal wall.
FAB_PCT = [0.0, 12.5]


def base_grid(code: str) -> dict:
    """Swept axes of the base grid for ``code`` (one of :data:`CODES`)."""
    if code == "b31_4":
        return {"p_mpa": P_B31, "d_mm": D_MM, "smys_mpa": SMYS_B31,
                "design_factor": F_B31_4, "joint_factor": E_B31, "ca_mm": CA_MM}
    if code == "b31_8":
        return {"p_mpa": P_B31, "d_mm": D_MM, "smys_mpa": SMYS_B31,
                "design_factor": F_B31_8, "temperature_factor": T_B31_8, "ca_mm": CA_MM}
    if code == "dnv":
        return {"p_mpa": P_DNV, "d_mm": D_MM_DNV, "smys_mpa": SMYS_DNV,
                "uts_ratio": UTS_RATIO, "derating_mpa": DERATING_MPA, "ca_mm": CA_MM,
                "fab_pct": FAB_PCT}
    raise ValueError(f"code must be one of {CODES}, got {code!r}")


_LOG_AXES = {"p_mpa": "log", "d_mm": "log"}


def build_table(
    code: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    safety_class: str = "normal",
    refine: bool = True,
    max_cells: int = 40_000,
    t_over_d_tol: float = 0.01,
) -> Table:
    """Sweep one code (DNV: one safety class).

    Refinement inserts midpoints where neighbouring wall-to-diameter ratios
    differ by more than ``t_over_d_tol`` or the refusal flag flips, up to
    ``max_cells``. Pressure and diameter midpoints are geometric.
    """
    grid = dict(grid if grid is not None else base_grid(code))
    if code == "dnv":
        if safety_class not in DNV_CLASSES:
            raise ValueError(f"safety_class must be one of {DNV_CLASSES}")
        func, fixed, flags = dnv_cell, {"safety_class": safety_class}, ("half_D",)
        function = "digitalmodel.subsea.pipeline.pipeline_pressure.dnv_wall_thickness"
    else:
        func, fixed, flags = b31_cell, {"code": code}, ("refused",)
        function = "digitalmodel.process_piping.b31_wall_thickness.compare_b31_wall_thickness"
    table = sweep(
        func,
        grid,
        fixed,
        flags=flags,
        refine_tol={"t_over_D": t_over_d_tol},
        refine=refine,
        axis_scale=_LOG_AXES,
        max_cells=max_cells,
    )
    table.meta.update({"function": function, "code": code})
    if code == "dnv":
        table.meta["safety_class"] = safety_class
    return table


def build_all(refine: bool = True, max_cells: int = 40_000, grids: Optional[dict] = None) -> dict:
    """Every table: ``b31_4``, ``b31_8`` and ``dnv_low``, ``dnv_normal``, ``dnv_high``."""
    grids = grids or {}
    out = {c: build_table(c, grids.get(c), refine=refine, max_cells=max_cells)
           for c in ("b31_4", "b31_8")}
    for sc in DNV_CLASSES:
        out[f"dnv_{sc}"] = build_table("dnv", grids.get("dnv"), safety_class=sc,
                                       refine=refine, max_cells=max_cells)
    return out


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
def _exact(row: Mapping[str, Any], wall: str) -> bool:
    """The allowance residual is within ``EXACT_ULPS`` of the wall.

    Only a row the engine refused is exempt: B31 ``refused`` True (D/6
    screen) or DNV ``half_D`` True with a NaN wall (D/2 refusal). A NaN
    residual anywhere else is missing evidence and fails.
    """
    if bool(row.get("refused", False)):
        return True
    if bool(row.get("half_D", False)) and math.isnan(_num(row[wall])):
        return True
    r, w = _num(row["ca_residual_m"]), _num(row[wall]) / 1e3
    if not (math.isfinite(r) and math.isfinite(w)):
        return False
    return abs(r) <= EXACT_ULPS * math.ulp(w)


def _finite_unless(flag: str, cols: Sequence[str]):
    def ok(row):
        return bool(row[flag]) or all(math.isfinite(_num(row[c])) for c in cols)
    return ok


#: Name of the DNV round-trip invariant (invariant 8 in the README).
ROUND_TRIP = "MAOP and check give back p_d"


def _round_trip(row) -> Optional[bool]:
    """True or False when the round trip ran; None when it was skipped.

    A ``half_D`` row has no wall to check (``dnv_wall_thickness`` refused
    it), so the round trip does not run. That row is a skip, not a pass; it is counted
    under "wall below D/2" only.
    """
    if row["half_D"]:
        return None
    return (abs(_num(row["maop_ratio"]) - 1.0) <= ROUND_TRIP_REL
            and abs(_num(row["check_utilisation"]) - 1.0) <= ROUND_TRIP_REL)


def round_trip_skipped(table: Table) -> int:
    """Rows of a DNV table where the round trip did not run (``half_D``)."""
    return sum(1 for r in table if _round_trip(r) is None)


class _RoundTrip(RowRule):
    """Invariant 8 over the rows where it ran; skipped rows are not counted."""

    def __init__(self) -> None:
        super().__init__(
            ROUND_TRIP, lambda r: _round_trip(r) is not False,
            lambda r: f"MAOP/p_d {r['maop_ratio']!r}, utilisation {r['check_utilisation']!r}")

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, _ = super().evaluate(table)
        return out, len(table) - round_trip_skipped(table)


def wall_invariants(code: str, axes: Sequence[str]) -> list:
    """Declared invariants for one table; ``axes`` limits the monotone checks."""
    if code not in CODES:
        raise ValueError(f"code must be one of {CODES}, got {code!r}")
    axes = set(axes)

    def mono(output, along, direction, label):
        return Monotone(output, along, direction, name=label) if along in axes else None

    if code == "dnv":
        wall = "t_mm"
        out = [
            RowRule("finite wall unless refused", _finite_unless("half_D", ["t_mm"]),
                    lambda r: f"t_mm {r['t_mm']!r}"),
            # A refused row has a NaN wall; any finite wall must be below D/2.
            RowRule("wall below D/2",
                    lambda r: math.isnan(_num(r["t_mm"])) or _num(r["t_mm"]) < r["d_mm"] / 2.0,
                    lambda r: f"t {_num(r['t_mm']):.6g} mm >= D/2 = {r['d_mm'] / 2:.6g} mm "
                              "returned without refusal"),
            _RoundTrip(),
            RowRule("corrosion allowance adds t_corr/(1-fab)", lambda r: _exact(r, "t_mm"),
                    lambda r: f"residual {r['ca_residual_m']!r} m"),
        ]
        out += [
            mono(wall, "p_mpa", "non_decreasing", "wall rises with p"),
            mono(wall, "d_mm", "non_decreasing", "wall rises with D"),
            mono(wall, "smys_mpa", "non_increasing", "wall falls with SMYS"),
            mono(wall, "uts_ratio", "non_increasing", "wall falls with SMTS/SMYS"),
            mono(wall, "derating_mpa", "non_decreasing", "wall rises with derating"),
            mono(wall, "fab_pct", "non_decreasing", "wall rises with fabrication tolerance"),
            mono(wall, "ca_mm", "non_decreasing", "wall rises with corrosion allowance"),
        ]
        # A D/2 refusal does not switch off as the case becomes more severe.
        # Refused where D (1 - tol - 2a) <= 2 CA, a = p_req / (K f_cb + p_req),
        # so it switches off as D grows.
        for along, direction in (("p_mpa", "non_decreasing"), ("d_mm", "non_increasing"),
                                 ("smys_mpa", "non_increasing"),
                                 ("uts_ratio", "non_increasing"),
                                 ("derating_mpa", "non_decreasing"),
                                 ("fab_pct", "non_decreasing"), ("ca_mm", "non_decreasing")):
            out.append(mono("half_D_num", along, direction, f"refusal monotone in {along}"))
        return [i for i in out if i is not None]

    wall, flag = "nominal_mm", "refused"
    out = [
        RowRule("finite wall unless refused", _finite_unless(flag, ["t_mm", "nominal_mm"]),
                lambda r: f"t_mm {r['t_mm']!r}, nominal_mm {r['nominal_mm']!r}"),
        RowRule("corrosion allowance adds exactly its value",
                lambda r: _exact(r, "nominal_mm"),
                lambda r: f"residual {r['ca_residual_m']!r} m"),
        RowRule("accepted wall below D/6",
                lambda r: r["refused"] or r["t_over_D"] < 1.0 / 6.0,
                lambda r: f"t/D {r['t_over_D']!r}"),
    ]
    for col, label in (("t_mm", "pressure wall"), ("nominal_mm", "nominal wall")):
        out += [
            mono(col, "p_mpa", "non_decreasing", f"{label} rises with p"),
            mono(col, "d_mm", "non_decreasing", f"{label} rises with D"),
            mono(col, "smys_mpa", "non_increasing", f"{label} falls with SMYS"),
            mono(col, "design_factor", "non_increasing",
                 f"{label} falls with F (stricter class never less)"),
            mono(col, "joint_factor", "non_increasing", f"{label} falls with E"),
            mono(col, "temperature_factor", "non_increasing", f"{label} falls with T"),
        ]
    out.append(mono("t_mm", "ca_mm", "non_decreasing", "pressure wall independent of CA (up)"))
    out.append(mono("t_mm", "ca_mm", "non_increasing", "pressure wall independent of CA (down)"))
    out.append(mono("nominal_mm", "ca_mm", "non_decreasing", "nominal wall rises with CA"))
    # A refusal does not switch off as the case becomes more severe.
    for along, direction in (("p_mpa", "non_decreasing"), ("ca_mm", "non_decreasing"),
                             ("smys_mpa", "non_increasing"),
                             ("design_factor", "non_increasing"),
                             ("joint_factor", "non_increasing"),
                             ("temperature_factor", "non_increasing")):
        out.append(mono("refused_num", along, direction, f"refusal monotone in {along}"))
    return [i for i in out if i is not None]


class ClassOrdering(Invariant):
    """A stricter DNV safety class never needs less wall (same inputs)."""

    name = "stricter safety class never less wall"

    def __init__(self, tables: Mapping[str, Table], rel_tol: float = 1e-12) -> None:
        self.tables, self.rel_tol = tables, rel_tol

    def evaluate(self, table: Optional[Table] = None) -> tuple[list, int]:
        out, n = [], 0
        for lo, hi in zip(DNV_CLASSES, DNV_CLASSES[1:]):
            a, b = self.tables[f"dnv_{lo}"], self.tables[f"dnv_{hi}"]
            for key, i in a.index.items():
                j = b.index.get(key)
                if j is None:
                    continue
                # A refused cell (D/2) counts as an infinite wall: a refusal in
                # the milder class with a wall in the stricter one is a break.
                x, y = (math.inf if r["half_D"] else _num(r["t_mm"])
                        for r in (a[i], b[j]))
                if math.isnan(x) or math.isnan(y):
                    continue
                n += 1
                if x > y * (1.0 + self.rel_tol):
                    out.append(Violation(self.name, [a.inputs_of(a[i])],
                                         f"{lo} {x:.6g} mm > {hi} {y:.6g} mm", [x, y]))
        return out, n


def check_class_ordering(tables: Mapping[str, Table]):
    """Run :class:`ClassOrdering` over the shared cells of the three DNV tables."""
    return ClassOrdering(tables).evaluate()
