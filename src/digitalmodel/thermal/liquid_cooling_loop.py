"""Direct-to-chip liquid cooling loop screen (#8058, part of epic #8069).

Engine of the planned Deckhand MCP tool ``liquid_cooling_loop_screen``. It is a
hand check of a technology cooling loop before CFD: flow for the heat load,
loop pressure drop, the split across parallel branches, the pump operating
point, the CDU approach, junction headroom and the ASHRAE liquid-cooling class.
SI units inside; flows are also reported in L/min and US gpm.

Method
------
* Energy balance Q = m cp dT by ``thermal.liquid_cooling.coolant_flow``, with
  the coolant properties at the mean of supply and return temperature.
* Water properties: NIST Chemistry WebBook, SRD 69, "Thermophysical Properties
  of Fluid Systems", water (C7732185), isobar 0.101325 MPa, 15 to 60 degC in
  1 degC steps (IAPWS-95 density and cp, IAPWS 2008 viscosity), retrieved
  26 Dec 2026; linear between rows.
* Aqueous propylene glycol at 25 % and 50 % by mass: CoolProp v7.2.0
  MPG.json, density, specific_heat and viscosity (Melinder 2010 fit).
  The assumed screening range for both supply and return is 15 to 60 degC.
  Use stated properties for other formulations, including inhibitor packages.
* Segment pressure drop dp = (f L / D + K) rho V^2 / 2 (Darcy-Weisbach). The
  Darcy friction factor is Colebrook-White (Colebrook 1939, J. Inst. Civ. Eng.
  11, 133-156) from the segment roughness, by
  ``water_pipelines.rising_main.colebrook_white_friction_factor``; below
  Re = 2300 it is the laminar 64/Re. Transitional flow (2300 <= Re < 4000) is
  flagged and screened with the Colebrook value.
* Minor losses: the caller states the sum of K per branch (applied at the
  velocity of the branch's first segment) or one K per segment. Published K
  ranges (Crane TP-410, Idelchik) are the caller's source; no K is built in.
* Parallel branches between one supply and one return header share one
  pressure drop: each branch flow solves dp_i(Q_i) = dp, and dp is found so
  that the branch flows sum to the total (nested bisection; dp_i is monotone in
  Q_i). dp_i jumps up at Re = 2300 (64/Re to Colebrook), so a
  branch can sit on the jump with no flow giving the shared drop. The branch
  drops of the final split are checked against dp: when one differs by more
  than SPLIT_REL_TOL of dp, the split is not established, the loop pressure
  drop is returned as None and the residual is reported.
* Series losses, when the caller states them: ``series_segments`` (supply and
  return headers, CDU piping) carry the total flow by the same Darcy-Weisbach
  and Colebrook form, with ``series_k_factors`` as for one branch; each of
  ``rated_losses`` (CDU, quick disconnects) is the caller's pressure drop at a
  rated flow, scaled with the square of the flow, dp = dp_rated (Q / Q_rated)^2
  (a fixed hydraulic resistance; stated in ``assumptions``). The loop pressure
  drop is the branch drop plus both. Without them, header, CDU and
  quick-disconnect losses are not established and the loop drop is the branch
  drop alone. No series or rated value is built in. Series segments are
  reported row by row and flagged in transitional flow as branch segments are.
* Pump operating point: the tabulated pump curve (L/min, kPa; linear between
  points, pressure not rising with flow) intersected with the system curve of
  the same branches, a closed loop without static head. The pressure residual
  is checked against SPLIT_REL_TOL of the pump pressure at both ends of the
  final bisection bracket, and the end that meets it is the pump point (an
  exact crossing on the Re 2300 jump lies at one end): when a segment sits on
  the jump the system curve can jump across a flat pump curve without meeting
  it, and the pump point is then not established (pump None, flagged). The
  parallel split at the pump flow is checked as at the design flow; when it
  has no equal-drop solution, the system pressure there is not established
  and neither is the pump point (pump None, flagged).
* For a single branch, T_j = T_return + R P uses the outlet coolant temperature
  and the caller's cold-plate resistance, including spreading and flow effects.
  For parallel branches the mixed return does not establish the hottest outlet.
  Junction temperature and headroom require individual branch heat loads.
* ASHRAE TC9.9 liquid-cooling classes W17, W27, W32, W40, W45 and W+ (above
  45 degC), cited by class name: the class number is the upper facility water
  supply temperature in degC. The class is taken for ``facility_supply_temp_c``
  when given, else for the loop supply temperature with that stated. The 2 degC minimum
  applies to all classes. Dew point is not checked.

Not established by this module: additive effects, header, CDU and
quick-disconnect losses not stated by the caller, pump
efficiency and power (see ``liquid_cooling.pump_power``), and any heat picked
up from or lost to the room.
"""

from __future__ import annotations

import math
from typing import Any, Mapping, Sequence

from digitalmodel.common import validate
from digitalmodel.thermal.liquid_cooling import coolant_flow
from digitalmodel.water_pipelines.rising_main import colebrook_white_friction_factor

__all__ = [
    "WATER_SOURCE",
    "ASHRAE_W_CLASSES",
    "water_properties",
    "ashrae_liquid_class",
    "liquid_cooling_loop_screen",
]

US_GALLON_M3 = 3.785411784e-3  # exact by definition (231 cubic inches)
LAMINAR_LIMIT_RE = 2300.0
TURBULENT_LIMIT_RE = 4000.0
SPLIT_REL_TOL = 1e-6  # largest branch drop residual, as a fraction of the shared drop

# (T degC, density kg/m3, cp J/(g K), dynamic viscosity Pa s): NIST WebBook,
# water, isobar 0.101325 MPa, six digits, rows 15 to 60 degC.
NIST_WATER_ISOBAR_0101325_MPA: tuple[tuple[float, float, float, float], ...] = (
    (15.0, 999.103, 4.18846, 0.00113757),
    (16.0, 998.946, 4.18742, 0.00110808),
    (17.0, 998.778, 4.18646, 0.00107981),
    (18.0, 998.599, 4.18558, 0.00105267),
    (19.0, 998.408, 4.18478, 0.00102662),
    (20.0, 998.207, 4.18405, 0.00100160),
    (21.0, 997.995, 4.18339, 0.000977537),
    (22.0, 997.773, 4.18278, 0.000954396),
    (23.0, 997.541, 4.18224, 0.000932126),
    (24.0, 997.299, 4.18175, 0.000910682),
    (25.0, 997.048, 4.18131, 0.000890022),
    (26.0, 996.786, 4.18093, 0.000870109),
    (27.0, 996.516, 4.18059, 0.000850906),
    (28.0, 996.236, 4.18029, 0.000832378),
    (29.0, 995.947, 4.18004, 0.000814493),
    (30.0, 995.649, 4.17982, 0.000797222),
    (31.0, 995.343, 4.17964, 0.000780535),
    (32.0, 995.028, 4.17950, 0.000764407),
    (33.0, 994.705, 4.17939, 0.000748811),
    (34.0, 994.373, 4.17931, 0.000733725),
    (35.0, 994.033, 4.17926, 0.000719126),
    (36.0, 993.685, 4.17924, 0.000704992),
    (37.0, 993.330, 4.17924, 0.000691304),
    (38.0, 992.966, 4.17928, 0.000678042),
    (39.0, 992.595, 4.17933, 0.000665189),
    (40.0, 992.216, 4.17941, 0.000652729),
    (41.0, 991.830, 4.17952, 0.000640644),
    (42.0, 991.437, 4.17964, 0.000628919),
    (43.0, 991.036, 4.17979, 0.000617541),
    (44.0, 990.628, 4.17996, 0.000606496),
    (45.0, 990.213, 4.18014, 0.000595769),
    (46.0, 989.791, 4.18035, 0.000585350),
    (47.0, 989.362, 4.18057, 0.000575226),
    (48.0, 988.926, 4.18081, 0.000565386),
    (49.0, 988.484, 4.18107, 0.000555820),
    (50.0, 988.035, 4.18134, 0.000546516),
    (51.0, 987.579, 4.18163, 0.000537467),
    (52.0, 987.117, 4.18194, 0.000528661),
    (53.0, 986.649, 4.18226, 0.000520091),
    (54.0, 986.174, 4.18260, 0.000511748),
    (55.0, 985.693, 4.18296, 0.000503625),
    (56.0, 985.206, 4.18333, 0.000495712),
    (57.0, 984.712, 4.18371, 0.000488004),
    (58.0, 984.213, 4.18411, 0.000480493),
    (59.0, 983.707, 4.18452, 0.000473172),
    (60.0, 983.196, 4.18495, 0.000466035),
)
WATER_SOURCE = ("NIST Chemistry WebBook SRD 69, Thermophysical Properties of Fluid Systems, "
                "water, isobar 0.101325 MPa, 15 to 60 degC (retrieved 2026-12-26)")

# Class name and its upper facility water supply temperature, degC.
ASHRAE_W_CLASSES: tuple[tuple[str, float], ...] = (
    ("W17", 17.0), ("W27", 27.0), ("W32", 32.0), ("W40", 40.0), ("W45", 45.0),
)
ASHRAE_SOURCE = ("ASHRAE TC9.9 Thermal Guidelines for Data Processing Environments, "
                 "5th ed. (2021), liquid-cooling classes W17 to W45 and W+, "
                 "upper limits assumed by class name, clause number not established "
                 "(class number = upper facility water supply temperature, degC)")
NOTICE = ("Screening estimate for a direct-to-chip loop before CFD; not a design. "
          "Check header, CDU and quick-disconnect losses and the vendor cold-plate data.")
PG_SOURCE = (
    "CoolProp v7.2.0, MPG.json (Melinder 2010), density, specific_heat and viscosity, "
    "mass fraction. https://github.com/CoolProp/CoolProp/blob/v7.2.0/dev/"
    "incompressible_liquids/json/MPG.json"
)

# Reduce the published coefficient matrices at x = 0.25 and 0.50 by mass.
# Each row i gives sum_j a[i,j] * (x - 0.307031)**j, rounded to 14 significant
# digits. IncompressibleFluid.cpp (v7.2.0), rho, c and visc use ascending powers
# of T[K] - 305.8583. The three cubics give kg/m3, J/(kg K) and ln(mu / Pa s).
_PG_CUBICS = {
    "pg25": (
        (1013.6095284285, -0.4863757827474, -0.0029937465275425, 1.4345731910283e-5),
        (3951.16111317, 2.4064449214782, -0.00095369673824987, -2.0584102726007e-5),
        (-6.4113954204614, -0.028199759937419, 0.00022757079404635, -1.2943745968601e-6),
    ),
    "pg50": (
        (1030.5352554939, -0.6956532932658, -0.0017979338101139, 1.2135548630283e-5),
        (3579.0127269146, 3.8368180466497, -0.00035017676087112, 9.15445773993e-7),
        (-5.5822369545064, -0.037350497060193, 0.00031874440321908, -1.7745486761101e-6),
    ),
}


def _real(name: str, value: Any) -> float:
    """Finite real scalar by ``common.validate.finite``; every refusal is a ValueError."""
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from None


def _positive(name: str, value: Any) -> float:
    x = _real(name, value)
    if x <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return x


def _nonnegative(name: str, value: Any) -> float:
    x = _real(name, value)
    if x < 0:
        raise ValueError(f"{name} must not be negative, got {value!r}")
    return x


def water_properties(temperature_c: float) -> dict[str, float]:
    """Water density, cp and viscosity at ``temperature_c`` (15 to 60 degC) from the NIST rows."""
    t = _real("temperature_c", temperature_c)
    rows = NIST_WATER_ISOBAR_0101325_MPA
    if not rows[0][0] <= t <= rows[-1][0]:
        raise ValueError(f"temperature_c must be within the tabulated 15 to 60 degC, got {t!r}")
    for lo, hi in zip(rows, rows[1:]):
        if lo[0] <= t <= hi[0]:
            break
    w = (t - lo[0]) / (hi[0] - lo[0])
    rho, cp, mu = (a + w * (b - a) for a, b in zip(lo[1:], hi[1:]))
    return {"temperature_c": t, "density_kg_m3": rho, "cp_j_kgk": cp * 1000.0,
            "dynamic_viscosity_pa_s": mu}


def ashrae_liquid_class(supply_temp_c: float) -> str:
    """Lowest ASHRAE W class whose upper supply temperature is at or above ``supply_temp_c``."""
    t = _real("supply_temp_c", supply_temp_c)
    # ASHRAE Thermal Guidelines, 5th ed., reference card Table 3.1.
    if t < 2.0:
        return "not established"
    for name, upper in ASHRAE_W_CLASSES:
        if t <= upper:
            return name
    return "W+"


def _coolant(coolant: Any, supply_c: float, rise_k: float) -> dict[str, Any]:
    mean_temp_c = supply_c + rise_k / 2.0
    if isinstance(coolant, str):
        key = coolant.strip().lower()
        if key == "water":
            props = water_properties(mean_temp_c)
            return {"name": "water", "density_kg_m3": props["density_kg_m3"],
                    "cp_j_kgk": props["cp_j_kgk"],
                    "dynamic_viscosity_pa_s": props["dynamic_viscosity_pa_s"],
                    "evaluated_at_c": mean_temp_c, "source": WATER_SOURCE}
        if key in _PG_CUBICS:
            if not 15.0 <= supply_c < supply_c + rise_k <= 60.0:
                raise ValueError(
                    f"coolant {key} needs 15 <= supply_temp_c < supply_temp_c + target_dt_c <= 60 degC"
                )
            t = mean_temp_c - 32.7083
            rho, cp, log_mu = (a + t * (b + t * (c + t * d)) for a, b, c, d in _PG_CUBICS[key])
            return {"name": key, "propylene_glycol_mass_fraction": 0.25 if key == "pg25" else 0.50,
                    "density_kg_m3": rho, "cp_j_kgk": cp, "dynamic_viscosity_pa_s": math.exp(log_mu),
                    "evaluated_at_c": mean_temp_c, "source": PG_SOURCE}
    if not isinstance(coolant, Mapping):
        raise ValueError(
            "coolant properties not established. Use 'water', 'pg25', 'pg50' or a mapping "
            "with density_kg_m3, cp_j_kgk, dynamic_viscosity_pa_s and source"
        )
    source = coolant.get("source")
    if not isinstance(source, str) or not source.strip():
        raise ValueError("a stated coolant needs a non-empty 'source' for its properties")
    return {"name": str(coolant.get("name", "stated coolant")),
            "density_kg_m3": _positive("coolant density_kg_m3", coolant.get("density_kg_m3")),
            "cp_j_kgk": _positive("coolant cp_j_kgk", coolant.get("cp_j_kgk")),
            "dynamic_viscosity_pa_s": _positive("coolant dynamic_viscosity_pa_s",
                                                coolant.get("dynamic_viscosity_pa_s")),
            "evaluated_at_c": mean_temp_c, "source": source}


def _branches(branch_segments: Any, k_factors: Any) -> list[list[tuple[float, float, float, float]]]:
    """Validate branches into lists of (length, diameter, roughness, K) per segment."""
    if isinstance(branch_segments, (str, bytes, Mapping)) or not isinstance(branch_segments, Sequence):
        raise ValueError("branch_segments must be a sequence of branches")
    if not branch_segments:
        raise ValueError("branch_segments must hold at least one branch")
    if isinstance(k_factors, (str, bytes, Mapping)) or not isinstance(k_factors, Sequence):
        raise ValueError("k_factors must be a sequence with one entry per branch")
    if len(k_factors) != len(branch_segments):
        raise ValueError(f"k_factors has {len(k_factors)} entries for {len(branch_segments)} branches")
    out = []
    for i, (segs, ks) in enumerate(zip(branch_segments, k_factors)):
        if isinstance(segs, (str, bytes, Mapping)) or not isinstance(segs, Sequence) or not segs:
            raise ValueError(f"branch {i} must be a non-empty sequence of segments")
        if isinstance(ks, Sequence) and not isinstance(ks, (str, bytes)):
            if len(ks) != len(segs):
                raise ValueError(f"branch {i}: {len(ks)} K values for {len(segs)} segments")
            kk = [_nonnegative(f"k_factors[{i}][{j}]", k) for j, k in enumerate(ks)]
        else:
            kk = [_nonnegative(f"k_factors[{i}]", ks)] + [0.0] * (len(segs) - 1)
        branch = []
        for j, (s, k) in enumerate(zip(segs, kk)):
            if not isinstance(s, Mapping):
                raise ValueError(f"branch {i} segment {j} must be a mapping")
            d = _positive(f"branch {i} segment {j} diameter_m", s.get("diameter_m"))
            rough = _nonnegative(f"branch {i} segment {j} roughness_m", s.get("roughness_m"))
            if rough / d >= 0.1:
                raise ValueError(f"branch {i} segment {j}: roughness / diameter must be below 0.1")
            branch.append((_positive(f"branch {i} segment {j} length_m", s.get("length_m")),
                           d, rough, k))
        out.append(branch)
    return out


def _segment_state(q: float, seg: tuple[float, float, float, float], rho: float, mu: float):
    length, d, rough, k = seg
    area = math.pi * d * d / 4.0
    if area == 0 or not math.isfinite(area):
        raise ValueError("diameter_m gives an unrepresentable pipe area")
    v = q / area
    re = rho * v * d / mu
    f = colebrook_white_friction_factor(re, rough / d)
    drop = (f * length / d + k) * rho * v * v / 2.0
    if not math.isfinite(drop) or drop <= 0:
        raise ValueError("segment pressure drop is out of range")
    return v, re, f, drop


def _regime(re: float) -> str:
    return ("laminar" if re < LAMINAR_LIMIT_RE else
            "transitional" if re < TURBULENT_LIMIT_RE else "turbulent")


def _branch_dp(q: float, branch, rho: float, mu: float) -> float:
    if q <= 0:
        return 0.0
    return math.fsum(_segment_state(q, s, rho, mu)[3] for s in branch)


def _bisect(fun, target: float, lo: float, hi: float) -> float:
    """x in [lo, hi] with fun(x) = target for a non-decreasing fun (expands hi)."""
    for _ in range(200):
        if fun(hi) >= target:
            break
        hi *= 2.0
    else:
        raise ValueError("no flow found for the stated pressure drop")
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if mid in (lo, hi):
            break
        if fun(mid) < target:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


def _split(total_q: float, branches, rho: float, mu: float) -> tuple[list[float], float]:
    if len(branches) == 1:
        return [total_q], _branch_dp(total_q, branches[0], rho, mu)

    def flow_at(dp: float) -> list[float]:
        return [_bisect(lambda q, b=b: _branch_dp(q, b, rho, mu), dp, 0.0, total_q) for b in branches]

    dp_hi = max(_branch_dp(total_q, b, rho, mu) for b in branches)
    dp = _bisect(lambda p: math.fsum(flow_at(p)), total_q, 0.0, dp_hi)
    flows = flow_at(dp)
    scale = total_q / math.fsum(flows)  # close the last rounding so the flows sum to the total
    flows = [q * scale for q in flows]
    # At Re 2300 the final flows can all land on the other side of the jump.
    drops = [_branch_dp(q, b, rho, mu) for q, b in zip(flows, branches)]
    if min(drops) == max(drops):
        dp = drops[0]
    return flows, dp


def _split_residual(flows: list[float], dp: float, branches, rho: float, mu: float) -> tuple[float, bool]:
    """Largest branch drop residual (Pa) of a split and whether it is within SPLIT_REL_TOL of dp."""
    if len(branches) == 1:
        return 0.0, True
    residual = max(abs(_branch_dp(qi, b, rho, mu) - dp) for qi, b in zip(flows, branches))
    limit = SPLIT_REL_TOL * dp
    return residual, residual <= limit or math.isclose(residual, limit, rel_tol=1e-9)


def _pressure_matches(residual_kpa: float, reference_kpa: float) -> bool:
    limit = SPLIT_REL_TOL * reference_kpa
    return residual_kpa <= limit or math.isclose(residual_kpa, limit, rel_tol=1e-9)


def _rated_losses(losses: Any) -> list[dict[str, Any]]:
    """Validate rated losses into dicts of name, pressure drop (kPa), rated flow (L/min), source."""
    if isinstance(losses, (str, bytes, Mapping)) or not isinstance(losses, Sequence):
        raise ValueError("rated_losses must be a sequence of mappings")
    out = []
    for i, x in enumerate(losses):
        if not isinstance(x, Mapping):
            raise ValueError(f"rated_losses[{i}] must be a mapping")
        name, source = x.get("name"), x.get("source")
        if not isinstance(name, str) or not name.strip():
            raise ValueError(f"rated_losses[{i}] needs a non-empty name")
        if not isinstance(source, str) or not source.strip():
            raise ValueError(f"rated_losses[{i}] needs a non-empty source")
        out.append({"name": name, "source": source,
                    "rated_pressure_drop_kpa": _nonnegative(f"rated_losses[{i}] pressure_drop_kpa",
                                                            x.get("pressure_drop_kpa")),
                    "rated_flow_lpm": _positive(f"rated_losses[{i}] rated_flow_lpm",
                                                x.get("rated_flow_lpm"))})
    return out


def _series_dp(q: float, series, rated, rho: float, mu: float) -> float:
    """Pressure drop (Pa) of the series segments and rated losses at total flow q (m3/s)."""
    if q <= 0:
        return 0.0
    q_lpm = q * 60000.0
    pipe = _branch_dp(q, series, rho, mu) if series else 0.0
    return math.fsum([pipe] + [x["rated_pressure_drop_kpa"] * 1000.0 * (q_lpm / x["rated_flow_lpm"]) ** 2
                               for x in rated])


def _pump_curve(curve: Any) -> list[tuple[float, float]]:
    if isinstance(curve, (str, bytes, Mapping)) or not isinstance(curve, Sequence) or len(curve) < 2:
        raise ValueError("pump_curve must hold at least two (flow_lpm, pressure_kpa) points")
    pts = []
    for i, p in enumerate(curve):
        if not isinstance(p, Sequence) or isinstance(p, (str, bytes)) or len(p) != 2:
            raise ValueError(f"pump_curve[{i}] must be a (flow_lpm, pressure_kpa) pair")
        pts.append((_nonnegative(f"pump_curve[{i}] flow_lpm", p[0]),
                    _nonnegative(f"pump_curve[{i}] pressure_kpa", p[1])))
    pts.sort()
    if any(b[0] <= a[0] for a, b in zip(pts, pts[1:])):
        raise ValueError("pump_curve flows must be distinct")
    if any(b[1] > a[1] for a, b in zip(pts, pts[1:])):
        raise ValueError("pump_curve pressure must not rise with flow")
    return pts


def _interp(pts: list[tuple[float, float]], x: float) -> float:
    for (x0, y0), (x1, y1) in zip(pts, pts[1:]):
        if x0 <= x <= x1:
            return y0 + (x - x0) / (x1 - x0) * (y1 - y0)
    raise ValueError("flow outside the pump curve")


def liquid_cooling_loop_screen(
    it_load_kw: float,
    coolant: str | Mapping[str, Any],
    supply_temp_c: float,
    target_dt_c: float,
    branch_segments: Sequence[Sequence[Mapping[str, float]]],
    k_factors: Sequence[float | Sequence[float]],
    coldplate_thermal_resistance_c_per_w: float | None = None,
    pump_curve: Sequence[tuple[float, float]] | None = None,
    *,
    chip_power_w: float | None = None,
    junction_limit_c: float | None = None,
    facility_supply_temp_c: float | None = None,
    series_segments: Sequence[Mapping[str, float]] | None = None,
    series_k_factors: float | Sequence[float] = 0.0,
    rated_losses: Sequence[Mapping[str, Any]] | None = None,
) -> dict[str, Any]:
    """Screen a direct-to-chip technology cooling loop (see the module docstring).

    Args:
        it_load_kw: Heat carried by the loop, kW.
        coolant: ``"water"`` (NIST), ``"pg25"`` or ``"pg50"`` (propylene glycol
            in water, 25 % or 50 % by mass, supply and return 15 to 60 degC),
            or a mapping with ``density_kg_m3``,
            ``cp_j_kgk``, ``dynamic_viscosity_pa_s`` and ``source``.
        supply_temp_c: Loop (TCS) supply temperature, degC.
        target_dt_c: Loop temperature rise, K.
        branch_segments: Parallel branches, each a sequence of segments with
            ``length_m``, ``diameter_m`` (internal) and ``roughness_m``.
        k_factors: Per branch, the sum of minor-loss K at the first segment's
            velocity, or one K per segment.
        coldplate_thermal_resistance_c_per_w: Junction to local coolant, K/W.
        pump_curve: (flow L/min, pressure kPa) points of the loop pump.
        chip_power_w: Power of the hottest chip on one cold plate, W.
        junction_limit_c: Allowed junction temperature, degC.
        facility_supply_temp_c: Facility water supply to the CDU, degC.
        series_segments: Segments in series with the branches that carry the
            total flow (supply and return headers, CDU piping), each with
            ``length_m``, ``diameter_m`` and ``roughness_m``.
        series_k_factors: Minor-loss K of the series segments, as one entry of
            ``k_factors``; only with ``series_segments``.
        rated_losses: Component losses in series (CDU, quick disconnects), each
            a mapping with ``name``, ``pressure_drop_kpa`` at ``rated_flow_lpm``
            and ``source``; scaled with the square of the flow.
    """
    load_w = _positive("it_load_kw", it_load_kw) * 1000.0
    t_sup = _real("supply_temp_c", supply_temp_c)
    dt = _positive("target_dt_c", target_dt_c)
    t_ret = t_sup + dt
    if isinstance(coolant, str) and coolant.strip().lower() == "water":
        # Both endpoints must lie within the NIST liquid-water table.
        water_properties(t_sup)
        water_properties(t_ret)
    props = _coolant(coolant, t_sup, dt)
    rho, cp, mu = props["density_kg_m3"], props["cp_j_kgk"], props["dynamic_viscosity_pa_s"]
    branches = _branches(branch_segments, k_factors)
    pts = None if pump_curve is None else _pump_curve(pump_curve)
    r_cp = (None if coldplate_thermal_resistance_c_per_w is None
            else _positive("coldplate_thermal_resistance_c_per_w", coldplate_thermal_resistance_c_per_w))
    p_chip = None if chip_power_w is None else _positive("chip_power_w", chip_power_w)
    t_lim = None if junction_limit_c is None else _real("junction_limit_c", junction_limit_c)
    t_fac = None if facility_supply_temp_c is None else _real("facility_supply_temp_c", facility_supply_temp_c)
    if series_segments is None:
        if not (isinstance(series_k_factors, (int, float)) and not isinstance(series_k_factors, bool)
                and series_k_factors == 0):
            raise ValueError("series_k_factors needs series_segments")
        series = []
    else:
        series = _branches([series_segments], [series_k_factors])[0]
    rated = [] if rated_losses is None else _rated_losses(rated_losses)
    has_series = series_segments is not None or rated_losses is not None

    flow = coolant_flow(load_w, t_sup, t_ret, cp, rho)
    q = flow.volume_flow_m3_s
    if q <= 0:
        raise ValueError("it_load_kw gives an unrepresentable volume flow")
    flows, dp = _split(q, branches, rho, mu)
    dp_series = _series_dp(q, series, rated, rho, mu)
    flags: list[str] = []
    assumptions: list[str] = []
    if "propylene_glycol_mass_fraction" in props:
        assumptions.append(
            "Aqueous propylene glycol by mass assumed, with no additive correction. "
            "Screening range assumed 15 to 60 degC. Properties held at the mean loop temperature."
        )
        if t_fac is None:
            assumptions.append("Loop supply assumed as a proxy for facility water temperature "
                               "for the W class. Glycol compatibility is not established.")
    if not has_series:
        not_established: list[str] = [
            "header, CDU and quick-disconnect pressure losses (not modelled)",
        ]
    else:
        not_established = []
        if series_segments is None:
            not_established.append("header and CDU piping losses (no series_segments given)")
        if rated_losses is None or not rated:
            not_established.append("CDU and quick-disconnect losses (no rated_losses given)")
        if rated:
            assumptions.append("rated losses scale with the square of the flow, "
                               "dp = dp_rated (Q / Q_rated)^2 (fixed hydraulic resistance)")
    branch_rows = []
    for i, (qi, b) in enumerate(zip(flows, branches)):
        segs = []
        for j, s in enumerate(b):
            v, re, f, dps = _segment_state(qi, s, rho, mu)
            regime = _regime(re)
            if regime == "transitional":
                flags.append(f"branch {i} segment {j}: transitional flow (Re = {re:.0f}); "
                             "Colebrook value used, friction not established")
            segs.append({"velocity_m_s": v, "reynolds": re, "friction_factor": f,
                         "regime": regime, "pressure_drop_kpa": dps / 1000.0})
        branch_rows.append({"flow_lpm": qi * 60000.0, "flow_gpm": qi / US_GALLON_M3 * 60.0,
                            "flow_fraction": qi / q,
                            "pressure_drop_kpa": _branch_dp(qi, b, rho, mu) / 1000.0,
                            "segments": segs})
    series_rows = []
    for j, s in enumerate(series):
        v, re, f, dps = _segment_state(q, s, rho, mu)
        regime = _regime(re)
        if regime == "transitional":
            flags.append(f"series segment {j}: transitional flow (Re = {re:.0f}); "
                         "Colebrook value used, friction not established")
        series_rows.append({"velocity_m_s": v, "reynolds": re, "friction_factor": f,
                            "regime": regime, "pressure_drop_kpa": dps / 1000.0})
    if len(branches) > 1:
        fr = [r["flow_fraction"] for r in branch_rows]
        imbalance = max(fr) / min(fr)
        residual_kpa = max(abs(r["pressure_drop_kpa"] - dp / 1000.0) for r in branch_rows)
    else:
        imbalance = 1.0
        residual_kpa = 0.0
    split_ok = _pressure_matches(residual_kpa, dp / 1000.0)
    if not split_ok:
        drops = ", ".join(f"{r['pressure_drop_kpa']:.6f}" for r in branch_rows)
        flags.append(f"parallel split has no equal-drop solution: branch drops {drops} kPa "
                     "(a branch sits on the Re 2300 friction jump)")
        not_established.append("parallel split and loop pressure drop (branch drops differ at "
                               "the Re 2300 laminar/turbulent friction jump)")

    pump = None
    if pts is None:
        not_established.append("pump operating point (no pump_curve given)")
    elif not split_ok:
        not_established.append("pump duty comparison (parallel split not established at required flow)")
    else:
        def system_kpa(q_lpm: float) -> float:
            qq = q_lpm / 60000.0
            return (0.0 if qq <= 0 else
                    (_split(qq, branches, rho, mu)[1] + _series_dp(qq, series, rated, rho, mu)) / 1000.0)

        def gap(q_lpm: float) -> float:
            return _interp(pts, q_lpm) - system_kpa(q_lpm)

        def pump_residual(q_lpm: float) -> tuple[float, bool]:
            p = _interp(pts, q_lpm)
            res = abs(p - system_kpa(q_lpm))
            lim = SPLIT_REL_TOL * p
            return res, res <= lim or math.isclose(res, lim, rel_tol=1e-9)

        lo, hi = pts[0][0], pts[-1][0]
        if gap(lo) < 0 or gap(hi) > 0:
            flags.append("pump curve does not cross the system curve inside its flow range")
            not_established.append("pump operating point (curves do not cross in the given range)")
        else:
            for _ in range(200):
                mid = 0.5 * (lo + hi)
                if mid in (lo, hi):
                    break
                if gap(mid) > 0:
                    lo = mid
                else:
                    hi = mid
            # Both final bracket ends are candidates: an exact crossing on the Re 2300
            # jump lies at one end, and the bisection midpoint can round to the other.
            ends = sorted({lo, hi}, key=lambda x: pump_residual(x)[0])
            q_op = next((x for x in ends if pump_residual(x)[1]), 0.5 * (lo + hi))
            need = flow.volume_flow_lpm
            p_op = _interp(pts, q_op)
            residual_kpa_op, pressure_ok = pump_residual(q_op)
            qq_op = q_op / 60000.0
            split_res_op, split_ok_op = (_split_residual(*_split(qq_op, branches, rho, mu), branches, rho, mu)
                                         if qq_op > 0 else (0.0, True))
            if pressure_ok and not split_ok_op:
                flags.append(f"parallel split has no equal-drop solution at the pump flow {q_op:.3f} L/min: "
                             f"branch drop residual {split_res_op / 1000.0:.6f} kPa (a branch sits on "
                             "the Re 2300 friction jump); pump point not established")
                not_established.append("pump operating point (the parallel split at the pump flow has no "
                                       "equal-drop solution at the Re 2300 laminar/turbulent friction jump)")
            elif pressure_ok:
                pump = {"flow_lpm": q_op, "flow_gpm": q_op / 60000.0 / US_GALLON_M3 * 60.0,
                        "pressure_kpa": p_op, "residual_kpa": residual_kpa_op,
                        "required_flow_lpm": need,
                        "flow_margin_pct": (q_op - need) / need * 100.0,
                        "meets_required_flow": q_op >= need}
                if q_op < need:
                    flags.append(f"pump delivers {q_op:.1f} L/min against {need:.1f} L/min required")
            else:
                flags.append(f"pump curve and system curve do not meet: at {q_op:.3f} L/min the pump "
                             f"gives {p_op:.6f} kPa and the system needs {system_kpa(lo):.6f} to "
                             f"{system_kpa(hi):.6f} kPa either side (a segment sits on the Re 2300 "
                             "friction jump)")
                not_established.append("pump operating point (the system curve jumps across the pump "
                                       "curve at the Re 2300 laminar/turbulent friction jump)")

    t_j = headroom = None
    if len(branches) > 1 and r_cp is not None and p_chip is not None:
        flags.append("mixed return temperature cannot establish parallel branch junction headroom")
        not_established.append("junction temperature and headroom (missing branch heat loads)")
    elif r_cp is not None and p_chip is not None:
        t_j = t_ret + r_cp * p_chip
        if t_lim is not None:
            # A junction within rel_tol 1e-9 of the limit is on it (#9868),
            # as the split residual check treats its limit.
            on_limit = math.isclose(t_j, t_lim, rel_tol=1e-9)
            headroom = 0.0 if on_limit else t_lim - t_j
            if headroom < 0:
                flags.append(f"junction {t_j:.1f} degC exceeds the {t_lim:.1f} degC limit")
        else:
            not_established.append("junction headroom (no junction_limit_c given)")
    else:
        not_established.append(
            "junction temperature (needs coldplate_thermal_resistance_c_per_w and chip_power_w)")
    approach = None
    if t_fac is None:
        not_established.append("CDU approach temperature (no facility_supply_temp_c given)")
    else:
        approach = t_sup - t_fac
        if approach <= 0:
            flags.append("loop supply is not above the facility supply: no CDU approach")
    class_t, basis = (t_fac, "facility_supply_temp_c") if t_fac is not None else (t_sup, "supply_temp_c")

    hydraulics = {"loop_pressure_drop_kpa": (dp + dp_series) / 1000.0 if split_ok else None,
                  "branches": branch_rows, "flow_imbalance_ratio": imbalance,
                  "split_established": split_ok, "split_max_residual_kpa": residual_kpa}
    if has_series:
        q_lpm = flow.volume_flow_lpm
        hydraulics["branch_pressure_drop_kpa"] = dp / 1000.0 if split_ok else None
        hydraulics["series_pressure_drop_kpa"] = (_branch_dp(q, series, rho, mu) / 1000.0
                                                  if series else 0.0)
        hydraulics["series_segments"] = series_rows
        hydraulics["rated_losses"] = [
            {**x, "pressure_drop_kpa": x["rated_pressure_drop_kpa"] * (q_lpm / x["rated_flow_lpm"]) ** 2}
            for x in rated]
    result = {
        "inputs": {"it_load_kw": load_w / 1000.0, "supply_temp_c": t_sup, "target_dt_c": dt,
                   "branches": len(branches)},
        "coolant": props,
        "flow": {"mass_flow_kg_s": flow.mass_flow_kg_s, "total_lpm": flow.volume_flow_lpm,
                 "total_gpm": q / US_GALLON_M3 * 60.0},
        "hydraulics": hydraulics,
        "pump": pump,
        "temperatures": {"supply_temp_c": t_sup, "return_temp_c": t_ret,
                         "approach_temp_k": approach, "junction_temp_c": t_j,
                         "junction_headroom_k": headroom},
        "ashrae": {"class": ashrae_liquid_class(class_t), "temperature_c": class_t,
                   "temperature_basis": basis, "source": ASHRAE_SOURCE},
        "flags": flags,
        "not_established": not_established,
        "review": [],
        "notice": NOTICE,
        "references": [props["source"],
                       "Colebrook (1939), J. Inst. Civ. Eng. 11, 133-156: Colebrook-White friction",
                       "Darcy-Weisbach with minor losses; K values are caller supplied",
                       ASHRAE_SOURCE],
    }
    if assumptions or has_series:
        result["assumptions"] = assumptions
    if has_series:
        result["references"] += [f"{x['name']}: {x['source']}" for x in rated]
    return result
