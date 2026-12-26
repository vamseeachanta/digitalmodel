"""cathodic_protection_anode_design: independent cases. DNV-RP-B401 (2010) Sec. 7 galvanic anode sizing, Tables 10-6 to 10-8."""

import math

TOOL = "cathodic_protection_anode_design"
FUNCTION = "digitalmodel.cathodic_protection.anode_sizing.design_cp_system"
UNITS_AND_DEFAULTS = [
    "surface_area_m2: tool m2 (0.1 to 1e6), function AnodeSizingInput.surface_area_m2 m2 (> 0) - agree",
    "current densities: tool mA/m2, all three required; function mA/m2, current_density_mA_m2 is the mean and the initial and "
    "final densities default to it when omitted - agree in unit; the tool has no default",
    "coating breakdown factors: tool dimensionless, initial 0 to 1, mean and final above 0 to 1; function coating_breakdown_factor "
    "(mean) 0 to 1, initial and final default to the mean - agree in unit; the tool has no default",
    "design_life_years: tool years (1 to 100), function years (> 0) - agree",
    "seawater_resistivity_ohm_m: tool ohm m, required (0.1 to 1.0); function resistivity_ohm_m ohm m with default 0.30 - agree in unit; "
    "the tool states no default",
    "anode_type: tool stand_off or flush_mount; function also bracelet, default stand_off - the tool covers two of three types",
    "anode_net_mass_kg and anode_length_m: tool kg and m, function kg and m - agree",
    "anode radius: tool anode_equivalent_radius_m for stand-off only (m); function anode_radius_m (m) required for every type, the "
    "half-width of a flush anode when no width is given - the adapter passes width / 2 for flush anodes",
    "anode_utilisation_factor: tool required, 0.5 to 0.9 and refused above the Table 10-8 value of the shape (0.90 / 0.85 stand-off, "
    "0.85 / 0.80 flush); function utilization_factor optional, default the Table 10-8 value of the fresh shape, any override in (0, 1] "
    "accepted - the tool is stricter",
    "capacity 2000 Ah/kg and driving voltage 0.25 V: tool fixed (a user may supply others in code_values); function defaults "
    "anode_capacity_Ah_kg and driving_voltage_V from b401_tables, the same values - agree",
    "alloy density 2750 kg/m3 for the depleted geometry: tool fixed; function anode_density_kg_m3 default 2750 - agree; the tool also "
    "refuses a net mass above 2800 kg/m3 x the anode volume, where the function only warns (stand-off)",
    "insert volume: tool neglects it; function anode_insert_volume_m3 default 0 - agree",
    "depleted long flush anode shorter than 4 x its final width: the tool refuses; the function silently uses the short flush "
    "formula on L x width - the tool is stricter",
    "b401_edition: tool required 2005/2010/2017/2021; function edition default 2021 (warns when omitted) - the constants used are the "
    "same in every edition in both",
    "rounding: tool total mass 2 decimals, function 3 decimals; both currents 4, resistances 6 decimals - tolerances allow for it",
    "not modelled in either: the 1.3 factor of Table 10-7 note 1 for a stand-off distance of 0.15 to 0.30 m",
]

CAPACITY = 2000.0  # Ah/kg, Al-based anode in seawater, Table 10-6
E_STEEL, E_ANODE = -0.80, -1.05  # V vs Ag/AgCl/seawater, Sec. 5.4 / 7.8.2 and Table 10-6
DRIVE = E_STEEL - E_ANODE  # 0.25 V, Eq. (3)
HOURS = 8760.0  # Eq. (2)
RHO_ALLOY = 2750.0  # kg/m3, the tool's stated Al-Zn-In density (B401 tabulates none)

FIELDS = (
    "number_of_anodes",
    "governing_case",
    "number_of_anodes_by_case.mass",
    "number_of_anodes_by_case.initial_current",
    "number_of_anodes_by_case.final_current",
    "required_total_net_anode_mass_kg",
    "installed_net_anode_mass_kg",
    "current_demand_a.initial",
    "current_demand_a.mean",
    "current_demand_a.final",
    "one_anode.initial_resistance_ohm",
    "one_anode.initial_current_output_a",
    "one_anode.final_resistance_ohm",
    "one_anode.final_current_output_a",
    "anode_capacity_ah_per_kg",
    "design_driving_voltage_v",
)
DIRECT_FIELDS = set(FIELDS) - {"installed_net_anode_mass_kg", "anode_capacity_ah_per_kg"}
UNITS = {
    "number_of_anodes": "-",
    "governing_case": "-",
    "number_of_anodes_by_case.mass": "-",
    "number_of_anodes_by_case.initial_current": "-",
    "number_of_anodes_by_case.final_current": "-",
    "required_total_net_anode_mass_kg": "kg",
    "installed_net_anode_mass_kg": "kg",
    "current_demand_a.initial": "A",
    "current_demand_a.mean": "A",
    "current_demand_a.final": "A",
    "one_anode.initial_resistance_ohm": "ohm",
    "one_anode.initial_current_output_a": "A",
    "one_anode.final_resistance_ohm": "ohm",
    "one_anode.final_current_output_a": "A",
    "anode_capacity_ah_per_kg": "Ah/kg",
    "design_driving_voltage_v": "V",
}
# Counts exact; reported values are rounded by the tool (mass 2, currents 4, resistances 6 decimals).
FIELD_TOL = {
    "required_total_net_anode_mass_kg": {"abs": 0.0051},
    "installed_net_anode_mass_kg": {"rel": 1e-12},
    "current_demand_a.initial": {"abs": 5.1e-5},
    "current_demand_a.mean": {"abs": 5.1e-5},
    "current_demand_a.final": {"abs": 5.1e-5},
    "one_anode.initial_resistance_ohm": {"abs": 5.1e-7},
    "one_anode.initial_current_output_a": {"abs": 5.1e-5},
    "one_anode.final_resistance_ohm": {"abs": 5.1e-7},
    "one_anode.final_current_output_a": {"abs": 5.1e-5},
    "anode_capacity_ah_per_kg": {"rel": 1e-12},
    "design_driving_voltage_v": {"rel": 1e-12},
}
DEFAULT_TOL = {"rel": 0.0, "abs": 0.0}

METHOD = (
    "closed form: DNV-RP-B401 (October 2010, amended April 2011) Sec. 7.4 Eq. (1) Ic = Ac ic fc, 7.7 Eq. (2) "
    "Ma = Icm tf 8760 / (u eps), 7.8 Eq. (3) Ia = (Ec - Ea) / Ra with Ec -0.80 V, Eqs. (5)-(7) for N, 7.9.3-7.9.6 depleted "
    "geometry (maf = ma (1 - u), 0.9 L), Table 10-6 (Al seawater 2,000 Ah/kg, -1.05 V), Table 10-7 resistance, Table 10-8 "
    "utilisation; 2,000 Ah/kg, -1.05 V and -0.80 V also in NORSOK M-503 rev. 2 (1997) 4.1 and Table 5.4"
)
DWIGHT = "; long slender stand-off Ra also as H.B. Dwight's equation in US Army PWTB 420-49-37, Eq. 1 (0.25 V driving voltage)"


def slender(rho, length, r):
    """Table 10-7 stand-off: long (L >= 4r) rho/(2 pi L)(ln(4L/r) - 1), short otherwise."""
    if length >= 4 * r:
        return rho / (2 * math.pi * length) * (math.log(4 * length / r) - 1)
    q = r / (2 * length)
    s = math.sqrt(1 + q * q)
    return rho / (2 * math.pi * length) * (math.log(2 * length / r * (1 + s)) + q - s)


def b401(a):
    """Independent B401 (2010) Sec. 7 design. Tie order mass, initial, final is the tool's stated convention."""
    area, life, u = a["surface_area_m2"], a["design_life_years"], a["anode_utilisation_factor"]
    rho, length, mass = a["seawater_resistivity_ohm_m"], a["anode_length_m"], a["anode_net_mass_kg"]
    demand = {
        ph: area * a[f"{ph}_current_density_ma_m2"] / 1000 * a[f"{ph}_coating_breakdown_factor"]
        for ph in ("initial", "mean", "final")
    }
    total = demand["mean"] * life * HOURS / (CAPACITY * u)
    final_volume = mass * (1 - u) / RHO_ALLOY  # 7.9.3, insert neglected
    final_length = 0.9 * length  # 7.9.4 / 7.9.5
    if a["anode_type"] == "stand_off":
        r0 = slender(rho, length, a["anode_equivalent_radius_m"])
        r1 = slender(rho, final_length, math.sqrt(final_volume / (math.pi * final_length)))
    else:
        w, t = a["anode_width_m"], a["anode_thickness_m"]
        if length >= 4 * w and length >= 4 * t:  # long flush, Ra = rho / (2 S), S = (L + W) / 2
            r0 = rho / (length + w)
            radius = math.sqrt(2 * final_volume / (math.pi * final_length))  # semi-cylinder, width 2 r
            r1 = rho / (final_length + 2 * radius)
        else:  # short flush 0.315 rho / sqrt(A): fresh face + sides, final = footprint (7.9.6)
            r0 = 0.315 * rho / math.sqrt(length * w + 2 * (length + w) * t)
            r1 = 0.315 * rho / math.sqrt(length * w)
    out0, out1 = DRIVE / r0, DRIVE / r1
    n = {
        "mass": math.ceil(total / mass),
        "initial_current": math.ceil(demand["initial"] / out0),
        "final_current": math.ceil(demand["final"] / out1),
    }
    count = max(1, *n.values())
    governing = next(k for k in ("mass", "initial_current", "final_current") if n[k] == max(n.values()))
    return {
        "number_of_anodes": count,
        "governing_case": {"initial_current": "initial", "final_current": "final"}.get(governing, governing),
        "number_of_anodes_by_case.mass": n["mass"],
        "number_of_anodes_by_case.initial_current": n["initial_current"],
        "number_of_anodes_by_case.final_current": n["final_current"],
        "required_total_net_anode_mass_kg": total,
        "installed_net_anode_mass_kg": count * mass,
        "current_demand_a.initial": demand["initial"],
        "current_demand_a.mean": demand["mean"],
        "current_demand_a.final": demand["final"],
        "one_anode.initial_resistance_ohm": r0,
        "one_anode.initial_current_output_a": out0,
        "one_anode.final_resistance_ohm": r1,
        "one_anode.final_current_output_a": out1,
        "anode_capacity_ah_per_kg": CAPACITY,
        "design_driving_voltage_v": DRIVE,
    }


def args(edition, area, dens, factors, life, rho, kind, mass, length, u, radius=None, width=None, thickness=None,
         component="structure"):
    a = dict(
        component=component,
        b401_edition=edition,
        surface_area_m2=area,
        initial_current_density_ma_m2=dens[0],
        mean_current_density_ma_m2=dens[1],
        final_current_density_ma_m2=dens[2],
        initial_coating_breakdown_factor=factors[0],
        mean_coating_breakdown_factor=factors[1],
        final_coating_breakdown_factor=factors[2],
        design_life_years=life,
        seawater_resistivity_ohm_m=rho,
        anode_type=kind,
        anode_net_mass_kg=mass,
        anode_length_m=length,
        anode_utilisation_factor=u,
    )
    if radius is not None:
        a["anode_equivalent_radius_m"] = radius
    if width is not None:
        a["anode_width_m"] = width
        a["anode_thickness_m"] = thickness
    return a


def case(case_id, kind, a, note, status="confirmed", source=METHOD + DWIGHT, **extra):
    return dict(
        id=case_id, kind=kind, args=a, expected=b401(a), tol=DEFAULT_TOL, field_tol=FIELD_TOL, units=UNITS,
        source=source, status=status, note=note, **extra,
    )


# The tool's own example (bare structure, 2010 basis).
EXAMPLE = args("2010", 8000, (200, 100, 130), (1, 1, 1), 25, 0.3, "stand_off", 200, 2, 0.9, radius=0.1076)
COATED = args("2005", 5000, (150, 70, 90), (0.02, 0.05, 0.08), 25, 0.3, "stand_off", 150, 1.5, 0.9, radius=0.12)
EXACT = args("2010", 1000, (150, 100, 100), (1, 1, 1), 20, 0.3, "stand_off", 146, 1.5, 0.75, radius=0.12)
EQUAL_4R = args("2010", 2000, (180, 90, 120), (1, 1, 1), 20, 0.25, "stand_off", 250, 0.8, 0.90, radius=0.2)
BELOW_4R = dict(EQUAL_4R, anode_length_m=0.79, anode_utilisation_factor=0.85)
SHORT = args("2010", 300, (220, 110, 140), (1, 1, 1), 15, 0.3, "stand_off", 120, 0.4, 0.85, radius=0.2)
LONG_FLUSH = args("2017", 600, (200, 100, 130), (0.1, 0.3, 0.6), 30, 0.3, "flush_mount", 75, 1.2, 0.85,
                  width=0.25, thickness=0.1)
SHORT_FLUSH = args("2021", 2.5, (200, 100, 130), (1, 1, 1), 20, 0.3, "flush_mount", 35, 0.6, 0.80,
                   width=0.3, thickness=0.08, component="flange")
COATED_NEW = args("2021", 3000, (200, 100, 130), (0, 0.04, 0.09), 25, 0.25, "stand_off", 100, 1.2, 0.9, radius=0.1)
FLUSH_DEPLETED = args("2010", 50, (200, 100, 130), (1, 1, 1), 10, 0.3, "flush_mount", 19, 0.5, 0.5,
                      width=0.12, thickness=0.12)
INTS = args("2010", 1000, (200, 100, 130), (1, 1, 1), 20, 1, "stand_off", 200, 2, 0.9, radius=0.1076)

CASES = [
    case(
        "typical_tool_example_bare_structure", "typical", EXAMPLE,
        "Bare structure, A 8000 m2, i 200/100/130 mA/m2, f 1. Ic = 1600 / 800 / 1040 A. Ma = 800 x 25 x 8760 / (2000 x 0.9) "
        "= 97,333.33 kg, 97,333.33 / 200 = 486.67 -> 487. Ra = 0.3 / (2 pi 2) (ln(8 / 0.1076) - 1) = 0.0238732 x 3.30875 "
        "= 0.078991 ohm, Ia = 0.25 / 0.078991 = 3.1649 A, 1600 / 3.1649 = 505.5 -> 506. Depleted: Vf = 200 x 0.1 / 2750 "
        "= 0.0072727 m3, Lf 1.8 m, rf = sqrt(Vf / (pi 1.8)) = 0.035862 m, Raf = 0.3 / (2 pi 1.8) (ln(7.2 / 0.035862) - 1) "
        "= 0.114118 ohm, Iaf 2.1907 A, 1040 / 2.1907 = 474.7 -> 475. N = 506, initial governs; installed 101,200 kg.",
    ),
    case(
        "typical_coated_structure_mass_governs", "typical", COATED,
        "Coated, f 0.02/0.05/0.08: Ic = 5000 x 0.150 x 0.02 = 15 A, 5000 x 0.070 x 0.05 = 17.5 A, 5000 x 0.090 x 0.08 = 36 A. "
        "Ma = 17.5 x 25 x 8760 / 1800 = 2129.17 kg, / 150 = 14.19 -> 15. Ra = 0.3 / (2 pi 1.5) (ln(50) - 1) = 0.031831 x 2.91202 "
        "= 0.092693 ohm, Ia 2.6971 A -> 6. rf = sqrt(150 x 0.1 / 2750 / (pi 1.35)) = 0.035862 m, Raf = 0.035368 x (ln(5.4 / 0.035862) "
        "- 1) = 0.0353678 x 4.01447 = 0.141983 ohm, Iaf 1.7608 A, 36 / 1.7608 = 20.45 -> 21. N = 21, final governs (2005 edition, same constants). "
        "The id is kept because the capture is keyed by it; the counts are 15 by mass, 6 initial and 21 final.",
    ),
    case(
        "limit_mass_count_exact_integer", "limit", EXACT,
        "Decision boundary of ceil(Ma / ma): Ma = 100 x 20 x 8760 / (2000 x 0.75) = 11,680 kg exactly and 11,680 / 146 = 80 exactly, "
        "so 80 anodes, not 81. Initial: Ra = 0.092693 ohm (L 1.5, r 0.12), Ia 2.6971 A, 150 / 2.6971 = 55.6 -> 56. Final: rf = "
        "sqrt(146 x 0.25 / 2750 / (pi 1.35)) = 0.055943 m, Raf = 0.035368 x (ln(5.4 / 0.055943) - 1) = 0.126257 ohm, Iaf 1.9801 A, "
        "100 / 1.9801 = 50.5 -> 51. N = 80, mass governs.",
    ),
    case(
        "limit_length_equals_4r_long_formula", "limit", EQUAL_4R,
        "L = 0.8 m = 4 r (r 0.2 m): Table 10-7 long slender applies at equality and Table 10-8 allows u = 0.90. "
        "Ra = 0.25 / (2 pi 0.8) (ln 16 - 1) = 0.0497359 x 1.772589 = 0.088161 ohm (the short formula would give 0.094183). "
        "Ia 2.8357 A, Ici 360 A -> 127; Ma = 180 x 20 x 8760 / 1800 = 17,520 kg, / 250 = 70.08 -> 71; rf = sqrt(25 / 2750 / (pi 0.72)) "
        "= 0.063397 m, Raf = 0.25 / (2 pi 0.72) (ln(2.88 / 0.063397) - 1) = 0.0552621 x 2.81613 = 0.155626 ohm, Iaf 1.6064 A, "
        "240 / 1.6064 = 149.4 -> 150. N = 150, final governs.",
    ),
    case(
        "nonlinear_length_just_below_4r_short_formula", "nonlinear", BELOW_4R,
        "L = 0.79 m < 4 r = 0.8 m: the short slender formula applies, a 7 % step in Ra at L = 4r. q = r / 2L = 0.126582, "
        "s = sqrt(1 + q^2) = 1.007980, Ra = 0.25 / (2 pi 0.79) [ln(7.9 x 2.007980) + q - s] = 0.0503655 x 1.882592 "
        "= 0.094818 ohm, Ia 2.6366 A, 360 / 2.6366 = 136.5 -> 137; u capped at 0.85 for the short shape, Ma = 180 x 20 x 8760 / 1700 "
        "= 18,550.59 kg -> 75. Depleted rf = sqrt(250 x 0.15 / 2750 / (pi 0.711)) = 0.078134 m, Lf 0.711 >= 4 rf: long formula at "
        "end of life, Raf = 0.0559613 x (ln(2.844 / 0.078134) - 1) = 0.145195 ohm, Iaf 1.7218 A, 240 / 1.7218 = 139.4 -> 140. "
        "N = 140, final governs.",
    ),
    case(
        "nonlinear_short_standoff_turns_long_when_depleted", "nonlinear", SHORT,
        "L / r = 2: short slender stand-off. q = 0.25, s = 1.030776, Ra = 0.3 / (2 pi 0.4) [ln(4 x 2.030776) + 0.25 - 1.030776] "
        "= 0.119366 x 1.313934 = 0.156840 ohm, Ia 1.5940 A, Ici 300 x 0.22 = 66 A, 66 / 1.594 = 41.4 -> 42. Depleted Vf = 120 x 0.15 "
        "/ 2750 = 0.0065455 m3, Lf 0.36, rf = 0.076076 m: Lf / rf = 4.73, the long formula, Raf = 0.3 / (2 pi 0.36) (ln(1.44 / 0.076076) "
        "- 1) = 0.132629 x 1.94065 = 0.257390 ohm, Iaf 0.97129 A, Icf 42 A, 42 / 0.97129 = 43.2 -> 44. Ma = 33 x 15 x 8760 / 1700 = 2550.7 kg -> 22. N = 44, final governs.",
        status="assumed",
        source=METHOD + "; the short slender stand-off formula is found only in DNV-RP-B401 (2005 and 2010 editions)",
    ),
    case(
        "typical_long_flush_coated", "typical", LONG_FLUSH,
        "Long flush: L 1.2 >= 4 x 0.25 and 4 x 0.1. Ra = rho / (2 S), S = (1.2 + 0.25) / 2: 0.3 / 1.45 = 0.206897 ohm, Ia 1.2083 A; "
        "Ic = 600 x 0.2 x 0.1 = 12 A -> 10, mean 18 A, final 46.8 A. Ma = 18 x 30 x 8760 / (2000 x 0.85) = 2782.59 kg, / 75 = 37.1 -> 38. "
        "Depleted semi-cylinder: Vf = 75 x 0.15 / 2750 = 0.0040909 m3, Lf 1.08, r = sqrt(2 Vf / (pi 1.08)) = 0.049106 m, width 0.098212, "
        "Raf = 0.3 / (1.08 + 0.098212) = 0.254623 ohm, Iaf 0.98184 A, 46.8 / 0.98184 = 47.7 -> 48. N = 48, final governs "
        "(2017 edition: constants assumed unchanged).",
        status="assumed",
        source=METHOD + "; long flush rho/(2S) found only in DNV-RP-B401; 2017 edition values not checked",
    ),
    case(
        "typical_short_flush_flange", "typical", SHORT_FLUSH,
        "Bare flange pair 2.5 m2: Ic = 0.5 / 0.25 / 0.325 A. Short flush plate (0.6 < 4 x 0.3): fresh exposed area = 0.6 x 0.3 + "
        "2 (0.6 + 0.3) 0.08 = 0.324 m2, Ra = 0.315 x 0.3 / sqrt(0.324) = 0.166020 ohm, Ia 1.5058 A -> 1; final area = footprint "
        "0.18 m2 (7.9.6), Raf = 0.0945 / 0.424264 = 0.222739 ohm, Iaf 1.1224 A -> 1. Ma = 0.25 x 20 x 8760 / 1600 = 27.375 kg, "
        "/ 35 = 0.78 -> 1. N = 1, all three tie at 1: mass reported first (tool convention). 2021 edition: constants assumed unchanged.",
        status="assumed",
        source=METHOD + "; short flush 0.315 rho / sqrt(A) found only in DNV-RP-B401; 2021 edition values not checked",
    ),
    case(
        "unusual_initial_breakdown_zero", "unusual", COATED_NEW,
        "Initial breakdown 0 (schema minimum): Ici = 0 A, so 0 anodes for the initial case. Icm = 3000 x 0.1 x 0.04 = 12 A, "
        "Ma = 12 x 25 x 8760 / 1800 = 1460 kg -> 15; Icf = 3000 x 0.13 x 0.09 = 35.1 A; rf = sqrt(100 x 0.1 / 2750 / (pi 1.08)) = 0.032738 m, "
        "Raf = 0.25 / (2 pi 1.08) (ln(4.32 / 0.032738) - 1) = 0.0368414 x 3.88248 = 0.143036 ohm, Iaf 1.7478 A, 35.1 / 1.7478 = 20.1 "
        "-> 21. Ra = 0.25 / (2 pi 1.2) (ln 48 - 1) = 0.0331573 x 2.87120 = 0.095201 ohm. N = 21, final governs. 2021 edition: constants assumed unchanged.",
        status="assumed",
        source=METHOD + DWIGHT + "; 2021 edition values not checked",
    ),
    dict(
        id="unusual_long_flush_depleted_outside_formula_refused",
        channels=("mcp",),
        schema_only="the tool refuses a depleted shape outside its resistance formula; design_cp_system computes",
        kind="unusual",
        args=FLUSH_DEPLETED,
        expected={"refused": True},
        refusal_match="outside the long flush-mounted resistance formula",
        units={},
        source=METHOD + "; Table 10-7 long flush needs L >= 4 x width, also for the depleted anode (7.9.5)",
        status="confirmed",
        note="Fresh L 0.5 >= 4 x 0.12: long flush. Depleted at u 0.5: Vf = 19 x 0.5 / 2750 = 0.0034545 m3, Lf 0.45 m, "
        "r = sqrt(2 Vf / (pi 0.45)) = 0.069908 m, width 0.13982 m; 4 x width = 0.559 > 0.45, so the long flush formula does not "
        "hold at end of life. The tool must refuse. The function instead evaluates the depleted anode with the short flush formula "
        "on L x width (calculate_anode_resistance falls back when the long-flush ratios fail), so the direct channel has no "
        "expectation (tool limit only).",
    ),
    dict(
        id="unusual_utilisation_above_short_shape_refused",
        channels=("mcp",),
        schema_only="the tool caps utilisation for a short anode shape; design_cp_system takes the value given",
        kind="unusual",
        args=dict(BELOW_4R, anode_utilisation_factor=0.90),
        expected={"refused": True},
        refusal_match="anode_utilisation_factor exceeds 0.85",
        units={},
        source=METHOD + "; Table 10-8: short slender stand-off L < 4r, u = 0.85",
        status="confirmed",
        note="L 0.79 < 4 r 0.8 with u 0.90: above the 0.85 of Table 10-8 for this shape; the tool must refuse. The function "
        "accepts a project override, so the direct channel has no expectation (tool limit only).",
    ),
    dict(
        id="unusual_mass_exceeds_anode_volume_refused",
        channels=("mcp",),
        schema_only="the tool refuses mass above the anode volume; design_cp_system warns (UserWarning) and computes",
        kind="unusual",
        args=dict(EXAMPLE, anode_equivalent_radius_m=0.0538),
        expected={"refused": True},
        refusal_match="anode_net_mass_kg is more aluminium alloy than the anode dimensions hold",
        units={},
        source="closed form: net mass cannot exceed alloy density x anode volume; cylinder pi r^2 L",
        status="confirmed",
        note="Radius 0.0538 m (the diameter halved twice): pi x 0.0538^2 x 2 = 0.018186 m3 holds at most 50.9 kg at 2800 kg/m3, "
        "less than 200 kg. The tool must refuse; the function only warns, so the direct channel has no expectation.",
    ),
    dict(
        id="unusual_nan_resistivity_direct",
        kind="unusual",
        channels=("direct",),
        args=EXAMPLE,
        direct_args=dict(EXAMPLE, seawater_resistivity_ohm_m=float("nan")),
        expected={"raises": "ValidationError", "match": "resistivity_ohm_m\n  Input should be greater than 0"},
        units={},
        source="closed form: a NaN resistivity has no anode resistance; the function must refuse it",
        status="confirmed",
        note="NaN must raise, not return NaN counts. AnodeSizingInput is a pydantic model: its refusal is a "
        "pydantic ValidationError, a subclass of ValueError.",
    ),
    case(
        "unusual_numpy_integer_inputs_direct", "unusual", INTS,
        "Every whole-number input a numpy.int64 (area, densities, breakdown factors 1, life, resistivity 1 ohm m, mass, length); "
        "u 0.9 and r 0.1076 stay float. Ic 200 / 100 / 130 A, Ma = 100 x 20 x 8760 / 1800 = 9733.33 kg -> 49; Ra = 1 / (4 pi) "
        "x 3.30875 = 0.263303 ohm, Ia 0.94947 A -> 211; Raf = 1 / (3.6 pi) x 4.30215 = 0.380393 ohm, Iaf 0.65722 A -> 198. N = 211.",
        channels=("direct",),
        direct_args=lambda: {
            k: (__import__("numpy").int64(v) if isinstance(v, int) else v) for k, v in INTS.items()
        },
    ),
]


def direct(a):
    from digitalmodel.cathodic_protection.anode_sizing import AnodeSizingInput, AnodeType, design_cp_system

    flush = a["anode_type"] == "flush_mount"
    inp = AnodeSizingInput(
        surface_area_m2=a["surface_area_m2"],
        coating_breakdown_factor=a["mean_coating_breakdown_factor"],
        current_density_mA_m2=a["mean_current_density_ma_m2"],
        initial_breakdown_factor=a["initial_coating_breakdown_factor"],
        final_breakdown_factor=a["final_coating_breakdown_factor"],
        initial_current_density_mA_m2=a["initial_current_density_ma_m2"],
        final_current_density_mA_m2=a["final_current_density_ma_m2"],
        design_life_years=a["design_life_years"],
        anode_type=AnodeType(a["anode_type"]),
        anode_length_m=a["anode_length_m"],
        anode_radius_m=a["anode_width_m"] / 2 if flush else a["anode_equivalent_radius_m"],
        anode_width_m=a.get("anode_width_m"),
        anode_thickness_m=a.get("anode_thickness_m"),
        anode_net_mass_kg=a["anode_net_mass_kg"],
        resistivity_ohm_m=a["seawater_resistivity_ohm_m"],
        utilization_factor=a["anode_utilisation_factor"],
    )
    r = design_cp_system(inp, edition=a["b401_edition"])
    return {
        "number_of_anodes": r.number_of_anodes,
        "governing_case": r.governing_case,
        "number_of_anodes_by_case": {
            "mass": r.number_of_anodes_mass,
            "initial_current": r.number_of_anodes_initial,
            "final_current": r.number_of_anodes_final,
        },
        "required_total_net_anode_mass_kg": r.total_anode_mass_kg,
        "current_demand_a": {
            "initial": r.initial_current_demand_A,
            "mean": r.current_demand_A,
            "final": r.final_current_demand_A,
        },
        "one_anode": {
            "initial_resistance_ohm": r.anode_resistance_ohm,
            "initial_current_output_a": r.anode_current_output_A,
            "final_resistance_ohm": r.final_anode_resistance_ohm,
            "final_current_output_a": r.final_anode_current_output_A,
        },
        "design_driving_voltage_v": r.driving_voltage_V,
    }
