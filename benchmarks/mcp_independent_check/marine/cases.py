"""Independent reference cases for the marine Deckhand MCP tools (group B).

Every expected value is computed here from a closed form or a published example,
never from digitalmodel or the website port. Standard library only.

Each case: tool, case, kind (typical, limit, nonlinear, unusual), args sent to the
tool, expected fields, relative tolerance, units, the calculation note and its basis.
``expected == REFUSE`` means the tool must refuse the input. A ``warning`` entry
means a warning containing that text (case-insensitive) must be returned.
"""

from math import acosh, atan, cos, degrees, exp, fsum, log10, pi, radians, sin, sqrt, tanh

REFUSE = "refuse"
G0 = 9.80665  # standard gravity, tonne-force to kN (CGPM 1901, NIST CODATA)
RHO_T = 1.025  # sea water, t/m3, the density every tool here states
# A case's tolerance is relative to its nonzero reference: |returned - expected| <= rel |expected|.
# A zero reference has no scale, so it alone takes this absolute tolerance, in the field's units.
# 1e-12 sits above libm noise on a zero result but below the 1.8e-12 t ballast residual (#512).
ZERO_ABS = 1e-12
CASES = []


def case(tool, name, kind, args, expected, note, basis, units, rel=1e-9):
    CASES.append(dict(tool=tool, case=name, kind=kind, args=args, expected=expected,
                      rel=rel, units=units, note=note, basis=basis))


CLOSED = "closed form"


# ---------------------------------------------------------------- mooring_catenary
# Uniform inextensible line, horizontal touchdown. a = H/w, s^2 = z^2 + 2 a z,
# x = a acosh(1 + z/a), T_top = H + w z, angle = atan(w s / H).
# The tool converts kg/m with g = 9.81 m/s2 (stated in its method); so does this file.
def catenary(h_kn, z, length, w_kg):
    w = w_kg * 9.81 / 1000
    a = h_kn / w
    s = sqrt(z * (z + 2 * a))
    return dict(horizontal_tension_kn=h_kn, height_m=z, length_m=length,
                submerged_weight_kg_per_m=w_kg), dict(
        fairlead_tension_kn=h_kn + w * z, arc_length_m=s,
        horizontal_distance_m=a * acosh(1 + z / a), grounded_length_m=length - s,
        fairlead_angle_deg=degrees(atan(w * s / h_kn)), catenary_parameter_m=a)


UNITS_CAT = "kN, m, kg/m in; kN, m, degrees out"
NOTE_CAT = "a = H/w, s = sqrt(z(z+2a)), x = a acosh(1+z/a), T = H + w z, angle = atan(ws/H); w = kg/m x 9.81/1000"
for name, kind, args in (
    ("typical_chain", "typical", (1000, 150, 1200, 150)),
    ("deep_polyester", "typical", (2500, 1500, 4000, 100)),
    ("slack_near_vertical", "nonlinear", (10, 100, 500, 200)),
    ("taut_shallow", "nonlinear", (20000, 30, 3000, 50)),
    ("tiny_rise", "limit", (100, 0.01, 50, 80)),
):
    a, e = catenary(*args)
    case("mooring_catenary", name, kind, a, e, NOTE_CAT, CLOSED, UNITS_CAT)
a, e = catenary(1000, 150, 1200, 150)
s_exact = e["arc_length_m"]
a_fit, e_fit = catenary(1000, 150, round(s_exact, 6) + 1e-6, 150)
case("mooring_catenary", "length_equals_arc", "limit", a_fit,
     {k: v for k, v in e_fit.items() if k != "grounded_length_m"},
     NOTE_CAT + "; length 1e-6 m above the arc: grounded length ~0", CLOSED, UNITS_CAT)
case("mooring_catenary", "lift_off_refused", "limit", catenary(1000, 150, 400, 150)[0], REFUSE,
     "arc 475.79 m exceeds the 400 m line: the touchdown model does not apply", CLOSED, UNITS_CAT)
case("mooring_catenary", "n_per_m_typed_as_kg", "unusual", catenary(1000, 150, 1200, 1471.5)[0],
     dict(catenary(1000, 150, 1200, 1471.5)[1], warning="N/m"),
     NOTE_CAT + "; 1471.5 is 150 kg/m written in N/m: above 700 kg/m the tool states it warns",
     CLOSED, UNITS_CAT)


# ---------------------------------------------------------------- berthing_energy
# PIANC WG33 (2002) normal energy E = 0.5 M V^2 Cm Ce Cs Cc, Cc = 1 here.
def berth(m, v, rated, cm=None, ce=None, cs=None):
    args = dict(displacement_t=m, approach_speed_m_s=v, fender_rated_energy_kj=rated)
    for key, val in (("mass_coefficient", cm), ("eccentricity_coefficient", ce),
                     ("softness_coefficient", cs)):
        if val is not None:
            args[key] = val
    e = 0.5 * m * v * v * (cm or 1.5) * (ce or 0.7) * (cs or 1.0)  # t (m/s)^2 = kJ
    return args, dict(berthing_energy_kj=e, utilisation=e / rated, adequate=e <= rated)


UNITS_B = "t, m/s, kJ"
NOTE_B = "E = 0.5 M V^2 Cm Ce Cs (t m2/s2 = kJ); utilisation E/rated"
BERTH = "PIANC WG33 (2002) E = 0.5 M V^2 Cm Ce Cs Cc: two sources (S1, S2)"
for name, kind, args in (
    ("tanker_typical", "typical", (60000, 0.15, 1200, 1.6, 0.5, 1.0)),
    ("defaults_stated", "typical", (10000, 0.2, 300)),
    ("zero_speed", "limit", (5000, 0.0, 10)),
    ("over_capacity", "typical", (80000, 0.2, 1000, 1.8, 0.6, 0.9)),
    ("vlcc_slow", "nonlinear", (300000, 0.08, 1100, 1.5, 0.5, 1.0)),
    ("equality", "limit", (10000, 0.1, 52.5, 1.5, 0.7, 1.0)),
):
    a, e = berth(*args)
    case("berthing_energy", name, kind, a, e, NOTE_B, BERTH, UNITS_B)
case("berthing_energy", "cedd_example_a2", "typical",
     berth(940, 0.3, 50, 1.33, 0.67, 1.0)[0], dict(berthing_energy_kj=37.7),
     "published worked example: 940 t at 0.3 m/s, Cm 1.33, Ce 0.67, Cs = Cc = 1 gives 37.7 kNm "
     "(printed to 3 figures; 37.69353 unrounded), tolerance 0.2 %",
     "Hong Kong CEDD Port Works Design Manual Part 2, App. A, A.2 (S2)", UNITS_B, rel=2e-3)
case("berthing_energy", "mass_coefficient_below_one", "unusual",
     berth(10000, 0.2, 300, 0.9)[0], REFUSE,
     "Cm < 1 is outside the stated range 1 to 5 (added mass cannot be negative)", BERTH, UNITS_B)


# ---------------------------------------------------------------- bollard_pull_required
# Wind 0.5 rho_a sum(Cs Ch A) V^2, current 0.5 rho_w Cd S V^2, drift (1/8) rho_w g B (R Hs)^2;
# tf = kN / 9.80665; BP = sum / eff. rho_a = 1.222 kg/m3, DNV-OS-C301 (2011) Ch.2 Sec.1 B101,
# the clause the module cites (S13); DNV-RP-C205 gives 1.226 (S7). The module uses 1.22, so
# cases with wind carry a 0.5 % tolerance that covers the spread of these densities.
RHO_AIR_T = 0.001222


def pull(parts, uw, uc, area, cd, beam, hs, refl, eff, g=None):
    args = dict(wind_parts=[dict(area_m2=a, shape_coefficient=s, height_coefficient=h)
                            for a, s, h in parts], wind_speed_m_s=uw, current_speed_m_s=uc,
                bow_area_m2=area, drag_coefficient=cd, beam_m=beam, hs_m=hs,
                reflection_coefficient=refl, tug_efficiency=eff)
    if g is not None:
        args["gravity_m_s2"] = g
    wind = 0.5 * RHO_AIR_T * uw ** 2 * sum(a * s * h for a, s, h in parts) / G0
    current = 0.5 * RHO_T * uc ** 2 * area * cd / G0
    drift = RHO_T * (g or G0) * beam * (refl * hs) ** 2 / 8 / G0
    tow = wind + current + drift
    return args, dict(wind_force_tf=wind, current_force_tf=current,
                      wave_drift_force_tf=drift, tow_force_tf=tow,
                      required_bollard_pull_tf=tow / eff)


UNITS_P = "m2, m/s, m in; tonnes-force out"
NOTE_P = ("wind 0.5 x 1.222 kg/m3 x sum(A Cs Ch) V^2; current 0.5 x 1025 x Cd S V^2; "
          "drift 1/8 x 1025 g B (R Hs)^2; tf = kN/9.80665; BP = total/efficiency")
H103 = "drift DNV-RP-H103 (2011) 7.2.6.4 and Table 7-1: two sources (S3, S4)"
AIR = "; air density one source each (S13, S7): assumed, 0.5 % tolerance"
for name, kind, args in (
    ("current_only", "typical", ([], 0, 1.5, 200, 1.0, 30, 0, 0.5, 0.8)),
    ("wind_only", "typical", ([(1000, 1.0, 1.0)], 20, 0, 0, 0, 30, 0, 0.5, 1.0)),
    ("drift_only", "typical", ([], 0, 0, 0, 0, 40, 3, 0.88, 0.75)),
    ("combined_barge", "typical", ([(600, 1.0, 1.1), (250, 1.5, 1.2)], 21, 1.0, 180, 1.0, 36, 2.5, 0.67, 0.75)),
    ("local_gravity_drift", "nonlinear", ([], 0, 0, 0, 0, 40, 3, 0.88, 0.75, 9.78)),
    ("all_zero", "limit", ([], 0, 0, 0, 0, 30, 0, 0.5, 1.0)),
):
    a, e = pull(*args)
    wind = bool(args[0])
    case("bollard_pull_required", name, kind, a, e, NOTE_P, H103 + (AIR if wind else ""), UNITS_P,
         rel=5e-3 if wind else 1e-9)
# Local gravity changes the drift force (rho g B ...), not current drag; the tonne-force
# stays 9.80665 kN.
a, e = pull([], 0, 1.5, 200, 1.0, 40, 0, 0.5, 1.0, 9.78)
case("bollard_pull_required", "local_gravity_current", "unusual", a, e,
     NOTE_P + "; g = 9.78 must leave the current drag unchanged", H103, UNITS_P)
case("bollard_pull_required", "efficiency_zero", "unusual",
     pull([], 0, 1.5, 200, 1.0, 30, 0, 0.5, 0.8)[0] | dict(tug_efficiency=0), REFUSE,
     "zero efficiency divides by zero; the stated range excludes it", H103, UNITS_P)


# ---------------------------------------------------------------- towline_load
# Other areas: MBL = 3.0 BP to 40 t, (220 - BP)/60 x BP from 40 to 100 t, 2.0 BP above;
# benign 2.0 BP. Bridle leg = MBL + min(0.25 MBL, 40 t).
def tow(bp, area="other", mbl=None):
    f = 2.0 if area == "benign" else min(3.0, max(2.0, (220 - bp) / 60))
    req = f * bp
    args = dict(continuous_bollard_pull_t=bp, towing_area=area)
    out = dict(required_towline_mbl_t=req, bollard_pull_factor=f,
               required_bridle_leg_ulc_t=req + min(0.25 * req, 40))
    if mbl is None:
        out |= dict(towline_utilisation=None, towline_strong_enough=None)
    else:
        args["selected_mbl_t"] = mbl
        out |= dict(towline_utilisation=req / mbl, towline_strong_enough=req <= mbl)
    return args, out


UNITS_T = "tonnes-force"
NOTE_T = "factor 3.0 (BP<=40), (220-BP)/60 (40-100), 2.0 (>100) or 2.0 benign; leg = MBL + min(25 %, 40 t)"
N001 = ("factors 2.0 (benign), 3.0 (maximum) and (220 - BP)/60: two sources (S5, S6); "
        "40 t and 100 t breakpoints, 2.0 plateau above 100 t and bridle leg rule: one source (S5), assumed")
for name, kind, args in (
    ("small_tug", "typical", (30,)),
    ("knee_40", "limit", (40,)),
    ("mid_range", "nonlinear", (70,)),
    ("knee_100", "limit", (100,)),
    ("large_tug", "typical", (150,)),
    ("benign", "typical", (70, "benign")),
    ("selected_ok", "typical", (70, "other", 180)),
    ("selected_short", "typical", (70, "other", 170)),
):
    a, e = tow(*args)
    case("towline_load", name, kind, a, e, NOTE_T, N001, UNITS_T)


# ---------------------------------------------------------------- sling_tension
def sling(p, ang):
    if not 0 <= ang < 90:
        raise ValueError("angle from vertical must be in [0, 90) degrees")
    v = p / 2
    t = v / cos(radians(ang))
    h = t * sin(radians(ang))
    return dict(load_kn=p, angle_from_vertical_deg=ang), dict(
        tension_per_leg_kn=t, vertical_force_per_leg_kn=v,
        left_horizontal_force_kn=-h, right_horizontal_force_kn=h)


UNITS_S = "kN, degrees from vertical"
NOTE_S = "T = (P/2)/cos(theta); horizontal = T sin(theta); sling angle factor 1/cos(theta)"
STATICS = "two-force equilibrium, closed form"
for name, kind, args in (
    ("vertical_legs", "limit", (200, 0)),
    ("thirty_deg", "typical", (200, 30)),
    ("forty_five_deg", "typical", (500, 45)),
    ("sixty_deg", "typical", (120, 60)),
    ("near_horizontal", "nonlinear", (200, 89.9)),
    ("tiny_load", "unusual", (0.001, 45)),
):
    a, e = sling(*args)
    case("sling_tension", name, kind, a, e, NOTE_S, STATICS, UNITS_S)
case("sling_tension", "horizontal_refused", "limit", dict(load_kn=200, angle_from_vertical_deg=90),
     REFUSE, "a horizontal leg carries no vertical load: tension unbounded", STATICS, UNITS_S)


# ---------------------------------------------------------------- snapback_energy
# Linear spring to break: k = MBL g / (L eps); stretch = F/k; E = 0.5 F stretch.
def snap(load, length, mbl, pct):
    f = load * G0  # kN
    stretch = length * pct / 100 * load / mbl
    return dict(line_load_t=load, line_length_m=length, line_mbl_t=mbl,
                elongation_at_break_percent=pct), dict(
        stored_energy_kj=0.5 * f * stretch, line_stretch_m=stretch, load_to_mbl_ratio=load / mbl)


UNITS_SB = "t, m, % in; kJ, m out"
NOTE_SB = "stretch = L eps F/MBL; E = 0.5 F stretch (kN m = kJ); F = t x 9.80665"
SPRING = "linear elastic spring work, 0.5 F x (any mechanics text)"
for name, kind, args in (
    ("half_mbl_synthetic", "typical", (50, 100, 100, 20)),
    ("at_mbl", "limit", (100, 100, 100, 20)),
    ("wire_low_stretch", "typical", (80, 600, 200, 2.5)),
    ("tiny_load", "limit", (0.001, 50, 100, 20)),
    ("full_elongation", "unusual", (10, 1, 20, 100)),
    ("quadratic_in_load", "nonlinear", (75, 100, 100, 20)),
):
    a, e = snap(*args)
    case("snapback_energy", name, kind, a, e, NOTE_SB, SPRING, UNITS_SB)
case("snapback_energy", "load_above_mbl", "unusual", snap(120, 100, 100, 20)[0], REFUSE,
     "a line cannot hold more than its breaking load; the tool states load <= MBL", SPRING, UNITS_SB)


# ---------------------------------------------------------------- current_drag
def cds(delta):
    if delta < 1e-4:
        return 0.65
    if delta > 1e-2:
        return 1.05
    return (29 + 4 * log10(delta)) / 20


def drag(v, d, cd=None, delta=None, rho=None, nu=None):
    args = dict(current_speed_m_s=v, diameter_m=d)
    for key, val in (("drag_coefficient", cd), ("roughness_ratio", delta),
                     ("water_density_kg_m3", rho), ("kinematic_viscosity_m2_s", nu)):
        if val is not None:
            args[key] = val
    c = cd if cd is not None else cds(delta)
    return args, dict(drag_n_per_m=0.5 * (rho or 1025) * c * d * v * v, drag_coefficient=c,
                      reynolds_number=v * d / (nu or 1.19e-6))


UNITS_C = "m/s, m in; N/m out"
NOTE_C = "f = 0.5 rho Cd D V^2, Re = V D / nu (defaults 1025 kg/m3, 1.19e-6 m2/s)"
C205 = "drag closed form; CDS(k/D) DNV-RP-C205 6.7.1.5, one publisher (S7): assumed"
for name, kind, args in (
    ("given_cd", "typical", (1.0, 1.0, 1.0)),
    ("rough_1e-3", "nonlinear", (1.5, 1.2, None, 1e-3)),
    ("smooth", "limit", (2.0, 0.8, None, 0.0)),
    ("very_rough", "limit", (1.2, 2.0, None, 0.05)),
    ("knee_1e-4", "limit", (1.5, 1.0, None, 1e-4)),
    ("knee_1e-2", "limit", (1.5, 1.0, None, 1e-2)),
    ("zero_speed", "limit", (0.0, 1.0, 1.0)),
    ("fresh_water", "unusual", (1.0, 0.5, 1.2, None, 1000, 1.0e-6)),
):
    a, e = drag(*args)
    case("current_drag", name, kind, a, e, NOTE_C, C205, UNITS_C)
a, e = drag(0.1, 0.5, None, 0.0)
case("current_drag", "subcritical_roughness", "unusual", a, dict(e, warning="Reynolds"),
     NOTE_C + "; Re = 42,000 is far below the 1e6 the CDS(k/D) curve needs: expect a warning",
     C205, UNITS_C)
case("current_drag", "cd_and_roughness", "unusual", drag(1.0, 1.0, 1.0)[0] | dict(roughness_ratio=1e-3),
     REFUSE, "give either Cd or k/D, as the tool states", C205, UNITS_C)


# ---------------------------------------------------------------- wave_number
def solve_kh(target):
    # Bisection on x tanh x = target: independent of the module's Newton iteration.
    lo, hi = 0.0, max(1.0, target + 1.0)
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if mid * tanh(mid) < target:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


def wave(t, h, g=None):
    gg = g or G0
    w = 2 * pi / t
    x = solve_kh(w * w * h / gg)
    k = x / h
    length = 2 * pi / k
    args = dict(period_s=t, water_depth_m=h)
    if g is not None:
        args["gravity_m_s2"] = g
    regime = "deep" if h / length > 0.5 else "shallow" if h / length < 0.05 else "intermediate"
    return args, dict(wave_number_rad_per_m=k, wavelength_m=length, phase_speed_m_s=length / t,
                      kh=x, deep_water_wavelength_m=gg * t * t / (2 * pi), depth_regime=regime)


UNITS_W = "s, m in; rad/m, m, m/s out"
NOTE_W = "solve w^2 = g k tanh(kh) by bisection; L = 2 pi/k; regime h/L > 1/2 deep, < 1/20 shallow"
AIRY = "linear dispersion relation, closed form"
for name, kind, args in (
    ("deep", "typical", (8, 500)),
    ("intermediate", "typical", (10, 20)),
    ("shallow", "nonlinear", (20, 2)),
    ("local_gravity", "unusual", (12, 50, 9.78)),
    ("short_period_min", "limit", (0.1, 10)),
    ("long_period_tide", "unusual", (44712, 4000)),
):
    a, e = wave(*args)
    case("wave_number", name, kind, a, e, NOTE_W, AIRY, UNITS_W)
CEM = "USACE EM 1110-2-1100 Part II-1, Example Problem II-1-1 (S14)"
for name, h, length in (("cem_example_deep", 200, 156.0), ("cem_example_shallow", 3, 53.2)):
    case("wave_number", name, "typical", dict(period_s=10, water_depth_m=h),
         dict(wavelength_m=length),
         f"published worked example: T = 10 s, d = {h} m gives L = {length} m "
         "(printed to 3 figures from tables), tolerance 0.5 %", CEM, UNITS_W, rel=5e-3)


# ---------------------------------------------------------------- weather_window
def windows(series, step, limit, dur, target=None):
    runs, run = [], 0
    for hs in series:
        if hs <= limit * (1 + 1e-12):
            run += 1
        else:
            if run:
                runs.append(run * step)
            run = 0
    if run:
        runs.append(run * step)
    record = len(series) * step
    usable = [r for r in runs if r >= dur]
    work = 100 * sum(usable) / record
    ok = bool(usable) and (target is None or work >= target)
    args = dict(hs_series_m=series, time_step_hours=step, hs_limit_m=limit,
                required_duration_hours=dur)
    if target is not None:
        args["required_workability_pct"] = target
    return args, dict(workability_pct=work, calm_hours_pct=100 * sum(runs) / record,
                      record_hours=record, number_of_windows=len(runs),
                      number_of_windows_long_enough=len(usable),
                      longest_window_hours=max(runs, default=0),
                      operation_fits_a_window=bool(usable), pass_fail="PASS" if ok else "FAIL")


UNITS_WW = "m, h in; %, h out"
NOTE_WW = "windows = unbroken runs with Hs <= limit; workability = hours in runs >= duration / record hours"
COUNT = "definition stated by the tool; counted by hand"
S1 = [0.5, 1.0, 1.5, 2.5, 1.2, 1.4, 1.5, 1.1, 3.0, 0.9]
for name, kind, args in (
    ("mixed_record", "typical", (S1, 3, 1.5, 9)),
    ("all_calm_exact_duration", "limit", ([1.0, 1.0, 1.0, 1.0], 6, 2.0, 24)),
    ("never_calm", "limit", ([2.1, 2.5, 3.0], 3, 2.0, 3)),
    ("target_met_exactly", "limit", (S1, 3, 1.5, 9, 70)),
    ("target_missed", "typical", (S1, 3, 1.5, 9, 70.1)),
    ("half_hour_steps", "unusual", ([0.4, 0.6, 0.9, 0.7, 0.5, 1.3, 0.2, 0.1], 0.5, 1.0, 1.5)),
    ("zero_heights", "unusual", ([0, 0, 0, 5, 0], 12, 0.5, 24)),
):
    a, e = windows(*args)
    case("weather_window", name, kind, a, e, NOTE_WW, COUNT, UNITS_WW)


# ---------------------------------------------------------------- scatter_workability
HS = [0.5, 1.5, 2.5, 3.5]
TP = [6, 8, 10]
COUNTS = [[10, 20, 5], [15, 30, 10], [5, 20, 15], [0, 5, 10]]


def interp(x, xs, ys):
    if x <= xs[0]:
        return ys[0]
    if x >= xs[-1]:
        return ys[-1]
    for (x0, y0), (x1, y1) in zip(zip(xs, ys), zip(xs[1:], ys[1:])):
        if x0 <= x <= x1:
            return y0 + (y1 - y0) * (x - x0) / (x1 - x0)


def scatter(limits, hs=HS, tp=TP, counts=COUNTS):
    if isinstance(limits, dict):
        lim = [interp(t, limits["Tp"], limits["Hs"]) for t in tp]
    elif isinstance(limits, list):
        lim = limits
    else:
        lim = [limits] * len(tp)
    ok = sum(c for h, row in zip(hs, counts) for c, m in zip(row, lim) if h <= m * (1 + 1e-12))
    return dict(Hs=hs, Tp=tp, counts=counts, limits=limits), dict(
        operability_pct=100 * ok / sum(map(sum, counts)))


UNITS_SC = "m, s, counts in; % out"
NOTE_SC = "sum counts with Hs <= limit(Tp) (linear interpolation, ends held) x 100 / total"
for name, kind, args in (
    ("curve", "typical", ({"Tp": [6, 10], "Hs": [3, 1]},)),
    ("scalar", "typical", (2.0,)),
    ("per_tp_list", "typical", ([3, 2, 1],)),
    ("inclusive_bin_centre", "limit", (1.5,)),
    ("curve_ends_held", "nonlinear", ({"Tp": [7, 9], "Hs": [3, 1]},)),
    ("percent_weights", "unusual", (1.0, [0.5, 1.5], [7, 9], [[40.5, 20.25], [30.0, 9.25]])),
):
    a, e = scatter(*args)
    case("scatter_workability", name, kind, a, e, NOTE_SC, COUNT, UNITS_SC)
case("scatter_workability", "all_zero_counts", "unusual",
     dict(Hs=HS, Tp=TP, counts=[[0] * 3] * 4, limits=2.0),
     dict(operability_pct=0, warning="occurrence is zero"),
     "0 of 0 occurrences: the percentage is undefined. Check the reported 0 % and zero-total warning.",
     COUNT, UNITS_SC)


# ---------------------------------------------------------------- stability_weight
def f109(w, h, lift, mu, gam, r=None, basis=None):
    rr = r or 0.0
    lat = max(0.0, (gam * (h + mu * lift) - rr) / mu)
    up = gam * lift
    req = max(lat, up)
    lu = gam * (h + mu * lift) / (mu * w + rr)
    vu = gam * lift / w
    args = dict(submerged_weight_n_per_m=w, horizontal_peak_n_per_m=h, lift_peak_n_per_m=lift,
                mu_soil=mu, gamma_sc=gam)
    if r is not None:
        args |= dict(passive_resistance_n_per_m=r, passive_resistance_basis=basis)
    gov = "no_load" if h == lift == 0 else "uplift" if up > 0 and up >= lat else "absolute_lateral"
    return args, dict(required_weight_n_per_m=req, weight_margin_n_per_m=w - req,
                      lateral_utilisation=lu, vertical_utilisation=vu,
                      governing_check=gov, is_stable=max(lu, vu) <= 1 + 1e-9)


UNITS_F = "N/m"
NOTE_F = ("required = max(max(0, (g(H + mu L) - R)/mu), g L); "
          "lateral g(H + mu L)/(mu W + R), vertical g L / W, both <= 1")
F109 = "DNV-RP-F109 (2010) Eqs. (3.38)-(3.39): two sources (S8, S9)"
for name, kind, args in (
    ("typical", "typical", (1500, 300, 200, 0.6, 1.1)),
    ("uplift_governs_passive", "nonlinear", (450, 100, 500, 0.5, 1.0, 200, "initial_penetration")),
    ("passive_exceeds_demand", "nonlinear", (100, 100, 10, 0.5, 1.2, 500, "prior_loading")),
    ("equality", "limit", (300, 120, 0, 0.6, 1.5)),
    ("unstable", "typical", (600, 400, 150, 0.5, 1.3)),
    ("max_friction", "limit", (2000, 1000, 300, 2.0, 1.0)),
):
    a, e = f109(*args)
    case("stability_weight", name, kind, a, e, NOTE_F, F109, UNITS_F)
a, e = f109(800, 0, 0, 0.6, 1.1)
case("stability_weight", "no_load", "limit", a,
     {k: v for k, v in e.items() if k != "lateral_utilisation"} | dict(weight_margin_ratio=None),
     NOTE_F + "; zero demand: required 0, margin ratio W/required undefined (null)", F109, UNITS_F)
case("stability_weight", "passive_without_basis", "unusual",
     f109(450, 100, 500, 0.5, 1.0)[0] | dict(passive_resistance_n_per_m=200), REFUSE,
     "passive resistance needs a stated basis (initial penetration or prior loading)", F109, UNITS_F)


# ---------------------------------------------------------------- tank_sloshing_period
def slosh(d, h):
    ks = 0.578 / sqrt(tanh(3.68 * h / d))
    return dict(tank_diameter_m=d, liquid_height_m=h), dict(
        convective_period_s=1.8 * ks * sqrt(d), sloshing_period_coefficient_ks=ks,
        liquid_height_to_diameter=h / d)


def slosh_theory(d, h):
    # Linear potential flow, first antisymmetric mode of an upright cylinder:
    # w^2 = (g j'11 / R) tanh(j'11 H / R), j'11 = 1.8411837813 (first zero of J1').
    j = 1.8411837813
    r = d / 2
    return 2 * pi / sqrt(G0 * j / r * tanh(j * h / r))


UNITS_TS = "m in; s out"
NOTE_TS = "Tc = 1.8 Ks sqrt(D), Ks = 0.578 / sqrt(tanh(3.68 H/D)) (SI form)"
API650 = "API 650 E.4.5.2 SI form, one secondary source (S10): assumed"
for name, kind, args in (
    ("typical", "typical", (30, 12)),
    ("tall_fill", "nonlinear", (20, 30)),
    ("shallow_fill", "nonlinear", (100, 1.0)),
    ("minimum_inputs", "limit", (1, 0.1)),
    ("maximum_inputs", "limit", (200, 100)),
):
    a, e = slosh(*args)
    case("tank_sloshing_period", name, kind, a, e, NOTE_TS, API650, UNITS_TS)
case("tank_sloshing_period", "linear_theory_cross_check", "typical",
     dict(tank_diameter_m=45, liquid_height_m=15),
     dict(convective_period_s=slosh_theory(45, 15)),
     "independent physics: T = 2 pi / sqrt(g j'11/R tanh(j'11 H/R)), j'11 = 1.84118; "
     "API's rounded coefficients sit about 0.5 % below it, so tolerance 1 %",
     "linear sloshing theory, closed form; j'11 = 1.84118 (S11, S12)", UNITS_TS, rel=0.01)
case("tank_sloshing_period", "fill_below_minimum", "unusual",
     dict(tank_diameter_m=30, liquid_height_m=0.05), REFUSE,
     "0.05 m is below the stated 0.1 m minimum", API650, UNITS_TS)


# ---------------------------------------------------------------- semisub_heave
def j1(x):
    # Only the small-argument series is needed here (kR < 1 for every column).
    if not abs(x) <= 1:
        raise ValueError("J1 series requires |kR| <= 1")
    term, total, m = x / 2, 0.0, 0
    while True:
        total += term
        m += 1
        term *= -(x / 2) ** 2 / (m * (m + 1))
        if abs(term) < 1e-18 * max(1.0, abs(total)):
            return total + term


def sinc(u):
    return 1.0 if abs(u) < 1e-12 else sin(u) / u


def depth_p(k, z, h):
    return exp(k * z) if h is None else (exp(k * z) + exp(-k * (z + 2 * h))) / (1 + exp(-2 * k * h))


def depth_v(k, z, h):
    return exp(k * z) if h is None else (exp(k * z) - exp(-k * (z + 2 * h))) / (1 - exp(-2 * k * h))


def k_of(w, h):
    return w * w / G0 if h is None else solve_kh(w * w * h / G0) / h


def member_area(m):
    return pi * m["diameter_m"] ** 2 / 4 if "diameter_m" in m else m["length_m"] * m["width_m"]


def heave_force(members, w, h, beta_deg, added, plan=True):
    """Froude-Krylov force on each wetted horizontal face, phase-averaged, minus a33 w^2."""
    k = k_of(w, h)
    b = radians(beta_deg)
    sub = [m for m in members if m["z_top_m"] < 0]
    area_sub = sum(member_area(m) for m in sub)
    re = im = 0.0
    for m in members:
        a = member_area(m)
        if plan:
            arg = -k * (m["x_m"] * cos(b) + m["y_m"] * sin(b))
            if "diameter_m" in m:
                kr = k * m["diameter_m"] / 2
                avg = 2 * j1(kr) / kr if kr > 1e-12 else 1.0
            else:
                avg = sinc(k * m["length_m"] * cos(b) / 2) * sinc(k * m["width_m"] * sin(b) / 2)
            c, s = cos(arg) * avg, sin(arg) * avg
        else:
            c, s = 1.0, 0.0
        f = RHO_T * G0 * a * depth_p(k, m["z_bottom_m"], h)
        if m["z_top_m"] < 0:
            f -= RHO_T * G0 * a * depth_p(k, m["z_top_m"], h)
            zc = 0.5 * (m["z_bottom_m"] + m["z_top_m"])
            f -= added * a / area_sub * w * w * depth_v(k, zc, h)
        re += f * c
        im += f * s
    return re, im


def heave(members, mass, added, damping=None, depth=None, heading=0.0, periods=range(5, 31)):
    aw = sum(member_area(m) for m in members if m["z_top_m"] >= 0)
    c = RHO_T * G0 * aw
    tn = 2 * pi * sqrt((mass + added) / c)
    out = dict(waterplane_area_m2=aw, stiffness_kn_m=c, natural_period_s=tn)
    for t in periods:
        w = 2 * pi / t
        if not damping and 0.85 * tn <= t <= 1.15 * tn:
            rao = None
        else:
            fr, fi = heave_force(members, w, depth, heading, added)
            dr, di = c - (mass + added) * w * w, w * (damping or 0.0)
            rao = sqrt((fr * fr + fi * fi) / (dr * dr + di * di))
        out[f"rao_table.{t - 5}.rao_m_m"] = rao
    args = dict(members=members, mass_t=mass, added_mass_t=added)
    if damping is not None:
        args["damping_kn_s_m"] = damping
    if depth is not None:
        args["water_depth_m"] = depth
    if heading:
        args["heading_deg"] = heading
    return args, out


def cancellation(members, added, depth=None):
    def f(t):
        return heave_force(members, 2 * pi / t, depth, 0.0, added, plan=False)[0]

    n = 5700  # 0.01 s steps from 60 s down to 3 s
    prev_t, prev = 60.0, f(60.0)
    for i in range(1, n + 1):
        t = 60.0 - i * 0.01
        cur = f(t)
        if (prev < 0) != (cur < 0):
            lo, hi = t, prev_t
            for _ in range(100):
                mid = 0.5 * (lo + hi)
                if (f(mid) < 0) == (cur < 0):
                    lo = mid
                else:
                    hi = mid
            return 0.5 * (lo + hi)
        prev_t, prev = t, cur
    return None


UNITS_H = "m, t, kN s/m in; s, m/m out"
NOTE_H = ("C = rho g Aw, Tn = 2 pi sqrt((M+A)/C); F = sum rho g A P(z) x phase average "
          "(2 J1(kR)/kR circle, sinc rectangle) minus a33 w^2 sinh k(zc+h)/sinh kh (vertical "
          "acceleration, not pressure); RAO = |F / (C - (M+A) w^2 + i w B)|; the whole table, "
          "5 to 30 s in 1 s steps")
FK = "linear wave theory, Froude-Krylov heave force (Faltinsen 1990, Ch. 3-4); closed form"

col = [dict(x_m=0, y_m=0, z_bottom_m=-20, z_top_m=10, diameter_m=10)]
a, e = heave(col, 1610, 0, 200)
case("semisub_heave", "single_column_deep", "typical", a, e | {"cancellation_period_s": None},
     NOTE_H + "; one column: F = rho g Aw e^{-20k} 2J1(5k)/(5k), no pontoon so no cancellation",
     FK, UNITS_H)
a, e = heave(col, 1610, 0, 200, depth=30)
case("semisub_heave", "single_column_finite_depth", "nonlinear", a, e,
     NOTE_H + "; 30 m depth: P = cosh k(z+h)/cosh kh, k from w^2 = g k tanh kh", FK, UNITS_H)

pair = [dict(x_m=x, y_m=0, z_bottom_m=-15, z_top_m=10, diameter_m=6) for x in (-25, 25)]
a, e = heave(pair, 800, 0, 100)
case("semisub_heave", "two_columns_head_seas", "nonlinear", a, e,
     NOTE_H + "; columns at x = +/-25 m: plan phase sum = 2 cos(25 k)", FK, UNITS_H)
a, e = heave(pair, 800, 0, 100, heading=90)
case("semisub_heave", "two_columns_beam_seas", "nonlinear", a, e,
     NOTE_H + "; heading 90 deg: both columns on the crest line, phase sum = 2", FK, UNITS_H)

cp = [dict(x_m=0, y_m=0, z_bottom_m=-10, z_top_m=10, diameter_m=8),
      dict(x_m=0, y_m=0, z_bottom_m=-20, z_top_m=-10, length_m=20, width_m=20)]
a, e = heave(cp, 5000, 3000, 300)
case("semisub_heave", "column_on_pontoon", "nonlinear", a,
     e | {"cancellation_period_s": cancellation(cp, 3000), "added_mass_t": 3000.0},
     NOTE_H + "; in-phase F(T) = rho g [Ac e^{-10k} + Ap (e^{-20k} - e^{-10k})] - A w^2 e^{-15k} = 0 "
     "solved by scan and bisection for the longest root", FK, UNITS_H, rel=1e-6)

hull = ([dict(x_m=0, y_m=y, z_bottom_m=-20, z_top_m=-12, length_m=72, width_m=12) for y in (-30, 30)]
        + [dict(x_m=x, y_m=0, z_bottom_m=-20, z_top_m=-12, length_m=12, width_m=48) for x in (-30, 30)]
        + [dict(x_m=x, y_m=y, z_bottom_m=-12, z_top_m=16, length_m=12, width_m=12)
           for x in (-30, 30) for y in (-30, 30)])
a, e = heave(hull, 30700.8, 12000, 500, depth=1000)
case("semisub_heave", "four_column_ring", "typical", a,
     e | {"cancellation_period_s": cancellation(hull, 12000, 1000)},
     NOTE_H + "; added mass shared by plan area over the four pontoons; Aw = 4 x 144 m2",
     FK, UNITS_H, rel=1e-6)
a, e = heave(hull, 30700.8, 12000, None, depth=1000)
case("semisub_heave", "undamped_resonance_band", "limit", a, e,
     NOTE_H + "; no damping: no RAO within 15 % of Tn = 17.06 s (14.50 to 19.62 s), values outside",
     FK, UNITS_H, rel=1e-6)
case("semisub_heave", "added_mass_without_pontoon", "unusual",
     dict(members=col, mass_t=1610, added_mass_t=500), REFUSE,
     "added mass needs a fully submerged member to carry it (the module refuses this)", FK, UNITS_H)


# ---------------------------------------------------------------- semisub_stability
def semi_boxes(kind, lc, bc, sl, st, top, wp, hp):
    x_end = 0.5 * (sl + lc)
    out = [((-x_end, x_end), (ys - wp / 2, ys + wp / 2), (0, hp)) for ys in (-st / 2, st / 2)]
    if kind == "ring":
        yi = st / 2 - wp / 2
        out += [((xs - wp / 2, xs + wp / 2), (-yi, yi), (0, hp)) for xs in (-sl / 2, sl / 2)]
    out += [((xs - lc / 2, xs + lc / 2), (ys - bc / 2, ys + bc / 2), (hp, top))
            for xs in (-sl / 2, sl / 2) for ys in (-st / 2, st / 2)]
    return out


def below(boxes, t):
    vol = mz = 0.0
    for (x0, x1), (y0, y1), (z0, z1) in boxes:
        hgt = max(0.0, min(z1, t) - z0)
        v = (x1 - x0) * (y1 - y0) * hgt
        vol += v
        mz += v * (z0 + hgt / 2)
    return vol, mz


def waterplane(boxes, t):
    area = it = il = 0.0
    for (x0, x1), (y0, y1), (z0, z1) in boxes:
        if z0 < t < z1:
            lx, ly = x1 - x0, y1 - y0
            xc, yc = (x0 + x1) / 2, (y0 + y1) / 2
            area += lx * ly
            it += lx * ly ** 3 / 12 + lx * ly * yc ** 2
            il += ly * lx ** 3 / 12 + lx * ly * xc ** 2
    return area, it, il


def wall_sided(gm, bm, arm):
    """tan(phi) (GM + BM tan^2(phi) / 2) = arm, bisection on tan(phi)."""
    lo, hi = 0.0, 1.0
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if mid * (gm + 0.5 * bm * mid * mid) < arm:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


def semi(kind, columns, pontoon, draft, weight, kg, tanks=(), comps=()):
    lc, bc, sl, st, top = columns
    wp, hp = pontoon
    boxes = semi_boxes(kind, lc, bc, sl, st, top, wp, hp)
    vol, mz = below(boxes, draft)
    disp = RHO_T * vol
    aw, it, il = waterplane(boxes, draft)
    kb = mz / vol
    usable = [RHO_T * (b[1] - b[0]) * (b[3] - b[2]) * (b[5] - b[4]) * f for b, f in tanks]
    total = fsum(usable)  # correctly rounded on every Python: 3.12 changed float sum()
    req = disp - weight
    if abs(req) < 1e-9 * disp:
        req = 0.0
    fill = req / total if total > 0 and req > 0 else 0.0
    kg_all, fsc_t, fsc_l, ballast_kg = kg, 0.0, 0.0, None
    if req > 0 and 0 < fill <= 1:
        mom = sum(u * fill * (b[4] + 0.5 * (b[5] - b[4]) * f * fill) for (b, f), u in zip(tanks, usable))
        ballast_kg = mom / req
        kg_all = (weight * kg + req * ballast_kg) / disp
        for b, f in tanks:
            if 0 < fill * f < 1:
                lx, ly = b[1] - b[0], b[3] - b[2]
                fsc_t += RHO_T * lx * ly ** 3 / 12 / disp
                fsc_l += RHO_T * ly * lx ** 3 / 12 / disp
    remaining = total - max(usable) if usable else 0.0
    margin = remaining - req if req >= 0 else req
    intact = {
        "intact.displacement_t": disp, "intact.volume_m3": vol, "intact.waterplane_area_m2": aw,
        "intact.kb_m": kb, "intact.bm_trans_m": it / vol, "intact.bm_long_m": il / vol,
        "intact.kg_m": kg_all, "intact.free_surface_correction_m": fsc_t,
        "intact.free_surface_correction_long_m": fsc_l,
        "intact.gm_trans_m": kb + it / vol - kg_all - fsc_t,
        "intact.gm_long_m": kb + il / vol - kg_all - fsc_l,
        "ballast.required_t": req, "ballast.usable_t": total,
        "ballast.usable_with_one_unavailable_t": remaining,
        "ballast.margin_with_one_unavailable_t": margin, "ballast.fill_fraction": fill,
        "ballast.sufficient_with_one_unavailable": margin >= 0, "ballast.ballast_kg_m": ballast_kg,
    }
    for i, (b, perm) in enumerate(comps):
        v = perm * (b[1] - b[0]) * (b[3] - b[2]) * (b[5] - b[4])
        xf, yf, zf = (b[0] + b[1]) / 2, (b[2] + b[3]) / 2, (b[4] + b[5]) / 2
        t2 = draft + v / aw  # lost buoyancy, wall-sided columns
        v2, mz2 = below(boxes, t2)
        kb_lost = (mz2 - v * zf) / vol  # remaining buoyant volume equals vol
        gm_t = kb_lost + it / vol - (kg_all + fsc_t)
        tphi = wall_sided(gm_t, it / vol, v * abs(yf) / vol)
        heel = degrees(atan(tphi)) * (-1 if yf > 0 else 1 if yf < 0 else 0)
        # Added weight, small angle: w = rho v at (yf, zf), draft t2.
        wt = RHO_T * v
        kg_aw = (disp * (kg_all + fsc_t) + wt * zf) / (disp + wt)
        gm_aw = mz2 / v2 + it / v2 - kg_aw
        p = f"flooded.{i}."
        intact |= {p + "draft_m": t2, p + "flooded_volume_m3": v, p + "equilibrium_heel_deg": heel,
                   p + "gm_damaged_m": (gm_t + 1.5 * it / vol * tphi ** 2) / cos(atan(tphi)),
                   p + "small_angle_heel_deg": degrees(atan(wt * abs(yf) / ((disp + wt) * gm_aw)))}
        if xf != 0:
            gm_l = kb_lost + il / vol - (kg_all + fsc_l)
            tth = wall_sided(gm_l, il / vol, v * abs(xf) / vol)
            intact[p + "trim_by_stern_m"] = (-1 if xf > 0 else 1) * (sl + lc) * tth
        else:
            intact[p + "trim_by_stern_m"] = 0.0
    args = dict(pontoon=kind, columns_m=list(columns), pontoon_m=list(pontoon), draft_m=draft,
                weight_t=weight, kg_m=kg, lcg_m=0)
    if tanks:
        args["tanks"] = [dict(box_m=list(b), usable_fraction=f) for b, f in tanks]
    if comps:
        args["compartments"] = [dict(box_m=list(b), permeability=p) for b, p in comps]
    return args, intact


UNITS_SS = "m, t in; m, t, m3, degrees out"
NOTE_SS = ("box hydrostatics: V, KB, BM = I/V; ballast = Delta - W, tanks to one fill fraction; "
           "FSC = sum rho l b^3/12 / Delta; flooded: lost buoyancy, wall-sided columns, "
           "tan(phi)(GM' + BM tan^2/2) = v y/V, GM at heel (GM' + 1.5 BM tan^2)/cos; "
           "small angle tan(phi) = w y/(Delta' GM'') by added weight")
PNA = "SNAME Principles of Naval Architecture Vol. I Ch. II-III relations; closed form"
TANKS = [((x0, x0 + 16, y - 5.5, y + 5.5, 0.5, 7.5), 0.98)
         for y in (30, -30) for x0 in (-35, -17, 1, 19)]
RING = ("ring", (12, 12, 60, 60, 36), (12, 8), 20)
a, e = semi(*RING, 23000, 24, TANKS, [((-1, 1, 24, 36, 0, 8), 0.95)])
case("semisub_stability", "ring_side_compartment", "typical", a, e, NOTE_SS, PNA, UNITS_SS, rel=1e-6)
a, e = semi(*RING, 23000, 24, TANKS, [((24, 36, -5, 5, 0, 8), 0.95)])
del e["flooded.0.gm_damaged_m"]  # transverse GM at a 10 deg trim has no closed form here
case("semisub_stability", "ring_cross_pontoon_trim", "nonlinear", a, e,
     NOTE_SS + "; compartment forward on the centreline: no heel, trim by the head; "
     "tan(theta)(GM_L' + BM_L tan^2/2) = v x/V with GM_L' using the longitudinal "
     "free-surface correction (wall-sided columns, waterline stays in them)", PNA, UNITS_SS, rel=1e-6)
full = [(b, 1.0) for b, _ in TANKS]
disp_ring = RHO_T * below(semi_boxes("ring", 12, 12, 60, 60, 36, 12, 8), 20)[0]
w_full = disp_ring - fsum(RHO_T * 16 * 11 * 7 for _ in full)
a, e = semi(*RING, w_full, 24, full)
case("semisub_stability", "tanks_pressed_full", "limit", a, e,
     NOTE_SS + "; ballast exactly fills every tank: no free surface", PNA, UNITS_SS, rel=1e-6)
TWIN = ("twin", (10, 10, 50, 40, 30), (10, 6), 15)
a, e = semi(*TWIN, 11070, 12)
case("semisub_stability", "twin_weight_equals_displacement", "limit", a, e,
     NOTE_SS + "; V = 7200 + 3600 m3, Delta = 11070 t: no ballast", PNA, UNITS_SS, rel=1e-6)
a, e = semi(*TWIN, 12000, 12)
case("semisub_stability", "twin_overweight", "unusual", a, e,
     NOTE_SS + "; weight exceeds displacement by 930 t: negative ballast, margin -930 t",
     PNA, UNITS_SS, rel=1e-6)
a, e = semi(*TWIN, 9000, 12)
case("semisub_stability", "twin_no_tanks", "unusual", a, e,
     NOTE_SS + "; 2070 t ballast needed, no tanks: margin -2070 t, G as given", PNA, UNITS_SS, rel=1e-6)
case("semisub_stability", "draft_at_pontoon_top", "unusual",
     dict(pontoon="twin", columns_m=[10, 10, 50, 40, 30], pontoon_m=[10, 6], draft_m=6,
          weight_t=9000, kg_m=12, lcg_m=0), REFUSE,
     "the draft must lie strictly between the pontoon top and the column top", PNA, UNITS_SS)


# A refusal passes only when the tool's own refusal ("Input refused.") names the input it
# rejected. An HTTP, JSON-RPC or "tool not listed" error is an infrastructure failure, not
# a refusal, and fails the case.
REFUSAL_PREFIX = "Input refused."
REFUSED_INPUTS = {
    ("mooring_catenary", "lift_off_refused"): ("length_m",),
    ("berthing_energy", "mass_coefficient_below_one"): ("mass_coefficient",),
    ("bollard_pull_required", "efficiency_zero"): ("tug_efficiency",),
    ("sling_tension", "horizontal_refused"): ("angle_from_vertical_deg",),
    ("snapback_energy", "load_above_mbl"): ("line_load_t",),
    ("current_drag", "cd_and_roughness"): ("drag_coefficient", "roughness_ratio"),
    ("stability_weight", "passive_without_basis"): ("passive_resistance_basis",),
    ("tank_sloshing_period", "fill_below_minimum"): ("liquid_height_m",),
    ("semisub_heave", "added_mass_without_pontoon"): ("added_mass_t",),
    ("semisub_stability", "draft_at_pontoon_top"): ("draft_m",),
}
for _c in CASES:
    if _c["expected"] == REFUSE:
        _c["refuses"] = REFUSED_INPUTS[_c["tool"], _c["case"]]
assert len(REFUSED_INPUTS) == sum(c["expected"] == REFUSE for c in CASES)
assert len({(c["tool"], c["case"]) for c in CASES}) == len(CASES)
