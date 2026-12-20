"""Independent SI calculations, except where the public input names specify otherwise."""

import csv
from pathlib import Path
from math import (
    acosh,
    acos,
    ceil,
    cos,
    degrees,
    exp,
    hypot,
    log,
    pi,
    radians,
    sqrt,
    tan,
    tanh,
)

CASES = {}


def add(tool, ordinary, limit, scale, negative, missing):
    args, _ = ordinary
    CASES[tool] = {
        "ordinary": ordinary,
        "limit": limit,
        "scale": (args | scale, None),
        "negative": (args | negative, None),
        "missing": ({k: v for k, v in args.items() if k != missing}, None),
    }
    assert (
        missing in args
        and scale.keys() <= args.keys()
        and negative.keys() <= args.keys()
    )


def sling(load, angle):
    # Hibbeler, Engineering Mechanics: Statics. Balance each half of the load.
    v = load / 2
    h = v * tan(radians(angle))
    return dict(load_kn=load, angle_from_vertical_deg=angle), dict(
        tension_per_leg_kn=v / cos(radians(angle)),
        vertical_force_per_leg_kn=v,
        left_horizontal_force_kn=-h,
        right_horizontal_force_kn=h,
    )


add(
    "sling_tension",
    sling(137, 32),
    sling(9.2, 89.8),
    dict(load_kn=137000),
    dict(load_kn=-137),
    "angle_from_vertical_deg",
)


def grade(u):
    return "PASS" if u <= 1 else "FAIL"


def berth(v, rating):
    # PIANC WG33, normal energy, configuration factor one.
    e = 18270 * v**2 / 2 * 1.4 * 0.64 * 0.97
    return dict(
        approach_speed_m_s=v,
        displacement_t=18270,
        mass_coefficient=1.4,
        eccentricity_coefficient=0.64,
        softness_coefficient=0.97,
        fender_rated_energy_kj=rating,
    ), dict(berthing_energy_kj=e, utilisation=e / rating, adequate=e <= rating)


add(
    "berthing_energy",
    berth(0.13, 225),
    berth(0.18, 257.2),
    dict(approach_speed_m_s=130),
    dict(displacement_t=-2),
    "fender_rated_energy_kj",
)


def pull(v, efficiency):
    # DNV-RP-H103, current alone. One tonne-force is 9806.65 N.
    current = 0.5 * 1025 * 83 * 0.92 * v**2 / 9806.65
    return dict(
        current_speed_m_s=v,
        bow_area_m2=83,
        drag_coefficient=0.92,
        beam_m=23,
        hs_m=0,
        reflection_coefficient=0.55,
        wind_parts=[],
        wind_speed_m_s=0,
        tug_efficiency=efficiency,
    ), dict(
        required_bollard_pull_tf=current / efficiency,
        current_force_tf=current,
        tow_force_tf=current,
        wind_force_tf=0,
        wave_drift_force_tf=0,
    )


add(
    "bollard_pull_required",
    pull(1.47, 0.76),
    pull(0.02, 1),
    dict(current_speed_m_s=147),
    dict(bow_area_m2=-4),
    "tug_efficiency",
)


def tow(bp, line):
    # DNV-ST-N001 (Dec 2023), non-benign, no length adjustment.
    mbl = bp * max(2, min(3, (220 - bp) / 60))
    return dict(
        continuous_bollard_pull_t=bp, selected_mbl_t=line, towing_area="other"
    ), dict(
        required_towline_mbl_t=mbl,
        required_bridle_leg_ulc_t=min(1.25 * mbl, mbl + 40),
        towline_utilisation=mbl / line,
        towline_strong_enough=line >= mbl,
    )


add(
    "towline_load",
    tow(76, 210),
    tow(39.99, 119.96),
    dict(continuous_bollard_pull_t=76000),
    dict(continuous_bollard_pull_t=-1),
    "towing_area",
)


def spring(load):
    # Linear spring, work equals triangular area under the force-extension curve.
    dx = 83 * 0.14 * load / 171
    return dict(
        line_load_t=load,
        line_length_m=83,
        line_mbl_t=171,
        elongation_at_break_percent=14,
    ), dict(
        stored_energy_kj=9.80665 * load * dx / 2,
        line_stretch_m=dx,
        load_to_mbl_ratio=load / 171,
    )


add(
    "snapback_energy",
    spring(63),
    spring(171),
    dict(line_length_m=83000),
    dict(line_length_m=-2),
    "line_mbl_t",
)


def chain(h, length):
    # LibreTexts, statics of a uniform catenary. Suspended reach only.
    w = 97 * 9.81 / 1000
    a = 523 / w
    arc = sqrt(h * (2 * a + h))
    return dict(height=h, length=length, H=523, weight=97), dict(
        fairlead_tension_kn=523 + h * w,
        horizontal_distance_m=a * acosh(1 + h / a),
        arc_length_m=arc,
        grounded_length_m=length - arc,
        fairlead_angle_deg=degrees(acos(a / (a + h))),
    )


add(
    "mooring_catenary",
    chain(73, 640),
    chain(73, round(sqrt(73 * (1046 / 0.95157 + 73)), 4) + 0.001),
    dict(weight=951.57),
    dict(length=-4),
    "H",
)


def drag(speed):
    return dict(
        current_speed_m_s=speed,
        diameter_m=0.74,
        drag_coefficient=0.91,
        kinematic_viscosity_m2_s=0.00000115,
    ), dict(
        drag_n_per_m=0.5 * 1025 * 0.74 * 0.91 * speed**2,
        reynolds_number=speed * 0.74 / 0.00000115,
    )


add(
    "current_drag",
    drag(1.71),
    drag(0.001),
    dict(diameter_m=740),
    dict(diameter_m=-0.74),
    "current_speed_m_s",
)


def morison(v):
    # Morison et al. Signed drag plus fluid acceleration times displaced mass and Cm.
    drag = 0.5 * 1027 * 0.57 * 0.82 * v * abs(v)
    inertia = 1027 * pi * (0.57 / 2) ** 2 * 1.92 * 0.76
    return dict(
        water_density_kg_m3=1027,
        coated_diameter_m=0.57,
        cd=0.82,
        cl=0.68,
        cm=1.92,
        water_velocity_m_s=v,
        water_acceleration_m_s2=0.76,
    ), dict(
        total_horizontal_n_per_m=drag + inertia,
        drag_n_per_m=drag,
        inertia_n_per_m=inertia,
        lift_n_per_m=0.5 * 1027 * 0.57 * 0.68 * v**2,
    )


add(
    "morison_pipe_loads",
    morison(-1.68),
    morison(0),
    dict(coated_diameter_m=570),
    dict(coated_diameter_m=-0.57),
    "cm",
)


def slosh(height):
    # API 650 Annex E, metric diameter
    ks = 0.578 / sqrt(tanh(3.68 * height / 31))
    return dict(tank_diameter_m=31, liquid_height_m=height), dict(
        convective_period_s=1.8 * ks * sqrt(31), sloshing_period_coefficient_ks=ks
    )


add(
    "tank_sloshing_period",
    slosh(12.6),
    slosh(0.101),
    dict(tank_diameter_m=31000),
    dict(tank_diameter_m=-3),
    "liquid_height_m",
)


def wave(depth):
    # Airy theory. Bisection in kh, with a bracket for both test depths.
    omega = 2 * pi / 9.3
    lo, hi = 0, 100
    for _ in range(90):
        x = (lo + hi) / 2
        if x * tanh(x) < omega**2 * depth / 9.80665:
            lo = x
        else:
            hi = x
    length = 2 * pi * depth / x
    return dict(period_s=9.3, water_depth_m=depth), dict(
        wavelength_m=length,
        wave_number_rad_per_m=x / depth,
        phase_speed_m_s=length / 9.3,
        depth_regime="shallow" if x < pi / 10 else "intermediate",
    )


add(
    "wave_number",
    wave(23.7),
    wave(0.23),
    dict(period_s=9300),
    dict(water_depth_m=-1),
    "period_s",
)


def lay(radius):
    over = 0.438 / 2 / radius
    sag = 0.438 / 2 / 79
    return dict(
        outside_diameter_m=0.438, overbend_radius_m=radius, sagbend_radius_m=79
    ), dict(
        overbend_strain=over,
        sagbend_strain=sag,
        overbend_utilisation=over / 0.005,
        sagbend_utilisation=sag / 0.005,
        pass_fail=grade(max(over, sag) / 0.005),
    )


add(
    "slay_strain",
    lay(57),
    lay(43.799),
    dict(outside_diameter_m=438),
    dict(outside_diameter_m=-1),
    "sagbend_radius_m",
)


def static_weight(h, w):
    # DNV-RP-F109 absolute stability without passive resistance.
    required = 1.3 * (h / 0.4 + 87)
    return dict(
        horizontal_peak_n_per_m=h,
        lift_peak_n_per_m=87,
        gamma_sc=1.3,
        mu_soil=0.4,
        submerged_weight_n_per_m=w,
    ), dict(
        required_weight_n_per_m=required,
        weight_margin_n_per_m=w - required,
        lateral_utilisation=required / w,
        vertical_utilisation=1.3 * 87 / w,
        is_stable=w >= required,
    )


add(
    "stability_weight",
    static_weight(137, 682),
    static_weight(137, 558.34),
    dict(submerged_weight_n_per_m=0.682),
    dict(submerged_weight_n_per_m=-1),
    "mu_soil",
)


def buoyancy(t, coat, contents):
    # Archimedes. Bare empty limit near neutral buoyancy.
    area = pi * 0.438**2 / 4
    bore = pi * (0.219 - t) ** 2
    outer = pi * (0.219 + coat) ** 2
    steel = (area - bore) * 7850
    coating = (outer - area) * 2280
    return dict(
        outside_diameter_m=0.438,
        wall_thickness_m=t,
        steel_density_kg_m3=7850,
        coating_density_kg_m3=2280,
        coating_thickness_m=coat,
        contents_density_kg_m3=contents,
        water_density_kg_m3=1025,
    ), dict(
        submerged_weight_n_per_m=9.81
        * (steel + coating + bore * contents - outer * 1025),
        steel_mass_kg_per_m=steel,
        coating_mass_kg_per_m=coating,
        contents_mass_kg_per_m=bore * contents,
        displaced_water_mass_kg_per_m=outer * 1025,
    )


add(
    "submerged_pipe_weight",
    buoyancy(0.018, 0.034, 847),
    buoyancy(0.01479, 0, 0),
    dict(coating_thickness_m=34),
    dict(wall_thickness_m=-0.018),
    "contents_density_kg_m3",
)


def mat(moment):
    # Hansen (1970), surface clay, purely vertical force, no depth or inclination factors.
    b = 5.6 - 2 * moment / 936
    area = b * 9
    q = (pi + 2) * 14 * (1 + 0.2 * b / 9)
    return dict(
        width_b_m=5.6,
        length_l_m=9,
        embedment_depth_m=0,
        condition="undrained",
        undrained_shear_strength_kpa=14,
        submerged_unit_weight_kn_m3=7,
        vertical_load_kn=936,
        moment_knm=moment,
    ), dict(
        vertical_capacity_kn=area * q,
        sliding_capacity_kn=area * 14,
        effective_width_m=b,
        bearing_utilisation=936 / (q * area),
    )


add(
    "mudmat_bearing_capacity",
    mat(234),
    mat(2619),
    dict(length_l_m=9000),
    dict(width_b_m=-1),
    "vertical_load_kn",
)


def pile(su):
    # API RP 2GEO, plugged circular pile.
    ratio = su / 88
    alpha = min(1, 0.5 * ratio ** (-0.5 if ratio <= 1 else -0.25))
    shaft = alpha * su * pi * 0.93 * 21
    tip = 9 * su * pi * 0.93**2 / 4
    return dict(
        embedded_length_m=21,
        outside_diameter_m=0.93,
        undrained_shear_strength_kpa=su,
        effective_overburden_kpa=88,
    ), dict(
        total_capacity_kn=shaft + tip,
        shaft_friction_kn=shaft,
        end_bearing_kn=tip,
        alpha=alpha,
    )


add(
    "pile_axial_capacity_clay",
    pile(47),
    pile(21.99),
    dict(outside_diameter_m=930),
    dict(embedded_length_m=-1),
    "effective_overburden_kpa",
)


# API RP 1111. Use a common pipe so the pressure and interaction screens cross-check.
D = 0.456
Y = 415
U = 527
OD = dict(outside_diameter_m=456)
BAD_WALL = dict(wall_thickness_m=-0.019)


def steel(t):
    return dict(outside_diameter_m=D, wall_thickness_m=t, smys_mpa=Y)


def pb(t):
    if D / t > 15:
        return 0.9 * (Y + U) * t / (D - t)
    return 0.45 * (Y + U) * log(D / (D - 2 * t))


def burst(t, pressure):
    ratio = pressure / (0.72 * pb(t))
    return dict(
        **steel(t),
        smts_mpa=U,
        burst_design_factor=0.72,
        net_internal_pressure_mpa=pressure,
    ), dict(
        burst_pressure_mpa=pb(t),
        allowable_pressure_mpa=0.72 * pb(t),
        utilisation=ratio,
        pass_fail=grade(ratio),
    )


add("pipe_burst", burst(0.019, 19.8), burst(0.03041, 43.7), OD, BAD_WALL, "smts_mpa")


def combined(t, force, p):
    ty = 1000 * pi * (D - t) * t * Y
    ratio = hypot((p - 3) / pb(t), force / ty) / 0.9
    return dict(
        **steel(t),
        smts_mpa=U,
        load_condition="operational",
        effective_tension_kn=force,
        internal_pressure_mpa=p,
        external_pressure_mpa=3,
    ), dict(
        utilisation=ratio,
        burst_pressure_mpa=pb(t),
        yield_tension_kn=ty,
        pass_fail=grade(ratio),
    )


add(
    "pipe_combined_loading",
    combined(0.019, 873, 21),
    combined(0.019, 9750, 3),
    OD,
    BAD_WALL,
    "effective_tension_kn",
)


def components(t):
    return 2 * 207000 * (t / D) ** 3 / (1 - 0.3**2), 2 * Y * t / D


def collapse(t, depth):
    pe, py = components(t)
    pc = 1 / hypot(1 / pe, 1 / py)
    ratio = 1025 * 9.81 * depth / 1e6 / (0.7 * pc)
    return dict(
        **steel(t),
        youngs_modulus_mpa=207000,
        poisson_ratio=0.3,
        manufacturing="seamless",
        water_depth_m=depth,
    ), dict(
        collapse_pressure_mpa=pc,
        elastic_collapse_pressure_mpa=pe,
        yield_pressure_mpa=py,
        utilisation=ratio,
        pass_fail=grade(ratio),
    )


add(
    "pipe_collapse",
    collapse(0.019, 937),
    collapse(0.019, 3999.9),
    OD,
    BAD_WALL,
    "poisson_ratio",
)


def bending(t, strain, po):
    pe, py = components(t)
    pc = 1 / hypot(1 / pe, 1 / py)
    eb = 50 * t / D
    ratio = (2 * strain / eb + po / (0.7 * pc)) * (1 + 20 * 0.003)
    return dict(
        **steel(t),
        bending_strain_percent=strain,
        ovality_percent=0.3,
        external_pressure_mpa=po,
        internal_pressure_mpa=0,
        manufacturing="erw",
        load_condition="in_place",
    ), dict(
        utilisation=ratio,
        pure_bending_buckling_strain_percent=eb,
        collapse_pressure_mpa=pc,
        pass_fail=grade(ratio),
    )


add(
    "pipe_bending_external_pressure",
    bending(0.019, 0.24, 6.8),
    bending(0.009121, 0.41, 0.9),
    OD,
    BAD_WALL,
    "load_condition",
)


def propagation(t, depth):
    p = 24 * Y * (t / D) ** 2.4
    return dict(**steel(t), water_depth_m=depth), dict(
        propagating_buckle_pressure_mpa=p,
        transition_water_depth_m=p * 1e6 / (1025 * 9.81),
    )


add(
    "propagating_buckle",
    propagation(0.019, 340),
    propagation(0.019, round(24 * Y * (0.019 / D) ** 2.4 * 1e6 / (1025 * 9.81), 2)),
    OD,
    BAD_WALL,
    "smys_mpa",
)


def ovality(t, f):
    # EPRG 2022. On this interval the LHS decreases and the RHS increases.
    pe, pp = components(t)
    low, high = 0, min(pe, pp)
    for _ in range(80):
        p = (low + high) / 2
        if (pe - p) * (pp**2 - p**2) > p * pe * pp * D / t * f:
            low = p
        else:
            high = p
    return dict(
        **steel(t), youngs_modulus_mpa=207000, poisson_ratio=0.3, ovality_fraction=f
    ), dict(
        collapse_pressure_mpa=p,
        elastic_collapse_pressure_mpa=pe,
        plastic_collapse_pressure_mpa=pp,
    )


add(
    "ovality_collapse",
    ovality(0.019, 0.0073),
    ovality(0.019, 0),
    OD,
    BAD_WALL,
    "ovality_fraction",
)


def corrosion(depth):
    # DNV-RP-F101 Part B, isolated defect, UTS taken as specified minimum.
    q = sqrt(1 + 0.31 * 7.3**2 / (22 * 0.5))
    intact = 2 * 0.5 * 70400 / (22 - 0.5)
    x = depth / 0.5
    return dict(
        outside_diameter_in=22,
        wall_thickness_in=0.5,
        smts_psi=70400,
        defect_depth_in=depth,
        defect_length_in=7.3,
    ), dict(
        capacity_pressure_psi=intact * (1 - x) / (1 - x / q),
        intact_pressure_psi=intact,
        Q=q,
    )


add(
    "corrosion_capacity",
    corrosion(0.177),
    corrosion(0.425),
    dict(outside_diameter_in=558.8),
    dict(wall_thickness_in=-0.5),
    "defect_depth_in",
)


def containment(ca, derating):
    # DNV-ST-F101, normal class, ordinary material, no external pressure.
    t1 = 0.019 * 0.9 - ca
    strength = 0.96 * min(Y - derating, (U - derating) / 1.15)
    resistance = 4 * t1 * strength / (sqrt(3) * (D - t1))
    return dict(
        **steel(0.019),
        smts_mpa=U,
        corrosion_allowance_m=ca,
        fabrication_tolerance_pct=10,
        temperature_derating_mpa=derating,
        safety_class="normal",
    ), dict(
        burst_resistance_mpa=resistance,
        maop_mpa=resistance / (1.1 * 1.15 * 1.138),
        t1_m=t1,
        f_cb_mpa=strength,
    )


add(
    "pipe_pressure_containment_dnv",
    containment(0.0013, 12),
    containment(0.017, 0),
    OD,
    BAD_WALL,
    "safety_class",
)


def walls(p, f):
    # ASME B31.4 and B31.8 Barlow equations. Nominal wall includes allowance.
    liquid = p * 456 / (2 * Y * 0.68) + 1.7
    gas = p * 456 / (2 * Y * f * 0.93) + 1.7
    return dict(
        outside_diameter_mm=456,
        design_pressure_mpa=p,
        corrosion_allowance_mm=1.7,
        mill_undertolerance_fraction=0.125,
        smys_mpa=Y,
        b31_4=dict(design_factor=0.68, joint_factor=1),
        b31_8=dict(design_factor=f, joint_factor=1, temperature_derating_factor=0.93),
    ), dict(
        governing_nominal_thickness_mm=max(liquid, gas),
        thinnest_nominal_thickness_mm=min(liquid, gas),
    )


add(
    "pipe_wall_thickness",
    walls(13.6, 0.6),
    walls(8.2, 0.8),
    dict(design_pressure_mpa=13600000),
    dict(outside_diameter_mm=-456),
    "corrosion_allowance_mm",
)


def cp(area, years):
    # DNV-RP-B401 (2010), bare steel, long stand-off cylinder.
    # With 90% mass consumed and 90% length remaining, radius falls to one third.
    radius = 0.082
    length = 1.8
    mass = 2750 * pi * radius**2 * length
    initial, mean, final = [area * j / 1000 for j in (183, 91, 124)]
    required = mean * years * 8760 / (2000 * 0.9)

    def count(current, length_m, r):
        resistance = 0.28 * (log(4 * length_m / r) - 1) / (2 * pi * length_m)
        return ceil(current * resistance / 0.25)

    n = max(
        ceil(required / mass),
        count(initial, length, radius),
        count(final, 0.9 * length, radius / 3),
    )
    return dict(
        component="structure",
        b401_edition="2010",
        surface_area_m2=area,
        initial_current_density_ma_m2=183,
        mean_current_density_ma_m2=91,
        final_current_density_ma_m2=124,
        initial_coating_breakdown_factor=1,
        mean_coating_breakdown_factor=1,
        final_coating_breakdown_factor=1,
        design_life_years=years,
        seawater_resistivity_ohm_m=0.28,
        anode_type="stand_off",
        anode_net_mass_kg=mass,
        anode_length_m=length,
        anode_equivalent_radius_m=radius,
        anode_utilisation_factor=0.9,
    ), dict(
        number_of_anodes=n,
        required_total_net_anode_mass_kg=required,
        installed_net_anode_mass_kg=n * mass,
    )


add(
    "cathodic_protection_anode_design",
    cp(1364, 22),
    cp(7.8, 1),
    dict(anode_length_m=1800),
    dict(anode_net_mass_kg=-1),
    "design_life_years",
)


def fatigue(stress, thickness, cycles):
    # DNV-RP-C203 D in air, effective ranges on either side of the knee.
    s = stress * max(1, thickness / 25) ** 0.2
    life = 10**12.164 / s**3 if s > 52.63 else 10**15.606 / s**5
    d = cycles / life
    return dict(
        detail_class="D",
        environment="air",
        thickness_mm=thickness,
        stress_histogram=[dict(stress_range_mpa=stress, cycles=cycles)],
        design_life_years=18,
        histogram_period_years=1,
        allowable_damage=0.5,
    ), dict(
        miner_damage_over_design_life=18 * d,
        fatigue_life_years=0.5 / d,
        pass_fail=grade(36 * d),
    )


add(
    "sn_fatigue_life",
    fatigue(86, 34, 48200),
    fatigue(52.61, 22, 277900),
    dict(thickness_mm=0.034),
    dict(thickness_mm=-2),
    "environment",
)


def arps(model, months, cap):
    # Synthetic exact Arps histories. Avoid regression by prescribing qi and Di.
    days = [31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31][:months]  # 2024

    def rate(years):
        return 714 * (
            exp(-0.48 * years) if model == "exponential" else 1 / (1 + 0.48 * years)
        )

    rates = [rate(sum(days[:i]) / 365.25) for i in range(months)]
    produced = sum(d * r for d, r in zip(days, rates))
    future = [rate(i / 12) for i in range(months, months + cap) if rate(i / 12) > 389]
    remaining = sum(future) * 365.25 / 12
    return dict(
        model=model,
        first_month="2024-01",
        monthly_oil_rate_bopd=rates,
        max_forecast_months=cap,
        economic_limit_bopd=389,
    ), dict(
        eur_bbl=produced + remaining,
        produced_in_history_bbl=produced,
        remaining_bbl=remaining,
        initial_rate_qi_bopd=714,
        nominal_decline_di_per_year=0.48,
        economic_limit_reached=len(future) < cap,
    )


add(
    "decline_and_eur",
    arps("exponential", 11, 48),
    arps("harmonic", 6, 1),
    dict(economic_limit_bopd=389000),
    dict(max_forecast_months=-1),
    "first_month",
)


def production(start, end):
    # BSEE OGOR-A, WR627 field, independent October 2026 extract, bbl / Mcf / bbl.
    with Path(__file__).with_name("wr627.csv").open() as stream:
        rows = [
            r for r in csv.DictReader(stream) if start <= int(r["month"][:4]) <= end
        ]
    assert len(rows) == 12 * (end - start + 1) and all(int(r["records"]) for r in rows)
    oil, gas, water = (
        sum(int(r[col]) for r in rows) for col in ("oil_bbl", "gas_mcf", "water_bbl")
    )
    return dict(lookup_by="field", code="WR627", first_year=start, last_year=end), {
        "total.oil_bbl": oil,
        "total.gas_mcf": gas,
        "total.water_bbl": water,
    }


add(
    "bsee_production_lookup",
    production(2018, 2019),
    production(2015, 2015),
    dict(first_year=201801),
    dict(first_year=-2018),
    "code",
)


def cost(start, end):
    # Published BLS annual index inputs (drilling, machinery). Equal shares at base year.
    points = {
        1998: (154.6, 160.1833),
        2014: (452.025, 267.8),
        2017: (323.5667, 265.425),
        2026: (400.1825, 336.447),
    }

    def to_reference(year):
        return sum(a / b for a, b in zip(points[2026], points[year])) / 2

    factor = to_reference(start) / to_reference(end)
    return dict(base_year=start, target_year=end, amount_usd=436725), dict(
        factor=factor, amount_usd=436725 * factor
    )


add(
    "cost_escalation_factor",
    cost(2014, 2017),
    cost(1998, 2026),
    dict(amount_usd=43672500),
    dict(amount_usd=-5),
    "target_year",
)


def lcoe(energy):
    # NREL Cost of Wind Energy Review, choose a 1 MW plant.
    capital = 2940 * 1000 * 0.074 / energy
    annual = 83 * 1000 / energy
    return dict(
        net_energy_mwh_per_mw_yr=energy,
        capex_usd_per_kw=2940,
        opex_usd_per_kw_yr=83,
        fixed_charge_rate_percent=7.4,
    ), dict(
        lcoe_usd_per_mwh=capital + annual,
        capital_part_usd_per_mwh=capital,
        operating_part_usd_per_mwh=annual,
        net_capacity_factor_percent=100 * energy / 8760,
    )


add(
    "wind_lcoe",
    lcoe(3741),
    lcoe(8760),
    dict(net_energy_mwh_per_mw_yr=3741000),
    dict(net_energy_mwh_per_mw_yr=-1),
    "fixed_charge_rate_percent",
)


def scatter(limit):
    heights = [0.7, 1.3, 2.6]
    counts = [[7, 3], [8, 19], [4, 6]]
    usable = sum(
        c for h, row in zip(heights, counts) for c, m in zip(row, limit) if h <= m
    )
    return dict(Hs=heights, Tp=[6.7, 9.4], counts=counts, limits=limit), dict(
        operability_pct=100 * usable / sum(map(sum, counts))
    )


add(
    "scatter_workability",
    scatter([1.7, 1.2]),
    scatter([0.6999, 0.7]),
    dict(Hs=[700, 1300, 2600]),
    dict(Tp=[-1, 9.4]),
    "counts",
)


def windows(duration):
    # At or below 1.7 m for 3, 1 and 2 consecutive two-hour intervals.
    runs = [6, 2, 4]
    usable = [h for h in runs if h >= duration]
    return dict(
        hs_series_m=[0.6, 1.2, 1.7, 2.2, 1.3, 2.1, 1.7, 0.8],
        time_step_hours=2,
        hs_limit_m=1.7,
        required_duration_hours=duration,
    ), dict(
        workability_pct=100 * sum(usable) / 16,
        calm_hours_pct=75,
        number_of_windows_long_enough=len(usable),
        operation_fits_a_window=bool(usable),
        pass_fail="PASS" if usable else "FAIL",
    )


add(
    "weather_window",
    windows(4),
    windows(6.01),
    dict(hs_limit_m=1700),
    dict(time_step_hours=-2),
    "required_duration_hours",
)


def growth(delta):
    strain = 11.7e-6 * delta
    return dict(
        length_m=378, expansion_coefficient_per_c=11.7e-6, temperature_change_c=delta
    ), dict(
        free_growth_m=378 * strain,
        free_growth_mm=378000 * strain,
        thermal_strain=strain,
    )


add(
    "thermal_growth",
    growth(-34),
    growth(499.9),
    dict(length_m=378000),
    dict(length_m=-1),
    "temperature_change_c",
)


def head(h):
    rise = 1023 * 9.81 * h
    return dict(
        height_m=h, density_kg_m3=1023, gravity_m_s2=9.81, surface_pressure_pa=101325
    ), dict(
        seabed_pressure_pa=101325 + rise,
        column_pressure_rise_pa=rise,
        seabed_pressure_bar=(101325 + rise) / 1e5,
    )


add(
    "seabed_pressure",
    head(158),
    head(11999),
    dict(height_m=158000),
    dict(height_m=-158),
    "density_kg_m3",
)


# Retain the original out-of-domain shallow fill as an extra validation probe.
CASES["tank_sloshing_period"]["below_minimum"] = (slosh(0.031)[0], None)
# At the near-limit weight, a kN/m value in the N/m field reverses the decision.
CASES["stability_weight"]["scale_horizontal"] = (static_weight(0.137, 558.34)[0], None)


# Exact decimal boundaries. Evaluate equality before converting to floating point.
def boundary(name, inputs, expected):
    CASES[name]["equality"] = (CASES[name]["ordinary"][0] | inputs, expected)


# .234 / (2 x 23.4) = 1/200
boundary(
    "slay_strain",
    dict(outside_diameter_m=0.234, overbend_radius_m=23.4),
    dict(overbend_strain=0.005, overbend_utilisation=1, pass_fail="PASS"),
)
# .17340 / .204 = 17/20
q_equal = sqrt(1 + 0.31 * 7.3**2 / (22 * 0.204))
boundary(
    "corrosion_capacity",
    dict(wall_thickness_in=0.204, defect_depth_in=0.1734),
    dict(
        capacity_pressure_psi=2
        * 0.204
        * 70400
        / (22 - 0.204)
        * 0.15
        / (1 - 0.85 / q_equal),
        d_over_t=0.85,
        Q=q_equal,
    ),
)
# OD/wall = 50 exactly
pe50 = 2 * 207000 / 50**3 / 0.91
pc50 = 1 / hypot(1 / pe50, 50 / (2 * Y))
u50 = (2 * 0.24 + 6.8 / (0.7 * pc50)) * 1.06
boundary(
    "pipe_bending_external_pressure",
    dict(outside_diameter_m=0.224, wall_thickness_m=0.00448),
    dict(utilisation=u50, collapse_pressure_mpa=pc50, pass_fail=grade(u50)),
)
# 13/10 x (82 / (2/5) + 87) = 379.6
boundary(
    "stability_weight",
    dict(horizontal_peak_n_per_m=82, submerged_weight_n_per_m=379.6),
    dict(required_weight_n_per_m=379.6, lateral_utilisation=1, is_stable=True),
)


# 10,000 tonnes at 0.1 m/s, added mass 1.5 and eccentricity 0.7.
boundary(
    "berthing_energy",
    dict(
        displacement_t=10000,
        approach_speed_m_s=0.1,
        mass_coefficient=1.5,
        eccentricity_coefficient=0.7,
        softness_coefficient=1,
        fender_rated_energy_kj=52.5,
    ),
    dict(berthing_energy_kj=52.5, utilisation=1, adequate=True),
)
boundary(
    "towline_load",
    dict(continuous_bollard_pull_t=33.2, selected_mbl_t=99.6),
    dict(
        required_towline_mbl_t=99.6, towline_utilisation=1, towline_strong_enough=True
    ),
)
# (D-t)/t = 30. Burst = 0.9 x 942 / 30 = 28.26 MPa.
boundary(
    "pipe_burst",
    dict(
        outside_diameter_m=0.403,
        wall_thickness_m=0.013,
        net_internal_pressure_mpa=20.3472,
    ),
    dict(
        burst_pressure_mpa=28.26,
        allowable_pressure_mpa=20.3472,
        utilisation=1,
        pass_fail="PASS",
    ),
)
boundary(
    "pipe_combined_loading",
    dict(
        outside_diameter_m=0.403,
        wall_thickness_m=0.013,
        effective_tension_kn=0,
        internal_pressure_mpa=28.434,
    ),
    dict(
        burst_pressure_mpa=28.26,
        combined_load_ratio=0.9,
        utilisation=1,
        pass_fail="PASS",
    ),
)


# Check decisions directly. The looser numerical replay tolerance cannot adjudicate
# a 1e-9 limit. Each delta is a relative overload on the governing quantity.
def probe(tool, label, changes, expected, base="ordinary"):
    CASES[tool][label] = (CASES[tool][base][0] | changes, expected)


def edges():
    pc = collapse(0.019, 0)[1]["collapse_pressure_mpa"]
    depth = 0.7 * pc * 1e6 / (1025 * 9.81)
    maop = containment(0.0013, 12)[1]["maop_mpa"]
    damage = fatigue(86, 34, 48200)[1]["miner_damage_over_design_life"]
    for label, delta in (
        ("just_below", -2e-9),
        ("exact", 0),
        ("within", 0.5e-9),
        ("beyond", 2e-9),
    ):
        k = 1 + delta
        ok = label != "beyond"
        verdict = "PASS" if ok else "FAIL"
        if delta:
            for tool, field, x, decision in (
                (
                    "pipe_burst",
                    "net_internal_pressure_mpa",
                    20.3472 * k,
                    dict(pass_fail=verdict),
                ),
                (
                    "pipe_combined_loading",
                    "internal_pressure_mpa",
                    3 + 25.434 * k,
                    dict(pass_fail=verdict),
                ),
                ("slay_strain", "overbend_radius_m", 23.4 / k, dict(pass_fail=verdict)),
                (
                    "stability_weight",
                    "submerged_weight_n_per_m",
                    379.6 / k,
                    dict(is_stable=ok),
                ),
                (
                    "berthing_energy",
                    "fender_rated_energy_kj",
                    52.5 / k,
                    dict(adequate=ok),
                ),
                (
                    "towline_load",
                    "selected_mbl_t",
                    99.6 / k,
                    dict(towline_strong_enough=ok),
                ),
            ):
                probe(tool, label, {field: x}, decision, "equality")
            # Inclusive domain boundaries. Beyond them the tool must refuse.
            probe(
                "corrosion_capacity",
                label,
                dict(defect_depth_in=0.1734 * k),
                dict(d_over_t=0.85 * k) if ok else None,
                "equality",
            )
            probe(
                "pipe_bending_external_pressure",
                label,
                dict(outside_diameter_m=0.224 * k),
                dict(pass_fail="FAIL") if ok else None,
                "equality",
            )
        probe(
            "pipe_collapse",
            label,
            dict(water_depth_m=depth * k),
            dict(pass_fail=verdict),
        )
        probe(
            "pipe_pressure_containment_dnv",
            label,
            dict(design_pressure_mpa=maop * k),
            dict(design_pressure_within_maop=ok),
        )
        probe(
            "sn_fatigue_life",
            label,
            dict(allowable_damage=damage / k),
            dict(pass_fail=verdict),
        )
        probe(
            "weather_window",
            label,
            dict(required_duration_hours=6 * k),
            dict(
                pass_fail=verdict,
                operation_fits_a_window=ok,
                workability_pct=37.5 if ok else 0,
            ),
        )
        # No pressure or ovality. 2 * strain / (50 t/D) = k.
        probe(
            "pipe_bending_external_pressure",
            "strain_" + label,
            dict(
                ovality_percent=0,
                external_pressure_mpa=0,
                bending_strain_percent=25 * 0.019 / D * k,
            ),
            dict(pass_fail=verdict),
        )
        # 1% is the *inclusive* lower end of ordinary sliding utilisation.
        # H = L = 4 gives 1.3 (4/0.4 + 4) = 18.2 N/m.
        probe(
            "stability_weight",
            "one_percent_" + label,
            dict(
                horizontal_peak_n_per_m=4,
                lift_peak_n_per_m=4,
                submerged_weight_n_per_m=1820 * k,
            ),
            dict(lateral_utilisation=0.01 / k, is_stable=True if ok else None),
        )


edges()

# Known unit slips and controls. "slip" tests the risk to the user even when
# both interpretations fall inside the declared ordinary range.
CASES["pipe_combined_loading"]["control_kn"] = combined(0.019, 10000, 21)
probe(
    "pipe_combined_loading",
    "slip_mn",
    dict(effective_tension_kn=10),
    dict(
        pass_fail="CHECK_UNITS", utilisation=combined(0.019, 10, 21)[1]["utilisation"]
    ),
)
CASES["stability_weight"]["control_newtons"] = static_weight(2000, 558.34)
probe(
    "stability_weight",
    "slip_kn",
    dict(horizontal_peak_n_per_m=2),
    dict(is_stable=None, required_weight_n_per_m=119.6),
    "limit",
)
# A target of 80% entered as 0.8%. The reference workability is 10/16.
for label, target, verdict in (
    ("control_pct", 80, "FAIL"),
    ("slip_fraction", 0.8, "CHECK_UNITS"),
):
    probe(
        "weather_window",
        label,
        dict(required_workability_pct=target),
        dict(workability_pct=62.5, pass_fail=verdict),
    )

# A high-cycle bin in GPa can hide behind a second, correctly entered bin.
for label, stress, verdict in (
    ("control_mpa", 100, "FAIL"),
    ("slip_mixed", 0.1, "CHECK_UNITS"),
):
    bins = [
        dict(stress_range_mpa=stress, cycles=100000),
        dict(stress_range_mpa=60, cycles=500),
    ]
    # Class D, air. Continue the first branch through the 10^7-cycle knee.
    knee = 10 ** ((12.164 - 7) / 3)
    annual = sum(
        b["cycles"]
        / 1e7
        * (b["stress_range_mpa"] / knee) ** (3 if b["stress_range_mpa"] >= knee else 5)
        for b in bins
    )
    probe(
        "sn_fatigue_life",
        label,
        dict(thickness_mm=25, stress_histogram=bins),
        dict(
            pass_fail=verdict,
            miner_damage_over_design_life=18 * annual,
            fatigue_life_years=0.5 / annual,
        ),
    )
probe(
    "sn_fatigue_life",
    "warn_gpa",
    dict(thickness_mm=25, stress_histogram=[dict(stress_range_mpa=0.1, cycles=100000)]),
    dict(pass_fail="CHECK_UNITS"),
)
probe(
    "weather_window",
    "warn_feet",
    dict(hs_limit_m=10),
    dict(pass_fail="CHECK_UNITS", operation_fits_a_window=None, workability_pct=100),
)
probe(
    "berthing_energy",
    "warn_joules",
    dict(fender_rated_energy_kj=225000),
    dict(adequate=None, berthing_energy_kj=berth(0.13, 225)[1]["berthing_energy_kj"]),
)
probe(
    "towline_load",
    "warn_kn",
    dict(selected_mbl_t=2100),
    dict(towline_strong_enough=None),
)
probe(
    "pipe_combined_loading",
    "warn_ksi",
    dict(smys_mpa=60, effective_tension_kn=0),
    dict(pass_fail="CHECK_UNITS"),
)
probe(
    "pipe_combined_loading",
    "warn_fail",
    dict(smys_mpa=60, internal_pressure_mpa=60),
    dict(pass_fail="FAIL"),
)
probe(
    "pipe_pressure_containment_dnv",
    "warn_fraction",
    dict(fabrication_tolerance_pct=0.1, design_pressure_mpa=20),
    dict(design_pressure_within_maop=None),
)

# Ordinary engineering scenarios even where a generic range excludes them.
probe(
    "weather_window",
    "control_half_hour",
    dict(time_step_hours=0.5, required_duration_hours=0.5),
    dict(operation_fits_a_window=True, pass_fail="PASS", workability_pct=75),
)
CASES["pipe_collapse"]["control_shallow"] = collapse(0.019, 5)
probe(
    "pipe_wall_thickness",
    "control_small_bore",
    dict(outside_diameter_mm=48.3),
    dict(governing_nominal_thickness_mm=13.6 * 48.3 / (2 * Y * 0.6 * 0.93) + 1.7),
)
CASES["sling_tension"]["control_lower"] = sling(1, 30)
CASES["sling_tension"]["control_upper"] = sling(10000, 30)
probe(
    "pipe_combined_loading",
    "control_zero",
    dict(external_pressure_mpa=0, effective_tension_kn=0),
    dict(pass_fail="PASS"),
)

# Explicitly check warnings separately from withholding and retained failures.
UNIT_FIELDS = {
    ("stability_weight", "one_percent_beyond"): "peak loads",
    ("pipe_combined_loading", "slip_mn"): "effective_tension_kn",
    ("stability_weight", "slip_kn"): "horizontal_peak_n_per_m",
    ("weather_window", "slip_fraction"): "required_workability_pct",
    ("sn_fatigue_life", "slip_mixed"): "stress_range_mpa",
    ("sn_fatigue_life", "warn_gpa"): "stress_range_mpa",
    ("weather_window", "warn_feet"): "hs_limit_m",
    ("berthing_energy", "warn_joules"): "fender_rated_energy_kj",
    ("towline_load", "warn_kn"): "selected_mbl_t",
    ("pipe_combined_loading", "warn_ksi"): "smys_mpa",
    ("pipe_combined_loading", "warn_fail"): "smys_mpa",
    ("pipe_pressure_containment_dnv", "warn_fraction"): "fabrication_tolerance_pct",
}


# OGOR-A. Check every annual row, including nulls, and the aggregation.
def records(kind, code, start, volumes):
    args = dict(
        lookup_by=kind, code=code, first_year=start, last_year=start + len(volumes) - 1
    )
    expected = {}
    for i, row in enumerate(volumes):
        prefix = f"annual_production.{i}."
        expected[prefix + "year"] = start + i
        expected[prefix + "record_status"] = (
            "no_record"
            if row is None
            else "volumes_reported"
            if any(row)
            else "zero_reported"
        )
        for j, key in enumerate(("oil_bbl", "gas_mcf", "water_bbl")):
            expected[prefix + key] = None if row is None else row[j]
            if row is not None:
                total = "total." + key
                expected[total] = expected.get(total, 0) + row[j]
    if all(row is None for row in volumes):
        expected.update(
            {"total." + key: None for key in ("oil_bbl", "gas_mcf", "water_bbl")}
        )
    return args, expected


bsee = CASES["bsee_production_lookup"]
zero = (0, 0, 0)
for label, years in (("limit", [2015]), ("ordinary", [2018, 2019])):
    totals = [tuple(production(year, year)[1].values()) for year in years]
    bsee[label][1].update(records("field", "WR627", years[0], totals)[1])
bsee["no_record"] = records("lease", "G20361", 2019, [None])
bsee["zero_then_absent"] = records("lease", "G20361", 2018, [zero, None])
bsee["zero_then_producing"] = records(
    "field", "WR627", 2015, [zero, (3665204, 364348, 18829)]
)
bsee["absent_then_producing"] = records(
    "lease", "G25251", 2016, [None, (586945, 66749, 4185)]
)
