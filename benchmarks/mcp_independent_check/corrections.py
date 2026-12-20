"""Independent reference cases for the next interface. See README for editions."""

from math import hypot, sqrt


def lay(radius):
    # API RP 1111 (2009), 4.3.2.1–2, (9)–(14), (17). Round, empty,
    # seamless pipe with no strain amplification. Both f_c and f_o are 0.7.
    d, t, y = 0.4, 0.016, 415
    args = dict(
        outside_diameter_m=d,
        wall_thickness_m=t,
        smys_mpa=y,
        sagbend_radius_m=100,
        overbend_radius_m=radius,
        sagbend_water_depth_m=200,
        overbend_water_depth_m=0,
        manufacturing="seamless",
        ovality_percent=0,
        bending_safety_factor=2,
        strain_amplification_factor=1,
    )
    pe = 2 * 207000 / (1 - 0.3**2) / 25**3
    py = 2 * y / 25
    collapse = 1 / hypot(1 / pe, 1 / py)
    pressure_term = 1025 * 9.81 * 200 / 1e6 / (0.7 * collapse)
    # Pure bending strain t/(2D) = 0.02, f1 = 2. Overbend limit at R = 20 m.
    return args, dict(
        overbend_strain=0.2 / radius,
        sagbend_strain=0.002,
        overbend_allowable_strain=0.01,
        sagbend_allowable_strain=0.01 * (1 - pressure_term),
        overbend_utilisation=20 / radius,
        sagbend_utilisation=0.2 + pressure_term,
        pass_fail="PASS" if radius >= 20 else "FAIL",
    )


def burst(kind, net):
    # API RP 1111 (2009), 4.3.1 (1)–(3), (5). D/t = 31, f_e = f_t = 1.
    pb = 0.90 * (415 + 527) / 30
    test = 0.90 * pb
    design, incidental = 0.80 * test, 0.90 * test
    limit = dict(
        hydrostatic_test=test, design_pressure=design, incidental_pressure=incidental
    )[kind]
    return dict(
        outside_diameter_m=0.403,
        wall_thickness_m=0.013,
        smys_mpa=415,
        smts_mpa=527,
        burst_design_factor=0.90,
        pressure_type=kind,
        net_internal_pressure_mpa=net,
    ), dict(
        burst_pressure_mpa=pb,
        test_pressure_limit_mpa=test,
        design_pressure_limit_mpa=design,
        incidental_pressure_limit_mpa=incidental,
        allowable_pressure_mpa=limit,
        utilisation=net / limit,
        pass_fail="PASS" if net <= round(limit, 8) else "FAIL",
    )


def low(fraction):
    # DNV-OS-F101 (Oct 2013), 5 D200 (5.6)–(5.9), Tables 5-2 to 5-4 and 5-9.
    # Specify system test pressure at the operating resistance, below the
    # maximum test pressure. Mill test non-governing. No deductions or head.
    pb = 4 * (0.96 * min(415, 527 / 1.15)) / (sqrt(3) * 23)
    test = pb / (1.15 * 1.046)
    incidental = min(test, test / 1.03)
    design = incidental / 1.1
    return dict(
        outside_diameter_m=0.456,
        wall_thickness_m=0.019,
        smys_mpa=415,
        smts_mpa=527,
        safety_class="low",
        design_pressure_mpa=fraction * design,
    ), dict(
        burst_resistance_mpa=pb,
        maop_mpa=design,
        resistance_factor=1.046 * 1.03,
        governing_limit="system_pressure_test",
        design_pressure_within_maop=fraction <= 1,
    )


def buckle(fraction):
    # API RP 1111 (2009), 4.3.2.3.2 (18), Pi = 0. The condition is >=.
    pp = 24 * 415 / 24**2.4
    threshold = 0.80 * pp
    head = threshold * 1e6 / (1025 * 9.81)
    return dict(
        outside_diameter_m=0.456,
        wall_thickness_m=0.019,
        smys_mpa=415,
        seawater_density_kg_m3=1025,
        water_depth_m=fraction * head,
    ), dict(
        propagating_buckle_pressure_mpa=pp,
        arrestor_design_factor=0.8,
        arrestor_pressure_limit_mpa=threshold,
        arrestor_water_depth_limit_m=head,
        external_to_arrestor_limit_ratio=fraction,
        depth_exceeds_transition=False,
        depth_exceeds_arrestor_limit=fraction > 1,
    )


def hot(temp, reduction=None):
    # DNV-RP-F101 (Oct 2010), 2.6 Table 2-1 and 8.2 step 1. Reduction
    # is a supplied test input, never inferred from temperature alone.
    args = dict(
        outside_diameter_in=20,
        wall_thickness_in=0.5,
        defect_depth_in=0.25,
        defect_length_in=10,
        smts_psi=70000,
        pipe_temperature_c=temp,
    )
    if reduction is not None:
        args["smts_reduction_psi"] = reduction
    elif temp > 50:
        return args, None
    fu = 70000 - (reduction or 0)
    q = sqrt(1 + 0.31 * 100 / 10)
    intact = fu / 19.5
    return args, dict(
        tensile_strength_used_psi=fu,
        Q=q,
        intact_pressure_psi=intact,
        capacity_pressure_psi=intact * 0.5 / (1 - 0.5 / q),
    )


CORRECTIONS = {
    "slay_strain": {"radius_limit": lay(20), "tighter": lay(19.9), "looser": lay(22)},
    "pipe_burst": {
        "test": burst("hydrostatic_test", 24),
        "incidental": burst("incidental_pressure", 24),
        "design": burst("design_pressure", 21),
        "design_limit": burst("design_pressure", 20.3472),
    },
    "pipe_pressure_containment_dnv": {
        "system_limit": low(1),
        "between_limits": low(1.01),
    },
    "propagating_buckle": {
        "below": buckle(0.99),
        "at": buckle(1),
        "between_limits": buckle(1.1),
    },
    "corrosion_capacity": {
        "at_50": hot(50),
        "reduced": hot(100, 4000),
        "missing_reduction": hot(100),
    },
}
