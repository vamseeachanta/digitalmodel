"""Write 18 plain-skirt clay installation cases to a directory.

Run with python examples/geotechnical/suction_caisson_matrix.py OUTPUT_DIR.
Existing case files in OUTPUT_DIR are refused, never replaced.

Synthetic example. All inputs except the generic soil profile are assumed.
A crane supports the entire submerged weight. For D = 3 m, t = 30.000 mm,
z = 9.144 m (30 ft) and alpha = 0.5, the pressure limit is exceeded.

Hand check using OTRC 6/06B171 (June 2006), Fig. 3, rows P30 and P31.
At 30 ft the tip strength is 80 + 10 x 30 = 380 psf and the wall mean
is (80 + 380)/2 = 230 psf. Multiply by 0.047880259 for kPa. Use of these
values for average tip and DSS strengths is assumed.

DNV-RP-E303 (October 2005), Appendix A, Eqs. (A-1) to (A-3) and A2.4.
With inside diameter i = D - 2t, bore area B = pi i²/4, rim area R = pi t(D-t)
and mean wall stress f = 0.5 x 230 x 0.047880259 kPa, the hand calculation is

    Q = 2 pi (D-t) z f + R (7.5 x 18.19450 + 6 z)
    required = Q/B
    allowable = 6.2 x (2/3) x 18.19450 + 4 z f/i
    heave = z R/B

    D (m)    t (mm)    Q (kN)    required (kPa)   allowable (kPa)   heave (m)
    3        30.000    993.119       146.291           143.706         0.3770
    5        25.000   1648.607        85.668           115.890         0.1857

The second pressure margin is positive. Installation feasibility remains
not established because cavitation and wall buckling have not been checked.
No published installation pressure is established for these synthetic rows.
"""

import argparse

from digitalmodel.geotechnical.suction_caisson_cases import (
    suction_caisson_case_matrix,
    write_suction_caisson_cases,
)


def worked_matrix():
    """Vary geometry, penetration (10, 20, 30 ft) and adhesion independently."""
    return suction_caisson_case_matrix(
        caissons=[
            {"diameter_m": 3, "wall_thickness_m": 0.030, "skirt_length_m": 10},
            {"diameter_m": 5, "wall_thickness_m": 0.025, "skirt_length_m": 10},
        ],
        penetrations_m=[3.048, 6.096, 9.144],
        alphas=[0.25, 0.5, 1],
        water_depth_m=1000,
        submerged_unit_weight_kn_m3=6,
        nc_tip=7.5,
        nc_heave=6.2,
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description="Generate plain-skirt installation screens.")
    parser.add_argument("output_dir")
    args = parser.parse_args()
    cases = worked_matrix()
    paths = write_suction_caisson_cases(cases, args.output_dir)
    failures = sum(case["result"]["pressure_limit_exceeded"] for case in cases)
    print(f"Wrote {len(paths)} cases. {failures} exceed the pressure limit.")
    worst = min(cases, key=lambda case: case["result"]["pressure_margin_kpa"])
    result = worst["result"]
    print(f"{worst['case_id']} requires {result['required_underpressure_kpa']:.3f} kPa "
          f"against {result['allowable_underpressure_kpa']:.3f} kPa allowable "
          f"(margin {result['pressure_margin_kpa']:.3f} kPa).")
    print(result["reference"])
    print("Installation feasibility remains not established for the other cases.")
    print("Screening result. Verify with a qualified engineer before use.")
