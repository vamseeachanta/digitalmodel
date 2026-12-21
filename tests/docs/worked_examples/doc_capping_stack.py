"""Worked examples of src/digitalmodel/subsea/capping_stack/docs/worked-static-containment.md, run on the current code (#5416)."""

from digitalmodel.subsea.capping_stack.containment_capacity import (
    check_containment,
    shut_in_wellhead_pressure,
)

DOCUMENT = "src/digitalmodel/subsea/capping_stack/docs/worked-static-containment.md"


def cases():
    inch = 0.0254
    pound = 0.45359237
    g = 9.80665
    psi = pound * g / inch**2
    rho = 11.5 * pound / (231 * inch**3)
    h = 10_000 * 0.3048
    R = 15_000 * psi
    H = rho * g * h
    rp = {
        "within_rating": 6292 * psi,
        "at_rating": H + R,
        "above_rating": H + 1.1 * R,
        "overbalanced": H / 2,
    }
    table = {
        "within_rating": (43.382, 2.192, 2.192, 103.421, 0.0212, True, 0.0001),
        "at_rating": (144.611, 103.421, 103.421, 103.421, 1.000, True, 0.0005),
        "above_rating": (154.953, 113.763, 113.763, 103.421, 1.100, False, 0.0005),
        "overbalanced": (20.595, -20.595, 0.000, 103.421, 0.000, True, 0.0005),
    }
    out = []
    for k, p in rp.items():
        cr = p - H if k == "at_rating" else R
        r = check_containment(
            rated_working_pressure=cr,
            reservoir_pressure=p,
            datum_to_mudline_tvd=h,
            column_density=rho,
        )
        d = shut_in_wellhead_pressure(
            reservoir_pressure=p, datum_to_mudline_tvd=h, column_density=rho
        )
        s = table[k]
        out += [
            dict(label=f"{k} p_res", stated=s[0], computed=p / 1e6, tolerance=0.0005),
            dict(
                label=f"{k} head MPa",
                stated=41.189,
                computed=r.hydrostatic_head / 1e6,
                tolerance=0.0005,
            ),
            dict(
                label=f"{k} raw p_res-head",
                stated=s[1],
                computed=(p - r.hydrostatic_head) / 1e6,
                tolerance=0.0005,
            ),
            dict(
                label=f"{k} direct siwhp == clamped",
                stated=s[2],
                computed=d / 1e6,
                tolerance=0.0005,
            ),
            dict(
                label=f"{k} clamped siwhp",
                stated=s[2],
                computed=r.siwhp / 1e6,
                tolerance=0.0005,
            ),
            dict(
                label=f"{k} limit",
                stated=s[3],
                computed=r.rated_working_pressure / 1e6,
                tolerance=0.0005,
            ),
            dict(label=f"{k} U", stated=s[4], computed=r.utilisation, tolerance=s[6]),
            dict(
                label=f"{k} contained",
                stated=s[5],
                computed=bool(r.is_contained),
                tolerance=0,
            ),
        ]
    return out
