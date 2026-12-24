# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Component breakdown and comparison with the published Holtrop-Mennen example.

The example is H82 section 5, p. 170: J. Holtrop and G.G.J. Mennen, "An
approximate power prediction method", International Shipbuilding Progress 29
(335), 1982. Its inputs and printed results are in
tests/fixtures/test_vectors/naval_architecture/holtrop_mennen.yaml.
"""

from digitalmodel.naval_architecture import holtrop_coefficients as hc
from digitalmodel.naval_architecture import holtrop_mennen as hm

_WAVE_INPUTS = (
    "lwl",
    "beam",
    "draft",
    "cb",
    "cm",
    "cwp",
    "cp",
    "lcb_pct",
    "cstern",
    "speed_ms",
    "abt",
    "tf",
    "hb",
    "at",
)
_FACTOR_INPUTS = ("lwl", "beam", "draft", "cp", "lcb_pct", "cstern")


def diagnose(case: dict, speed: float | None = None) -> dict:
    """Return dimensional components and their common qS normalization.

    qS = rho*S*V**2/2 and PE = RT*V: EN400, Summer 2020, Chapter 7
    (also used in the existing resistance and friction-scaling modules).
    """
    inputs = dict(case["inputs"])
    if speed is not None:
        inputs["speed_ms"] = speed
    area = hm.wetted_surface_holtrop(
        **{
            key: inputs[key]
            for key in ("lwl", "beam", "draft", "cb", "cm", "cwp", "abt")
        }
    )
    factor = hm.form_factor_k1(**{key: inputs[key] for key in _FACTOR_INPUTS})
    length, velocity = inputs["lwl"], inputs["speed_ms"]
    rf = hm.frictional_resistance(length, velocity, area)
    rw = hm.wave_resistance(**{key: inputs[key] for key in _WAVE_INPUTS})
    rapp = hm.appendage_resistance(
        velocity,
        inputs.get("appendage_areas", []),
        inputs.get("appendage_factors", []),
        length,
    )
    rb = hm.bulbous_bow_resistance(velocity, inputs["abt"], inputs["tf"], inputs["hb"])
    rtr = hm.transom_resistance(
        velocity, inputs["at"], inputs["beam"], inputs["cwp"], length
    )
    c2 = hc.coeff_c2(
        hc.coeff_c3(
            inputs["abt"], inputs["beam"], inputs["draft"], inputs["tf"], inputs["hb"]
        )
    )
    ca = hm.correlation_allowance(length, inputs["cb"], inputs["tf"], c2)
    denominator = hc.RHO_SW * area * velocity**2 / 2
    ra = denominator * ca
    rt = hm.total_resistance(**inputs)
    return {
        "id": case["id"],
        "speed_ms": velocity,
        "lwl_m": length,
        "froude_number": velocity / (hc.G * length) ** 0.5,
        "wetted_surface_m2": area,
        "form_factor": factor,
        "rf_n": rf,
        "rw_n": rw,
        "rapp_n": rapp,
        "rb_n": rb,
        "rtr_n": rtr,
        "ra_n": ra,
        "rt_n": rt,
        "component_sum_n": rf * factor + rapp + rw + rb + rtr + ra,
        "effective_power_w": hm.effective_power(rt, velocity),
        "viscous_ct": rf * factor / denominator,
        "wave_ct": rw / denominator,
        "ca": ca,
        "ct": rt / denominator,
    }


def published_quantities(case: dict) -> dict[str, float]:
    """Compute every resistance quantity that H82 prints for its example."""
    i = case["inputs"]
    row = diagnose(case)
    lwl, beam, draft = i["lwl"], i["beam"], i["draft"]
    volume = lwl * beam * draft * i["cb"]
    fn = row["froude_number"]
    run = hc.length_of_run(lwl, i["cp"], i["lcb_pct"])
    angle = hc.half_angle_of_entrance(
        lwl, beam, i["cwp"], i["cp"], i["lcb_pct"], run, i["cb"], draft=draft
    )
    c3 = hc.coeff_c3(i["abt"], beam, draft, i["tf"], i["hb"])
    ratio = lwl**3 / volume
    return {
        "froude_number": fn,
        "cp": i["cp"],
        "length_of_run_m": run,
        "c12": hc.coeff_c12(draft / lwl),
        "c13": hc.coeff_c13(i["cstern"]),
        "form_factor": row["form_factor"],
        "wetted_surface_m2": row["wetted_surface_m2"],
        "cf": row["viscous_ct"] / row["form_factor"],
        "rf_kn": row["rf_n"] / 1000,
        "rapp_kn": row["rapp_n"] / 1000,
        "c7": hc.coeff_c7(beam / lwl),
        "half_angle_deg": angle,
        "c1": hc.coeff_c1(
            lwl, beam, draft, i["cb"], i["cwp"], i["cp"], i["lcb_pct"], run
        ),
        "c3": c3,
        "c2": hc.coeff_c2(c3),
        "c5": hc.coeff_c5(i["at"], beam, draft, i["cm"]),
        "m1": hc.exponent_m1(lwl, draft, beam, volume, i["cp"]),
        "c15": hc.coeff_c15(ratio),
        "m2": hc.exponent_m2(i["cp"], ratio, fn),
        "lambda": hc.lambda_wave(lwl, beam, i["cp"]),
        "rw_kn": row["rw_n"] / 1000,
        "rb_kn": row["rb_n"] / 1000,
        "rtr_kn": row["rtr_n"] / 1000,
        "c4": hc.coeff_c4(i["tf"] / lwl),
        "ca": row["ca"],
        "ra_kn": row["ra_n"] / 1000,
        "rtotal_kn": row["rt_n"] / 1000,
        "pe_kw": row["effective_power_w"] / 1000,
    }


def compare_published(case: dict) -> list[dict]:
    """Return paper, code and percentage difference for each printed quantity."""
    computed = published_quantities(case)
    if set(computed) != set(case["outputs"]):
        raise ValueError("fixture outputs do not match the published quantities")
    return [
        {
            "quantity": name,
            "paper": paper,
            "code": computed[name],
            "difference_pct": 100 * (computed[name] / paper - 1) if paper else None,
        }
        for name, paper in case["outputs"].items()
    ]
