"""Worked examples of docs/domains/risers/lift-riser-analysis.md, run on the current code (#5416)."""

# Doc: docs/domains/risers/lift-riser-analysis.md (H1 worked example table)
import importlib.util
import math

DOCUMENT = "docs/domains/risers/lift-riser-analysis.md"


def _example():
    spec = importlib.util.spec_from_file_location(
        "h1_analysis", "examples/mining_lift_riser/analysis.py"
    )
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def cases():
    from digitalmodel.subsea.lift_design_basis import screen_case

    ex = _example()
    a = ex.run_example()
    w = screen_case(ex.example_basis(), "operating").weights
    return [
        dict(
            label="L152 dry weight N",
            stated=377.0,
            computed=a["dry_weight_n"],
            tolerance=0.05,
        ),
        dict(
            label="L152 contents weight N",
            stated=31.4,
            computed=a["contents_weight_n"],
            tolerance=0.05,
        ),
        dict(
            label="L152 filled weight N",
            stated=408.4,
            computed=w.filled_weight_n,
            tolerance=0.05,
        ),
        dict(
            label="L152 buoyancy N",
            stated=62.8,
            computed=a["buoyancy_n"],
            tolerance=0.05,
        ),
        dict(
            label="L153 top tension N",
            stated=345.6,
            computed=a["top_tension_n"],
            tolerance=0.05,
        ),
        dict(
            label="L153 extension m (11/60)",
            stated=0.2,
            computed=a["reference_extension_m"],
            tolerance=0.05,
        ),
        dict(
            label="L154 criterion status vs 350 N",
            stated="PASS",
            computed=a["tension_status"],
            tolerance=0,
        ),
        dict(
            label="L155 first axial period s (32 elements)",
            stated=0.8,
            computed=a["first_axial_period_s"],
            tolerance=0.05,
        ),
        dict(
            label="L156 F1 settling m/s",
            stated=2.0,
            computed=a["settling_velocity_m_s"],
            tolerance=0.05,
        ),
        dict(
            label="L157 F2 deposition m/s",
            stated=4.9,
            computed=a["horizontal_deposition_velocity_m_s"],
            tolerance=0.05,
        ),
        dict(
            label="L158 F3 vertical flux m/s",
            stated=2.5,
            computed=a["vertical_transport_flux_m_s"],
            tolerance=0.05,
        ),
        dict(
            label="L159 F4 gas power W",
            stated=8.3,
            computed=a["isothermal_gas_power_w"],
            tolerance=0.05,
        ),
        dict(
            label="L159 F4 liquid flow ln(4)/16 m3/s",
            stated=math.log(4) / 16,
            computed=a["energy_limited_liquid_flow_m3_s"],
            tolerance=1e-9,
        ),
        dict(
            label="L160 slugging",
            stated="NOT_EVALUATED",
            computed=a["slugging_status"],
            tolerance=0,
        ),
    ]
