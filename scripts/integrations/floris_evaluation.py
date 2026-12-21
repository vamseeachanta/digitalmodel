"""Screen two IEA 15 MW row spacings and yaw control with FLORIS 4.7.

Use the isolated environment in docs/integrations/floris-evaluation.md.
"""

import json

import numpy as np

from digitalmodel.wind_energy.power_curve import PowerCurve
from digitalmodel.wind_energy.wake import grid_layout, turbine_speeds


def evaluate() -> dict:
    """Compare aligned and crosswind flow with the same power and Ct tables."""
    import floris
    from floris.optimization.yaw_optimization.yaw_optimizer_sr import YawOptimizationSR
    from floris.turbine_library.turbine_utilities import build_cosine_loss_turbine_dict

    curve = PowerCurve.iea_15mw()
    turbine = build_cosine_loss_turbine_dict(
        {"wind_speed": curve.wind_speed, "power": curve.power_kw, "thrust_coefficient": curve.ct},
        curve.name,
        hub_height=curve.hub_height_m,
        rotor_diameter=curve.rotor_diameter_m,
        ref_air_density=curve.rho_ref,
        ref_tilt=6.0,
        TSR=8.0,
    )
    speed, ti = 8.0, 0.06
    directions = [270.0, 0.0]  # Meteorological degrees from north, x east.
    cases = []
    for spacing in (5, 7):
        layout = grid_layout(1, 3, spacing * curve.rotor_diameter_m, 0)
        model = floris.FlorisModel("defaults")
        model.set(
            layout_x=layout.x,
            layout_y=layout.y,
            turbine_type=[turbine],
            reference_wind_height=curve.hub_height_m,
            air_density=curve.rho_ref,
            wind_shear=0.0,
            wind_directions=directions,
            wind_speeds=[speed] * len(directions),
            turbulence_intensities=[ti] * len(directions),
        )
        # FLORIS takes a kW curve but returns power in W.
        model.run_no_wake()
        free = model.get_farm_power() / 1000
        model.run()
        baseline = model.get_turbine_powers() / 1000

        # Replay the setpoints so turbine sums can be checked against optimizer totals.
        optimum = YawOptimizationSR(model).optimize(print_progress=False)
        yaw = np.stack(optimum["yaw_angles_opt"])
        model.set(yaw_angles=yaw)
        model.run()
        steered = model.get_turbine_powers() / 1000
        rotor_speeds = model.turbine_average_velocities

        for i, direction in enumerate(directions):
            native = turbine_speeds(layout, curve, direction, speed, model="gaussian")
            base_kw = float(optimum["farm_power_baseline"].iloc[i]) / 1000
            steered_kw = float(optimum["farm_power_opt"].iloc[i]) / 1000
            cases.append({
                "spacing_d": spacing,
                "wind_from_deg": direction,
                "native_gaussian_kw": round(float(curve.power(native).sum()), 3),
                "no_wake_kw": round(float(free[i]), 3),
                "baseline_turbine_kw": baseline[i].round(3).tolist(),
                "baseline_kw": round(base_kw, 3),
                "wake_loss_pct": round(100 * (1 - base_kw / float(free[i])), 3),
                "yaw_deg": yaw[i].tolist(),
                "steered_rotor_speed_ms": rotor_speeds[i].round(3).tolist(),
                "steered_turbine_kw": steered[i].round(3).tolist(),
                "steered_kw": round(steered_kw, 3),
                "yaw_gain_pct": round(100 * (steered_kw / base_kw - 1), 3),
            })
    return {
        "floris_version": floris.__version__,
        "turbine": curve.name,
        "wind_speed_ms": speed,
        "turbulence_intensity": ti,
        "cases": cases,
    }


if __name__ == "__main__":
    print(json.dumps(evaluate(), indent=2, allow_nan=False))
