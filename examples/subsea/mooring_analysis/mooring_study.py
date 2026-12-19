"""Four-line spread with independent synthetic strength and fatigue load cases."""

from math import pi
from pathlib import Path

import numpy as np
from matplotlib.figure import Figure

from digitalmodel.subsea.mooring_analysis import (
    AnchorProperties,
    CatenaryAnalyzer,
    ConditionType,
    LineType,
    MooringDesigner,
    MooringLine,
    MooringLineProperties,
    MooringSystem,
    MooringType,
    VesselParticulars,
)
from digitalmodel.subsea.mooring_analysis.screening import (
    api_2sk_strength,
    api_studless_damage,
    dnv_e301_strength,
    dnv_studless_damage,
    harmonic_surge,
)


def main(output: Path) -> None:
    # Vryhof 2018, p. 142, 76 mm chain with 0.110 t/m submerged mass.
    # Choose 100 tf at the fairlead. Remaining inputs are illustrative.
    chain = MooringLineProperties(LineType.CHAIN, 600, 76, 5000, 110, 500_000)
    reference = CatenaryAnalyzer(100).solve_for_horizontal_tension(chain, 981)
    radius = reference.horizontal_distance + reference.grounded_length
    lines = [
        MooringLine(
            name, [chain], AnchorProperties("pile", 4000, (x, y, -100)), (0, 0, 0)
        )
        for name, x, y in [
            ("West", -radius, 0),
            ("East", radius, 0),
            ("North", 0, radius),
            ("South", 0, -radius),
        ]
    ]
    vessel = VesselParticulars("barge", 120, 30, 8, 20_000, 800)
    model = MooringDesigner(MooringSystem(MooringType.SPREAD, 100, lines, vessel))

    offsets = np.linspace(-5, 5, 101)
    states = [model.surge_restoring((x, 0, 0)) for x in offsets]
    k = model.surge_restoring((0, 0, 0)).stiffness_kn_m
    print(f"Reach {radius:.3f} m, surge stiffness {k:.3f} kN/m")

    def response(omega):
        return harmonic_surge(
            stiffness_kn_m=k,
            effective_mass_t=25_000,
            damping_ratio=0.12,
            force_amplitude_kn=100,
            omega_rad_s=omega,
        )

    static = response(0)
    print(
        f"Natural period {static.natural_period_s:.3f} s, static shift {static.amplitude_m:.3f} m"
    )
    amplitude = response(2 * pi / 80).amplitude_m
    print(f"Surge amplitude at 80 s {amplitude:.3f} m")
    for shift in (amplitude, 5.0):
        force = model.surge_restoring((shift, 0, 0)).force_kn
        print(
            f"At +{shift:.3f} m, restoring force {force:.3f} kN, tangent estimate {-k * shift:.3f} kN"
        )

    # The prescribed offset and the independent dynamic cases illustrate
    # different inputs. The surge response supplies neither design extremes nor cycles.
    peak = max(max(state.fairlead_tensions_kn.values()) for state in states)
    print(f"Maximum quasi-static tension {peak:.3f} kN")
    checks = [
        api_2sk_strength(
            max_tension_kn=peak,
            mbs_kn=chain.mbl,
            condition=ConditionType.INTACT,
            analysis="quasi-static",
        ),
        api_2sk_strength(
            max_tension_kn=2500,
            mbs_kn=chain.mbl,
            condition=ConditionType.INTACT,
            analysis="dynamic",
        ),
        dnv_e301_strength(
            pretension_kn=981,
            environmental_tension_kn=1519,
            capacity_kn=4800,
            consequence_class=2,
            limit_state="ULS",
        ),
    ]
    for check in checks:
        print(
            f"{check.basis}  {check.required_capacity_kn:.3f} kN  u={check.utilization:.4f}"
        )

    # Annual peak-to-trough kN ranges and counts from a synthetic dynamic spectrum.
    bins = [(60, 300_000), (180, 25_000), (360, 1000)]
    api = api_studless_damage(bins, orq_mbs_kn=4000)
    dnv = dnv_studless_damage(bins, fatigue_diameter_mm=74)
    print(f"Annual damage  API {api:.6f}, DNV {dnv:.6f}")

    fig = Figure(figsize=(10, 3.8), layout="constrained")
    tension, motion = fig.subplots(1, 2)
    for name, color in [("West", "#15648a"), ("East", "#bc5322"), ("North", "#436e49")]:
        values = [state.fairlead_tensions_kn[name] for state in states]
        label = "North and south" if name == "North" else name
        tension.plot(offsets, values, color=color, label=label, linewidth=2)
    tension.set(
        title="Quasi-static fairlead tensions",
        xlabel="Surge offset (m)",
        ylabel="Tension (kN)",
    )
    periods = np.linspace(20, 150, 261)
    amplitudes = [response(2 * pi / t).amplitude_m for t in periods]
    motion.plot(
        periods, amplitudes, color="#15648a", linewidth=2, label="100 kN forcing"
    )
    motion.axhline(
        static.amplitude_m, color="#bc5322", linestyle="--", label="Static limit"
    )
    motion.set(
        title="Harmonic surge response",
        xlabel="Forcing period (s)",
        ylabel="Amplitude (m)",
    )
    for axis in (tension, motion):
        axis.set_ylim(bottom=0)
        axis.grid(alpha=0.2)
        axis.legend(frameon=False)
    fig.savefig(output, dpi=150)


if __name__ == "__main__":
    main(Path(__file__).with_suffix(".png"))
