"""CDU secondary-loop sizing example (issue #5826): flow, network, pump, NPSH.

Illustrative inputs only, not a design: four racks of 100 kW each on a
direct-return secondary loop of carbon-steel pipe, water at 30 degC.

1. Coolant flow from heat load and temperature rise, Q = P / (rho cp dT)
   (``thermal.liquid_cooling.coolant_flow``).
2. Supply and return headers with four rack branches, balanced by Hardy Cross
   (``process_piping.hydraulics.solve_network``); the rack flow imbalance of a
   direct-return header follows.
3. Pump duty point: tabulated pump curve against the network system curve
   (``water_pipelines.rising_main.pump_duty_point``).
4. NPSH available against the pump maker's NPSHr with a stated margin ratio
   (``process_piping.npsh.check_suction``).

Water at 30 degC and 0.1 MPa (rounded NIST Chemistry WebBook values from
IAPWS-95 and the IAPWS 2008 viscosity formulation): density 995.65 kg/m3,
cp 4180 J/(kg K), dynamic viscosity 0.7972 mPa s, saturation pressure
4247 Pa. Pipe bores are ASME B36.10M Schedule 40 inside diameters
(NPS 4: 102.26 mm, NPS 1-1/2: 40.89 mm). Roughness 0.045 mm, rack K = 20,
pump curve, NPSHr and expansion-tank pressure are assumed illustration
values.

Run: ``python examples/process_piping/cdu_secondary_loop.py``
"""

from __future__ import annotations

from digitalmodel.process_piping.hydraulics import Pipe, network_system_curve
from digitalmodel.process_piping.npsh import check_suction
from digitalmodel.thermal.liquid_cooling import coolant_flow, pump_power
from digitalmodel.water_pipelines.rising_main import (
    Fluid,
    darcy_weisbach_head_loss,
    pump_duty_point,
)

RHO = 995.65  # kg/m3
CP = 4180.0  # J/(kg K)
MU = 0.7972e-3  # Pa s
P_VAP = 4247.0  # Pa abs
WATER_30C = Fluid(density=RHO, bulk_modulus=2.2e9, kinematic_viscosity=MU / RHO)

RACKS = 4
RACK_LOAD_W = 100e3
SUPPLY_C, RETURN_C = 30.0, 40.0
HEADER_ID, BRANCH_ID = 0.10226, 0.04089  # m
ROUGHNESS = 0.045e-3  # m, assumed
RACK_K = 20.0  # rack manifold, quick-disconnects and cold plates, assumed
# Assumed pump curve, (Q m3/s, H m).
PUMP_CURVE = [(0.0, 9.0), (0.004, 8.7), (0.008, 7.9), (0.012, 6.5), (0.016, 4.5)]
TANK_PRESSURE_PA_ABS = 200e3  # expansion tank, assumed
NPSHR_M = 3.0  # pump maker's value at duty, assumed
NPSH_RATIO, NPSH_BASIS = 1.3, "assumed for illustration; take from project specification"


def loop_pipes() -> list[Pipe]:
    """Direct-return loop: cdu_out -> S1..S4 -> rack k -> R4..R1 -> cdu_in."""
    pipes = [Pipe("cdu_out", "S1", 10.0, HEADER_ID, ROUGHNESS, 2.0, name="supply_lead")]
    for k in range(1, RACKS):
        pipes.append(Pipe(f"S{k}", f"S{k + 1}", 3.0, HEADER_ID, ROUGHNESS, name=f"supply_{k}"))
        pipes.append(Pipe(f"R{k + 1}", f"R{k}", 3.0, HEADER_ID, ROUGHNESS, name=f"return_{k}"))
    for k in range(1, RACKS + 1):
        pipes.append(
            Pipe(f"S{k}", f"R{k}", 6.0, BRANCH_ID, ROUGHNESS, RACK_K, name=f"rack_{k}")
        )
    pipes.append(Pipe("R1", "cdu_in", 10.0, HEADER_ID, ROUGHNESS, 2.0 + 10.0, name="return_lead"))
    return pipes  # return_lead K includes the CDU exchanger, assumed K = 10


def run() -> dict:
    duty = coolant_flow(RACKS * RACK_LOAD_W, SUPPLY_C, RETURN_C, CP, RHO)
    curve = network_system_curve(loop_pipes(), "cdu_out", "cdu_in", fluid=WATER_30C)
    design = curve.solve(duty.volume_flow_m3_s)
    rack_flows = [design.flow(f"rack_{k}") for k in range(1, RACKS + 1)]
    q_op, h_op = pump_duty_point(curve, PUMP_CURVE)
    suction_loss = darcy_weisbach_head_loss(
        q_op, HEADER_ID, 2.0, ROUGHNESS, minor_loss_k=1.0, fluid=WATER_30C
    ).total_head_m
    npsh = check_suction(
        surface_pressure_pa_abs=TANK_PRESSURE_PA_ABS,
        vapour_pressure_pa_abs=P_VAP,
        density_kg_m3=RHO,
        surface_height_m=1.0,
        suction_loss_m=suction_loss,
        npshr_m=NPSHR_M,
        required_ratio=NPSH_RATIO,
        required_ratio_basis=NPSH_BASIS,
    )
    return {
        "design_flow_m3_s": duty.volume_flow_m3_s,
        "design_flow_lpm": duty.volume_flow_lpm,
        "design_head_m": curve.head(duty.volume_flow_m3_s),
        "rack_flows_m3_s": rack_flows,
        "rack_imbalance_ratio": max(rack_flows) / min(rack_flows),
        "duty_flow_m3_s": q_op,
        "duty_head_m": h_op,
        "flow_margin": q_op / duty.volume_flow_m3_s - 1.0,
        "shaft_power_w_at_eta_0_7": pump_power(q_op, h_op, RHO, 0.7).shaft_power_w,
        "npsh": npsh,
        "warnings": design.warnings,
    }


if __name__ == "__main__":
    r = run()
    print(f"design flow        {r['design_flow_lpm']:.1f} L/min ({r['design_flow_m3_s']:.6f} m3/s)")
    print(f"loop head at design {r['design_head_m']:.3f} m")
    print("rack flows L/min   " + ", ".join(f"{q * 60000:.1f}" for q in r["rack_flows_m3_s"]))
    print(f"rack imbalance     {r['rack_imbalance_ratio']:.4f} (max/min)")
    print(f"pump duty point    {r['duty_flow_m3_s'] * 60000:.1f} L/min at {r['duty_head_m']:.3f} m"
          f" ({r['flow_margin']:+.1%} on design flow)")
    print(f"shaft power        {r['shaft_power_w_at_eta_0_7'] / 1000:.2f} kW at eta 0.7")
    n = r["npsh"]
    print(f"NPSHa {n.npsha_m:.3f} m vs {n.required_ratio} x NPSHr {n.npshr_m:.3f} m:"
          f" {'meets' if n.acceptable else 'does not meet'} the stated ratio")
