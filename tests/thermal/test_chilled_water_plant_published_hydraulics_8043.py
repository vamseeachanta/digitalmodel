"""Issue #8043 item 5: loop head and pump power against published worked examples.

Source: J. G. Leishman, "Introduction to Aerospace Flight Vehicles",
Embry-Riddle Aeronautical University (open textbook, CC BY-NC-ND 4.0),
chapter "Worked Examples: Internal Flows", Worked Examples #17, #18 and #24,
https://eaglepubs.erau.edu/introductiontoaerospaceflightvehicles/chapter/worked-examples-internal-flows/
(read 1 Jan 2027). Only the printed values are used here.

The screen evaluates water from its NIST rows, so the published fluids are
fed to the helpers the screen calls. Example #18 uses a fixed Darcy f, so its
head in metres does not depend on density and is checked through the screen.
"""

import math

import pytest

from digitalmodel.process_piping.hydraulics import GRAVITY_M_S2, Pipe, pipe_head_loss
from digitalmodel.thermal.chilled_water_plant import (
    chilled_water_plant_screen,
    water_properties,
)
from digitalmodel.thermal.liquid_cooling import pump_power
from digitalmodel.water_pipelines.rising_main import Fluid


@pytest.mark.parametrize(
    "roughness_m, f_published, dp_published_pa",
    [(0.0, 0.01564, 75.06e3), (0.10e-3, 0.02431, 116.68e3)],
)
def test_example_17_colebrook_white_water_pipe(roughness_m, f_published, dp_published_pa):
    # Water 1000 kg/m3, nu 1e-6 m2/s, 4 m/s in a 50 mm pipe 30 m long; Re 2.0e5.
    flow = math.pi * 0.050**2 / 4.0 * 4.0
    loss = pipe_head_loss(Pipe("a", "b", 30.0, 0.050, roughness_m, 0.0), flow,
                          fluid=Fluid(1000.0, math.nan, 1e-6))
    assert loss.reynolds == pytest.approx(2.0e5, rel=1e-12)
    # Printed to four significant figures.
    assert loss.friction_factor == pytest.approx(f_published, abs=5e-6)
    assert loss.head_loss_m * 1000.0 * GRAVITY_M_S2 == pytest.approx(dp_published_pa, abs=5.0)


def test_example_18_fixed_f_and_fittings_through_the_screen():
    # f 0.025, 15 m of 25 mm pipe at 3 m/s, sum K = 4(0.30) + 2.0 + 4.0 = 7.2.
    # Published: 54.0 kPa + 25.92 kPa = 79.92 kPa at 800 kg/m3, so the head is
    # 79.92e3 / (800 g) m of liquid for any density at this fixed f.
    flow = math.pi * 0.025**2 / 4.0 * 3.0
    assert flow == pytest.approx(1.473e-3, abs=5e-7)
    supply, ret = 7.0, 13.0
    water = water_properties((supply + ret) / 2.0)
    load_kw = flow * water["density_kg_m3"] * water["cp_j_kgk"] * (ret - supply) / 1000.0
    result = chilled_water_plant_screen(
        it_load_kw=load_kw, supply_c=supply, return_c=ret, chiller_capacity_kw=100.0,
        redundancy="N", pump_capacity_m3_s=0.01, velocity_limit_m_s=3.5,
        candidate_bores_m=[0.025], fixed_head_m=0.0, pump_efficiency=0.75,
        main={"length_m": 15.0, "friction_factor": 0.025, "minor_loss_k": 7.2},
    )
    main = result["main"]
    assert main["velocity_m_s"] == pytest.approx(3.0, rel=1e-12)
    g800 = 800.0 * GRAVITY_M_S2
    assert main["friction_head_m"] == pytest.approx(54.0e3 / g800, rel=1e-9)
    assert main["minor_head_m"] == pytest.approx(25.92e3 / g800, rel=1e-9)
    assert result["pump_head_m"] == pytest.approx(79.92e3 / g800, rel=1e-9)
    assert any("Worked Examples #17, #18 and #24" in ref for ref in result["references"])
    assert result["not_established"][-1] == "published comparison for plant counts"


def test_example_24_pump_hydraulic_and_shaft_power():
    # Q 0.006325 m3/s, head 22.0 m, water 1000 kg/m3, efficiency 72 %.
    # Published 1.365 kW and 1.896 kW; the textbook's g is not stated, and
    # standard gravity gives 1.8953 kW, so the shaft check allows 1e-3.
    power = pump_power(0.006325, 22.0, 1000.0, 0.72)
    assert power.hydraulic_power_w == pytest.approx(1365.0, abs=0.5)
    assert power.shaft_power_w == pytest.approx(1896.0, rel=1e-3)
    assert power.shaft_power_w == pytest.approx(power.hydraulic_power_w / 0.72, rel=1e-12)
