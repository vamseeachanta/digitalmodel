# Can a 0.20 kPa pump carry 1 kW at a 10 K rise?

For the assumed pipe alone, PG25 needs 0.131816 kPa and has 0.068184 kPa
to spare. PG50 needs 0.354645 kPa and falls short by 0.154645 kPa. Header,
CDU and connector losses are missing, so installed pump adequacy is
**not established**. Screening result. Verify with a qualified engineer before use.

Run from the repository root in the test environment.

```python
from digitalmodel.thermal.liquid_cooling_loop import liquid_cooling_loop_screen

pipe = {"length_m": 10, "diameter_m": 0.020, "roughness_m": 0}
for coolant in ("pg25", "pg50"):
    result = liquid_cooling_loop_screen(
        1, coolant, 20, 10, [[pipe]], [0], pump_curve=[(0, 0.20), (3, 0.20)]
    )
    print(coolant, result["flow"]["total_lpm"], result["hydraulics"]["loop_pressure_drop_kpa"])
    print(result["pump"], result["not_established"])
```

## Hand check

Both cases assume a single smooth 10 m pipe of 20 mm internal diameter,
zero minor losses, and a flat pump curve from 0 to 3 L/min. The glycol
percentages are assumed by mass in water. Properties are held at the mean
of 20 and 30 °C. The screen assumes 15–60 °C for both loop endpoints.
Additive effects and compatibility with the equipment are not established.

The [CDU energy balance](https://github.com/vamseeachanta/digitalmodel/issues/5826)
gives mass flow $m = 1000/(10 c_p)$ in kg/s and volume flow $q=m/ρ$ in m³/s.
Both Reynolds numbers $4m/(π D μ)$ are below 2300, so the independent
Hagen–Poiseuille check is $Δp=128 μ L q/(π D^4)$ in Pa.

- **PG25** has $c_p=3932.5643$ J/(kg K), $ρ=1017.1742$ kg/m³ and
  $μ=0.0020706171$ Pa s. The resulting 0.02542870 kg/s gives 1.499961 L/min,
  Re 782 and 131.816 Pa. Linear scaling gives 2.275838 L/min at 200 Pa.
- **PG50** has $c_p=3549.4162$ J/(kg K), $ρ=1035.7852$ kg/m³ and
  $μ=0.0051201260$ Pa s. The resulting 0.02817365 kg/s gives 1.632017 L/min,
  Re 350 and 354.645 Pa. Linear scaling gives 0.920366 L/min at 200 Pa.

## Public sources and checks

- [CoolProp v7.2.0, MPG.json](https://github.com/CoolProp/CoolProp/blob/v7.2.0/dev/incompressible_liquids/json/MPG.json)
  supplies the mass basis and density, specific heat and viscosity coefficient tables.
  For each property, sum the entries at row i and column j multiplied by
  $(T_K-305.8583)^i (x-0.307031)^j$, indexing from zero. Exponentiate the
  viscosity sum. See [IncompressibleFluid.cpp, rho, c and visc](https://github.com/CoolProp/CoolProp/blob/v7.2.0/src/Backends/Incompressible/IncompressibleFluid.cpp#L109-L155).
- [Modelica Buildings v12.0.0, PropyleneGlycolWater validation](https://github.com/lbl-srg/modelica-buildings/blob/v12.0.0/Buildings/Media/Antifreeze/Validation/PropyleneGlycolWater.mo)
  uses 50% at index 6 and sweeps 223.15 to 373.15 K over time 0 to 1
  ([FluidProperties.mo](https://github.com/lbl-srg/modelica-buildings/blob/v12.0.0/Buildings/Media/Antifreeze/Validation/BaseClasses/FluidProperties.mo)),
  so time 0.5 is 25 °C. The
  [published Dymola results](https://github.com/lbl-srg/modelica-buildings/blob/v12.0.0/Buildings/Resources/ReferenceResults/Dymola/Buildings_Media_Antifreeze_Validation_PropyleneGlycolWater.txt)
  hold 101 points per variable, 1.5 K apart. The 51st values of d[6], cp[6] and
  eta[6] (1035.78515625 kg/m³, 3549.416259765625 J/(kg K) and
  0.005120124667882919 Pa s) agree with this module within 0.0001% relative
  (largest 0.26 ppm, for viscosity). Both implementations
  use the Melinder 2010 fit. This checks evaluation of the fit. A measured
  loop pressure drop and a 25% row in that validation set are not established.
- ASHRAE TC 9.9, Thermal Guidelines for Data Processing Environments, 5th ed.
  (2021), liquid-cooling W classes W17 to W+: [ASHRAE's 5th-edition reference card](https://www.ashrae.org/file%20library/technical%20resources/bookstore/supplemental%20files/therm-gdlns-5th-r-e-refcard.pdf)
  (S91) and the [Upsite summary of the 5th-edition liquid-cooling chapter](https://www.upsite.com/blog/major-changes-to-ashraes-fifth-edition-of-thermal-guidelines-part-3-liquid-cooling-chapter-updates/)
  (S22), ids in the [rack thermal sources file](../../docs/research/ai-compute-infrastructure/aic-04-rack-pod-hall-thermal.sources.yaml).
  That file also lists the OCP liquid-CDU white paper (S25) as reproducing the
  W-class table. Its publisher's page refused an automated read, so S25 is assumed.
  The upper-limit convention is assumed. The numbered clause is not established.
  W27 here uses loop supply as a proxy for facility supply. Actual facility
  class and dew-point margin are not established.

Run `python -m pytest -q tests/thermal/test_liquid_cooling_loop_glycol_8058.py`
to reproduce the checks.
