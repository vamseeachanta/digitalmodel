## Introduction

Upheaval buckling occurs when a buried or trenched pipeline, put into axial compression by thermal expansion and internal pressure, cannot move sideways and instead vents that compression vertically at an out-of-straightness such as an overbend. It is resisted by the download available from the pipe's submerged weight plus the uplift resistance of the cover, so the design levers are cover depth and imperfection sharpness rather than lateral friction. The surface-laid counterpart is [lateral buckling](lateral_buckling.md).

Objective:  Estimate the thermal movement and associated reaction forces for single pipe or Pipe-in-Pipe (PIP) systems.

## Summary

### Input data

- Pipe properties
  - Pipe diameter
  - Pipe wall thickness
  - Pipe material properties
    - Young's modulus
    - Poisson's ratio
    - Yield strength
    - Thermal expansion coefficient
  - internal fluid
    - density
    - internal pressure
    - topside elevation w.r.t MSL

  - corrosion allowance
  - average metal loss due to internal corrosion
  - insulation
    - insulation thickness
    - insulation density
  - COrrosion Coating
    - Coating thickness
    - Coating density
  - Concrete Coating
    - Concrete water absorption rate (%)
    - Concrete thermal conductivity
    - Concrete density
    - concrete thickness

- Pipeline length
- Pipe Temperature (along length)
- water depth (along length)
- Soil properties
  - Axial friction coefficient
  - lateral breakout coefficient
- Pipe boundary conditions
  - tension/resistance at start
  - tension/resistance at end
- Route
  - lay tension
  - Route Curve radius

### Method and limits of the module

- The restrained force is the effective force S0 = H - dp_i A_i (1 - 2 nu) - A_s E alpha dT, DNV-RP-F110 (October 2007) Sec. 5.3.1 Eq. 7. `true_wall_force_fully_restrained` in the CSV is the pipe wall force; it is not the force that drives global buckling.
- dp_i is the internal pressure less that at laying (`tension.internal_pressure_at_lay`, zero by default).
- The required download comes from the caller. DNV-RP-F110 Sec. 8.3 derives it from the surveyed configuration with the factors of Eq. 21, 22 and 26 to 28. Without it the cover check reads `Not evaluated`.
- The demand is `pipeline.required_download` with a value and a unit, N/m or lbf/in. The result keys `available_download_N_m`, `required_download_N_m` and `download_margin_N_m` are in N/m. Before #5181 they held lbf/in, 175.13 times smaller. The former input key `required_download_N_m` is refused.
- `tension.unit` (kip or lbf) applies to `lay_tension`, `start` and `end`, here and in the lateral buckling route.
- The available download is unfactored.

## Illusratoins

![alt text](image-1.png)

![alt text](image.png)

![alt text](image-2.png)
