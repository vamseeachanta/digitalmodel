# Floater water lines

At **2.500 m/s**, the assumed ballast suction line exceeds the selected
pump-suction bound by **0.3664 m/s**. Check the suction bore and pump duty.
The same flow has **0.548 m/s** of margin under the general-water bound.
The service selection changes the decision even though the loss stays fixed.

The screen uses the existing water upper bounds from ASHRAE Fundamentals
2017, Chapter 22, Table 22. Marine applicability is assumed. The fire-main
criterion, class approval and the actual fitting geometry are not established.
A pump redundancy result covers pump capacity and independence only.

## Reproduce the suction comparison

```python
from math import pi
from digitalmodel.process_piping.floater_screen import service_line_pressure_drop

line = dict(flow_m3_h=90*pi, inner_diameter_m=0.2, length_m=100,
            roughness_m=4.5e-5, density_kg_m3=1025,
            kinematic_viscosity_m2_s=1.19e-6,
            fittings={"elbow_long": 2, "gate_open": 1})
for service in ("pump_suction_water", "general_water"):
    result = service_line_pressure_drop(service=service, **line)
    print(service, result["velocity_check"], result["minor_head_m"])
```

All line inputs are assumed. By hand, the bore area is 0.01π m² and
90π m³/h gives 2.500 m/s. EPANET 2.2 §3.1 Table 3.3 gives a combined
K of 2 × 0.6 + 0.2 = 1.4. The added head is
1.4 × 2.5² / (2 × 9.80665) = **0.446126 m**.
That head reduces available NPSH by the same amount at fixed flow.

## Published check

With one fully open globe valve and 54π m³/h, the same bore gives
1.500 m/s and K = 10. By hand, 10 × 1.5² / (2 × 9.80665) gives
**1.14718074 m**. The test checks the unrounded minor head against the
published `fluids` 1.1.0 `core.head_from_K` example to relative tolerance
1e-12. The example establishes the conversion from K and velocity to head.
The pipe, valve choice and marine use are assumed.

## Apply to rings and suction lines

Use `fittings` and `service` on a ballast `suction_line`, on each ring
segment or on each mesh pipe. For the simple two-path ring, use
`fittings_a` and `fittings_b` with a shared `service`. The named services
are optional in these mappings. An explicit `velocity_limit_m_s` replaces
the named service and a numeric `minor_loss_k` replaces the fitting counts
(with suffixes `_a` and `_b` for the two paths). Giving both alternatives
for a quantity raises an error.

Count fully open valves with `globe_open`, `angle_open` and `gate_open`.
Elbows use `elbow_short`, `elbow_medium`, `elbow_long` or `elbow_45`.
Choose `tee_run` or `tee_branch` for the actual flow path. Use positive
integer counts and an empty mapping for no fittings. Confirm the flow
path and K for each valve lineup. A closed or stagnant leg or an absent
velocity limit leaves the velocity check **not established**. A leg is
stagnant when its head loss is within the solver's head tolerance: 1e-9
of the summed segment head losses for a single loop, 1e-10 m (the
Hardy Cross loop tolerance) for a mesh, and 2.1e-9 m for a mesh with
fixed-head or pump-curve supplies. The Newton search leaves each such
supply up to 1e-9 m off its head, so a pipe between two of them can show
up to 1e-10 + 2 × 1e-9 = 2.1e-9 m of head loss at zero flow. The
solver cannot tell a flow within the cut from zero.

[Public sources and check value](../../../tests/process_piping/data/sources.yml)
· [Line and suction tests](../../../tests/process_piping/test_floater_screen_7720.py)
· [Ring tests](../../../tests/process_piping/test_floater_ring_network_7720.py)

Screening result. Verify with a qualified engineer before use.
