# FFS inspection campaign

Run the five synthetic pipe inspections from the repository root in a
configured project environment. No network, external data or solver is required.

```sh
python -m digitalmodel examples/workflows/ffs-campaign-demo/input.yml
```

Open `examples/workflows/ffs-campaign-demo/results/ffs-report.html` or see the
[committed report](../../../docs/api/ffs/ffs-campaign-demo.html).
The workflow API exposes the same HTML and records via
`run_workflow("ffs-campaign-demo").result["value"]`.

Each component supplies a unique ID, geometry in inches, pressure and
strength in psi, a corrosion rate in inches/year, a consequence class A–E,
axial pitch in inches and a rectangular grid of remaining wall. Grid units
default to inches. Set `input_units: mm` on a row for millimetre readings.
A zero rate must be explicit. The example covers general and local metal
loss with zero future corrosion allowance. Supply the operating conditions
and expected wall penetration in `repair_context` for any REPAIR case:
`active_leak`, `through_wall_now`, `through_wall_within_repair_life`,
`service`, `pressure_psi`, `temperature_f`, `axial_load` and
`repair_life_yr`. A missing field leaves the repair classes not evaluated.

`active_leak` and `through_wall_now` are read for every verdict: if either is
true, an ACCEPT, MONITOR or RE_RATE screen becomes REPAIR and no re-rated
pressure is given. The other fields are read only for a REPAIR verdict; on any
other verdict the result names each one in `inputs_not_used`. PIPE-04 reaches
the repair route; PIPE-03 re-rates on wall loss alone.

Read the field actions before using the ranked inspection plan. Zero
means action now. A repair follow-up only applies after an engineered
repair. See the [RBI worked case](../../../docs/domains/asset-integrity/rbi-screening-validation-2026-12-14.md)
and [repair categories](../../../docs/domains/asset-integrity/composite-repair-validation-2026-12-14.md)
for the assumptions and limits.
