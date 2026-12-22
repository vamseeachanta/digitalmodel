# Pilot proposal: onshore water pipeline calculations

**Answer.** Run a nine-week pilot of the rising-main module on three public or synthetic schemes, decide on 26 Feb 2027, and build the next three modules in this order: pressure class and wall selection, thrust restraint, buried-pipe structural design.

## Footprint

- Code: `digitalmodel.water_pipelines` only. No change to offshore modules; the module calls `common.hydraulics` and `subsea.hipps.pressure_surge` without changing them.
- Cases: three schemes built from public or synthetic data, no client data:
  1. ductile-iron rising main, about 3 km, one duty pump, pump-trip surge;
  2. PE100 rising main, about 1.5 km, undulating profile, down-surge at high points;
  3. steel gravity transfer main, about 10 km, valve-closure surge.
- Comparison: each case also run by hand or spreadsheet by one engineer, recording time taken and results.
- Effort: about 5 engineer-days for the cases and comparison, plus agent time for fixes.

## Expected advantage

- Time: a rising-main head-loss, system-curve and surge screen should fall from about one day by spreadsheet to under one hour (estimate, to be measured in the pilot).
- Consistency: one cited method for friction, wave speed and surge, with the transient-analysis trigger stated in every result.
- Reuse: the same wave-speed and Joukowsky code serves offshore HIPPS and onshore mains.

## Decision on 26 Feb 2027

Continue to the next modules if all three hold:

1. all three cases run end to end in the module;
2. head loss, duty point and Joukowsky head agree with the independent spreadsheet within 1%;
3. measured time per case is at least 50% below the spreadsheet time.

Otherwise record what failed and stop or rescope.

## Next three modules, in priority order

| Priority | Module | Why this order | Reuses |
|---|---|---|---|
| 1 | Pressure class and wall selection (EN 805 DP/MDP/STP; PE/PVC SDR and PN; steel hoop stress per AWWA M11; ductile-iron class) | Takes the surge result directly; every scheme needs it; most existing code | `process_piping.b31_wall_thickness`, `process_piping.pressure`, `subsea.pipeline.pipeline_pressure.dnv_wall_thickness` |
| 2 | Thrust restraint (blank ends, bends, tees, reducers; thrust-block area; restrained length) | Short closed-form work; uses the test pressure from module 1 | `geotechnical` bearing; `subsea.pipeline.thermal_expansion` |
| 3 | Buried-pipe structural (BS 9295 UK method; AWWA M11/M45/M55 and ASCE MOP 119: soil and traffic load, ring deflection, soil-supported buckling, flotation) | Highest value but needs a soil and traffic load model; no existing code | `subsea.pipeline.pipeline_pressure.api_elastic_collapse_pressure`; Deckhand `submerged_pipe_weight`, `stability_weight` |

Later: a transient solver with friction and pump trip (extend `subsea.hipps.pressure_surge.simulate_surge`), air valves and washouts, gravity sewer and storm overflow sizing.

## Continual improvement

- Record time per case and agreement with the spreadsheet in this file after each pilot run.
- Move any check that fails into a test before fixing it.
- Revisit the module order at the decision date using the measured times.
