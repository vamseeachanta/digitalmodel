# Heat-transfer monitor fixtures (#4833)

Four replayed cases of a two-region cold plate (fluid region `coolant`, solid region `chip`), 12 steady iterations each, written by hand from the documented text formats. No solver produced them.

- `log.chtMultiRegionFoam`: banner with `Version:` and `Build`, then per iteration `Time = <n>`, `Solving for fluid region coolant`, `Solving for solid region chip` and linear-solver lines `<solver>:  Solving for <field>, Initial residual = ..., Final residual = ..., No Iterations <n>`. `p_rgh` is solved twice per iteration; the first initial residual is the one judged.
- `postProcessing/<object>/<region>/<startTime>/<file>.dat`: comment lines, a `# Time <columns>` header and whitespace-separated rows. `wallHeatFlux.dat` has one row per patch per time. `chipT` was restarted at time 6; its first directory holds stale values (999 K) at times 6 to 8 that the restart directory replaces.
- Column names such as `sum(enthalpyFlux)` and `subtract(areaAverage(p))` are this case's choice; the monitor reads whichever column the spec names.

| Case | Heat terms in the last window, W | Imbalance | Expected verdict |
|---|---|---|---|
| good | heater +50.0, inlet +120.0, outlet -169.6, casing -0.2 | 0.2 / 170.0 = 0.118 % | converged |
| drifting | heater +50.0, inlet +120.0, outlet -(145.0 to 155.0), casing -0.2 | 14.8 / 170.0 = 8.706 % at the last step, falling | continue |
| diverging | heater +50.0, inlet +120.0, outlet -(147.0 to 132.0), casing -0.2 | 37.8 / 170.0 = 22.2 % at the last step, rising | stop_diverging |
| stalled | as good | 0.118 % | stop_stalled (residual of `coolant/h` flat at about 1e-2) |

Table 1. Hand-worked heat balances. Sign +1 marks heat entering the coolant and chip together; the casing loss is a negative `Q` with sign +1.
