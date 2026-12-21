# Heat-transfer CFD cases

Four cases were run with OpenFOAM v2606 (OpenCFD), the newest release on the
solve host, on at most 6 MPI ranks. The longest run (Natick, transient) took
71 minutes on 4 ranks. Each case
is compared with a hand calculation or published data:

| Case | Headline result | CFD against hand or published | Folder |
|---|---|---|---|
| Ship engine room, ISO 8861 | Bulk rise 4.7 K at the casing exhaust against 5.6 K by energy balance. The ISO 8861 design rise of 12.5 K is not reached, because the engines draw room air. Air above 12.5 K fills 0.3 % of the volume, all within 1 m of an engine | -16 % (rise) | [engine_room](engine_room/README.md) |
| Data center pod, 40 and 100 kW per rack | In an open pod with 10 % oversupply, the end racks recirculate exhaust. RCI_HI is 75 % (40 kW) and 80 % (100 kW, 80 % liquid). A supply ratio of 1.3 gives 95 % | Return temperature within 4.2 % | [datacenter_row](datacenter_row/README.md) |
| GPU cold plate, 700 W, CHT | Junction 80.0 C at 1.5 L/min of 30 C water; R_ja = 0.0714 K/W | -1.7 % (R_ja); -17 % (pressure drop) | [gpu_cold_plate](gpu_cold_plate/README.md) |
| Undersea data center (Microsoft Project Natick Phase 2; not Google) | Rack heat exchangers carry 98.8 % of the 240 kW; the hull 1.2 %. The hull path warms the wake by 0.0005 K at 5 m, consistent with "a few thousandths of a degree" | Hull rise -27 % against a flat-plate correlation (high-Pr wall function); cold aisle 13.3 C at full load against 12 C published at deployment | [natick_vessel](natick_vessel/README.md) |

Table 1. Summary of the heat-transfer cases.

## Layout

```
heat_transfer/
  common/            openfoam_env.sh (newest OpenCFD release at run time),
                     run_manifest.py, foamio.py (dictionary writer), foamread.py
  <case>/make_case.py   writes the full case from the hand-calculation inputs
  <case>/Allrun         mesh, solve on NP ranks, reconstruct, write run_manifest.json
  <case>/analyze.py     results.json, sampled CSVs and plots into results/<run>/
  <case>/results/       committed outputs; meshes and time directories are not committed
```

Hand calculations are in `src/digitalmodel/thermal/`: `iso8861.py`,
`datacenter.py`, `cold_plate.py` and `natick.py`. Their tests are in
`tests/thermal/`.

## OpenFOAM policy

The newest installed OpenCFD release is resolved at run time and recorded
in each `run_manifest.json`, together with the CPU, MPI ranks, mesh size and
wall time. See the [CFD road map](https://github.com/vamseeachanta/digitalmodel/blob/main/docs/domains/openfoam/cfd-roadmap.md).
