# Drilling riser: simplified envelopes by operation

Generic Gulf of Mexico riser in 1,500 m and 3,000 m of water. All results are
illustrative. They do not qualify a rig, a riser or a well.

| What | Where |
| --- | --- |
| Riser response, offset windows, minimum tension | [operations_envelope.py](../../../../src/digitalmodel/drilling_riser/operations_envelope.py) |
| Hang-off, drift-off, drive-off, watch circles | [operations_events.py](../../../../src/digitalmodel/drilling_riser/operations_events.py) |
| Generic inputs, each marked cited or assumed | [operations_generic.yml](../../../../src/digitalmodel/drilling_riser/operations_generic.yml) |
| Results | [generic-gulf-of-mexico.json](generic-gulf-of-mexico.json) |
| OrcaFlex cases to run next (not run) | [orcaflex-analysis-matrix.csv](orcaflex-analysis-matrix.csv) |

Rebuild the results with
`python scripts/drilling_riser/build_operations_envelope_data.py`.

## Why a second envelope module

`envelope.py` uses one tension for the whole riser (#4860), puts current drag on the
pipe instead of the foam (#4873) and compares vessel offset with the moonpool size
(#4862). Its output is pinned by the operability atlas, so it stays unchanged here.
The new module uses tension that varies with depth, the foam diameter for drag and a
current profile. The drift model limits mean wave drift to full reflection (#4864).

## Checks

| Check | Result |
| --- | --- |
| Independent boundary-value solution (`scipy.solve_bvp`), 600 m, joint springs | Lower angle within 0.2 % |
| String with linearly varying tension (closed form in #4860) | Lower angle within 3 % |
| Constant-tension solver with a weightless string | Lower angle within 0.2 % |
| Minimum tension, stress, axial period, constant-force drift | Hand calculations in the tests |
| Public drift-off event (BSEE workshop, 8 May 2015): 136 ft in about 3 minutes | 138 s beam-on, 248 s bow-on, with an assumed hull |

The drift event is a bracket, not a validation: the hull data and sea state are assumed.

## Limits

- Waves enter as fixed allowances for angle and heave. There is no dynamic analysis.
- Top tension is constant. Tensioner stiffness and stroke-out are not modelled.
- The soil is one Winkler modulus. The weight of the BOP on a tilted stack is left out,
  which understates the conductor moment.
- Not evaluated: vortex-induced vibration, fatigue, recoil, weak point, moonpool contact.
- Minimum tension uses the wire-rope equation. Direct-acting tensioners need ABS Eq. (3.3).
