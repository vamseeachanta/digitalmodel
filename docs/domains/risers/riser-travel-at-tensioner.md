# Riser travel at the tensioner

`digitalmodel.drilling_riser.heave_response.riser_travel` (PRO-137, [#5466](https://github.com/vamseeachanta/digitalmodel/issues/5466)) gives the set-down from platform offset, the static stretch of the riser, the up and down travel at the tensioner and the margin to each stop. It is a feasibility screen. **The inputs in both examples below are invented; they are not the data of any platform or riser.**

## Method

| Part | Formula | Direction |
|---|---|---|
| Set-down | L − sqrt(L² − X²), the drop of the top of a straight riser of fixed length L, with X = steady + dynamic offset, evaluated as X² / (L + sqrt(L² − X²)) | down |
| Stretch | (T_top L − w L² / 2) / EA, tension falling linearly by the weight in water w | up, only when the neutral position was set with the riser unstretched |
| Heave, tide, draft change | amplitudes | up and down |

The steady and dynamic offsets add to one peak offset before set-down, because set-down is not linear in offset. All parts add arithmetically, which assumes their peaks coincide: an upper bound, not a time history. Margin = available travel − demand; a negative margin is reported as a FAIL with the overrun in metres.

The formulas are first principles: Pythagoras for set-down and Hooke's law for stretch. The budget follows `stroke_budget` and `stop_margin` in the same module. Limits: straight riser, constant tensioner tension (stretch does not change with offset or heave), linear elasticity, no tensioner stiffness, no phasing.

A missing or unknown input is refused by name (`RiserTravelInput.from_mapping`). The platform offset is an input until the mooring offset function of PRO-134 is merged.

## Worked cases

Invented inputs: weight in water 1,500 N/m, EA 8.0e9 N, steady offset 3 % and dynamic offset 2 % of the length, heave amplitude 1.5 m, tide 0.5 m, draft change 1.0 m.

| Case | L (m) | T_top (N) | Set-down (m) | Stretch (m) | Up travel (m) | Down travel (m) | Up margin (m) | Down margin (m) | Verdict |
|---|---|---|---|---|---|---|---|---|---|
| 6,000 ft, neutral tensioned, stops 7.5 m | 1,828.8 | 4.0e6 | 2.287 | 0.601 (no travel) | 3.000 | 5.287 | 4.500 | 2.213 | PASS |
| 10,000 ft, neutral untensioned, down stop 6.5 m | 3,048.0 | 7.0e6 | 3.812 | 1.796 (up-travel) | 4.796 | 6.812 | 2.704 | −0.312 | FAIL: travel past the down stop by 0.312 m |

Table 1. Hand-checked cases of `tests/drilling_riser/test_riser_travel_5466.py`, where each step of the arithmetic is written out. At small offset the forms already in the package agree with the fixed-length drop: the fleet study's stroke tool uses X² / (2L), 0.06 % below it at 5 % offset, and `subsea.riser.ttr_screening` uses sqrt(L² + X²) − L, 0.12 % below it. At large offset they differ: L = 1,000 m and X = 600 m give a drop of 200 m against 166.2 m from the `ttr_screening` form.
