# Direction sweep · 20 December 2026

**No result moved the wrong way on the unsafe side.**
The [CSV](direction-sweep-2026-12-20.csv) holds 48 findings in 25 functions. All 48 are physics or naming artifacts, and each has its reason. No correction was needed, so this sweep adds no test.

The input sweep ([#5364](https://github.com/vamseeachanta/digitalmodel/issues/5364)) replaced one input with a bad value. This sweep ([#5413](https://github.com/vamseeachanta/digitalmodel/issues/5413)) keeps every input valid. It scales one load-like or strength-like input at a time and records whether these outputs move the way the physics requires: utilisations, lives, capacities, safety factors and verdicts.

The sweep is `scripts/audits/direction_sweep.py`. It reuses the discovery, test-call parsing and process isolation of `scripts/audits/input_sweep.py`, and like that tool it runs offline, is opt-in, sits outside the pull request gate and has no tests of its own:

```bash
uv run python scripts/audits/direction_sweep.py --workers 8
uv run python scripts/audits/direction_sweep.py --dense --output /tmp/dense.csv
```

## Method

- Each input is scaled to 0.70, 0.85, 1.00, 1.15 and 1.30 times its test value. An integer input is rounded, and a value that repeats after rounding is used once. `--dense` covers 0.5 to 2.0 times in 16 geometric steps, plus the test value.
- Load-like inputs are matched by name: load, force, tension, moment, pressure, depth, stress, stress range, cycles, corrosion or metal loss, wave height, velocity, weight and displacement. As loads rise, a utilisation must rise or hold, and a life or safety factor must fall or hold. A fail must not turn into a pass.
- Strength-like inputs are matched by name: thickness, wall, yield, SMYS, SMTS or grade. As strength rises, a capacity, life or safety factor must rise or hold, and a utilisation must fall or hold. A pass must not turn into a fail. A required, minimum or retirement thickness counts as a load.
- Three findings are recorded:
  - wrong direction: the size is the largest step against the expected direction, divided by the baseline value
  - jump: one step at least 10 times each neighbouring step and over 5 % of the baseline
  - verdict reversed
- Names that are not used:
  - single letters and unit suffixes (`_t`, `_n`, `_v`), which name tonnes, newtons and volts as often as a thickness, a cycle count or a velocity
  - a bare `ratio` output, which can be demand over capacity or the reverse

## Coverage

- 1,610 public functions had a working baseline call.
- 234 of them return an output whose name says what it is: a utilisation, life, capacity, safety factor or verdict.
- The standard pass made 1,387 calls and the dense pass 4,622.
- The 48 findings are the union of the two passes. 42 come from the standard pass. The dense pass found 44, and 6 of those are not in the standard pass.

Functions whose outputs are not named this way, and inputs with other names, were not tested. That includes most fatigue functions, which return a damage inside a larger record. A sweep by output role would need a declared registry of directions per function. No such registry exists today.

## Findings

| Reason | Findings |
|---|---:|
| Stabilising or restraining input (submerged weight, axial friction, a heavier tug) | 13 |
| Ranked list reordered by the input | 5 |
| Two-sided consistency or tolerance check, or a flag that is not a verdict | 5 |
| Pressure differential, not one pressure | 4 |
| Bisection margin, zero by construction | 4 |
| Retained fraction of intact capacity; the damaged plate holds | 2 |
| Allowable stress falls with plate area while the force capacity rises (ABS 3-2-A4/3.3.1) | 1 |
| Unit-dimension baseline only; rises with the test girder | 3 |
| DNV-RP-C201 Sec. 7.5.2 tripping form: web area enters the warping denominator | 2 |
| Other quantities named like capacities or margins (electrical resistance, weight allowance, MAWP flag, catenary length, metal-loss margin, inelastic-to-elastic regime, shear planes) | 9 |

The girder tripping result is the one with an engineering consequence: in the test girder, a 30 % thicker web lowers the tripping capacity by 1.0 %, from 326.12 MPa to 322.91 MPa. This follows from the closed form as implemented. Whether a designer expects this is a matter for review of the formula against the edition held, not a code defect found by this sweep.
