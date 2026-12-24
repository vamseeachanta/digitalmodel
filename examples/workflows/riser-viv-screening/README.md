# Riser VIV screening

This synthetic, offline example screens a uniform pinned span for vortex-induced
vibration using an envelope of the supplied current. It returns cross-flow and
in-line lock-in flags, a narrow-band cross-flow damage rate, and a screening
verdict. It does not establish a detailed response prediction or a certified
fatigue assessment.

Run from the repository root:

```bash
uv run --no-sources python -m digitalmodel examples/workflows/riser-viv-screening/input.yml
```

The structure has a length of 60 metres, outer diameter of 0.2731 metres, inner
diameter of 0.2287 metres, Young's modulus of 207 billion pascals, and mass per
length including added mass of 180 kilograms per metre. Effective tension is
zero newtons. The scalar current speed is 0.22 metres per second and annual
exposure is 0.05. All values are synthetic inputs retained in `input.yml`.

The design life is 20 years and the explicit design fatigue factor is 3.0, giving
a required screening life of 60 years. Mode 1 is cross-flow locked and mode 2 is
in-line locked. The amplitude ratio of 0.5111 gives a cross-flow stress range of
46.002 megapascals. The computed damage rate is 0.0834879778 per year and the
screening life is 11.97777244 years, below the 60-year requirement; the verdict is
`fail`. The in-line flag does not carry an in-line damage estimate.
The summary field `il_lock_in_unassessed` is true whenever any mode is
in-line locked and false otherwise.

The input `unit_modal_stress_MPa` is the supplied stress amplitude at unit
amplitude-to-diameter ratio; it is 45 megapascals in this example. Neither stress
nor the design fatigue factor is supplied by the module base configuration.
Missing `dff` raises a configuration error. Missing modal stress when either
lock-in direction is flagged requires escalation instead of a guessed damage.

A scalar current or a nonempty profile of depth and speed pairs is required.
Profiles are screened by their minimum and maximum speeds; spatial mode shapes
and current shear are not resolved. The optional mode count defaults to 10 and
the optional S-N curve to F1 in seawater with cathodic protection.

The cross-flow lock-in band is a reduced velocity of 3 to 16, which DNV-RP-C205
(October 2010), Sec. 9.1.7, gives for low mass ratios such as risers and
pipelines. Other bands are rejected. The reused amplitude relation covers only 4
to 8: a mode locked in outside that interval has no established response and
escalates. The stability parameter is Ks = 2 mₑ δ / (ρ D²) with δ = 2πζ
(Sec. 9.1.8 of the same document).

### In-line fatigue

An in-line lock-in cannot pass unless the input declares how it is assessed:

```yaml
viv_screening:
  in_line:
    safety_class: normal        # low, normal or high
    span_type: well_defined     # very_well_defined, well_defined or not_well_defined
    turbulence_intensity: 0.05  # optional, with flow_angle_deg
    flow_angle_deg: 90
```

The screen then uses the in-line response model of DNV-RP-F105 (February 2006),
Sec. 4.3: amplitude by 4.3.5, flow reduction by 4.3.6 and stress range by 4.3.3,
with the safety factors of Tables 2-2 and 2-3. The life is the lower of the
in-line and cross-flow lives (2.4.8). `dff` must be at least 1/eta for the class.
Without the two optional flow inputs the reduction factors are 1.0, their upper
bound.

Figure 4-5 of the same document gives a cross-flow response between design
reduced velocities of 2 and 16. This workflow does not model that response, so a
case with a mode in that range can return `fail` or `escalate`, not `pass`. The
committed example does not declare the block, so its results do not change.

The applicability checks require detailed SHEAR7/VIVANA-class analysis when
modal stress is missing, a cross-flow amplitude ratio exceeds 0.8, three or more
unique modes are locked, the last checked frequency is below the maximum-current
shedding frequency, or the maximum-current Reynolds number lies outside 300 to
10 million. Escalation suppresses damage and life values in every result output.
A non-escalating `pass` is a screening comparison only; a sheared-current
response remains outside this damage estimate.

The methods reference DNV-RP-C205 (October 2010), Sec. 9.1.7 and 9.1.8, for the
cross-flow band and the stability parameter; a simplified amplitude relation
after DNV-RP-C205 (2019) Figure 9-3, an edition not held; DNV-RP-F105 (2017), Section 4 for natural frequency; and
DNV-RP-C203 for the reused S-N curve and Palmgren-Miner calculation. The Reynolds
window and escalation thresholds are workflow applicability criteria specified
by the approved plan, rather than newly derived standard limits.

Running the command above writes three deterministic outputs under `results/`:
`input.yml`, `input_viv_screening.csv`, and `input_viv_screening_summary.csv`.
All three files follow `viv_screening.output_dir` when supplied; the default
remains `results/` beside the input. The summary CSV includes the boolean
`il_lock_in_unassessed`; the echo includes the same field in its result block.
As for the other workflow examples, this directory is not tracked by the repository;
the outputs are regenerated by running the example. The YAML echo
contains the input and result blocks without runtime paths or timestamps. CSV
headers declare stress in megapascals and frequency in hertz using the workflow
contract's unit suffixes. Annual cycles omit the design-life multiplier.

| Output | SHA-256 |
| --- | --- |
| `results/input.yml` | `3d1aa89f0e43ebb028e9a1f8a5713c519d1349711cf787b5c8a769ad738831c2` |
| `results/input_viv_screening.csv` | `be06be07273fba6ac62cee4dac4b8e0dc1707ac8700be501c37d9886b215dbce` |
| `results/input_viv_screening_summary.csv` | `7c0defd01c1d865d5206576cef89b779f36117e3379301ec4104426b30f71700` |

Table 1. Regenerated synthetic example outputs at the time of this check.

Validation against a de-identified corpus remains deferred to
[the corpus intake](https://github.com/vamseeachanta/digitalmodel/issues/808) and
[validation work](https://github.com/vamseeachanta/digitalmodel/issues/816).
[Unified riser schema alignment](https://github.com/vamseeachanta/digitalmodel/issues/809)
and [report rendering](https://github.com/vamseeachanta/digitalmodel/issues/814)
remain follow-ups. The analytic golden result is not corpus validation.
