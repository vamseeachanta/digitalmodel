# Free-Span Rectification Design

Designs the **intermediate-support layout** to rectify an over-long subsea pipeline free span, building on the allowable length of the DNV-RP-F105 (February 2006) VIV screens.

When an as-surveyed span `L_a` exceeds the allowable span `L_allow`, it is split into shorter sub-spans by intermediate supports (grout bags, mattresses, rock berms). The minimum number of equally spaced supports is:

```
n_supports = ceil(L_a / L_allow) − 1
```

giving `n_supports + 1` equal sub-spans of length `L_a / (n_supports + 1)`, each within the allowable limit. No rectification is needed when `L_a ≤ L_allow`.

The allowable span is computed by the same tested `SpanAllowableLength` calculator used by `digitalmodel:free-span-f105` (the shorter of the in-line screen of Sec. 2.3.3 and the cross-flow screen of Sec. 2.3.4; the result names the one that governs). The workflow reports the allowable span, the required support count and spacing, the resulting sub-span utilisation, and a top-level `screening_status` — `fail` when the as-built span exceeds the allowable (rectification required), `pass` otherwise.

The example takes a 60 m surveyed span against an 11.47 m allowable → 5 supports, 10.0 m sub-spans.

The screens cover VIV fatigue only. Sec. 2.3.1 requires the ULS criterion of Sec. 2.5 in every case; the result reports it as `NOT_EVALUATED`. `wave_fatigue_check_required` is true where Sec. 2.3.6 asks for a fatigue analysis for direct wave action.

Run with `uv run python -m digitalmodel examples/workflows/span-rectification/input.yml`.

Reference: DNV-RP-F105 (free spanning pipelines), February 2006, Sec. 2.3.
