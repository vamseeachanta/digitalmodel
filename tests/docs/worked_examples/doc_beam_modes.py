"""Worked examples of docs/examples/tensioned-beam-mode-order.md, run on the current code (#5416)."""

from digitalmodel.drilling_riser.global_model.hand_checks import (
    BeamSegment,
    tensioned_beam_periods,
)

DOCUMENT = "docs/examples/tensioned-beam-mode-order.md"


def cases():
    segs = [BeamSegment(300.0 / 300, 1.0, 2.0e6, 2.0e6, 800.0) for _ in range(300)]
    ref = (12.0, 6.0, 4.0, 3.0, 2.4)
    per = tensioned_beam_periods(segs, n_modes=5)
    out = [
        {
            "label": f"T{n} s (1 dp, rel 5e-3)",
            "stated": r,
            "computed": p,
            "tolerance": max(0.05, 5e-3 * r),
        }
        for n, (r, p) in enumerate(zip(ref, per), 1)
    ]
    out.append(
        {"label": "f1 Hz", "stated": 0.083, "computed": 1 / per[0], "tolerance": 0.0005}
    )
    out.append(
        {
            "label": "descending",
            "stated": True,
            "computed": all(a > b for a, b in zip(per, per[1:])),
            "tolerance": 0,
        }
    )
    print("max rel err", max(abs(p / r - 1) for p, r in zip(per, ref)))
    return out
