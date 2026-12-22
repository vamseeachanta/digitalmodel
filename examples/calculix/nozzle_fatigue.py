"""Screen a 0–2–0 MPa pressure cycle using the saved nozzle junction study."""

from dataclasses import dataclass
from math import isfinite

from digitalmodel.fatigue import get_library_curve
from examples.calculix.nozzle_figures import DOCS, table

# Full stress range, not amplitude. No weld strength reduction factor
# is applied (implicit factor 1.0); class D is illustrative, not qualified.
WELD_STRENGTH_REDUCTION_FACTOR = 1.0
CURVE_ID = "DNV-RP-C203:D:air"


@dataclass(frozen=True)
class FatigueCase:
    factor: float
    range_mpa: float
    cycles: float

    @property
    def damage_per_cycle(self) -> float:
        return 1 / self.cycles


def screen(saved: str) -> list[FatigueCase]:
    """Use the larger linearised face stress for proportional loading from zero."""
    pressure = table(saved, "M+B")
    if [row["h (mm)"] for row in pressure] != [2.5, 1.25, 0.625, 0.3125]:
        raise ValueError("Expected the saved four-mesh junction pressure study")
    full_range = pressure[-1]["M+B"]
    if not isfinite(full_range) or full_range <= 0:
        raise ValueError("Expected a finite positive junction M+B range")

    curve = get_library_curve(CURVE_ID)
    cases = []
    for factor in (0.9, 1.0, 1.1):
        stress = factor * full_range
        cases.append(FatigueCase(factor, stress, curve.cycles(stress)))
    return cases


if __name__ == "__main__":
    saved = (DOCS / "calculix-nozzle-vessel.md").read_text(encoding="utf-8")
    print(f"Junction M+B, 0–2–0 MPa pressure, {CURVE_ID} (2011, Table 2-1)")
    print("Factor   Range (MPa)   S-N cycles   Miner damage/cycle")
    for case in screen(saved):
        print(
            f"{case.factor:6.2f}   {case.range_mpa:11.4f}   {case.cycles:10,.0f}"
            f"   {case.damage_per_cycle:.4e}"
        )
    print("Full stress range (not amplitude); no weld strength reduction factor applied (1.0).")
    print("Illustrative class D proxy; service life is not established.")
