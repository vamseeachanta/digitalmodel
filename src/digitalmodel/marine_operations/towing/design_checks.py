"""Selected towing gear checks outside ice, DNV-ST-N001 (December 2023).

The towline and connection factors were verified against Noble Denton
0030/ND Rev 6.1 (June 2016), 13.2.1, Table 13-1 and 13.2.4, the guideline
that DNV-ST-N001 replaced; the values are the same
(``citations/edition_evidence.yaml``, ``noble-denton-0030nd-2016-towing-gear``).
"""

from dataclasses import dataclass, field

from digitalmodel.common.limits import within_limit
from digitalmodel.common.safety_cautions import CAUTIONS
from digitalmodel.tug.constants import GRAVITY_M_S2

from ._validation import efficiency as check_efficiency
from ._validation import nonnegative, positive

_N_PER_TF = 1000 * GRAVITY_M_S2


@dataclass(frozen=True)
class TowEquipment:
    """Actual tug rating, effective fraction and certified gear capacities."""

    continuous_bp_n: float
    efficiency: float
    towline_mbl_n: float
    bridle_leg_ulc_n: float  # Weaker leg's ultimate load capacity

    def __post_init__(self) -> None:
        positive(
            continuous_bp_n=self.continuous_bp_n,
            towline_mbl_n=self.towline_mbl_n,
            bridle_leg_ulc_n=self.bridle_leg_ulc_n,
        )
        check_efficiency(self.efficiency)


@dataclass(frozen=True)
class GearCheck:
    required_mbl_n: float
    required_leg_ulc_n: float
    towline_ok: bool
    bridle_ok: bool
    caution: str = field(default=CAUTIONS["towline_load"], init=False, compare=False)


def check_towing_gear(
    equipment: TowEquipment,
    *,
    benign_area: bool = False,
    short_line_rtbl_n: float = 0.0,
) -> GearCheck:
    """Check Table 11-18 and §11.13.3.5 for a normal symmetric bridle.

    Use the full continuous BP, with no oversized-tug concessions. Supply
    any increased required towline breaking load (RTBL) from a separate
    deployable-length assessment under §11.13.4.7.
    """
    nonnegative(short_line_rtbl_n=short_line_rtbl_n)
    if not isinstance(benign_area, bool):
        raise ValueError("benign_area must be a boolean")
    bp = equipment.continuous_bp_n
    bp_tf = bp / _N_PER_TF
    factor = 2.0 if benign_area else min(3.0, max(2.0, (220 - bp_tf) / 60))
    required = max(factor * bp, short_line_rtbl_n)
    leg = required + min(0.25 * required, 40 * _N_PER_TF)
    return GearCheck(
        required,
        leg,
        within_limit(required, equipment.towline_mbl_n),
        within_limit(leg, equipment.bridle_leg_ulc_n),
    )
