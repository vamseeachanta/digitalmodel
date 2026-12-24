"""Balanced pretension for a made-up ship at a berth. Prints Table 2 of docs/domains/mooring/berth-pretension.md."""

from digitalmodel.subsea.mooring_analysis.berth_pretension import (
    BerthLine,
    balance_pretension,
    equal_pretension_shift,
)

MBL_KN = 700.0
# Metres: x forward, y toward the berth, z above the water. Two lines per pair.
LINES = [
    BerthLine("Head", (95, -24, 12), (125, 14, 5), MBL_KN, 2),
    BerthLine("Forward breast", (85, -16, 12), (90, 14, 5), MBL_KN, 2),
    BerthLine("Forward spring", (68, -8, 9), (30, 1, 3), MBL_KN, 2),
    BerthLine("Aft spring", (-52, -8, 9), (-25, 1, 3), MBL_KN, 2),
    BerthLine("Aft breast", (-78, -10, 10), (-90, 14, 5), MBL_KN, 2),
    BerthLine("Stern", (-94, -28, 10), (-125, 14, 5), MBL_KN, 2),
]


def main() -> None:
    got = balance_pretension(LINES, minimum_percent=5, maximum_percent=8)
    for name, percent in got.percent_mbl.items():
        print(f"{name:16s}{percent:6.2f} % MBL{got.tension_kn[name]:8.1f} kN")
    print("balanced:", got.load)
    print("equal:   ", got.equal_pretension_load)
    print(
        f"equal pretension would move the ship {equal_pretension_shift(LINES):.2f} m along the berth"
    )


if __name__ == "__main__":
    main()
