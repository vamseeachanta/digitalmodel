# ABOUTME: Source records for wind-assisted propulsion inputs: every coefficient
# ABOUTME: polar and every code value names the document and locator it came from.
"""Source records.

Lift and drag coefficients are never built into this package. Each polar the
caller supplies carries a :class:`Source` naming where its numbers are printed.
Code values the package does use (air density, height exponent, the 50 %
probability rule) are listed in :data:`REFERENCES` with their clause and
whether the clause was read in the source document (``confirmed``) or still
needs checking (``to verify``).
"""

from __future__ import annotations

from dataclasses import dataclass

#: Locator states. ``confirmed``: the clause was read in the cited document.
#: ``to verify``: the clause number or value has not been checked in the source.
LOCATOR_STATES = ("confirmed", "to verify")


@dataclass(frozen=True)
class Source:
    """Where a number is printed."""

    document: str
    locator: str
    status: str = "to verify"
    note: str = ""

    def __post_init__(self) -> None:
        for name in ("document", "locator"):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"Source.{name} must be a non-empty string")
        if self.status not in LOCATOR_STATES:
            raise ValueError(f"Source.status must be one of {LOCATOR_STATES}")

    def cite(self) -> str:
        text = f"{self.document}, {self.locator} [{self.status}]"
        return f"{text} ({self.note})" if self.note else text


CIRC_896 = (
    "IMO MEPC.1/Circ.896 (14 Dec 2021), 2021 Guidance on treatment of innovative "
    "energy efficiency technologies for calculation and verification of the "
    "attained EEDI and EEXI, Annex part 2 (wind assisted propulsion, category B-2)"
)

ITTC_7_5_04_01_01_1 = (
    "ITTC Recommended Procedures and Guidelines 7.5-04-01-01.1, Preparation, "
    "Conduct and Analysis of Speed/Power Trials, Revision 06 (approved 29th ITTC, "
    "06/2021), ittc.info copy SHA-256 c7cd3e8a6303cdf721099642a1b26a0d"
    "fdbc5b1b0d126932fa7453d1161c4cdf"
)

#: Code values used by the package, with their locators.
REFERENCES: dict[str, Source] = {
    "available_effective_power": Source(
        CIRC_896,
        "para 2.3.1 (formula, q defined by the 1/2 cumulative-probability rule)",
        "confirmed",
        "An IMO tie rule is not established. For equal forces the assumed module order "
        "is ascending wind speed, angle, probability and drive power.",
    ),
    "eta_d_default_0p7": Source(CIRC_896, "para 2.3.1.4", "confirmed"),
    "knot_factor_0p5144": Source(CIRC_896, "para 2.3.1.2", "confirmed"),
    "wind_speed_at_10m": Source(CIRC_896, "para 2.2.1.5", "confirmed"),
    "wind_angle_5deg_72_sectors": Source(CIRC_896, "para 2.2.1.7", "confirmed"),
    "bin_centre_speed": Source(CIRC_896, "para 2.4.3.1.2", "confirmed"),
    "height_power_law_alpha_1_9_cap_300m": Source(
        CIRC_896,
        "para 2.4.3.1.3 and footnote 5 (cites ITTC 7.5-04-01-01.1, 2017)",
        "confirmed",
        "the ITTC clause is read in Revision 06 (2021), see "
        "height_power_law_exponent_ittc; the 2017 edition named in footnote 5 is not read",
    ),
    "height_power_law_exponent_ittc": Source(
        ITTC_7_5_04_01_01_1,
        "Annex E, E.2, Eq. (E-8), page 38 of 77",
        "confirmed",
        "V_WTref = V_WT (Z_ref / Z_a)^(1/9), Z_ref normally 10 m; the 300 m cap "
        "is Circ.896's own and is not part of Eq. (E-8)",
    ),
    "air_density_1p225": Source(CIRC_896, "para 2.4.3.1.6.2", "confirmed"),
    "force_from_cfx": Source(CIRC_896, "para 2.4.3.1.6", "confirmed"),
    "operational_limit_zero_force": Source(
        CIRC_896, "paras 2.4.3.1.6 (item .6) and 2.4.4.2", "confirmed"
    ),
    "limit_force_to_resistance": Source(
        CIRC_896, "para 2.4.3.1.6 (item .8)", "confirmed"
    ),
    "side_force_and_list_documented": Source(
        CIRC_896, "paras 2.4.4.3 and 2.4.4.4", "confirmed"
    ),
    "secondary_effects_ignored": Source(
        CIRC_896, "para 2.1.2 (leeway, heel and rudder drag ignored)", "confirmed"
    ),
    "global_wind_probability_matrix": Source(
        CIRC_896,
        "Appendix 2, Table 1 (26 speed bins x 72 angles)",
        "confirmed",
        "printed to 4 decimals; the printed entries sum to 0.996",
    ),
    "operational_domain_basis": Source(
        CIRC_896,
        "para 2.4.4.2 (Annex page 16), with paras 2.4.4.1 and 2.4.4.4",
        "confirmed",
        "F(Vref)k is zero for any (wind direction; wind force) pair outside the operational "
        "domain validated in the operations manual; the circular does not state whether that "
        "domain is on apparent or true wind, so the apparent-wind stowage limit of sail_forces "
        "is the module's own basis",
    ),
    "open_top_bin_centre_25p5": Source(
        CIRC_896,
        "para 2.4.3.1.2 (Annex page 14) states the bin centre for closed bins only",
        "to verify",
        "25.5 m/s for the >=25 m/s bin is the module's own choice; every printed entry of that "
        "row is 0.0000 (Appendix 2, Table 1, Annex page 23), so power is unchanged but q can vary",
    ),
    "ittc_wind_assisted_power_prediction": Source(
        "ITTC Specialist Committee on Wind Assisted and Wind Powered Ships "
        "(30th ITTC) guideline on power prediction for wind assisted ships",
        "procedure number and clauses not identified",
        "to verify",
        "not used for any number in this package",
    ),
}
