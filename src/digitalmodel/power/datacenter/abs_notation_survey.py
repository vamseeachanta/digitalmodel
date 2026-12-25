"""Notation applicability and survey screen for floating data centres.

Source: ABS Requirements for Data Centers for Marine and Offshore
Applications, October 2026 edition. Clause numbers and values only; see
``docs/research/ai-compute-infrastructure/abs-data-center-requirements-map.md``
(rows R07, R12, R13, R16, R18 and R19). Screening result only: verify with a
qualified engineer before use.

Accepted input domain: every numeric input is a finite real number of zero
or more (Python or NumPy int or float), checked with
``digitalmodel.common.validate``. Person counts and survey numbers must be
whole numbers; deadweight must be above zero; a survey number is 1 or more.
Flags must be Python booleans. Booleans in numeric inputs, None, strings,
complex, datetime, timedelta, masked values, NaN and infinity raise TypeError
or ValueError.

Assumed readings (the edition text was not re-read for this module):
"within 5 NM" includes 5 NM; "up to Special Periodical Survey No. 4 or 20
years of age" means both limits hold (whichever comes first).
"""

from __future__ import annotations

from digitalmodel.common import validate

BARGE_MAX_DISTANCE_NM = 5.0  # 2/2.1
BARGE_MAX_PERSONS = 36  # 2/2.1 to 2/2.3
IGC_FUEL_SHARE_OF_DWT = 0.40  # 1/7, applies above this
LIFERAFT_CAPACITY_SHARE = 1.00  # 2/19, of persons on board
PART_7B_MIN_YEARS_ON_STATION = 5.0  # 4/3.3.2
UWILD_MAX_SPECIAL_SURVEY = 4  # 4/3.3.2
UWILD_MAX_AGE_YEARS = 20.0  # 4/3.3.2


def _flag(name: str, value: object) -> bool:
    if not isinstance(value, bool):
        raise TypeError(f"{name} must be a bool, got {value!r}")
    return value


def _whole(name: str, value: object) -> float:
    number = validate.non_negative(name, value)
    if not number.is_integer():
        raise ValueError(f"{name} must be a whole number, got {value!r}")
    return number


def barge_notation_ok(
    distance_from_shore_nm: float,
    persons_on_board: int,
    *,
    protected_waters: bool = False,
    sleeping_accommodation: bool = False,
    helideck: bool = False,
) -> bool:
    """True when a data-centre barge meets the notation limits of 2/2.

    The barge is within 5 NM of shore (or in protected waters), carries at
    most 36 persons and has no sleeping accommodation and no helideck.
    """
    distance = validate.non_negative("distance_from_shore_nm", distance_from_shore_nm)
    persons = _whole("persons_on_board", persons_on_board)
    protected = _flag("protected_waters", protected_waters)
    sleeping = _flag("sleeping_accommodation", sleeping_accommodation)
    heli = _flag("helideck", helideck)
    site_ok = protected or distance <= BARGE_MAX_DISTANCE_NM
    return site_ok and persons <= BARGE_MAX_PERSONS and not sleeping and not heli


def igc_stability_applies(low_flashpoint_fuel_capacity_t: float, deadweight_t: float) -> bool:
    """True when low-flashpoint fuel tank capacity is above 40 % of deadweight (1/7).

    Then the IGC Code stability criteria apply. Both inputs are in tonnes.
    """
    capacity = validate.non_negative("low_flashpoint_fuel_capacity_t", low_flashpoint_fuel_capacity_t)
    deadweight = validate.positive("deadweight_t", deadweight_t)
    return capacity > IGC_FUEL_SHARE_OF_DWT * deadweight


def liferaft_capacity_ok(liferaft_capacity_persons: int, persons_on_board: int) -> bool:
    """True when liferafts hold 100 % of the persons on board (2/19)."""
    capacity = _whole("liferaft_capacity_persons", liferaft_capacity_persons)
    persons = _whole("persons_on_board", persons_on_board)
    return capacity >= LIFERAFT_CAPACITY_SHARE * persons


def part_7b_surveys_apply(years_on_station: float) -> bool:
    """True when a unit on station 5 years or longer uses Part 7B surveys (4/3.3.2)."""
    years = validate.non_negative("years_on_station", years_on_station)
    return years >= PART_7B_MIN_YEARS_ON_STATION


def uwild_in_lieu_of_drydocking(special_survey_number: int, age_years: float) -> bool:
    """True when UWILD may count as drydocking (4/3.3.2).

    Accepted up to Special Periodical Survey No. 4 and up to 20 years of age
    (assumed: both limits hold).
    """
    survey = _whole("special_survey_number", special_survey_number)
    if survey < 1:
        raise ValueError(f"special_survey_number must be 1 or more, got {special_survey_number!r}")
    age = validate.non_negative("age_years", age_years)
    return survey <= UWILD_MAX_SPECIAL_SURVEY and age <= UWILD_MAX_AGE_YEARS
