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

Readings: "within 5 NM" includes 5 NM; "up to and including Special
Periodical Survey No. 4 or 20 years of age, whichever comes first" means both
limits hold. 1/7 applies the IGC criteria when capacity *exceeds* 40 % of
deadweight, so a capacity equal to 40 % (within float round-off) does not.
Distance, years on station and age are judged with
``digitalmodel.common.limits.within_limit`` (1e-9 relative), so 5 NM built
from 0.1 NM steps is 5 NM. The UWILD allowance of 4/3.3.2 belongs to the
Part 7B route for units meant to stay on station five years or longer; other
barges follow the Part 7 surveys of 4/3.1.2 and 4/3.2.2 and get no
allowance from this clause.
"""

from __future__ import annotations

import math

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

BARGE_MAX_DISTANCE_NM = 5.0  # 2/2.1
BARGE_MAX_PERSONS = 36  # 2/2.1 to 2/2.3
IGC_FUEL_SHARE_OF_DWT = 0.40  # 1/7, applies above this
IGC_LIMIT_REL_TOL = 1e-12  # round-off band at the 1/7 limit, relative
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
    """True when a data-centre barge meets the four notation conditions of 2/2.1.

    The extra 2/2.2 jetty-moored conditions (power source, no onboard
    liquefied-gas storage or regasification) and the 2/2.3 river-barge
    special consideration are not modelled.

    The barge is within 5 NM of shore (or in protected waters), carries at
    most 36 persons and has no sleeping accommodation and no helideck.
    """
    distance = validate.non_negative("distance_from_shore_nm", distance_from_shore_nm)
    persons = _whole("persons_on_board", persons_on_board)
    protected = _flag("protected_waters", protected_waters)
    sleeping = _flag("sleeping_accommodation", sleeping_accommodation)
    heli = _flag("helideck", helideck)
    site_ok = protected or within_limit(distance, BARGE_MAX_DISTANCE_NM)
    return site_ok and persons <= BARGE_MAX_PERSONS and not sleeping and not heli


def igc_stability_applies(low_flashpoint_fuel_capacity_t: float, deadweight_t: float) -> bool:
    """True when low-flashpoint fuel tank capacity is above 40 % of deadweight (1/7).

    Then the IGC Code stability criteria apply. Both inputs are in tonnes.
    """
    capacity = validate.non_negative("low_flashpoint_fuel_capacity_t", low_flashpoint_fuel_capacity_t)
    deadweight = validate.positive("deadweight_t", deadweight_t)
    limit = IGC_FUEL_SHARE_OF_DWT * deadweight
    # 0.4 * 19996.6 is 7998.639999999999 in binary: a capacity written as
    # exactly 40 % must not read as above it.
    return capacity > limit and not math.isclose(capacity, limit, rel_tol=IGC_LIMIT_REL_TOL, abs_tol=0.0)


def liferaft_capacity_ok(liferaft_capacity_persons: int, persons_on_board: int) -> bool:
    """True when liferafts hold 100 % of the persons on board (2/19)."""
    capacity = _whole("liferaft_capacity_persons", liferaft_capacity_persons)
    persons = _whole("persons_on_board", persons_on_board)
    return capacity >= LIFERAFT_CAPACITY_SHARE * persons


def part_7b_surveys_apply(years_on_station: float) -> bool:
    """True when a unit on station 5 years or longer uses Part 7B surveys (4/3.3.2)."""
    years = validate.non_negative("years_on_station", years_on_station)
    return within_limit(PART_7B_MIN_YEARS_ON_STATION, years)


def uwild_in_lieu_of_drydocking(
    special_survey_number: int, age_years: float, *, years_on_station: float
) -> bool:
    """True when UWILD may count as drydocking under 4/3.3.2.

    The allowance comes with the Part 7B surveys, so the unit must be meant to
    stay on station five years or longer (``part_7b_surveys_apply``). Then it
    holds up to and including Special Periodical Survey No. 4 and 20 years of
    age, whichever comes first.
    """
    survey = _whole("special_survey_number", special_survey_number)
    if survey < 1:
        raise ValueError(f"special_survey_number must be 1 or more, got {special_survey_number!r}")
    age = validate.non_negative("age_years", age_years)
    long_term = part_7b_surveys_apply(years_on_station)
    return long_term and survey <= UWILD_MAX_SPECIAL_SURVEY and within_limit(age, UWILD_MAX_AGE_YEARS)
