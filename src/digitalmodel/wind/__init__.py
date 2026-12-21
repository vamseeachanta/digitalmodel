"""Wind-load module and cross-code variation study (issue #4974).

* :mod:`.averaging`  averaging-period conversion by several models
  (Froya-type offshore, Durst-type gust curve) with the spread between them;
* :mod:`.profiles`   power-law and log-law height profiles;
* :mod:`.loads`      velocity pressure and force ``F = C q A``;
* :mod:`.vortex`     circular-cylinder vortex-shedding check;
* :mod:`.comparison` one structure, several bases, max/min spread;
* :mod:`.coefficients`, :mod:`.gust`, :mod:`.crosswind` code coefficients,
  along-wind gust factors and cross-wind response, all from the register;
* :mod:`.benchmarks` four structures through several codes, spread by step;
* :mod:`.spread`     every code basis with every averaging model (phase 3),
  min/median/max by structure and the 1 m2 lookup table;
* :mod:`.sources`    sourced values and the register of code numbers.

No code coefficient is built in. Each comes from the register
(``data/wind_basis_register.yml``, every entry naming its document and
locator) or is a caller input. Method and sources: ``docs/domains/wind/README.md``.
"""

from __future__ import annotations

from digitalmodel.wind.averaging import (
    STANDARD_PERIODS,
    FroyaTypeModel,
    GustCurveModel,
    compare_conversions,
    period_seconds,
)
from digitalmodel.wind.comparison import (
    CylinderStructure,
    DesignWind,
    WindBasis,
    compare_bases,
    evaluate_basis,
)
from digitalmodel.wind.loads import WindForce, dynamic_pressure, wind_force
from digitalmodel.wind.profiles import LogLawProfile, PowerLawProfile
from digitalmodel.wind.sources import (
    MissingCodeValue,
    Register,
    Source,
    SourcedValue,
    load_register,
    parse_register,
)
from digitalmodel.wind.table import ResultsTable, Spread
from digitalmodel.wind.vortex import (
    VortexCheck,
    critical_speed,
    log_decrement_from_damping_ratio,
    scruton_number,
    shedding_frequency,
    vortex_check,
)

__all__ = [
    "STANDARD_PERIODS",
    "CylinderStructure",
    "DesignWind",
    "FroyaTypeModel",
    "GustCurveModel",
    "LogLawProfile",
    "MissingCodeValue",
    "PowerLawProfile",
    "Register",
    "ResultsTable",
    "Source",
    "SourcedValue",
    "Spread",
    "VortexCheck",
    "WindBasis",
    "WindForce",
    "compare_bases",
    "compare_conversions",
    "critical_speed",
    "dynamic_pressure",
    "evaluate_basis",
    "load_register",
    "log_decrement_from_damping_ratio",
    "parse_register",
    "period_seconds",
    "scruton_number",
    "shedding_frequency",
    "vortex_check",
    "wind_force",
]
