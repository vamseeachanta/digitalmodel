"""Wave and wave-plus-current loads on unit members (issue #5003, wave phase).

* :mod:`.theory`       linear (Airy, Wheeler stretching) and stream-function
  (Fenton 1988) kinematics, Doppler shift by an in-line current, and the
  theory-selection chart rule;
* :mod:`.coefficients` Cd and Cm by code, roughness and Keulegan-Carpenter number;
* :mod:`.loads`        Morison base shear and seabed overturning moment on a
  vertical circular member, wave only or wave plus stretched current;
* :mod:`.codes`        code bases (DNV-RP-C205, API RP 2A-WSD / ISO 19901-1 and
  19902) and the reference-case spread;
* :mod:`.lookup`       CSV lookup table, wave height x period x depth;
* :mod:`.sources`      register of code values with document, clause and status.

Method, reference case and limits of use: ``docs/domains/wave/README.md``.
Current profiles come from :mod:`digitalmodel.current_loads`.
"""

from digitalmodel.wave_loads.codes import (
    REFERENCE_CASE,
    WaveBasis,
    reference_bases,
    reference_spread,
    spread_by_step,
    spread_summary,
    spread_table_markdown,
)
from digitalmodel.wave_loads.coefficients import (
    Coefficients,
    api_coefficients,
    dnv_cm,
    dnv_coefficients,
    dnv_wake_amplification,
    keulegan_carpenter,
)
from digitalmodel.wave_loads.loads import RHO_SEAWATER, WaveLoad, morison_member_load
from digitalmodel.wave_loads.sources import CodeValue, MissingCodeValue, load_register
from digitalmodel.wave_loads.theory import (
    AiryWave,
    StreamFunctionWave,
    TheoryChoice,
    apparent_period,
    effective_inline_current,
    select_theory,
    wave_number,
)

__all__ = [
    "REFERENCE_CASE", "WaveBasis", "reference_bases", "reference_spread", "spread_by_step", "spread_summary",
    "spread_table_markdown", "Coefficients", "api_coefficients", "dnv_cm", "dnv_coefficients",
    "dnv_wake_amplification", "keulegan_carpenter", "RHO_SEAWATER", "WaveLoad", "morison_member_load",
    "CodeValue", "MissingCodeValue", "load_register", "AiryWave", "StreamFunctionWave", "TheoryChoice",
    "apparent_period", "effective_inline_current", "select_theory", "wave_number",
]
