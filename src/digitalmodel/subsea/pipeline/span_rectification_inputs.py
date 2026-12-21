"""Span rectification inputs that the result does not use (#5415).

Called by the engine route after ``span_rectification.router``;
span_rectification.py is part of the span-rectification atlas basis and is
left unchanged.
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common.workflow_inputs import inputs_not_used

# The allowable span of SpanAllowableLength takes the lowest in-line onset
# velocity VR_onset_IL = 1.0 / gamma_on_IL (DNV-RP-F105 Sec. 4.3.5) without the
# stability parameter Ks, so the damping ratios and gamma_k enter no result.
_KS_REASON = (
    "not read: the in-line screen takes VR_onset_IL = 1.0 / gamma_on_IL "
    "(DNV-RP-F105 Sec. 4.3.5) without the stability parameter Ks"
)
_PIPE_SPAN_NOT_USED = {
    "sag_m": (
        "not read: the allowable span uses the straight-beam frequency without "
        "the sag term, which belongs to the surveyed span"
    ),
    "structural_damping": _KS_REASON,
    "hydrodynamic_damping": _KS_REASON,
    "gamma_k": _KS_REASON,
}
_SPAN_LENGTH_REASON = (
    "not read: actual_span_length_m is rectified and the allowable span is "
    "solved for; span_length_m is used only without actual_span_length_m"
)
_SETTINGS_NOT_USED = {
    "submerged_weight_N_m": (
        "validated only: it enters the expected scour span of Sec. 2.2.2, which "
        "the result does not hold; the allowable span screens do not use it"
    ),
}


def span_rectification_inputs_not_used(settings: dict[str, Any]) -> list[dict[str, str]]:
    """Entries ``{"input", "reason"}`` for supplied inputs the result does not use."""
    where = "span_rectification"
    reasons = dict(_PIPE_SPAN_NOT_USED)
    if "actual_span_length_m" in settings:
        reasons["span_length_m"] = _SPAN_LENGTH_REASON
    not_used = inputs_not_used(f"{where}.pipe_span", settings.get("pipe_span"), reasons)
    return not_used + inputs_not_used(where, settings, _SETTINGS_NOT_USED)
