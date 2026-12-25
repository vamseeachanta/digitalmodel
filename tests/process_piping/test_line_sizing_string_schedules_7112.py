"""size_line given one schedule label as a bare string (#7112 F2).

Before the fix, schedules="40" passed validation because a string is a
sequence of one-character strings. Each character missed the catalog, every
NPS was skipped, and the call raised "no candidate meets supplied criteria; "
with no reason, which reads as a velocity or pressure-budget failure.
"""

import pytest

from digitalmodel.process_piping.line_sizing import Flow, size_line

WATER = Flow("liquid", 0.02, 998.0, 1.0e-3, 100.0, 4.5e-5, fittings_k=2.0)


@pytest.mark.parametrize("label", ["40", "STD", "SCH 80"])
def test_bare_string_schedule_is_refused_by_name(label):
    with pytest.raises(ValueError, match="schedules must be a tuple"):
        size_line(WATER, velocity_limit_m_s=3.048, schedules=label)


def test_tuple_schedule_still_selects():
    result = size_line(WATER, velocity_limit_m_s=3.048, schedules=("40",),
                       candidate_nps=(3.0, 3.5, 4.0))
    assert result.nps == 4.0
