"""Free-span frequency approximation and its DNV-RP-F105 background (#9715).

February 2006 clause numbers are assumed pending verification against DNV's
text. DNV's PET manual, Eq. 4.18, adds axial load and sag inside one root,
and the module follows it with a zero in-line and 0.8 pinned cross-flow Ce.
"""
import datetime
import re
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span import span_natural_frequency as snf
from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import (
    SpanNaturalFrequency,
)

DOCS = {
    "module": snf.__doc__,
    "class": SpanNaturalFrequency.__doc__,
    "_fn": SpanNaturalFrequency._fn.__doc__,
    "fn_IL": SpanNaturalFrequency.fn_IL.__doc__,
    "fn_CF": SpanNaturalFrequency.fn_CF.__doc__,
}


def test_no_fundamental_frequency_doc_cites_sec_6_8():
    # The module doc may say what Sec. 6.8 is, once, to explain why it is not used.
    note = "Sec. 6.8 covers higher order modes"
    assert snf.__doc__.count(note) == 1
    for name, doc in DOCS.items():
        assert not re.search(r"6\.8", doc.replace(note, "")), name


def test_each_frequency_doc_cites_sec_6_7_2():
    for name, doc in DOCS.items():
        assert "6.7.2" in doc, name


def test_module_doc_cites_added_mass_clause_and_ld_limit():
    doc = snf.__doc__
    assert "6.9.1" in doc
    assert "6.7.1" in doc and "140" in doc


def test_frequency_docs_distinguish_the_approximation_from_the_reference():
    for name, doc in DOCS.items():
        assert "complete form" not in doc.lower(), name
        assert "approximation" in doc.lower(), name
    assert "assumed" in snf.__doc__
    assert "√(1 + Se/Pcr + Ce × (δ/D)²)" in snf.__doc__
    assert "PET Eq. 4.18" in SpanNaturalFrequency._fn.__doc__


def test_pinned_span_with_both_tension_and_sag_adds_under_one_root():
    # EI = 180109768.777 N m², m_e = 587.579928 kg/m, Pcr = 711044.867 N,
    # f0 = 0.34788238 Hz. At Se/Pcr = 0.25 and sag/D = 1: IL (Ce = 0) is
    # f0*sqrt(1.25), CF (Ce = 0.8) is f0*sqrt(2.05), Ce = 0.4 gives
    # f0*sqrt(1.65). A product would give CF = f0*sqrt(1.25*1.8) = 0.52182357.
    calc = SpanNaturalFrequency(PipeSpanInput(
        od_m=0.5, wt_m=0.02, span_length_m=np.int32(50), seabed_gap_m=0.4,
        sag_m=0.5, effective_axial_force_N=177761.21666,
    ))
    assert calc.fn_IL() == pytest.approx(0.38894433, abs=5e-9)
    assert calc.fn_CF() == pytest.approx(0.49809177, abs=5e-9)
    assert calc._fn(np.int32(0)) == pytest.approx(0.38894433, abs=5e-9)
    assert calc._fn(0.4) == pytest.approx(0.44686301, abs=5e-9)


@pytest.mark.parametrize("value", [
    True, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True), np.nan, np.inf, None,
    datetime.date(2020, 1, 1), datetime.time(), datetime.datetime(2020, 1, 1),
    datetime.timedelta(days=1),
    np.datetime64("2020-01-01"), np.timedelta64(1, "D"), 1j, np.complex64(1j),
    "", "bad", [], {}, np.array([np.nan, np.nan]),
])
def test_frequency_rejects_invalid_scalars(value):
    pipe = PipeSpanInput(od_m=0.5, wt_m=0.02, span_length_m=50)
    with pytest.raises(ValueError, match="ce"):
        SpanNaturalFrequency(pipe)._fn(value)
    for name in ("span_length_m", "sag_m", "effective_axial_force_N"):
        with pytest.raises(ValueError, match=name):
            SpanNaturalFrequency(replace(pipe, **{name: value}))


def _pack_frequency_line():
    from pathlib import Path

    pack = Path(snf.__file__).parents[1] / "docs" / "agent-pack.md"
    lines = [line for line in pack.read_text(encoding="utf-8").splitlines()
             if line.startswith("- DNV-RP-F105 (edition unresolved), natural frequency")]
    assert len(lines) == 1
    return lines[0]


def test_knowledge_pack_cites_sec_6_7_2_for_the_frequency():
    line = _pack_frequency_line()
    assert "frequency cites 6.7.2 (assumed)" in line
    assert "cites 6.8" not in line


def test_knowledge_pack_frequency_anchors_land_on_the_definitions():
    import inspect

    line = _pack_frequency_line()
    src = inspect.getsource(snf).splitlines()
    path = "span_natural_frequency.py"
    spans = [tuple(map(int, m)) for m in re.findall(path + r":L(\d+)-L(\d+)", line)]
    assert len(spans) == 2
    (ca_a, ca_b), (fn_a, fn_b) = spans
    ca = "\n".join(src[ca_a - 1:ca_b])
    assert "Sec. 6.9.1" in ca and "def _added_mass_coefficient" in ca
    assert ca.rstrip().endswith("return 0.68 + 1.6 / (1.0 + 5.0 * max(0.0, e_over_D))")
    fn = "\n".join(src[fn_a - 1:fn_b])
    assert src[fn_a - 1].strip().startswith("def _fn(")
    assert src[fn_b - 1].strip() == "return base_freq * math.sqrt(stiffness_ratio + ce * sag_ratio**2)"
    assert "6.7.2" in fn
