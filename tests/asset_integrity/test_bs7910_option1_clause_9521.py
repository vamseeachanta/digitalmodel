"""BS 7910:2013 clause numbers for the Option 1 curve and the Lr cut-off (#9521).

Cosham, Macdonald, Hadley and Moore, "ECAs: Lifting the lid of the Black Box",
OMAE2017 (TWI published paper) list "7.3.2 The cut-off value of Lr ...
(Equation 25)" and "7.3.3 Option 1 [the definition of the failure assessment
line] (Equations 26-28)". Option 1 citations must therefore name 7.3.3, and
the Lr_max cut-off keeps 7.3.2.
"""

import datetime
import re
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.asset_integrity.assessment import crack_fad

REPO = Path(__file__).resolve().parents[2]
OPTION1_AT_732 = re.compile(r"7\.3\.2[^.\n]{0,20}Option\s*1|Option\s*1[^.\n]{0,12}7\.3\.2")


def test_module_docstring_cites_7_3_3_for_option1():
    doc = crack_fad.__doc__
    assert not OPTION1_AT_732.search(doc)
    assert re.search(r"7\.3\.3 Option 1", doc)


def test_option1_function_docstring_cites_7_3_3():
    doc = crack_fad.fad_curve_option1.__doc__
    assert not OPTION1_AT_732.search(doc)
    assert "Clause 7.3.3 Option 1" in doc


def test_lr_max_keeps_7_3_2_cutoff_clause():
    assert "7.3.2" in crack_fad.lr_max.__doc__


def test_failure_assessment_vector_names_7_3_3():
    path = REPO / "tests/fixtures/test_vectors/asset_integrity/failure_assessment.yaml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    assert data["option1"]["source_section"].startswith("Clause 7.3.3, Option 1")


def test_agent_pack_names_both_clauses():
    text = (REPO / "src/digitalmodel/asset_integrity/common/docs/agent-pack.md").read_text(
        encoding="utf-8"
    )
    row = next(line for line in text.splitlines() if "BS7910_2013_option_1" in line)
    assert "7.3.3" in row and "7.3.2" in row


# Accepted domain of fad_curve_option1 (unchanged by this fix): lr a finite real
# >= 0; sigma_y_mpa, sigma_u_mpa and e_mpa finite reals > 0 with
# sigma_u_mpa >= sigma_y_mpa; all checked by digitalmodel.common.validate.
GOOD = {"lr": 0.5, "sigma_y_mpa": 450.0, "sigma_u_mpa": 535.0, "e_mpa": 207_000.0}
BAD = [
    True,
    np.bool_(False),
    np.ma.masked,
    float("nan"),
    float("inf"),
    None,
    np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"),
    datetime.date(2026, 1, 1),
    datetime.time(1, 0),
    1 + 0j,
    "0.5",
    "abc",
    -1.0,
]


@pytest.mark.parametrize("name", sorted(GOOD))
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_option1_refuses_bad_inputs(name, bad):
    kwargs = dict(GOOD, **{name: bad})
    with pytest.raises((TypeError, ValueError)):
        crack_fad.fad_curve_option1(**kwargs)


def test_option1_accepts_numpy_integers():
    # sigma_y = 450, sigma_u = 535, E = 207000: mu = min(0.001*207000/450, 0.6)
    # = min(0.46, 0.6) = 0.46. At Lr = 0: f = 1 * (0.3 + 0.7) = 1.
    assert crack_fad.fad_curve_option1(
        np.int64(0), np.int32(450), np.int16(535), np.int64(207_000)
    ) == 1.0
