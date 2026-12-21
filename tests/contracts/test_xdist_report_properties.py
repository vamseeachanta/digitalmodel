"""Recorded properties must survive pytest-xdist's report transport (#5108).

execnet serialises only built-in types. One numpy.float64 passed to
``record_property`` stopped the whole ``-n 4`` run with an INTERNALERROR.
"""
import importlib.util
from pathlib import Path

import execnet
import numpy as np
import pytest

_spec = importlib.util.spec_from_file_location(
    "tests_root_conftest", Path(__file__).resolve().parents[1] / "conftest.py")
_conftest = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_conftest)


def test_numpy_scalar_alone_cannot_be_sent():
    with pytest.raises(execnet.DumpError):
        execnet.dumps(np.float64(1.5))


@pytest.mark.parametrize("value, expected", [
    (np.float64(13917.25), 13917.25),
    (np.int64(512), 512),
    (np.bool_(True), True),
])
def test_numpy_scalar_becomes_the_python_number(value, expected):
    plain = _conftest.plain_property_value(value)
    assert plain == expected and type(plain) is type(expected)
    execnet.dumps(plain)


@pytest.mark.parametrize("value", [1.5, 7, "text", '{"a": 1}', None])
def test_builtin_values_are_unchanged(value):
    assert _conftest.plain_property_value(value) is value

