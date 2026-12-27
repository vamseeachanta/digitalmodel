"""Case file names are refused when Windows would not keep them as files (#8550 read).

The after-merge read of #8550 found that a pipe id such as ``NUL.pipe`` passed
the preflight: the case file ``NUL.pipe-onsoy_soft_clay-empty.yml`` names the
NUL device on Windows, because a reserved device name stays reserved when an
extension follows it. These tests pin the check on the complete file name and
the refusal of Windows' reserved file-name characters, before any file is written.
"""

import datetime as dt
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pipe_soil_inputs import (
    PipeSoilInputError,
    pipe_soil_case_matrix,
    write_case_specs,
)

W = {"empty": 500.0}  # illustrative weight, not a design value


def _pipe(pid):
    return {"id": pid, "outer_diameter_m": 0.27305, "submerged_weight_n_per_m": dict(W)}


def _matrix(pid):
    return pipe_soil_case_matrix([_pipe(pid)], seabed_ids=("onsoy_soft_clay",),
                                 load_cases=("empty",))


DEVICES = ["NUL", "nul", "CON", "con", "PRN", "AUX", "COM1", "com9", "LPT1", "lpt9",
           "COM\u00b9", "LPT\u00b3", "CONIN$", "conout$", "NUL "]


@pytest.mark.parametrize("device", DEVICES)
def test_matrix_refuses_a_pipe_id_that_makes_a_device_file_name(device):
    # "NUL.pipe" -> "NUL.pipe-onsoy_soft_clay-empty.yml": the part before the
    # first dot is NUL, so Windows opens the NUL device.
    with pytest.raises(PipeSoilInputError, match="Windows device name"):
        _matrix(f"{device}.pipe")


@pytest.mark.parametrize("cid", [d.strip() for d in DEVICES]
                         + ["NUL.pipe-onsoy_soft_clay-empty", "Com1.x", "NUL .pipe"])
def test_writer_refuses_a_device_file_name_before_writing(tmp_path, cid):
    out = tmp_path / "out"
    with pytest.raises(PipeSoilInputError, match="Windows device name"):
        write_case_specs([{"case_id": "ok-case"}, {"case_id": cid}], out)
    assert not out.exists()


@pytest.mark.parametrize("ch", list('<>:"|?*'))
def test_reserved_characters_are_refused_before_writing(tmp_path, ch):
    out = tmp_path / "out"
    with pytest.raises(PipeSoilInputError, match="plain file name"):
        _matrix(f"p{ch}1")
    with pytest.raises(PipeSoilInputError, match="plain file name"):
        write_case_specs([{"case_id": "ok-case"}, {"case_id": f"c{ch}1"}], out)
    assert not out.exists()


@pytest.mark.parametrize("pid", ["NUL", "COM1", "NULL", "CONSOLE", "COM0x", "LPT10",
                                 "pipe.NUL", "my-con", "COM", "AUXILIARY.pipe", "p-NUL"])
def test_names_that_only_contain_a_device_name_are_kept(tmp_path, pid):
    (case,) = _matrix(pid)
    (path,) = write_case_specs([case], tmp_path)
    assert path.name == f"{pid}-onsoy_soft_clay-empty.yml"
    assert path.is_file()


def test_device_name_in_a_later_part_of_the_case_id_is_kept(tmp_path):
    # Only the part before the first dot of the whole file name is a device name.
    (case,) = pipe_soil_case_matrix([{**_pipe("p"), "submerged_weight_n_per_m": {"NUL": 1.0}}],
                                    seabed_ids=("onsoy_soft_clay",), load_cases=("NUL",))
    assert case["case_id"] == "p-onsoy_soft_clay-NUL"
    (path,) = write_case_specs([case], tmp_path)
    assert path.is_file()


@pytest.mark.parametrize("cid", [math.nan, None, np.int64(1), np.timedelta64(1, "s"), True,
                                 np.bool_(True), dt.datetime(2026, 1, 1), dt.timedelta(1),
                                 1 + 2j, b"NUL", np.ma.masked, ""])
def test_writer_refuses_a_case_id_that_is_not_text_before_writing(tmp_path, cid):
    out = tmp_path / "out"
    with pytest.raises(PipeSoilInputError):
        write_case_specs([{"case_id": "ok-case"}, {"case_id": cid}], out)
    assert not out.exists()


def test_numpy_text_case_id_is_checked_like_text(tmp_path):
    with pytest.raises(PipeSoilInputError, match="Windows device name"):
        write_case_specs([{"case_id": np.str_("nul.pipe")}], tmp_path / "out")


def test_writer_checks_every_case_serialises_before_writing(tmp_path):
    # NumPy text is not plain YAML; the writer refuses it before the folder exists.
    out = tmp_path / "out"
    with pytest.raises(PipeSoilInputError, match="cannot be written as YAML"):
        write_case_specs([{"case_id": "ok-case"}, {"case_id": np.str_("p-1")}], out)
    assert not out.exists()
