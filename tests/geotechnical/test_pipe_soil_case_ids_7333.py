"""Case ids are unique plain file names; inputs outside the domain are refused (#7333 read).

The after-merge read of #7333 found that two pipes with the same id, a repeated
load case or a path-like id made ``write_case_specs`` overwrite a spec or write
outside the target folder. These tests pin the fix and the input domain of
``pipe_soil_case_matrix`` and ``write_case_specs``.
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

# API 5L nominal outside diameters 10-3/4 in and 16 in: 10.75 x 25.4 = 273.05 mm,
# 16 x 25.4 = 406.4 mm. The weight is illustrative, not a design value.
W = {"empty": 500.0}
SEABED = ("onsoy_soft_clay",)


def _pipe(pid="p", od=0.27305, weights=None):
    return {"id": pid, "outer_diameter_m": od,
            "submerged_weight_n_per_m": dict(W) if weights is None else weights}


def _matrix(pipes, seabeds=SEABED, loads=("empty",), **kw):
    return pipe_soil_case_matrix(pipes, seabed_ids=seabeds, load_cases=loads, **kw)


# -- CHANGES 1: duplicates -------------------------------------------------

def test_duplicate_pipe_ids_are_refused():
    with pytest.raises(PipeSoilInputError, match="duplicate pipe id 'p'"):
        _matrix([_pipe(), _pipe(od=0.4064)])


def test_duplicate_load_cases_are_refused():
    with pytest.raises(PipeSoilInputError, match="duplicate load case 'empty'"):
        _matrix([_pipe()], loads=("empty", "empty"))


def test_duplicate_seabed_ids_are_refused():
    with pytest.raises(PipeSoilInputError, match="duplicate seabed id 'onsoy_soft_clay'"):
        _matrix([_pipe()], seabeds=("onsoy_soft_clay", "onsoy_soft_clay"))


def test_ids_that_join_to_the_same_case_id_are_refused():
    # "x-onsoy_soft_clay" + gom + "L"  and  "x" + onsoy + "gom_generic_nc_clay-L"
    # both give "x-onsoy_soft_clay-gom_generic_nc_clay-L".
    weights = {"L": 1.0, "gom_generic_nc_clay-L": 1.0}
    pipes = [_pipe("x-onsoy_soft_clay", weights=weights), _pipe("x", weights=weights)]
    with pytest.raises(PipeSoilInputError, match="duplicate case id"):
        _matrix(pipes, seabeds=("onsoy_soft_clay", "gom_generic_nc_clay"),
                loads=tuple(weights))


# -- CHANGES 1: path-like ids ----------------------------------------------

@pytest.mark.parametrize("pid", ["../esc", "a/b", "a\\b", "..", "a..b", ".", "",
                                 " p", "p ", "p\n", "p\x00"])
def test_path_like_or_malformed_pipe_ids_are_refused(pid):
    with pytest.raises(PipeSoilInputError, match="pipe id"):
        _matrix([_pipe(pid)])


@pytest.mark.parametrize("lc", ["../esc", "a/b", "a\\b", "..", ""])
def test_path_like_load_cases_are_refused(lc):
    with pytest.raises(PipeSoilInputError, match="load case"):
        _matrix([_pipe(weights={lc: 500.0})], loads=(lc,))


def test_load_cases_as_one_string_are_refused():
    with pytest.raises(PipeSoilInputError, match="load_cases"):
        _matrix([_pipe()], loads="empty")


# -- write_case_specs --------------------------------------------------------

def test_write_refuses_a_repeated_case_id_before_writing(tmp_path):
    case = _matrix([_pipe()])[0]
    other = {**case, "geometry": {**case["geometry"], "outer_diameter_m": 0.4064}}
    out = tmp_path / "out"
    with pytest.raises(PipeSoilInputError, match="duplicate case id"):
        write_case_specs([case, other], out)
    assert not out.exists() or not any(out.iterdir())


def test_write_refuses_ids_that_differ_only_in_letter_case(tmp_path):
    # On a case-insensitive file system "P-..." and "p-..." are the same file.
    a = _matrix([_pipe("p")])[0]
    b = _matrix([_pipe("P")])[0]
    with pytest.raises(PipeSoilInputError, match="duplicate case id"):
        write_case_specs([a, b], tmp_path)
    assert not any(tmp_path.iterdir())


@pytest.mark.parametrize("cid", ["../esc", "a/b", "a\\b", "..", "", None, 3, True])
def test_write_refuses_a_path_like_or_missing_case_id(tmp_path, cid):
    case = {**_matrix([_pipe()])[0], "case_id": cid}
    out = tmp_path / "out"
    with pytest.raises(PipeSoilInputError, match="case id"):
        write_case_specs([case], out)
    assert not (tmp_path / "esc.yml").exists()


@pytest.mark.parametrize("case", [None, [], "x", {"geometry": {}}])
def test_write_refuses_a_case_that_is_not_a_case_mapping(tmp_path, case):
    with pytest.raises(PipeSoilInputError):
        write_case_specs([case], tmp_path)


@pytest.mark.parametrize("directory", [None, True, 3, ""])
def test_write_refuses_a_bad_directory(directory):
    with pytest.raises(PipeSoilInputError, match="directory"):
        write_case_specs([], directory)


def test_write_unique_cases_still_writes_one_file_each(tmp_path):
    cases = _matrix([_pipe("a"), _pipe("b", od=0.4064)])
    paths = write_case_specs(cases, tmp_path)
    assert [p.name for p in paths] == ["a-onsoy_soft_clay-empty.yml",
                                       "b-onsoy_soft_clay-empty.yml"]
    assert len(list(tmp_path.iterdir())) == 2


# -- input domain (digitalmodel.common.validate) ----------------------------

BAD_SCALARS = [
    True, np.bool_(True), math.nan, math.inf, None, 0.0, -1.0, 1 + 0j, "0.3",
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), dt.timedelta(seconds=1),
    dt.datetime(2026, 1, 1), np.ma.masked, np.float64("nan"),
]


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_bad_outer_diameter_is_refused(bad):
    with pytest.raises(PipeSoilInputError, match="outer_diameter_m"):
        _matrix([_pipe(od=bad)])


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_bad_weight_is_refused(bad):
    with pytest.raises(PipeSoilInputError, match="submerged_weight_n_per_m"):
        _matrix([_pipe(weights={"empty": bad})])


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_bad_lay_tension_is_refused(bad):
    if bad is None:
        pytest.skip("None means the optional lay tension is not given")
    with pytest.raises(PipeSoilInputError, match="lay_tension_n"):
        _matrix([{**_pipe(), "lay_tension_n": bad}])


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_bad_water_unit_weight_is_refused(bad):
    if bad is None:
        pytest.skip("None means no water unit weight, so no embedment")
    with pytest.raises(PipeSoilInputError, match="water_unit_weight_kn_m3"):
        _matrix([_pipe()], water_unit_weight_kn_m3=bad, water_unit_weight_source="x")


def test_numpy_integer_and_float_inputs_are_accepted():
    cases = _matrix([_pipe(od=np.float64(0.27305), weights={"empty": np.int64(500)})])
    assert cases[0]["geometry"]["outer_diameter_m"] == 0.27305
    assert cases[0]["load_case"]["submerged_weight_n_per_m"] == 500.0
    assert type(cases[0]["load_case"]["submerged_weight_n_per_m"]) is float


def test_numpy_integer_water_unit_weight_gives_the_float_result():
    a = _matrix([_pipe()], water_unit_weight_kn_m3=10, water_unit_weight_source="x")
    b = _matrix([_pipe()], water_unit_weight_kn_m3=np.int64(10),
                water_unit_weight_source="x")
    assert a == b


def test_a_fully_missing_column_is_refused():
    pipes = [{"id": "a", "submerged_weight_n_per_m": dict(W)},
             {"id": "b", "submerged_weight_n_per_m": dict(W)}]
    with pytest.raises(PipeSoilInputError, match="outer_diameter_m"):
        _matrix(pipes)
    with pytest.raises(PipeSoilInputError, match="submerged_weight_n_per_m"):
        _matrix([{"id": "a", "outer_diameter_m": 0.27305}])


@pytest.mark.parametrize("pipes", [None, "p", {"id": "p"}, [None], [["p"]], [3]], ids=repr)
def test_pipes_that_are_not_mappings_are_refused(pipes):
    with pytest.raises(PipeSoilInputError, match="pipe"):
        _matrix(pipes)


@pytest.mark.parametrize("weights", [[500.0], "500", 500.0], ids=repr)
def test_weights_that_are_not_a_mapping_are_refused(weights):
    with pytest.raises(PipeSoilInputError, match="submerged_weight_n_per_m"):
        _matrix([_pipe(weights=weights)])


@pytest.mark.parametrize("pid", [None, 3, True, np.bool_(True), b"p", ["p"]], ids=repr)
def test_non_text_pipe_ids_are_refused(pid):
    with pytest.raises(PipeSoilInputError, match="pipe id"):
        _matrix([_pipe(pid)])


@pytest.mark.parametrize("seabeds", ["onsoy_soft_clay", [None], [["x"]], [3]], ids=repr)
def test_bad_seabed_ids_are_refused(seabeds):
    with pytest.raises(PipeSoilInputError, match="seabed"):
        _matrix([_pipe()], seabeds=seabeds)


@pytest.mark.parametrize("loads", [(None,), ([],), (3,), (True,)], ids=repr)
def test_non_text_load_cases_are_refused(loads):
    with pytest.raises(PipeSoilInputError, match="load case"):
        _matrix([_pipe()], loads=loads)


@pytest.mark.parametrize("methods", ["static", [["static"]], [None]], ids=repr)
def test_bad_embedment_methods_are_refused(methods):
    with pytest.raises(PipeSoilInputError, match="embedment_methods"):
        _matrix([_pipe()], embedment_methods=methods)


@pytest.mark.parametrize("inputs", [{}, "x", 3], ids=repr)
def test_inputs_that_are_not_pipe_soil_inputs_are_refused(inputs):
    with pytest.raises(PipeSoilInputError, match="inputs"):
        _matrix([_pipe()], inputs=inputs)


def test_an_empty_pipe_list_still_gives_no_cases():
    assert _matrix([]) == []
