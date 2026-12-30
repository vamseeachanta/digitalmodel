"""Free-decay case writer for an OpenFAST r-test case (#5780).

The input files below are trimmed to the keys the writer reads or changes,
in the OpenFAST ``<value> <Key> - <description>`` layout.
"""

from __future__ import annotations

import datetime
import math
import sys

import numpy as np
import pytest

from digitalmodel.floating_wind import openfast_decay_deck
from digitalmodel.floating_wind.openfast_decay_deck import (
    DECAY_DOFS,
    read_value,
    set_value,
    write_decay_case,
)

FST = """\
------- OpenFAST INPUT FILE -------------------------------------------
OC4 semi, trimmed for tests
           60   TMax            - Total run time (s)
            1   CompInflow      - Compute inflow wind velocities (switch)
            2   CompAero        - Compute aerodynamic loads (switch)
            1   CompServo       - Compute control and electrical-drive dynamics (switch)
            4   OutFileFmt      - Format for tabular output file (switch): 1 text .out, 4 binary .outb
{seast_line}"OC4_ElastoDyn.dat"    EDFile          - Name of file containing ElastoDyn input parameters (quoted string)
"OC4_HydroDyn.dat"    HydroFile       - Name of file containing hydrodynamic input parameters (quoted string)
{seast_file}"""
ED = """\
True          GenDOF      - Generator DOF (flag)
True          YawDOF      - Yaw DOF (flag)
         12.1   RotSpeed        - Initial or fixed rotor speed (rpm)
            1   PtfmSurge       - Initial or fixed horizontal surge translational displacement of platform (meters)
            0   PtfmSway        - Initial or fixed horizontal sway translational displacement of platform (meters)
            0   PtfmHeave       - Initial or fixed vertical heave translational displacement of platform (meters)
            0   PtfmRoll        - Initial or fixed roll tilt rotational displacement of platform (degrees)
            0   PtfmPitch       - Initial or fixed pitch tilt rotational displacement of platform (degrees)
            0   PtfmYaw         - Initial or fixed yaw rotational displacement of platform (degrees)
"""
HD = """\
            2   WaveMod         - Incident wave kinematics model {0: none=still water}
"../5MW_Baseline/HydroData/marin_semi"    PotFile       - Root name of potential-flow model data (quoted string)
"""
SS = "            2   WaveMod         - Incident wave kinematics model {0: none=still water}\n"


@pytest.fixture
def case(tmp_path):
    def make(seastate=False):
        (tmp_path / "OC4_ElastoDyn.dat").write_text(ED)
        (tmp_path / "OC4_HydroDyn.dat").write_text(HD)
        line = file = ""
        if seastate:
            (tmp_path / "OC4_SeaState.dat").write_text(SS)
            line = "            1   CompSeaSt       - Compute sea state (switch)\n"
            file = '"OC4_SeaState.dat"    SeaStFile       - Name of the SeaState file\n'
        fst = tmp_path / "OC4.fst"
        fst.write_text(FST.format(seast_line=line, seast_file=file))
        return fst
    return make


def test_pitch_decay_case_pre_seastate(case, tmp_path):
    fst = case()
    originals = {p.name: p.read_text() for p in tmp_path.iterdir()}
    out = write_decay_case(fst, "pitch", 8, tmax_s=600, wamit_root=tmp_path / "wamit" / "oc4")
    assert out == tmp_path / "OC4_decay_pitch.fst"
    text = out.read_text()
    assert read_value(text, "TMax") == "600.0"
    assert [read_value(text, k) for k in ("CompInflow", "CompAero", "CompServo")] == ["0"] * 3
    assert read_value(text, "EDFile") == "OC4_decay_pitch_ElastoDyn.dat"
    ed = (tmp_path / read_value(text, "EDFile")).read_text()
    assert {d: read_value(ed, k) for d, k in DECAY_DOFS.items()} == {
        "surge": "0", "sway": "0", "heave": "0", "roll": "0", "pitch": "8.0", "yaw": "0"}
    assert read_value(ed, "RotSpeed") == "0"
    hd = (tmp_path / read_value(text, "HydroFile")).read_text()
    assert read_value(hd, "WaveMod") == "0"
    assert read_value(hd, "PotFile") == (tmp_path / "wamit" / "oc4").resolve().as_posix()
    assert "Root name of potential-flow" in hd  # description kept
    for name, body in originals.items():  # originals untouched
        assert (tmp_path / name).read_text() == body


def test_seastate_carries_wavemod_and_potfile_kept(case, tmp_path):
    fst = case(seastate=True)
    out = write_decay_case(fst, np.str_("heave"), np.int32(-3), tmax_s=np.float64(300))
    text = out.read_text()
    ss = (tmp_path / read_value(text, "SeaStFile")).read_text()
    assert read_value(ss, "WaveMod") == "0"
    hd = (tmp_path / read_value(text, "HydroFile")).read_text()
    assert read_value(hd, "WaveMod") == "2"  # pre-4.0 key, unused by HydroDyn here
    assert read_value(hd, "PotFile") == "../5MW_Baseline/HydroData/marin_semi"
    ed = (tmp_path / read_value(text, "EDFile")).read_text()
    assert read_value(ed, "PtfmHeave") == "-3.0" and read_value(ed, "PtfmSurge") == "0"


@pytest.mark.parametrize("dof", sorted(DECAY_DOFS))
def test_decay_case_locks_rotor_and_nacelle_and_writes_text_output(case, tmp_path, dof):
    # The r-test OC4 decks set GenDOF and YawDOF True and OutFileFmt 4 (binary
    # .outb). With ServoDyn off there is no generator torque and no yaw spring,
    # and run_openfast reads only the text .out.
    text = write_decay_case(case(seastate=True), dof, 2.0, tmax_s=60).read_text()
    assert read_value(text, "OutFileFmt") == "1"
    ed = (tmp_path / read_value(text, "EDFile")).read_text()
    assert (read_value(ed, "GenDOF"), read_value(ed, "YawDOF")) == ("False", "False")
    assert read_value((tmp_path / "OC4_ElastoDyn.dat").read_text(), "YawDOF") == "True"


@pytest.mark.parametrize("dof", ["Pitch", "rotor", "", None, 3, True])
def test_unknown_dof_refused(case, dof):
    with pytest.raises(ValueError, match="dof must be one of"):
        write_decay_case(case(), dof, 1.0, tmax_s=60)


@pytest.mark.parametrize("offset", [0, 0.0, -0.0, math.nan, math.inf, -math.inf, np.float32("nan")])
def test_bad_offset_value_refused(case, offset):
    with pytest.raises(ValueError, match="offset"):
        write_decay_case(case(), "surge", offset, tmax_s=60)


@pytest.mark.parametrize("value", [True, np.bool_(True), None, "5", 1 + 2j,
                                   datetime.timedelta(seconds=5), datetime.datetime(2026, 1, 1),
                                   np.ma.masked])
@pytest.mark.parametrize("arg", ["offset", "tmax_s"])
def test_non_real_inputs_refused(case, arg, value):
    kwargs = {"offset": 1.0, "tmax_s": 60.0, arg: value}
    with pytest.raises((TypeError, ValueError)):
        write_decay_case(case(), "surge", kwargs["offset"], tmax_s=kwargs["tmax_s"])


@pytest.mark.parametrize("tmax", [0, -1.0, math.nan, math.inf])
def test_bad_tmax_refused(case, tmax):
    with pytest.raises(ValueError, match="tmax_s"):
        write_decay_case(case(), "surge", 1.0, tmax_s=tmax)


def test_missing_key_and_files_refused(case, tmp_path):
    fst = case()
    (tmp_path / "OC4_HydroDyn.dat").write_text("   2   WaveMod   - x\n")  # no PotFile
    with pytest.raises(ValueError, match="'PotFile' line, found 0"):
        write_decay_case(fst, "surge", 1.0, tmax_s=60, wamit_root="oc4")
    (tmp_path / "OC4_HydroDyn.dat").unlink()
    with pytest.raises(FileNotFoundError, match="HydroFile"):
        write_decay_case(fst, "surge", 1.0, tmax_s=60)
    with pytest.raises(FileNotFoundError):
        write_decay_case(tmp_path / "absent.fst", "surge", 1.0, tmax_s=60)


def test_file_outside_case_folder_refused(case, tmp_path):
    fst = case()
    fst.write_text(fst.read_text().replace('"OC4_ElastoDyn.dat"', '"sub/OC4_ElastoDyn.dat"'))
    (tmp_path / "sub").mkdir()
    (tmp_path / "sub" / "OC4_ElastoDyn.dat").write_text(ED)
    with pytest.raises(ValueError, match="not in the folder"):
        write_decay_case(fst, "surge", 1.0, tmax_s=60)


def test_set_value_needs_exactly_one_line():
    assert set_value("  1  TMaxX - a\n  2  TMax - b\n", "TMax", "9") == "  1  TMaxX - a\n  9  TMax - b\n"
    with pytest.raises(ValueError, match="found 2"):
        set_value("1 TMax\n2 TMax\n", "TMax", "3")
    with pytest.raises(ValueError, match="found 0"):
        read_value("TMax 1\n", "TMax")


@pytest.mark.parametrize("root", ["", ".", "./", "..", np.str_(""), "wamit_dir", "wamit_dir/",
                                  "wamit_dir  "])
def test_folder_as_wamit_root_refused(case, tmp_path, monkeypatch, root):
    # "" and "." resolve to the working directory, which would be written as
    # PotFile; an existing directory is a folder, not a WAMIT root.
    fst = case()
    (tmp_path / "wamit_dir").mkdir()
    monkeypatch.chdir(tmp_path)
    before = sorted(p.name for p in tmp_path.iterdir())
    with pytest.raises(ValueError, match="wamit_root"):
        write_decay_case(fst, "pitch", 1.0, tmax_s=60, wamit_root=root)
    with pytest.raises(ValueError, match="wamit_root"):
        write_decay_case(fst, "pitch", 1.0, tmax_s=60, wamit_root=tmp_path / root)
    assert sorted(p.name for p in tmp_path.iterdir()) == before  # nothing written


@pytest.mark.parametrize("root", [math.nan, 5, np.int64(5), b"oc4"])
def test_non_path_wamit_root_refused(case, root):
    with pytest.raises(TypeError):
        write_decay_case(case(), "pitch", 1.0, tmax_s=60, wamit_root=root)


def test_relative_wamit_root_written_absolute(case, tmp_path, monkeypatch):
    fst = case()
    monkeypatch.chdir(tmp_path)
    out = write_decay_case(fst, "pitch", 1.0, tmax_s=60, wamit_root="wamit/oc4")
    hd = (tmp_path / read_value(out.read_text(), "HydroFile")).read_text()
    assert read_value(hd, "PotFile") == (tmp_path / "wamit" / "oc4").resolve().as_posix()


def test_docstring_gives_seastate_version():
    # SeaState first shipped in OpenFAST v4.0.0 (release notes; FAST_Subs.f90
    # has no CompSeaSt at v3.5.3).
    doc = openfast_decay_deck.__doc__
    assert "(OpenFAST 4.0 and later) SeaState" in doc
    assert "(OpenFAST before 4.0)" in doc
    assert "3.5" not in doc


def test_decay_destinations_cannot_replace_inputs(case, tmp_path):
    fst = case()
    source = tmp_path / "OC4_decay_pitch_HydroDyn.dat"
    (tmp_path / "OC4_HydroDyn.dat").rename(source)
    fst.write_text(fst.read_text().replace("OC4_HydroDyn.dat", source.name))
    original = {p: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(FileExistsError):
        write_decay_case(fst, "pitch", 5, tmax_s=240)
    assert {p: p.read_bytes() for p in tmp_path.iterdir()} == original


MOORING_LINES = (
    "            3   CompMooring     - Compute mooring system (switch)\n"
    '"{name}"    MooringFile     - Name of file containing mooring system input parameters (quoted string)\n'
)


def _add_mooring(fst, name="OC4_MoorDyn.dat", quote='"'):
    fst.write_text(fst.read_text() + MOORING_LINES.replace('"', quote).format(name=name))


@pytest.mark.parametrize("quote, name", [('"', "OC4_MoorDyn.dat"), ("'", "OC4 MoorDyn.dat")])
def test_linked_output_cannot_replace_mooring_input(case, tmp_path, quote, name):
    # OpenFAST NWTC_IO.GetWords accepts either delimiter around a file name.
    fst = case()
    mooring = tmp_path / name
    _add_mooring(fst, mooring.name, quote)
    mooring.write_text("MoorDyn input\n")
    (tmp_path / "OC4_decay_pitch_HydroDyn.dat").symlink_to(mooring)
    original = {p: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(FileExistsError, match="replace an input"):
        write_decay_case(fst, "pitch", 8, tmax_s=600)
    assert {p: p.read_bytes() for p in tmp_path.iterdir()} == original
    assert mooring.read_text() == "MoorDyn input\n"


@pytest.mark.parametrize("output", ["OC4_decay_pitch_HydroDyn.dat", "OC4_decay_pitch.fst",
                                    "OC4_decay_pitch_ElastoDyn.dat"])
@pytest.mark.parametrize("quote", ['"', "'"])
def test_directly_named_output_cannot_replace_input(case, tmp_path, output, quote):
    fst = case()
    _add_mooring(fst, output, quote)
    (tmp_path / output).write_text("MoorDyn input\n")
    original = {p: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(FileExistsError):
        write_decay_case(fst, "pitch", 8, tmax_s=600)
    assert {p: p.read_bytes() for p in tmp_path.iterdir()} == original


def test_read_value_decodes_only_the_enclosing_delimiter():
    assert read_value("""' O''Brien ""data""  ' MooringFile""", "MooringFile") == ' O\'Brien ""data""'
    assert read_value('"OC""4 data " PotFile', "PotFile") == 'OC"4 data'


@pytest.mark.parametrize("reference", ["{name}, MooringFile", "{name},MooringFile,description"])
def test_comma_delimited_mooring_file_preserves_input(case, tmp_path, reference):
    fst = case(seastate=True)
    destination = tmp_path / "OC4_decay_pitch_HydroDyn.dat"
    destination.write_text("MoorDyn input\n")
    line = reference.format(name=destination.name)
    fst.write_text(fst.read_text() + f"3 CompMooring\n{line}\n")
    before = {p: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(FileExistsError, match="replace an input"):
        write_decay_case(fst, "pitch", 8, tmax_s=600)
    assert {p: p.read_bytes() for p in tmp_path.iterdir()} == before


def test_escaped_apostrophe_in_mooring_file_preserves_input(case, tmp_path):
    fst = case(seastate=True).rename(tmp_path / "O'Brien.fst")
    destination = tmp_path / "O'Brien_decay_pitch_HydroDyn.dat"
    _add_mooring(fst, destination.name.replace("'", "''"), "'")
    destination.write_text("MoorDyn input\n")
    before = {p: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(FileExistsError, match="replace an input"):
        write_decay_case(fst, "pitch", 8, tmax_s=600)
    assert {p: p.read_bytes() for p in tmp_path.iterdir()} == before


def test_file_named_by_a_module_input_is_protected(case, tmp_path):
    fst = case()
    (tmp_path / "OC4_ElastoDyn.dat").write_text(
        ED + '"OC4_decay_pitch_HydroDyn.dat"    TwrFile     - Tower file\n')
    (tmp_path / "OC4_decay_pitch_HydroDyn.dat").write_text("tower input\n")
    with pytest.raises(FileExistsError):
        write_decay_case(fst, "pitch", 8, tmax_s=600)
    assert (tmp_path / "OC4_decay_pitch_HydroDyn.dat").read_text() == "tower input\n"


@pytest.mark.parametrize("link", ["symlink_to", "hardlink_to"])
def test_linked_output_preserves_wamit_input_named_by_root(case, tmp_path, link):
    # HydroDyn names a PotFile root. The .hst file is an implicit input.
    fst = case()
    hydro = tmp_path / "OC4_HydroDyn.dat"
    hydro.write_text(set_value(HD, "PotFile", '"OC4"'))
    restoring = tmp_path / "OC4.hst"
    restoring.write_text("3 3 1.0\n")
    getattr(tmp_path / "OC4_decay_pitch_HydroDyn.dat", link)(restoring)
    original = {p: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(FileExistsError):
        write_decay_case(fst, "pitch", 8, tmax_s=600)
    assert {p: p.read_bytes() for p in tmp_path.iterdir()} == original


@pytest.mark.parametrize("potfile, override, component, output", [
    ('"OC4"', None, "OC4.hst", "OC4_decay_pitch_HydroDyn.dat"),
    ('"OC4 "', None, "OC4.hst", "OC4_decay_pitch_HydroDyn.dat"),
    ('"OC4"', "new  ", "new.hst", "OC4_decay_pitch_SeaState.dat"),
    ("'O''Brien'", None, "O'Brien.hst", "OC4_decay_pitch_HydroDyn.dat"),
    ("' O''Brien data  '", "new", " O'Brien data.hst", "OC4_decay_pitch.fst"),
    pytest.param(
        '"first", "OC""4 data  ", "last"', None, 'OC"4 data.3', "OC4_decay_pitch.fst",
        marks=pytest.mark.skipif(sys.platform == "win32", reason='Windows filenames exclude "'),
    ),
    ("'OC4 data.v1'", None, "OC4 data.v1.1", "OC4_decay_pitch.fst"),
    ('"OC4"', "new", "OC4.3", "OC4_decay_pitch_ElastoDyn.dat"),
    ('"OC4"', "new", "new.hst", "OC4_decay_pitch_SeaState.dat"),
    ('"first", "second"', None, "first.12d", "OC4_decay_pitch_HydroDyn.dat"),
    ('"data PotFile root"', None, "data PotFile root.ss", "OC4_decay_pitch.fst"),
])
def test_wamit_symlink_to_ordinary_output_is_protected(
    case, tmp_path, potfile, override, component, output,
):
    fst = case(seastate=output.endswith("SeaState.dat"))
    (tmp_path / "OC4_HydroDyn.dat").write_text(set_value(HD, "PotFile", potfile))
    destination = tmp_path / output
    destination.write_text("3 3 1.0\n")
    (tmp_path / component).symlink_to(destination.name)
    before = {p: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(FileExistsError, match="replace an input"):
        write_decay_case(fst, "pitch", np.int32(8), tmax_s=np.int32(600),
                         wamit_root=tmp_path / override if override else None)
    assert {p: p.read_bytes() for p in tmp_path.iterdir()} == before


@pytest.mark.parametrize("bodies, line, component", [
    (1, '"OC4",PotFile,Root name', "OC4.hst"),
    (2, '2*"OC4" PotFile', "OC4.hst"),
    (2, "2*'O''Brien data  ' PotFile", "O'Brien data.hst"),
    (2, "2*OC4 PotFile", "OC4.hst"),
    (4, '2*"OC4", PotFile.v1, "last" PotFile! roots', "last.3"),
])
def test_potfile_preserves_wamit_input(case, tmp_path, bodies, line, component):
    fst = case(seastate=True)
    (tmp_path / "OC4_HydroDyn.dat").write_text(
        f"1 PotMod\n{bodies} NBody\n2 NBodyMod\n{line}\n")
    destination = tmp_path / "OC4_decay_pitch_HydroDyn.dat"
    destination.write_text("3 3 1.0\n")
    (tmp_path / component).symlink_to(destination.name)
    before = {p: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(FileExistsError, match="replace an input"):
        write_decay_case(fst, "pitch", 8, tmax_s=600)
    assert {p: p.read_bytes() for p in tmp_path.iterdir()} == before


def test_repeated_potfile_is_copied_without_expanding_it(case, tmp_path):
    fst = case(seastate=True)
    hydro = '"other PotFile data" OtherFile\n2*"OC4" PotFile\n'
    (tmp_path / "OC4_HydroDyn.dat").write_text(hydro)
    out = write_decay_case(fst, "pitch", np.int32(8), tmax_s=np.int32(600))
    assert (tmp_path / read_value(out.read_text(), "HydroFile")).read_text() == hydro


@pytest.mark.parametrize("value", ['2*"OC4"', "2*'OC4 data'", "2*OC4"])
def test_replacement_keeps_potfile_repeat_count(case, tmp_path, value):
    fst = case(seastate=True)
    hydro = tmp_path / "OC4_HydroDyn.dat"
    original = f"1 PotMod\n2 NBody\n2 NBodyMod\n  {value}  PotFile - shared root\n"
    hydro.write_text(original)
    replacement = tmp_path / "new root"
    out = write_decay_case(fst, "pitch", np.int32(8), tmax_s=np.int32(600),
                           wamit_root=replacement)
    copied = tmp_path / read_value(out.read_text(), "HydroFile")
    assert copied.read_text() == original.replace(value, f'2*"{replacement.resolve().as_posix()}"')
    assert hydro.read_text() == original


@pytest.mark.parametrize("override", [None, "new"])
def test_description_apostrophe_cannot_hide_potfile(case, tmp_path, override):
    fst = case(seastate=True)
    (tmp_path / "OC4_HydroDyn.dat").write_text(
        "1 PotMod\n1 NBody\n2 NBodyMod\nO'Brien PotFile - Body's WAMIT files\n")
    destination = tmp_path / "OC4_decay_pitch_HydroDyn.dat"
    destination.write_text("3 3 1.0\n")
    (tmp_path / "O'Brien.hst").symlink_to(destination.name)
    before = {p: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(ValueError, match="PotFile"):
        write_decay_case(fst, "pitch", 8, tmax_s=600, wamit_root=override)
    assert {p: p.read_bytes() for p in tmp_path.iterdir()} == before


def test_single_override_cannot_collapse_distinct_potfile_roots(case, tmp_path):
    fst = case(seastate=True)
    (tmp_path / "OC4_HydroDyn.dat").write_text(
        "1 PotMod\n2 NBody\n2 NBodyMod\nfirst,second PotFile\n")
    with pytest.raises(ValueError, match="PotFile"):
        write_decay_case(fst, "pitch", 8, tmax_s=600, wamit_root=tmp_path / "new")
    assert not list(tmp_path.glob("*_decay_*"))


@pytest.mark.parametrize("values", [
    "", '0*"OC4"', '2*', '2*""', '2*"OC4', "first,,last", "sub/OC4", "first PotFile last",
])
def test_malformed_potfile_refused_before_writing(case, tmp_path, values):
    fst = case(seastate=True)
    (tmp_path / "OC4_HydroDyn.dat").write_text(f"{values} PotFile\n")
    with pytest.raises(ValueError, match="PotFile"):
        write_decay_case(fst, "pitch", 8, tmax_s=600)
    assert not list(tmp_path.glob("*_decay_*"))


@pytest.mark.parametrize("root", ['bad"name', "bad\nname", "bad\rname", "   "])
def test_invalid_potfile_text_refused_before_writing(case, tmp_path, root):
    fst = case()
    with pytest.raises(ValueError, match="wamit_root"):
        write_decay_case(fst, "pitch", 8, tmax_s=600, wamit_root=root)
    assert not list(tmp_path.glob("*_decay_*"))


def test_unrelated_mooring_input_still_writes(case, tmp_path):
    fst = case()
    _add_mooring(fst)
    (tmp_path / "OC4_MoorDyn.dat").write_text("MoorDyn input\n")
    out = write_decay_case(fst, "pitch", 8, tmax_s=600)
    assert read_value(out.read_text(), "MooringFile") == "OC4_MoorDyn.dat"
    assert (tmp_path / "OC4_MoorDyn.dat").read_text() == "MoorDyn input\n"
    # A second run may overwrite its own earlier outputs.
    assert write_decay_case(fst, "pitch", 8, tmax_s=600) == out
