"""Restoring precedence through actual DAT parsing and G0 validation."""
import numpy as np
import pytest

from digitalmodel.hydrodynamics.aqwa.aqwa_dat_files import AqwaDATFiles
from tests.hydrodynamics.aqwa.test_audit_workflow import SyntheticLIS, case


class PrecedenceLIS(SyntheticLIS):
    def __init__(self, restoring):
        self.restoring = restoring

    def parse_lis_file(self, path):
        result = super().parse_lis_file(path)
        result["frequencies"] = np.array([1e-6, 0.5, 10.])
        result["structure"] = np.int32(2)
        return result

    def matrix(self, value):
        result = super().matrix(value)
        result["frequencies"] = np.array([1e-6, 0.5, 10.])
        return result

    def extract_restoring_coefficients(self, path):
        return {"diagonal": self.restoring}


def row(i, value, card="LSTF"):
    return f"    AB{card}     {i:5}" + "".join(
        f"{value if i == j else 0:>10}" for j in range(1, 7))


BASE = "\n".join(row(i, i * 100) for i in range(1, 7))
ELEMENTS = "    02    ELM1\n      ITNK\n END\n          ELM2 hull\n END\n          FINI\n"
WAVES = "          WFS1\n      GMXX\n END\n    07    WFS2\n"
TOTAL = {"C33": 300., "C44": 380., "C55": 500.}


def run_case(tmp_path, lis_diagonal):
    module, dataset, config = case(tmp_path)
    module.lis_parser = PrecedenceLIS(lis_diagonal)
    dat = dataset["manifest"][0]["dat"]
    with dat.open("a") as stream:
        stream.write("\n" + ELEMENTS + WAVES + BASE + "\n")
        stream.write("  * DECK 2\n  !   GMYY\n    / " + row(4, -100, "ASTF")[6:])
        stream.write("\n END" + row(4, "-2D1", "ASTF")[4:])
    return module._process_case(dataset, config)["records"][0]


def test_restoring_prioritizes_lis_values(tmp_path):
    lis = {"C33": 1111., "C44": 2222., "C55": 3333.}
    record = run_case(tmp_path, lis)
    assert record["inspection"].restoring == TOTAL
    assert record["restoring"] == pytest.approx(lis)


def test_restoring_falls_back_to_dat_when_lis_missing(tmp_path):
    record = run_case(tmp_path, {})
    assert record["restoring"] == pytest.approx(TOTAL)


@pytest.mark.parametrize("change", [
    ("ELM2 hull", "ELM2 hull\n  / DECK 7\n    02ITNK\n      FINI"),
    ("ELM2 hull", "ELM3"), (" END\n07    FINI", " END07GMYY        10"),
    ("WFS2", "WFS2\n      GMXX"), ("WFS2", "WFS3"),
    (row(5, 500), ""), ("       300", "       NaN"), ("       100", "       1j "),
    ("       600", "       BAD"), (row(4, 400), row(4, 400) + "\n" + row(4, 400)),
    ("WFS2", "WFS2\n07    FINI"), ("       200", "     1D999"),
    (" END\n07    FINI", ""), (" END\n07    FINI", " END\n      GMYY"),
])
def test_uncertain_dat_requires_totals(tmp_path, change):
    module, dataset, config = case(tmp_path)
    module.lis_parser = PrecedenceLIS({})
    dat = dataset["manifest"][0]["dat"]
    prefix = dat.read_text() + "\nDECK 5\n" + "1 " * 36 + "\n"
    records = ELEMENTS + WAVES + BASE + "\n END\n07    FINI"
    assert change[0] in records
    dat.write_text(prefix + records.replace(*change))
    with pytest.raises(ValueError, match="Missing required hydrostatic coefficient C33"):
        module._process_case(dataset, config)
    config["hydrostatics"]["restoring"] = TOTAL
    assert module._process_case(dataset, config)["records"][0]["restoring"] == TOTAL


def test_blank_column_and_invalid_structure(tmp_path):
    path = tmp_path / "input.dat"
    path.write_text("DECK 5\n" + "1 " * 36 + "\n" + ELEMENTS + WAVES + "\n".join(
        line[:30] + " " * 10 + line[40:] for line in BASE.splitlines()) + "\n END")
    parser = AqwaDATFiles()
    assert parser.inspect_dat_file(path).restoring == {}
    assert parser.inspect_dat_file(path, deck7_structure=2).restoring == {}
    for invalid in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1),
                    np.datetime64("NaT"), 1j, "2", 0, 51, 1.5):
        with pytest.raises((TypeError, ValueError)):
            parser.inspect_dat_file(path, deck7_structure=invalid)
        with pytest.raises((TypeError, ValueError, OSError)):
            parser.inspect_dat_file(invalid)
