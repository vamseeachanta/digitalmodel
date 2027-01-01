"""Exercise the real DAT validators and workflow with synthetic LIS payloads."""
import os
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.aqwa.aqwa_dat_files import AqwaDATFiles
from digitalmodel.hydrodynamics.aqwa.viscous_damping_determination import ViscousDampingDetermination
from digitalmodel.marine_ops.marine_analysis.aqwa_enhanced_parser import AQWAEnhancedParser


class SyntheticLIS:
    def parse_lis_file(self, path):
        return {"frequencies": np.array([0.2, 0.5, 0.8]), "headings": [0.],
                "raos": {d: {"amplitude": np.ones((3, 1)), "unit": u}
                         for d, u in (("heave", "m/m"), ("roll", "rad/m"), ("pitch", "rad/m"))}}

    def matrix(self, value):
        return {"frequencies": np.array([0.2, 0.5, 0.8]), "matrices": np.array([np.eye(6)*value]*3)}

    def extract_damping_matrices(self, path):
        return self.matrix(1e7)

    def extract_added_mass_matrices(self, path):
        return self.matrix(2e8)

    def extract_added_mass_at_infinite_frequency(self, path):
        return {"diagonal": {f"A{k}": 2e8 for k in (33, 44, 55)}}

    def extract_drag_table(self, path):
        return []

    def extract_external_damping(self, path):
        return {}

    def extract_percent_critical_damping(self, path):
        return {}

    def extract_restoring_coefficients(self, path):
        return {"diagonal": {f"C{k}": 2e8 for k in (33, 44, 55)}}


def case(tmp_path, node=98000):
    line = AqwaDATFiles().get_dc_01_body({}, {"data": {"raw": [
        {"structure": 1, "node": node, "X": 0., "Y": 0., "Z": 0.}
    ]}})[0]
    dat, lis = tmp_path / "input.dat", tmp_path / "input.lis"
    dat.write_text("DECK 0\nOPTIONS LDRG\nDECK 1\n" + line)
    lis.write_text("Synthetic fixture; no solver execution")
    dataset = {"id": "case", "manifest": [{"id": "record", "dat": dat, "lis": lis}]}
    config = {"context": {"wave_amplitude": {"value": 1., "unit": "m"}, "cog_element": node},
              "hydrostatics": {"inertia": {f"I{k}": 1e9 for k in (33, 44, 55)}}}
    module = ViscousDampingDetermination()
    module.lis_parser = SyntheticLIS()
    return module, dataset, config


def test_config_inertia_fills_missing_deck4(tmp_path):
    module, dataset, config = case(tmp_path)
    record = module._process_case(dataset, config)["records"][0]
    assert record["inertia"]["I44"] == 1e9
    assert record["critical"]["infinite_frequency"]["roll"]["zeta_at_natural_frequency"] == pytest.approx(0.0102062073)


def test_missing_inertia_raises(tmp_path):
    module, dataset, config = case(tmp_path)
    config["hydrostatics"] = {}
    with pytest.raises(ValueError, match="I33|I44|inertia"):
        module._process_case(dataset, config)


def test_configured_cog_is_passed(tmp_path):
    module, dataset, config = case(tmp_path, node=97000)
    record = module._process_case(dataset, config)["records"][0]
    assert record["inspection"].deck_one.cog_element == 97000


@pytest.mark.parametrize("configured", [False, True])
def test_cog_evidence_distinguishes_configuration_from_default(tmp_path, configured):
    module, dataset, config = case(tmp_path)
    if not configured:
        del config["context"]["cog_element"]
    gate = module._process_case(dataset, config)["records"][0]["qa_gates"]["AQ-01"]
    assert gate["evidence"]["cog_source"] == ("configured" if configured else "default")
    assert gate["checks"]["expected_cog_matches"] is True


def test_lis_pages_and_units():
    path = Path(__file__).resolve().parents[3] / "docs/domains/aqwa/examples/03_dat/001_ship_raos/001_SHIP_RAOS.LIS"
    result = AQWAEnhancedParser().parse_lis_file(str(path))
    assert result["frequencies"].tolist() == [0.1, 0.407, 0.715, 1.022, 1.33, 1.637, 1.945, 2.252]
    assert result["raos"]["heave"]["amplitude"][0, 0] == pytest.approx(0.9973)
    assert result["raos"]["roll"]["unit"] is None
    assert "(RAD/S)" in result["units_rows"][0]


def _synthetic_two_body_lis(path: Path) -> Path:
    """A minimal two-structure AQWA listing with displacement RAO pages.

    Generic values, not taken from any project: 3 frequencies, headings -180
    to 180 deg in 15 deg steps, and a different heave RAO per structure. Rows
    follow the listing layout (period, frequency, direction, then amplitude and
    phase for X, Y, Z, RX, RY, RZ; repeat headings omit period and frequency).
    """
    lines = []
    for sid, heave_scale in ((1, 1.0), (2, 0.5)):
        lines += [
            "1",
            "        H Y D R O D Y N A M I C   P A R A M E T E R S   F O R   "
            f"S T R U C T U R E   {sid}",
            "",
            "                     R.A.O.S-VARIATION WITH WAVE DIRECTION",
            "  PERIOD   FREQ   DIRECTION    X          Y          Z"
            "          RX         RY         RZ",
            "  (SECS)  (RAD/S)  (DEGREES)  AMP PHASE  ...  (DEG/M)",
        ]
        for k, freq in enumerate((0.2, 0.6, 1.0)):
            period = 2.0 * np.pi / freq
            for j, heading in enumerate(range(-180, 181, 15)):
                heave = heave_scale * (1.0 - 0.3 * k) * (1.0 + 0.001 * j)
                values = [0.5, 10.0, 0.4, 20.0, heave, 30.0,
                          1.0, 40.0, 0.8, 50.0, 0.2, 60.0]
                body = " ".join(f"{v:9.4f}" for v in values)
                if j == 0:
                    lines.append(f"{period:8.2f}{freq:8.3f}{heading:11.2f} {body}")
                else:
                    lines.append(f"{'':16s}{heading:11.2f} {body}")
        lines.append("")
    path.write_text("\n".join(lines), encoding="utf-8")
    return path


def _multibody_listings(tmp_path: Path) -> list[Path]:
    fixtures = [_synthetic_two_body_lis(tmp_path / "two_body.LIS")]
    # A project listing kept in the private data repository can be added.
    private = os.environ.get("DM_AQWA_MULTIBODY_LIS", "")
    if private and Path(private).is_file():
        fixtures.append(Path(private))
    return fixtures


def test_multibody_lis_requires_and_honours_structure_selector(tmp_path):
    from digitalmodel.marine_ops.marine_analysis.aqwa_enhanced_parser import AQWAFileError
    for path in _multibody_listings(tmp_path):
        parser = AQWAEnhancedParser()
        with pytest.raises(AQWAFileError, match="structure"):
            parser.parse_lis_file(str(path))
        first = parser.parse_lis_file(str(path), structure=1)
        second = parser.parse_lis_file(str(path), structure=2)
        for sid, payload in ((1, first), (2, second)):
            assert payload["structure"] == sid
            assert payload["headings"].tolist() == list(range(-180, 181, 15))
            assert all(np.isfinite(entry["amplitude"]).all() for entry in payload["raos"].values())
        assert not np.array_equal(first["raos"]["heave"]["amplitude"], second["raos"]["heave"]["amplitude"])
        with pytest.raises(AQWAFileError, match="structure"):
            parser.parse_lis_file(str(path), structure=3)


def test_mixed_drag_members(tmp_path):
    module, dataset, config = case(tmp_path)
    module.lis_parser.extract_drag_table = lambda path: [
        {"structure_id": sid, "centroid": (1, 1, 0), "area": 10, "cd_normal": 1}
        for sid in (1, 2)
    ]
    with pytest.raises(ValueError, match="structure"):
        module._process_case(dataset, config)


def test_duplicate_input_names_before_copy(tmp_path):
    for folder in ("base", "retrofit"):
        (tmp_path / folder).mkdir()
        for ext in ("DAT", "LIS"):
            (tmp_path / folder / f"model.{ext}").write_text(folder)
    cfg = {"id": "pair", "files": ["*/model.*"]}
    with pytest.raises(ValueError, match="duplicate"):
        ViscousDampingDetermination()._prepare_case_dataset(cfg, tmp_path, tmp_path / "out")
    assert not list((tmp_path / "out").rglob("model.*"))


def test_dat_lis_mismatch(tmp_path):
    module, dataset, config = case(tmp_path)
    with dataset["manifest"][0]["dat"].open("a") as stream:
        stream.write("\nDECK 6\n      FREQ    1    3       0.3       0.6       0.9\n")
    with pytest.raises(ValueError, match="Frequency grids"):
        module._process_case(dataset, config)


@pytest.mark.parametrize("lis_structure,error", [(2, "no FDR2 block"), (1, "Frequency grids")])
def test_dat_lis_missing_structure(tmp_path, monkeypatch, lis_structure, error):
    # AQWA 2025 R1, Chapter 10: FDR1 is structure 1's grid; LIS grid is 0.2, 0.5, 0.8.
    module, dataset, config = case(tmp_path)
    parse = module.lis_parser.parse_lis_file
    monkeypatch.setattr(module.lis_parser, "parse_lis_file",
                        lambda path: {**parse(path), "structure": lis_structure})
    with dataset["manifest"][0]["dat"].open("a") as stream:
        stream.write("\nDECK 6\nFDR1\n      FREQ    1    3       0.3       0.6       0.9\n")
    with pytest.raises(ValueError, match=error):
        module._process_case(dataset, config)


@pytest.mark.parametrize("field", ["fluid_density", "wave_amplitude"])
def test_boolean_physical_input(tmp_path, field):
    module, dataset, config = case(tmp_path)
    config["context"][field] = True if field == "fluid_density" else {"value": True, "unit": "m"}
    with pytest.raises(ValueError, match=field.replace("_", " ")):
        module._process_case(dataset, config)


_ALL_CARDS = ("LSTF", "FIAM", "FIDP")
_SPLIT_CARDS = {1: ("FIDP",), 2: ("LSTF",)}


@pytest.mark.parametrize("structure,blocks,identifier", [
    (1, {2: _ALL_CARDS}, ""),
    (1, {1: _ALL_CARDS, 2: _ALL_CARDS}, ""),
    (2, {2: _ALL_CARDS, 1: _ALL_CARDS}, ""),
    (1, _SPLIT_CARDS, "AB"), (1, _SPLIT_CARDS, "01"), (1, _SPLIT_CARDS, "07"),
])
def test_deck7_matches_lis_structure(tmp_path, structure, blocks, identifier):
    module, dataset, config = case(tmp_path)
    parse = module.lis_parser.parse_lis_file
    module.lis_parser.parse_lis_file = lambda path: {**parse(path), "structure": np.int32(structure)}
    module.lis_parser.extract_restoring_coefficients = lambda path: {}
    values = {1: (2e8, 3000, 300), 2: (5e8, 9000, 900)}
    with dataset["manifest"][0]["dat"].open("a") as stream:
        stream.write("\nDECK 6\n")
        for sid in range(1, structure + 1):
            stream.write(f"FDR{sid}\n      FREQ    1    3       0.2       0.5       0.8\nEND\n")
        stream.write("DECK 7\n")
        for sid, cards in blocks.items():
            stream.write(f"    {identifier:2}    WFS{sid}\n")
            coefficients = dict(zip(_ALL_CARDS, values[sid]))
            for card in cards:
                value = coefficients[card]
                for row in range(1, 7):
                    fields = "".join(f"{value if i == row else 0:10.3E}" for i in range(1, 7))
                    end = "END" if identifier and card == cards[-1] and row == 6 else "   "
                    stream.write(f" {end}  {card}{row:10d}{fields}\n")
            if not identifier:
                stream.write("END\n")

    if "LSTF" not in blocks.get(structure, ()):
        with pytest.raises(ValueError, match="C33"):
            module._process_case(dataset, config)
        return
    record = module._process_case(dataset, config)["records"][0]
    stiffness, mass, damping = values[structure]
    assert record["restoring"] == {f"C{k}": stiffness for k in (33, 44, 55)}
    assert record["inspection"].added_mass_matrix.matrix[2, 2] == mass
    assert record["inspection"].drag_matrix.matrix[2, 2] == damping
    roll = record["critical"]["infinite_frequency"]["roll"]
    assert roll["zeta_at_natural_frequency"] == pytest.approx(1e7 / (2 * np.sqrt(1.2e9 * stiffness)))


def test_partial_lstf_does_not_inherit_configured_pitch(tmp_path):
    # AQWA 2025 R1 §11.3.1 resets omitted LSTF rows to zero.
    module, dataset, config = case(tmp_path)
    module.lis_parser.extract_restoring_coefficients = lambda path: {}
    config["hydrostatics"]["restoring"] = {"C55": 2e8}
    with dataset["manifest"][0]["dat"].open("a") as stream:
        stream.write("\nDECK 7\n    AB    WFS1\n")
        for row in (3, 4):
            fields = "".join(f"{2e8 if col == row else 0:10.3E}" for col in range(1, 7))
            stream.write(f"      LSTF{row:10d}{fields}\n")
        stream.write(" END\n")
    with pytest.raises(ValueError, match="pitch restoring"):
        module._process_case(dataset, config)


def test_astf_adds_to_selected_lstf_before_resonance(tmp_path):
    # Aqwa Reference Manual 2025 R1 §11.3.2. The configured value is a total.
    module, dataset, config = case(tmp_path)
    module.lis_parser.extract_restoring_coefficients = lambda path: {}
    config["hydrostatics"]["restoring"] = {"C44": 3e8}
    with dataset["manifest"][0]["dat"].open("a") as stream:
        stream.write("\nDECK 6\nFDR1\n      FREQ    1    3       0.2       0.5       0.8\nEND\n")
        stream.write("DECK 7\n    AB    WFS1\n      ZCGE                 0.0\n      BFEQ              9.81E9\n")
        for card, diagonal in (("LSTF", {3: 2e8, 4: 2e8, 5: 2e8}), ("ASTF", {4: 1e8})):
            for row in range(1, 7):
                fields = "".join(f"{diagonal.get(row, 0) if col == row else 0:10.3E}" for col in range(1, 7))
                stream.write(f"      {card}{row:10d}{fields}\n")
        stream.write("END\n    01    WFS2\n      ASTF         4       0.0       0.0       0.0     9.0E8       0.0       0.0\nEND\n")

    record = module._process_case(dataset, config)["records"][0]
    assert record["inspection"].restoring == {"C33": 2e8, "C44": 3e8, "C55": 2e8}
    assert record["qa_gates"]["AQ-03"]["evidence"]["restoring"]["C44"] == 3e8
    # sqrt(3e8 / 1.2e9) = 0.5 rad/s, B / (2 M omega) = 1e7 / 1.2e9.
    for ratios in record["critical"].values():
        assert ratios["roll"]["natural_frequency_rad_s"] == pytest.approx(0.5)
        assert ratios["roll"]["zeta_at_natural_frequency"] == pytest.approx(1 / 120)


@pytest.mark.parametrize("cards", ["", "      DIRN    1    1       0.0\n", "      CSTR    1\n"])
def test_empty_fdr_requires_database_copy(tmp_path, cards):
    # Aqwa Reference Manual 2025 R1 §§10.7–10.11. Only CPDB imports the grid here.
    module, dataset, config = case(tmp_path)
    parse = module.lis_parser.parse_lis_file
    module.lis_parser.parse_lis_file = lambda path: {**parse(path), "structure": np.int32(2)}
    module.lis_parser.extract_restoring_coefficients = lambda path: {}
    dat = dataset["manifest"][0]["dat"]
    prefix = dat.read_text() + "\nDECK 6\nFDR1\n      FREQ    1    3       0.3       0.6       0.9\nEND\nFDR2\n"
    suffix = "END\nDECK 7\nWFS2\nLSTF 3 0 0 2e8 0 0 0\nLSTF 4 0 0 0 2e8 0 0\nLSTF 5 0 0 0 0 2e8 0\nEND\n"
    dat.write_text(prefix + "      FILE          run.hyd\n      CSTR    1\n      CPDB\n" + suffix)
    assert module._process_case(dataset, config)["records"][0]["qa_gates"]["AQ-02"]["decision"] == "PASS"

    dat.write_text(prefix + cards + suffix)
    with pytest.raises(ValueError, match="FDR2"):
        module._process_case(dataset, config)


_TANK = ("      ITNK          (PERM=1.0,ZTHT=0.0)\n"
         "      TMAT          (DENS=1000,DAMP=0.02)\n      FINI\n")


def _adjusted_case(tmp_path, tank="", gm=""):
    module, dataset, config = case(tmp_path)
    parse = module.lis_parser.parse_lis_file
    module.lis_parser.parse_lis_file = lambda path: {**parse(path), "structure": np.int32(1)}
    module.lis_parser.extract_restoring_coefficients = lambda path: {}
    with dataset["manifest"][0]["dat"].open("a") as stream:
        if tank:
            stream.write("\nDECK 2\n" + tank + "END\n")
        stream.write("\nDECK 6\nFDR1\n      FREQ    1    3       0.2       0.5       0.8\nEND\n")
        stream.write("DECK 7\n    AB    WFS1\n      ZCGE                 0.0\n      BFEQ              9.81E7\n")
        for row in range(1, 7):
            fields = "".join(f"{2e8 if col == row else 0:10.3E}" for col in range(1, 7))
            stream.write(f"      LSTF{row:10d}{fields}\n")
        stream.write(gm or "END\n")
    return module, dataset, config


@pytest.mark.parametrize("tank,gm", [
    ("          ELM1\n" + _TANK, ""),
    ("", "      GMXX          3.05810398\nEND\n"),
    ("", " END01GMYY          3.05810398\n"),
    (_TANK, ""),  # A tank without a structure cannot be ruled out.
    ("", "    *XGMXX          3.05810398\nEND\n"),
], ids=["tank", "gmxx", "gmyy-final", "unknown-tank-owner", "gm-identifier"])
def test_adjusted_stiffness_requires_totals(tmp_path, tank, gm):
    # Aqwa 2025 R1 §§6.14, 11.3.1 and 11.3.4. The solver determines the total.
    module, dataset, config = _adjusted_case(tmp_path, tank, gm)
    totals = {"C33": 2e8, "C44": np.int32(300_000_000), "C55": 2e8}
    config["hydrostatics"]["restoring"] = totals
    record = module._process_case(dataset, config)["records"][0]
    assert record["qa_gates"]["AQ-03"]["evidence"]["restoring"] == totals
    assert record["inspection"].restoring == {}
    for ratios in record["critical"].values():
        assert ratios["roll"]["natural_frequency_rad_s"] == pytest.approx(0.5)
        assert ratios["roll"]["zeta_at_natural_frequency"] == pytest.approx(1 / 120)

    del config["hydrostatics"]["restoring"]
    with pytest.raises(ValueError, match="Missing required hydrostatic coefficient C33"):
        module._process_case(dataset, config)
    module.lis_parser.extract_restoring_coefficients = lambda path: {"diagonal": totals}
    assert module._process_case(dataset, config)["records"][0]["restoring"] == totals


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 3e8 + 0j, "invalid",
])
@pytest.mark.parametrize("source", ["lis", "config"])
def test_invalid_adjusted_stiffness(tmp_path, bad, source):
    module, dataset, config = _adjusted_case(tmp_path, gm="      GMXX          3.05810398\nEND\n")
    totals = {"C33": 2e8, "C44": 3e8, "C55": 2e8}
    config["hydrostatics"]["restoring"] = totals
    if source == "lis":
        module.lis_parser.extract_restoring_coefficients = lambda path: {"diagonal": {"C44": bad}}
    else:
        totals["C44"] = bad
    with pytest.raises((TypeError, ValueError), match="C44"):
        module._process_case(dataset, config)


def test_other_structure_adjustments_do_not_suppress_stiffness(tmp_path):
    module, dataset, config = _adjusted_case(
        tmp_path, tank="    AB    EL10      Other hull\n" + _TANK,
        gm="*     GMXX          3.05810398\nEND\n    01    WF10\n END  GMYY          3.05810398\n",
    )
    record = module._process_case(dataset, config)["records"][0]
    assert record["restoring"] == {"C33": 2e8, "C44": 2e8, "C55": 2e8}
