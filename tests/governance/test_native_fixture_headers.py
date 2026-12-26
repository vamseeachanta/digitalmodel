"""Committed native-solver fixtures carry no user, host or licence header text (slice 5 of #2096, C5).

Every file under ``tests/fixtures/solver`` is read as bytes. ASCII and UTF-16LE
text runs are searched for a user home path, a UNC host path, an e-mail address,
a licence key, server or holder field, an environment dump of the user or
machine name and a company-style machine name (letters, a hyphen, letters or
digits ending in a digit). The native header string slot of an ``.owr`` or
``.sim`` file (after ``0xFF 0xFA`` and 13 zero bytes, a ``0x0E`` tag and a 16-bit
little-endian length) must be empty or ``host-removed``; every committed ``.owr``
and ``.sim`` fixture must have that slot, so a new layout fails until it is read.
The slot is assumed to hold the saving machine, user or licence name: the Orcina
documentation for it was not found. Workbooks (``.xlsx``) are unzipped and every member is searched the
same way; their document author fields must be blank, ``(removed)`` or
``openpyxl``, and an OrcaFlex/OrcaWave header line in ``Summary!A2`` may name only
the saving program in its trailing ``by`` field.

Nothing here runs a solver. A hit is fixed by redacting the fixture and listing
the redaction in the PR; see ``c5_present_means`` in
``docs/governance/solver-control-register.yml``.
"""

import io
import re
import zipfile
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = ROOT / "tests" / "fixtures" / "solver"
BINARY = {".owr", ".sim"}
WORKBOOK = {".xlsx"}
IGNORED = {".gitkeep"}  # file names

FORBIDDEN = {
    "windows user path": re.compile(r"[A-Za-z]:[\\/]+(?:Users|Documents and Settings)[\\/]+[^\\/\s]+", re.I),
    "posix home path": re.compile(r"/(?:home|Users)/[A-Za-z0-9._-]+/"),
    "UNC host path": re.compile(r"\\\\[A-Za-z0-9._-]{2,}\\[A-Za-z0-9$._-]+"),
    # Lower-case domain labels of two or more characters and a common top-level domain:
    # random bytes in the binary fixtures form short look-alikes (one letter, '@', one letter, a dot, two letters).
    "e-mail address": re.compile(
        r"[A-Za-z0-9._%+-]{2,}@[a-z0-9-]{2,}(?:\.[a-z0-9-]{2,})*"
        r"\.(?:com|org|net|edu|gov|mil|int|io|co|uk|de|no|nl|fr|au|ca|us|info|biz)\b"
    ),
    "licence field": re.compile(r"licen[cs]e[ _-]?(?:key|server|holder|owner|file|id)\b", re.I),
    "user or machine variable": re.compile(r"\b(?:USERNAME|USERDOMAIN|COMPUTERNAME|HOSTNAME|LOGNAME)\s*=", re.I),
    "machine name": re.compile(r"\b[A-Z]{2,}-[A-Z0-9]{2,}\d\b"),
}
SLOT_OK = {"", "host-removed"}  # the redaction placeholder keeps the slot length (12) and every offset
_SLOT = re.compile(rb"\xff\xfa\x00{13}\x0e(?P<n>[\x00-\xff]{2})")
AUTHOR_OK = {"", "(removed)", "openpyxl"}
# 'OrcaFlex 11.6c: L00_test01.owr (modified 7:45 PM on 9/24/2026 by OrcaFlex 11.6c)'
HEADER = re.compile(r"^Orca(?:Flex|Wave) [^:]+: .+ \(modified .+ by (?P<by>.+)\)$")
PROGRAM = re.compile(r"^Orca(?:Flex|Wave) \d+(?:\.\d+)*[a-z]?$")
_ASCII = re.compile(rb"[\x20-\x7e]{4,}")
_UTF16 = re.compile(rb"(?:[\x20-\x7e]\x00){4,}")


def _require_bytes(data) -> bytes:
    if not isinstance(data, bytes):
        raise TypeError(f"expected bytes, got {type(data).__name__}")
    return data


def _text_runs(data) -> list[str]:
    """Printable ASCII and UTF-16LE runs of four or more characters."""
    data = _require_bytes(data)
    runs = [m.group().decode("ascii") for m in _ASCII.finditer(data)]
    runs += [m.group().decode("utf-16-le") for m in _UTF16.finditer(data)]
    return runs


def _header_slots(data) -> list[str]:
    """Values of the native header string slot; bytes past the end of the data are not read."""
    data = _require_bytes(data)
    slots = []
    for m in _SLOT.finditer(data):
        size = int.from_bytes(m.group("n"), "little")
        slots.append(data[m.end():m.end() + size].decode("latin-1"))
    return slots


def _text_findings(data) -> list[tuple[str, str]]:
    found = [("header string slot", slot) for slot in _header_slots(data) if slot not in SLOT_OK]
    for run in _text_runs(data):
        for label, pattern in FORBIDDEN.items():
            hit = pattern.search(run)
            if hit:
                found.append((label, hit.group()))
    return found


def _core_field(xml: str, tag: str) -> str:
    hit = re.search(rf"<{tag}[^>]*>(.*?)</{tag}>", xml, re.S)
    return hit.group(1).strip() if hit else ""


def _header_by(cell) -> str | None:
    """The trailing 'by' field of a native header line, or None when the cell is not one."""
    if not isinstance(cell, str):
        return None
    hit = HEADER.match(cell.strip())
    return hit.group("by").strip() if hit else None


def _workbook_findings(data) -> list[tuple[str, str]]:
    data = _require_bytes(data)
    found = []
    with zipfile.ZipFile(io.BytesIO(data)) as book:
        for name in book.namelist():
            found += [(f"{name}: {label}", hit) for label, hit in _text_findings(book.read(name))]
        core = book.read("docProps/core.xml").decode("utf-8") if "docProps/core.xml" in book.namelist() else ""
        app = book.read("docProps/app.xml").decode("utf-8") if "docProps/app.xml" in book.namelist() else ""
    for tag in ("dc:creator", "cp:lastModifiedBy"):
        value = _core_field(core, tag)
        if value not in AUTHOR_OK:
            found.append((f"core {tag}", value))
    for tag in ("Company", "Manager"):
        value = _core_field(app, tag)
        if value:
            found.append((f"app {tag}", value))
    import openpyxl

    wb = openpyxl.load_workbook(io.BytesIO(data), read_only=True)
    try:
        if "Summary" in wb.sheetnames:
            by = _header_by(wb["Summary"]["A2"].value)
            if by is not None and not PROGRAM.match(by):
                found.append(("Summary!A2 by field", by))
    finally:
        wb.close()
    return found


def _fixtures() -> list[Path]:
    return sorted(p for p in FIXTURES.iterdir() if p.is_file() and p.name not in IGNORED)


def test_every_fixture_has_a_scanned_type():
    files = _fixtures()
    assert len(files) >= 11, "fixture folder matched too few files"
    unknown = [p.name for p in files if p.suffix not in BINARY | WORKBOOK]
    assert not unknown, f"add a header scan for these fixture types: {unknown}"


@pytest.mark.filterwarnings("ignore:Workbook contains no default style")
@pytest.mark.parametrize("path", _fixtures(), ids=lambda p: p.name)
def test_fixture_carries_no_user_host_or_licence_text(path):
    data = path.read_bytes()
    found = _workbook_findings(data) if path.suffix in WORKBOOK else _text_findings(data)
    assert not found, f"{path.name}: redact before public use: {found}"


@pytest.mark.parametrize("path", [p for p in _fixtures() if p.suffix in BINARY], ids=lambda p: p.name)
def test_native_fixture_has_a_redacted_header_slot(path):
    slots = _header_slots(path.read_bytes())
    assert slots, f"{path.name}: header string slot not found; read the new layout and extend the scan"
    assert set(slots) <= SLOT_OK, f"{path.name}: redact the header string slot with a same-length placeholder"


# --- the scanner itself -------------------------------------------------------------------

# Planted examples are built at run time so the repository's own identifier scan does not flag them.
_BS = chr(92)
_WIN = "C:" + _BS + "Users" + _BS

@pytest.mark.parametrize("text, label", [
    (_WIN + "jdoe" + _BS + "run.owd", "windows user path"),
    ("d:" + "/users/" + "jdoe/model.sim", "windows user path"),
    ("saved from /home/jdoe/work/model.owr", "posix home path"),
    (_BS * 2 + "fileserver01" + _BS + "projects" + _BS + "model.owr", "UNC host path"),
    ("contact jdoe" + "@" + "example.com", "e-mail address"),
    ("License server: 1055@lichost", "licence field"),
    ("licence_holder Some Company", "licence field"),
    ("COMPUTERNAME=WS-1234", "user or machine variable"),
    ("saved on " + "ACME" + "-" + "HOST001", "machine name"),
])
@pytest.mark.parametrize("encoding", ["ascii", "utf-16-le"])
def test_scanner_finds_each_kind_in_ascii_and_utf16(text, label, encoding):
    data = b"\x00\x01\xff" + text.encode(encoding) + b"\x00\xfe"
    assert label in [kind for kind, _ in _text_findings(data)]


# The fixture layout: 0xFF 0xFA, 13 zero bytes, the 0x0E tag, length 12 (0x0C 0x00), the value, 0xFF 0xFE.
def _slot(value: bytes) -> bytes:
    return b"\x00\xff\xfa" + b"\x00" * 13 + b"\x0e" + len(value).to_bytes(2, "little") + value + b"\xff\xfe"


@pytest.mark.parametrize("value", [b"acme" + b"host0001", b"ACME" + b"-" + b"HOST001", b"J Doe", b"x"])
def test_header_slot_value_is_found(value):
    assert ("header string slot", value.decode()) in _text_findings(_slot(value))


@pytest.mark.parametrize("value", [b"host-removed", b""])
def test_redacted_header_slot_passes(value):
    assert _header_slots(_slot(value)) == [value.decode()]
    assert _text_findings(_slot(value)) == []


def test_header_slot_reads_no_bytes_past_the_end():
    data = b"\xff\xfa" + b"\x00" * 13 + b"\x0e\x0c\x00" + b"ab"
    assert _header_slots(data) == ["ab"]
    assert _header_slots(b"\xff\xfa" + b"\x00" * 13 + b"\x0e\x0c") == []


def test_scanner_passes_plain_solver_text():
    data = b"OrcaFlex 11.6c\x00Pontoon morison\x00\x00" + "Hydrostatics".encode("utf-16-le")
    assert _text_findings(data) == []


@pytest.mark.parametrize("bad", [None, _WIN + "x", bytearray(b"x"), memoryview(b"x"), 1, np.int32(1),
                                 float("nan"), np.nan, True, np.bool_(True), 1 + 2j,
                                 np.datetime64("2026-12-25"), np.timedelta64(1, "s")])
def test_scanner_refuses_input_that_is_not_bytes(bad):
    with pytest.raises(TypeError, match="expected bytes"):
        _text_findings(bad)
    with pytest.raises(TypeError, match="expected bytes"):
        _workbook_findings(bad)
    with pytest.raises(TypeError, match="expected bytes"):
        _header_slots(bad)


@pytest.mark.parametrize("cell, by", [
    ("OrcaFlex 11.6c: a.owr (modified 7:45 PM on 9/24/2026 by OrcaFlex 11.6c)", "OrcaFlex 11.6c"),
    ("OrcaWave 11.0: b.owr (modified 1:00 AM on 1/1/2026 by J Doe)", "J Doe"),
    ("Property", None), (None, None), (float("nan"), None), (np.int32(3), None), (True, None),
])
def test_header_by_field(cell, by):
    assert _header_by(cell) == by


@pytest.mark.parametrize("by, ok", [
    ("OrcaFlex 11.6c", True), ("OrcaWave 11.0", True), ("OrcaFlex 11", True),
    ("J Doe", False), ("OrcaFlex 11.6c (jdoe)", False), ("", False),
])
def test_by_field_must_name_the_program(by, ok):
    assert bool(PROGRAM.match(by)) is ok


def _book(creator="openpyxl", a2="Summary", company=""):
    import openpyxl

    wb = openpyxl.Workbook()
    ws = wb.active
    ws.title = "Summary"
    ws["A1"], ws["A2"] = "Summary", a2
    wb.properties.creator = creator
    buf = io.BytesIO()
    wb.save(buf)
    data = buf.getvalue()
    if not company:
        return data
    src, out = zipfile.ZipFile(io.BytesIO(data)), io.BytesIO()
    with zipfile.ZipFile(out, "w") as dst:
        for name in src.namelist():
            body = src.read(name)
            if name == "docProps/app.xml":
                body = body.replace(b"</Properties>", f"<Company>{company}</Company></Properties>".encode())
            dst.writestr(name, body)
    return out.getvalue()


def test_clean_workbook_passes():
    assert _workbook_findings(_book()) == []


@pytest.mark.parametrize("kwargs, label", [
    ({"creator": "J Doe"}, "core dc:creator"),
    ({"a2": "OrcaFlex 11.6c: a.owr (modified 7:45 PM on 9/24/2026 by J Doe)"}, "Summary!A2 by field"),
    ({"company": "Some Company"}, "app Company"),
    ({"a2": "saved from " + _WIN + "jdoe" + _BS + "a.owr"}, "xl/worksheets/sheet1.xml: windows user path"),
])
def test_workbook_author_header_and_text_are_checked(kwargs, label):
    labels = [kind for kind, _ in _workbook_findings(_book(**kwargs))]
    assert label in labels, labels


def test_register_points_at_this_scan():
    import yaml

    register = yaml.safe_load((ROOT / "docs/governance/solver-control-register.yml").read_text(encoding="utf-8"))
    assert Path(__file__).relative_to(ROOT).as_posix() in register["c5_fixture_scan"]
