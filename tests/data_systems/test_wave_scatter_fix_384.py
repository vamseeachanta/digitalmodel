"""WA buoy extraction and catalogue regressions for #7526, #7548 and #8907."""

import gzip
import json
import shutil

import pytest

from digitalmodel.data_systems import wave_scatter as ws
from scripts.data import dotwa_wave_hourly, dotwa_waverider_components_hourly


@pytest.fixture(params=[dotwa_wave_hourly, dotwa_waverider_components_hourly])
def extractor(request, tmp_path):
    # Synthetic netCDF with one observation at 00:07 UTC, seven minutes after epoch.
    netcdf = pytest.importorskip("netCDF4")
    source = tmp_path / "buoy.nc"
    with netcdf.Dataset(source, "w") as ds:
        ds.createDimension("TIME", 1)
        for name, value in dict(TIME=7 / 1440, WSSH=2, WPPE=10, WAVE_quality_control=1,
                                SWSSH=1.6, SWPD=270, WWSSH=1.2, WWPD=240).items():
            var = ds.createVariable(name, "f8", ("TIME",))
            var[:] = [value]
            if name in ("SWPD", "WWPD"):
                var.reference_datum = "magnetic north"
    return request.param.main, source


@pytest.mark.parametrize("start,end", [("00:07:00", "02:00:00"), ("00:00:00", "01:00:01"),
                                       ("02:00:00", "01:00:00")])
def test_bad_hours_preserve_output(extractor, tmp_path, start, end):
    main, source = extractor
    out = tmp_path / "out.csv"
    out.write_bytes(b"existing")
    with pytest.raises(SystemExit) as error:
        main([str(out), "--start", f"1950-01-01T{start}Z", "--end", f"1950-01-01T{end}Z", str(source)])
    assert error.value.code == 2
    assert out.read_bytes() == b"existing"


@pytest.mark.parametrize("alias", [False, True])
def test_preserve_any_input(extractor, tmp_path, alias):
    main, source = extractor
    before = source.read_bytes()
    other = tmp_path / "other.nc"
    other.write_bytes(before)
    out = source
    if alias:
        out = tmp_path / "alias.csv"
        out.hardlink_to(source)
    with pytest.raises(SystemExit) as error:
        main([str(out), "--start", "1950-01-01T00:00:00Z", "--end", "1950-01-01T00:00:00Z",
              str(other), str(source)])
    assert error.value.code == 2
    assert source.read_bytes() == before


def test_full_catalogue_rebuild_matches_archive(tmp_path):
    """Rebuild all buoy records from the committed hourly series."""
    rebuilt = ws.write_catalogue(tmp_path).read_bytes()
    records = json.loads(rebuilt)["records"]
    assert len(records) == len({record["id"] for record in records}) == 16
    assert rebuilt == (ws.DEFAULT_CATALOGUE / "data.json").read_bytes()


def test_catalogue_accepts_ndbc_path(tmp_path, monkeypatch):
    # Exercise both call forms without rebuilding every unrelated buoy.
    monkeypatch.setattr(ws, "RECORD_BUILDERS", (ws.build_record, lambda: {"id": "other"}))
    custom = tmp_path / "custom.csv"
    with gzip.open(ws.NDBC_44008_2023, "rt") as source:
        custom.write_text(source.read().replace(",1.5,7.14", ",2.5,7.14", 1))
    for path, by_name in [(custom, True), (ws.NDBC_44008_2023, False)]:
        target = ws.write_catalogue(tmp_path, path=path) if by_name else ws.write_catalogue(tmp_path, path)
        assert json.loads(target.read_text())["records"] == [ws.build_record(path), {"id": "other"}]


@pytest.mark.parametrize("alias", ["direct", "symlink", "hardlink"])
def test_catalogue_preserves_ndbc_input(tmp_path, monkeypatch, alias):
    monkeypatch.setattr(ws, "RECORD_BUILDERS", (ws.build_record,))
    target = tmp_path / "data.json"
    source = target if alias == "direct" else tmp_path / "input.csv"
    before = gzip.decompress(ws.NDBC_44008_2023.read_bytes())
    source.write_bytes(before)
    if alias == "hardlink":
        target.hardlink_to(source)
    elif alias == "symlink":
        target.symlink_to(source)
    with pytest.raises(ValueError, match="input"):
        ws.write_catalogue(tmp_path, path=source)
    assert source.read_bytes() == before
    assert target.samefile(source)


@pytest.mark.parametrize("pair,parts,maximum", [
    ("5.16,11.76", "5,263,1.27,226", "5.16 m"), (",", ",,,", "not established"),
])
def test_exmouth_maximum_uses_only_pairs(tmp_path, pair, parts, maximum):
    total, components = tmp_path / "total.csv", tmp_path / "parts.csv"
    total.write_text(f"time_utc,hs_m,tp_s\n2008-02-19T12:00:00Z,{pair}\n2008-02-19T13:00:00Z,5.66,\n")
    header = ws.DOTWA_EXMOUTH_COMPONENTS.read_text().splitlines()[0]
    components.write_text(f"{header}\n2008-02-19T12:00:00Z,{parts}\n2008-02-19T13:00:00Z,,,,\n")
    row = ws.build_dotwa_exmouth_record(total, components)
    assert maximum in row["not_established"][1]
    assert "5.66" not in row["not_established"][1]


def test_sparse_exmouth_hours(tmp_path):
    paths = []
    for source in (ws.DOTWA_EXMOUTH, ws.DOTWA_EXMOUTH_COMPONENTS):
        header, first, _, third = source.read_text().splitlines()[:4]
        paths.append(tmp_path / source.name)
        paths[-1].write_text(f"{header}\n{first}\n{third}\n")
    row = ws.build_dotwa_exmouth_record(*paths)
    table = row["component_direction"]
    assert (table["valid_hours"], table["missing_hours"]) == (2, 1)
    ws._check_components(row)


@pytest.mark.parametrize("change", ["hours", "edges", "centres", "width"])
def test_reject_inconsistent_components(tmp_path, change):
    for name in ("schema.json", "sources.yml"):
        shutil.copy(ws.DEFAULT_CATALOGUE / name, tmp_path)
    data = json.loads((ws.DEFAULT_CATALOGUE / "data.json").read_text())
    row = next(r for r in data["records"] if r["id"] == "dotwa-exmouth-2006-2009")
    table = row["component_direction"]
    if change == "hours":
        table["swell_counts"][2][9] -= 500
        table["wind_sea_counts"][1][8] -= 500
        table["valid_hours"] -= 500
        table["missing_hours"] += 500
    elif change == "edges":
        table["hs_edges_m"][2] = 0.5
    elif change == "centres":
        table["sector_centres_deg"] = [0] * 12
    else:
        table["sector_width_deg"] = 15
    (tmp_path / "data.json").write_text(json.dumps(data))
    with pytest.raises(ws.CatalogueValidationError, match="component direction"):
        ws.load_wave_scatter(tmp_path)
