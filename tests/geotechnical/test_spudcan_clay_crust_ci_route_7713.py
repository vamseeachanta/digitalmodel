"""CI selection for the stiff-over-soft clay sources (#7713).

``spudcan_clay_crust_cases`` reads ``data/spudcan_clay_crust/sources.yml``;
a change to that file must select the domain that runs its tests.
"""
import importlib.util
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
READER_TESTS = (
    "tests/geotechnical/test_spudcan_clay_crust_7713.py",
    "tests/geotechnical/test_spudcan_clay_crust_published_7713.py",
    "tests/geotechnical/test_spudcan_clay_crust_gradient_7713.py",
)


def _domains_of(path, monkeypatch):
    spec = importlib.util.spec_from_file_location(
        "detect_touched_domains", ROOT / "scripts/ci/detect_touched_domains.py")
    detector = importlib.util.module_from_spec(spec)
    monkeypatch.setitem(sys.modules, spec.name, detector)
    spec.loader.exec_module(detector)
    domains = detector.parse_domains(ROOT / "tests/DOMAINS.md")
    routes = detector.load_src_routes()
    return {d.name for d in detector.touched_domains([path], domains, src_routes=routes)}


def test_sources_select_the_domain_of_their_reader_tests(monkeypatch):
    reader_domains = set.union(*(_domains_of(t, monkeypatch) for t in READER_TESTS))
    assert reader_domains == {"specialized"}
    assert (ROOT / "data/spudcan_clay_crust/sources.yml").is_file()
    assert _domains_of("data/spudcan_clay_crust/sources.yml", monkeypatch) >= reader_domains
