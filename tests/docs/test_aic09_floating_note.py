"""Offline checks for the AIC-09 floating data centre note (#5855, PR #5874)."""

import math
import re
from pathlib import Path

import numpy as np
import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-09-floating-offshore-data-centres"
GPM_PER_M3H = 1 / 0.227124707  # US gallons per minute in one m3/h
US_GAL_M3 = 0.003785411784
RHO_CP = 1025 * 3990  # assumed seawater rho (kg/m3) x cp (J/kg K)

# A signed decimal: a sign directly before the digits is kept, so "-3.34" reads as -3.34,
# while the "-" of a range such as "10-12" (a word character before it) is not a sign.
NUMBER = r"(?<![\w.])([-+\u2212]?(?:\d{1,3}(?:,\d{3})+|\d+)(?:\.\d+)?)(?![\w.])"
ROLE = re.compile(r"estimate|expected|limit|example", re.I)
FLOW_ROLE = re.compile(r"full-load|estimate|typical", re.I)
# A clause ends at "." or ";" followed by a capital, so "U.S. gallons" and "0.28 m3/s" stay whole.
CLAUSE_END = re.compile(r"(?<=[a-z0-9\]\)][.;])\s+(?=[A-Z])")
NEGATION = re.compile(r"\b(?:not|never|no longer|neither|nor|un\w+)\b", re.I)
BASE_LOAD = "Base Load not Subject to Additional Study"
# Money amounts are kept out of public files (repository AGENTS.md, "Repo rules", last bullet).
PRICE = re.compile(
    r"(?:\bUSD|US\$|\$|\bNOK|\bEUR|\bGBP|\u20ac|\u00a3)\s?\d|\bM/MW\b|\bM per MW\b|\bper (?:serving )?MW-year\b"
)

# The distributed-backup recommendation of FM DS 5-32, pinned from subject to section.
FIRE_EXCLUSION = (
    "Processing rooms with battery units in the racks (distributed backup): FM Data Sheet 5-32 "
    "(January 2026, interim revision July 2026) excludes clean-agent and hybrid (water and inert gas) "
    "systems there, section 2.4.3.6.4.1 (p. 22)."
)
FIRE_SPECIFIED = (
    "For the same rooms the sheet specifies quick-response sprinklers (section 2.4.3.6.2.1), "
    "or FM Approved automatic water mist approved for HC-2 occupancies (section 2.4.3.6.3.1), "
    "and a vertical barrier after every third rack: solid sheet metal of at least 20 gauge (0.9 mm) "
    "covering the rack side (sections 2.4.3.6.1.1.1 to 2.4.3.6.1.1.3 and the figure) [F60]."
)


def to_number(text):
    return float(text.replace(",", "").replace("\u2212", "-"))


def numbers_before(text, unit):
    """Every signed decimal number written directly before ``unit`` in ``text``.

    Thousands separators are accepted; "nan", "inf" and empty text give none.
    """
    pattern = NUMBER + r"\s*" + re.escape(unit)
    return [to_number(m.group(1)) for m in re.finditer(pattern, text or "")]


def written_as(value, text, unit, places=2):
    """True when ``value``, rounded to ``places``, is written before ``unit``."""
    value = float(value)
    if not math.isfinite(value):
        return False
    return any(
        abs(n - round(value, places)) < 0.5 * 10**-places
        for n in numbers_before(text, unit)
    )


def heat_pairs(text):
    """Each ``<Q> MW at ... <dT> K`` written in ``text``, as (Q, dT) pairs."""
    pattern = NUMBER + r"\s*MW at [^,;]*?" + NUMBER + r"\s*K\b"
    return [
        (to_number(m.group(1)), to_number(m.group(2)))
        for m in re.finditer(pattern, text or "")
    ]


def temperature_roles(text):
    """Each ``<F> F`` in ``text``, with or without a ``(<K> K)`` note, as (role, F, K or None).

    The role is the last role word before the number on its line; None when there is none.
    """
    found = []
    for line in (text or "").splitlines():
        for m in re.finditer(NUMBER + r"\s*F\b(?:\s*\(" + NUMBER + r"\s*K\))?", line):
            words = [w.lower() for w in ROLE.findall(line[: m.start()])]
            kelvin = to_number(m.group(2)) if m.group(2) else None
            found.append((words[-1] if words else None, to_number(m.group(1)), kelvin))
    return found


def flow_roles(text):
    """Each ``<Q> m3/h`` in ``text`` with the last flow role word before it in its clause."""
    found = []
    for line in (text or "").splitlines():
        for clause in CLAUSE_END.split(line):
            for m in re.finditer(NUMBER + r"\s*m3/h", clause):
                words = [w.lower() for w in FLOW_ROLE.findall(clause[: m.start()])]
                found.append((words[-1] if words else None, to_number(m.group(1))))
    return found


def stockton_flows():
    """The three Stockton flows in m3/h, each computed from its own source value."""
    return {
        "full-load": round(7e6 / (RHO_CP * 2.2) * 3600),  # C01, 7 MW at 2.2 K
        "estimate": round(
            6.5e6 * US_GAL_M3 / 86_400 * 3600
        ),  # F64, 6.5 million gal/day
        "typical": round(4500 / GPM_PER_M3H),  # F58, 4,500 gpm
    }


def check_flow_roles(text, required):
    """Every m3/h figure in ``text`` carries a role and the flow computed for that role."""
    expected = stockton_flows()
    found = flow_roles(text)
    for role, flow in found:
        assert role in expected and flow == expected[role], (role, flow, text)
    assert {r for r, _ in found} >= set(required), (found, text)


def check_degrees(text, required=()):
    """Estimates are 4 F, limits 20 F and examples lie between; kelvin notes match."""
    found = temperature_roles(text)
    for role, deg_f, kelvin in found:
        if role == "example":
            assert 4 < deg_f <= 20, (role, deg_f)
        else:
            assert role in ("estimate", "expected", "limit"), (role, deg_f, text)
            assert deg_f == (20 if role == "limit" else 4), (role, deg_f)
        assert kelvin is None or kelvin == round(deg_f * 5 / 9, 1), (deg_f, kelvin)
    roles = {"estimate" if r == "expected" else r for r, _, _ in found}
    assert roles >= set(required), (found, text)


def check_affirmative(text, phrase):
    """Every ``phrase`` in ``text`` is stated, not negated, in the words just before it."""
    assert phrase in (text or ""), phrase
    for part in text.split(phrase)[:-1]:
        lead = CLAUSE_END.split(part)[-1].rsplit(",", 1)[-1].rsplit(":", 1)[-1]
        assert NEGATION.search(lead) is None, lead


def check_no_prices(raw):
    """No money amount or unit price in the public files; source URLs are only pointers."""
    for name, text in raw.items():
        lines = [ln for ln in text.splitlines() if not ln.strip().startswith("url:")]
        hits = [ln.strip()[:80] for ln in lines if PRICE.search(ln)]
        assert not hits, (name, hits)


def load(markdown, records_text, sources_text):
    sources = yaml.safe_load(sources_text)
    records = yaml.safe_load(records_text)
    projects = {p["id"]: p for p in records["records"]["projects"]}
    computed = {c["id"]: c for c in records["records"]["computed"]}
    return sources, projects, computed, markdown


def raw_texts():
    return {
        "md": (DOC_DIR / f"{STEM}.md").read_text("utf-8"),
        "records": (DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"),
        "sources": (DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8"),
    }


@pytest.fixture(scope="module")
def note():
    raw = raw_texts()
    return load(raw["md"], raw["records"], raw["sources"])


def section(markdown, start, end):
    return markdown.split(start)[1].split(end)[0]


def check_stockton_heat(markdown, computed):
    """Each heat result matches its own rise, and the estimated flow is right in both files."""
    flow_m3s = 6.5e6 * US_GAL_M3 / 86_400
    cooling = section(markdown, "**Seawater cooling.**", "**Fire.**")
    for text in (cooling, computed["C01"].get("check")):
        assert text, "C01 check missing"
        pairs = heat_pairs(text)
        assert sorted(dt for _, dt in pairs) == [2.2, 2.222], pairs
        for heat, dt in pairs:
            assert heat == round(flow_m3s * RHO_CP * dt / 1e6, 2), (heat, dt)
        estimate = text.split("6.5 million")[1].split("[F64]")[0]
        assert numbers_before(estimate, "m3/h") == [round(flow_m3s * 3600)], estimate
        assert numbers_before(estimate, "gpm") == [round(6.5e6 / 1440)], estimate
        assert numbers_before(estimate, "m3/s") in ([], [round(flow_m3s, 5)]), estimate


def cfd_nautilus(markdown):
    cfd = section(markdown, "## CFD cross-references", "## Continual improvement")
    return next(
        line for line in cfd.splitlines() if line.strip().startswith("- Nautilus:")
    )


def check_temperature_roles(markdown, projects, computed, sources=None):
    """Every Fahrenheit figure, with or without kelvin, is 4 F as estimate and 20 F as limit."""
    check_degrees(markdown)
    for text in (projects["P01"].get("cooling"), *computed["C01"].values()):
        check_degrees(str(text))
    if sources is not None:
        for s in sources["sources"]:
            check_degrees(s.get("note"))
    check_degrees(
        section(markdown, "**Nautilus Stockton", "**Keppel"), {"estimate", "limit"}
    )
    check_degrees(projects["P01"].get("cooling"), {"estimate", "limit"})
    check_degrees(computed["C01"].get("check"), {"estimate", "limit"})
    check_degrees(cfd_nautilus(markdown), {"estimate", "limit"})


def check_stockton_flows(markdown, computed):
    """Full-load, estimated and typical flows each carry their own value, wherever written."""
    cooling = section(markdown, "**Seawater cooling.**", "- Computed for 50 MW")
    check_flow_roles(cooling, {"full-load", "estimate", "typical"})
    check_flow_roles(cfd_nautilus(markdown), {"full-load", "estimate"})
    check_flow_roles(computed["C01"].get("check"), {"estimate", "typical"})
    assert numbers_before(computed["C01"].get("result"), "m3/h") == [
        stockton_flows()["full-load"]
    ]


def check_c05(computed):
    result = computed["C05"].get("result")
    expected = {
        "SHI hull plan": 50_000 / (190 * 60),
        "Keppel sea space": 19_200 / 7_580,
        "Keppel hull plan": 19_200 / (np.int32(101) * np.int32(57)),
        "Keppel press figure": 25_000 / 7_580,
    }
    assert expected["Keppel hull plan"] == pytest.approx(3.33507, abs=5e-6)
    written = numbers_before(result, "kW/m2")
    assert len(written) == len(expected), written
    for (label, value), shown in zip(expected.items(), written):
        assert shown == round(float(value), 2), (label, shown, value)
    uplift = (25_000 / 7_580) / (19_200 / 7_580) - 1
    assert written_as(100 * uplift, result, "percent", places=1)


def check_fire(markdown, sources):
    fire = section(markdown, "**Fire.**", "**FPSO")
    assert "approved water mist or clean agent" not in fire
    distributed = next(line for line in fire.splitlines() if "in the racks" in line)
    assert distributed.strip().removeprefix("- ").startswith(FIRE_EXCLUSION), (
        distributed
    )
    assert FIRE_SPECIFIED in distributed, distributed
    assert (
        re.search(r"\b(recommends|permits|allows|uses)\s+clean[- ]agent", distributed)
        is None
    )
    # FM names no metal for the rack barrier; steel may appear only as a design choice.
    for sentence in re.split(r"(?<=[.\]])\s+(?=[A-Z])", markdown + str(sources)):
        if re.search(r"\bsteel\b", sentence, re.I) and "rack" in sentence:
            assert "design choice" in sentence, sentence
    # HKA (April 2024) predates the July 2026 revision; its mist exclusion is historical only.
    assert "F63" not in distributed or (
        "predates" in distributed and "historical" in distributed
    )
    f60 = {s["id"]: s for s in sources["sources"]}["F60"]["note"]
    assert (
        "it excludes clean-agent and hybrid (water and inert gas) systems (2.4.3.6.4.1)"
        in f60
    )
    assert "20 gauge (0.9 mm)" in f60 and "no particular metal" in f60


def check_texas(markdown, projects, sources):
    by_id = {s["id"]: s for s in sources["sources"]}
    f52 = by_id["F52"]["note"]
    for condition in (
        "section 9.6",
        "Base Load not Subject to Additional Study",
        "eligibility verification",
    ):
        assert condition in f52, condition
    assert "service delivery points" in by_id["F65"]["note"]
    texas = section(markdown, "- Texas grid queue and pause:", "**Korean designs")
    check_affirmative(f52, BASE_LOAD)
    for text in (texas, projects["P09"].get("grid_context") or ""):
        check_affirmative(text, BASE_LOAD)
        assert "points of interconnection or service delivery points" in text
    assert "common service delivery point" in texas


def test_number_helpers_handle_unusual_inputs():
    assert numbers_before("2,801 m3/h and 12,332.5 gpm", "gpm") == [12332.5]
    assert numbers_before("nan MW, inf MW and MW", "MW") == []
    assert numbers_before("", "MW") == [] and numbers_before(None, "MW") == []
    assert numbers_before("-3.34 kW/m2 and \u22122.5 kW/m2", "kW/m2") == [-3.34, -2.5]
    assert numbers_before("10-12 MW", "MW") == [12]
    assert not written_as(float("nan"), "nan MW", "MW")
    assert written_as(np.int32(7), "7 MW", "MW", places=0)
    assert written_as(np.float64(2.56231), "about 2.56 MW", "MW")
    assert not written_as(2.56231, "about 99.99 MW", "MW")
    assert not written_as(3.34, "-3.34 kW/m2", "kW/m2")


def test_pair_helpers_handle_unusual_inputs():
    assert heat_pairs(None) == [] and heat_pairs("nan MW at 2.2 K") == []
    assert heat_pairs(
        "2.56 MW at a 2.2 K rise, or 2.59 MW at the exact 4 x 5/9 = 2.222 K"
    ) == [
        (2.56, 2.2),
        (2.59, 2.222),
    ]
    assert heat_pairs("-2.56 MW at 2.2 K") == [(-2.56, 2.2)]
    assert temperature_roles(None) == [] and temperature_roles("4 F (2.2 K)") == [
        (None, 4, 2.2)
    ]
    assert temperature_roles("the limit is 20 F (11.1 K)") == [("limit", 20, 11.1)]
    assert temperature_roles("the limit is 4 F [F64]") == [("limit", 4, None)]
    assert temperature_roles("4 F64 and 4 Fahrenheit") == []
    assert temperature_roles("nan F and inf F") == []
    with pytest.raises(AssertionError):
        check_degrees("the limit is 4 F")
    with pytest.raises(AssertionError):
        check_degrees("a 5 F rise")  # no role
    check_degrees("For example, a 5 F rise", {"example"})
    assert flow_roles(None) == [] and flow_roles("nan m3/h") == []
    assert flow_roles(
        "about 6.5 million U.S. gallons a day as the project estimate, or 1,025 m3/h"
    ) == [("estimate", 1025)]
    assert flow_roles("A full-load case. The estimate is 1,025 m3/h") == [
        ("estimate", 1025)
    ]
    assert flow_roles("A full-load case of 2,801 m3/h. Then 1,025 m3/h") == [
        ("full-load", 2801),
        (None, 1025),
    ]
    assert stockton_flows() == {"full-load": 2801, "estimate": 1025, "typical": 1022}
    assert all(isinstance(v, int) for v in stockton_flows().values())
    with pytest.raises(AssertionError):
        check_flow_roles("the project estimate is 2,801 m3/h", {"estimate"})
    with pytest.raises(AssertionError):
        check_flow_roles("1,025 m3/h", ())  # no role


def test_negation_and_price_helpers_handle_unusual_inputs():
    check_affirmative(
        "loads that are classed Base Load not Subject to Additional Study", BASE_LOAD
    )
    for negated in (
        "are not classed",
        "are no longer classed",
        "are unclassed as",
        "were never classed",
    ):
        with pytest.raises(AssertionError):
            check_affirmative(f"loads that {negated} {BASE_LOAD}", BASE_LOAD)
    with pytest.raises(AssertionError):
        check_affirmative(None, BASE_LOAD)
    # A negation in an earlier clause does not count against this one.
    check_affirmative(f"It did not pause. Loads are classed {BASE_LOAD}", BASE_LOAD)
    for priced in (
        "for USD 1 M",
        "at US$9m",
        "price $9m",
        "9.99 M/MW",
        "NOK 1 million",
        "EUR 3 M",
        "\u20ac5",
    ):
        with pytest.raises(AssertionError):
            check_no_prices({"md": priced})
    check_no_prices(
        {
            "md": "44.4 percent below asking; 3.85 times EBITDA; 6.5 million US gal/day; 7 MW"
        }
    )
    check_no_prices({"sources": "  url: https://example.org/sale-at-45m/"})


def test_missing_or_nan_record_fields_fail_cleanly(note):
    sources, projects, computed, markdown = note
    no_check = {
        **computed,
        "C01": {k: v for k, v in computed["C01"].items() if k != "check"},
    }
    with pytest.raises(AssertionError):
        check_stockton_heat(markdown, no_check)
    nan_c05 = {**computed, "C05": {**computed["C05"], "result": "nan kW/m2"}}
    with pytest.raises(AssertionError):
        check_c05(nan_c05)
    with pytest.raises(AssertionError):
        check_c05({**computed, "C05": {"id": "C05"}})


# Edits the second reader showed passing the round 3 tests, plus two for round 4's fixes.
# Each must now be rejected by the named check.
MUTANTS = {
    "fire exclusion negated": (
        "md",
        "July 2026) excludes clean-agent",
        "July 2026) no longer excludes clean-agent",
        "fire",
    ),
    "C01 heat results exchanged": (
        "records",
        "= 2.56 MW at 2.2 K, or 2.59 MW at approximately 2.222 K (20/9 K exactly)",
        "= 2.59 MW at 2.2 K, or 2.56 MW at approximately 2.222 K (20/9 K exactly)",
        "heat",
    ),
    "C01 estimated flow changed": (
        "records",
        "= 1,025 m3/h, at up to 4 F",
        "= 9,999 m3/h, at up to 4 F",
        "heat",
    ),
    "estimate and limit exchanged": (
        "md",
        "4 F (2.2 K) above the intake|20 F (11.1 K), judged",
        "20 F (11.1 K) above the intake|4 F (2.2 K), judged",
        "roles",
    ),
    "C05 density sign flipped": ("records", "= 3.34 kW/m2", "= -3.34 kW/m2", "c05"),
    "barrier called steel": (
        "md",
        "and a vertical barrier after",
        "and a steel barrier after",
        "fire",
    ),
    "F52 third condition dropped": (
        "sources",
        "are classified as Base Load not Subject to Additional Study in the Batch Zero Process, and ",
        "",
        "texas",
    ),
    "service delivery point dropped": (
        "md",
        "common points of interconnection or service delivery points (Nodal",
        "common points of interconnection (Nodal",
        "texas",
    ),
    # Round 5: the second reader's edits that passed the round 4 tests, and the price rule.
    "CFD flows exchanged": (
        "md",
        "full-load case of 2,801 m3/h|about 1,025 m3/h at up to 4 F",
        "full-load case of 1,025 m3/h|about 2,801 m3/h at up to 4 F",
        "flows",
    ),
    "CFD estimate and limit exchanged, kelvin dropped": (
        "md",
        "about 1,025 m3/h at up to 4 F (2.2 K)|compliance limit is 20 F (11.1 K) over the receiving water [F64];",
        "about 1,025 m3/h at up to 20 F|compliance limit is 4 F over the receiving water [F64];",
        "roles",
    ),
    "C01 limit reversed, kelvin dropped": (
        "records",
        "limit is 20 F (11.1 K)",
        "limit is 4 F",
        "roles",
    ),
    "P09 eligibility negated": (
        "records",
        "and are classed Base Load",
        "and are not classed Base Load",
        "texas",
    ),
    "sale price republished": (
        "md",
        "sold in December 2026 ",
        "sold in December 2026 for USD 99 M ",
        "prices",
    ),
}


def run_check(name, sources, projects, computed, markdown):
    {
        "fire": lambda: check_fire(markdown, sources),
        "heat": lambda: check_stockton_heat(markdown, computed),
        "roles": lambda: check_temperature_roles(markdown, projects, computed, sources),
        "flows": lambda: check_stockton_flows(markdown, computed),
        "prices": lambda: check_no_prices(
            raw_texts_from(markdown, projects, computed, sources)
        ),
        "c05": lambda: check_c05(computed),
        "texas": lambda: check_texas(markdown, projects, sources),
    }[name]()


def raw_texts_from(markdown, projects, computed, sources):
    return {
        "md": markdown,
        "records": yaml.safe_dump([projects, computed]),
        "sources": yaml.safe_dump(sources),
    }


@pytest.mark.parametrize("label", sorted(MUTANTS))
def test_review_mutations_are_rejected(label):
    target, old, new, check = MUTANTS[label]
    raw = raw_texts()
    text = raw[target]
    for before, after in zip(old.split("|"), new.split("|")):
        assert text.count(before) == 1, (label, before)
        text = text.replace(before, after)
    raw[target] = text
    mutated = load(raw["md"], raw["records"], raw["sources"])
    run_check(check, *load(*raw_texts().values()))  # the real files pass
    with pytest.raises(AssertionError):
        run_check(check, *mutated)


def test_every_cited_source_resolves_and_is_used(note):
    sources, projects, computed, markdown = note
    ids = [s["id"] for s in sources["sources"]]
    assert len(ids) == len(set(ids))
    text = markdown + yaml.safe_dump([projects, computed])
    cited = set(re.findall(r"\bF\d+\b", text))
    assert cited <= set(ids), sorted(cited - set(ids))
    assert set(ids) <= cited, sorted(set(ids) - cited)


def test_c01_is_a_hypothetical_full_load_case(note):
    _, projects, computed, markdown = note
    flow_m3h = 7e6 / (RHO_CP * 2.2) * 3600
    gpm = flow_m3h * GPM_PER_M3H
    assert round(gpm) == 12332
    c01 = computed["C01"]
    assert "hypothetical" in c01["quantity"].lower()
    assert "12,332" in c01["result"]
    assert "matches" not in markdown.split("**Seawater cooling.**")[1][:600]
    # Project estimate: about 6.5 million gal/day and at most 4 F over intake [F64].
    assert round(6.5e6 / 1440) == 4514
    assert "4,514" in c01["check"] and "F64" in c01["check"]


def test_stockton_heat_at_the_estimated_flow_is_computed_independently(note):
    _, projects, computed, markdown = note
    flow_m3s = 6.5e6 * US_GAL_M3 / 86_400
    assert flow_m3s == pytest.approx(0.28478214, rel=1e-7)
    assert flow_m3s * 3600 == pytest.approx(1025.21569, abs=5e-6)
    assert flow_m3s * RHO_CP * 2.2 / 1e6 == pytest.approx(2.562313, abs=5e-7)
    assert flow_m3s * RHO_CP * (4 * 5 / 9) / 1e6 == pytest.approx(2.588195, abs=5e-7)
    check_stockton_heat(markdown, computed)


def test_stockton_estimate_is_kept_apart_from_the_permit_limit(note):
    sources, projects, computed, markdown = note
    by_id = {s["id"]: s for s in sources["sources"]}
    assert (
        "8 Jan 2024" in by_id["F64"]["citation"] and "supersede" in by_id["F64"]["note"]
    )
    assert "F64" in by_id["F59"]["note"]
    stockton = section(markdown, "**Nautilus Stockton", "**Keppel")
    assert "project estimate" in stockton and "F64" in stockton
    assert "EFF-001" in stockton and "INF-001" in stockton and "same day" in stockton
    check_temperature_roles(markdown, projects, computed)
    assert (
        "permitted discharge"
        not in (markdown + str(projects["P01"]) + str(computed["C01"])).lower()
    )
    cfd = section(markdown, "## CFD cross-references", "## Continual improvement")
    assert "project estimate" in cfd and "F64" in cfd


def test_keppel_it_load_uses_the_eia_value(note):
    _, projects, computed, _ = note
    p02 = projects["P02"]
    assert "19.2" in str(p02["it_capacity_mw"]) and "F8" in str(p02["it_capacity_mw"])
    assert "retention pile" in p02["mooring"]
    assert "3.3 kW/m2 of sea space" not in computed["C05"]["result"]


def test_c05_densities_match_independent_arithmetic(note):
    _, _, computed, _ = note
    check_c05(computed)


def test_texas_queue_is_not_attributed_to_data_centres_alone(note):
    _, projects, _, markdown = note
    assert "90 percent of them from data centres" not in markdown
    assert "crypto" in markdown and "75 MW" in markdown
    assert "F51" in str(projects["P09"]) or "F51" in markdown


def test_texas_single_unit_exemption_is_not_claimed(note):
    _, projects, _, markdown = note
    texas = section(markdown, "- Texas grid queue and pause:", "**Korean designs")
    p09 = projects["P09"]["grid_context"]
    for text in (texas, p09):
        assert "Base Load not Subject to Additional Study" in text
        assert "aggregate" in text and "F65" in text
        assert "unproven" in text
        assert "below the 75 MW threshold" not in text and "is below 75 MW" not in text
    assert "not on a single unit" not in markdown
    check_texas(markdown, projects, note[0])
    assert written_as(50 + 25, texas, "MW", places=0) and written_as(
        2 * 50, texas, "MW", places=0
    )


def test_yokohama_ratings_are_recorded(note):
    _, projects, _, markdown = note
    assert "No IT kW, solar kW or battery kWh has been published" not in markdown
    power = projects["P03"]["power"]
    assert "44 kW" in power and "358 kWh" in power and "80 kW" in power


def test_orcadian_events_are_separate(note):
    _, projects, _, markdown = note
    status = projects["P16"]["status"]
    assert "cancelled" not in status.lower()
    assert "F55" in status and "F56" in status
    assert "tenants walking away" not in markdown


def test_orcadian_power_station_rating_is_not_it_capacity(note):
    _, projects, _, markdown = note
    p16 = projects["P16"]
    it, power = str(p16["it_capacity_mw"]), str(p16["power"])
    assert "200 MW offshore power station" in power and "F56" in power
    assert "F56" in it and "not stated" in it
    assert "power station" not in it
    assert "mutual" in p16["status"]
    risk = section(markdown, "- **Risk to value.**", "## Open questions")
    assert "mutual consent" in risk and "Orcadian's partner ended" not in risk


def test_stockton_approval_count(note):
    _, _, _, markdown = note
    assert "Eight agencies gave approvals" not in markdown
    assert "seven" in markdown and "F57" in markdown


def test_fire_note_follows_the_cited_ds_5_32_edition(note):
    sources, _, _, markdown = note
    check_fire(markdown, sources)


def test_fire_claims_outside_the_sources_are_labelled(note):
    sources, _, _, markdown = note
    fire = section(markdown, "**Fire.**", "**FPSO")
    rooms = next(line for line in fire.splitlines() if "Dedicated battery" in line)
    assert "5-28" in rooms and "2.4.3.8.1" in rooms and "F66" in rooms
    assert "engineering judgement" in rooms
    crew = next(line for line in fire.splitlines() if "fire brigade" in line)
    assert "engineering judgement" in crew and "F48" not in crew
    status = {s["id"]: s["status"] for s in sources["sources"]}
    assert status["F48"] == "read" and status["F60"] == "read"
    assert "not read" not in fire


def test_cfd_and_cooling_flows_keep_their_roles(note):
    _, _, computed, markdown = note
    check_stockton_flows(markdown, computed)


def test_public_files_carry_no_prices():
    check_no_prices(raw_texts())
    _, _, computed, markdown = load(*raw_texts().values())
    economic = section(markdown, "### Economic view", "- **Capex.**")
    # Ratios worked from the F2 and F4 amounts, which stay in private working material.
    assert written_as(44.4, economic, "percent", places=1)  # sale below asking
    assert written_as(3.85, economic, "times", places=2)  # sale price / run-rate EBITDA
    assert written_as(36.1, economic, "percent", places=1)  # EBITDA / revenue
    assert written_as(
        np.int32(65) / np.int32(56), computed["C06"]["result"], "times", places=3
    )
