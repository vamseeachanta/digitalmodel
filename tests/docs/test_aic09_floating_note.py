"""Offline checks for the AIC-09 floating data centre note (#5855, PR #5874).

Each verified statement is pinned word for word, with its numbers computed here from
the cited inputs, at every place it is written. A scan then rejects any temperature,
Stockton flow, Texas condition or sale ratio written outside a pinned statement, so an
edit can neither change a pinned statement nor add a competing one.
"""

import math
import re
import sys
from pathlib import Path

import numpy as np
import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-09-floating-offshore-data-centres"
US_GAL_M3 = 0.003785411784  # 231 cubic inches
GPM_M3H = US_GAL_M3 * 60  # one US gpm in m3/h
RHO, CP = 1025, 3990  # assumed seawater rho (kg/m3) and cp (J/kg K)
RHO_CP = RHO * CP
MGD = 6.5  # F64 project estimate, million US gallons a day

# A signed decimal: a sign directly before the digits is kept, so "-3.34" reads as -3.34,
# while the "-" of a range such as "10-12" (a word character before it) is not a sign.
NUMBER = r"(?<![\w.])([-+\u2212]?(?:\d{1,3}(?:,\d{3})+|\d+)(?:\.\d+)?)(?![\w.])"

# Money amounts stay out of public files (repository AGENTS.md, "Repo rules", last bullet),
# links included.
_SCALE = r"(?:k|m|mn|bn|thousand|million|billion)"
PRICE = re.compile(
    r"(?:\bUSD|US\$|\$|\bNOK|\bEUR|\bGBP|\u20ac|\u00a3)\s*\d"
    r"|\d\s*" + _SCALE + r"?\s*(?:USD|US dollars|dollars|NOK|EUR|euros?|GBP|pounds)\b"
    r"|\bM/MW\b|\bM per MW\b|\bper (?:serving )?MW-year\b"
    r"|[-_/]\d+(?:\.\d+)?" + _SCALE + r"(?=[-_/.]|$)",
    re.I | re.M,
)

# What may appear only inside a pinned statement, per group.
LEFTOVER = {
    "cooling": re.compile(
        r"\d\s*(?:\u00b0|\u00ba|deg(?:rees)?\.?)?\s*F\b|\u2109|\bFahrenheit\b"
        r"|(?:2,801|1,025|1,022)\s*m3/h|\b12,332\b|\b4,514\b|\b2\.5[69] MW"
        # The flow estimate and the assumed water properties, however written.
        r"|million (?:U\.?S\.? )?gal|\bMGD\b|\bgal(?:lons)?(?: a day|/day|/d)\b"
        r"|kg/m3|J/kg|\b(?:rho|cp)\s*=?\s*\d"
        r"|\d\s*K rise \(hypothetical"
    ),
    "texas": re.compile(
        r"eligibility verification|Base Load not Subject|\b90 percent|reaches \d+ MW"
        # The Large Load threshold and the count of resumption conditions.
        r"|MW or more|\bat least [\d,.]+ MW"
        r"|\b(?:one|two|three|four|five|all|both|\d+) conditions\b"
    ),
    "ratios": re.compile(
        r"\b(?:above|below) (?:its |the )?(?:2024 )?asking|times (?:run-rate )?EBITDA"
        r"|EBITDA = |of run-rate revenue|percent (?:of the price )?(?:in )?cash"
        # The financing split and the installed and serving capacities.
        r"|seller (?:financing|debt)|MW serving|serving customers|MW capacity with"
        r"|MW of critical IT installed"
    ),
}


def valid_number(value, places):
    # The note uses at most five decimal places. Reject text and boolean coercions.
    return (
        isinstance(value, (int, float, np.integer, np.floating))
        and not isinstance(value, bool)
        and -sys.float_info.max <= value <= sys.float_info.max
        and type(places) is int
        and 0 <= places <= 5
    )


def fmt(value, places=0):
    """``value`` as written in the note: thousands commas, ``places`` decimals."""
    assert valid_number(value, places), (value, places)
    return f"{float(value):,.{places}f}"


def to_number(text):
    assert isinstance(text, str) and re.fullmatch(NUMBER, text)
    number = float(text.replace(",", "").replace("\u2212", "-"))
    assert math.isfinite(number)
    return number


def numbers_before(text, unit):
    """Every signed decimal number written directly before ``unit`` in ``text``."""
    if not isinstance(text, str) or not isinstance(unit, str) or not unit.strip():
        return []
    pattern = NUMBER + r"\s*" + re.escape(unit) + r"(?![\w/])"
    return [to_number(m.group(1)) for m in re.finditer(pattern, text or "")]


def written_as(value, text, unit, places=2):
    """True when ``value``, rounded to ``places``, is written before ``unit``."""
    if not valid_number(value, places):
        return False
    value = float(value)
    return any(
        abs(n - round(value, places)) < 0.5 * 10**-places
        for n in numbers_before(text, unit)
    )


def kelvin(deg_f):
    """A Fahrenheit difference in kelvin, to one decimal as the note writes it."""
    assert valid_number(deg_f, 1)
    return fmt(float(deg_f) * (5 / 9), 1)


def claims():
    """(group, location, exact text) for every pinned statement.

    A location is ("md", section start, section end) or (file, record id, field).
    """
    dt = 2.2  # K: the project estimate of 4 F (F64), as rounded in C01
    est_f, limit_f, example_f = 4, 20, 5  # F64 estimate, F64 limit, worked example
    assert est_f < example_f <= limit_f
    assert fmt(est_f * 5 / 9, 1) == fmt(dt, 1)
    full_m3s = 7e6 / (RHO_CP * dt)  # C01: 7 MW design load [F1]
    full_m3h, full_gpm = full_m3s * 3600, full_m3s * 3600 / GPM_M3H
    gal_day = MGD * 1e6  # F64: about 6.5 million US gal/day
    est_m3s = gal_day * US_GAL_M3 / 86_400
    over = 100 * (full_gpm / 12_000 - 1)  # F58: about 12,000 gpm from eight pumps
    q_12k = 12_000 * GPM_M3H / 3600 * RHO_CP * dt / 1e6
    q_est, q_exact = (est_m3s * RHO_CP * x / 1e6 for x in (dt, est_f * 5 / 9))
    cooling = [
        ("md", "**Nautilus Stockton", "**Keppel"),
        ("md", "**Seawater cooling.**", "**Fire.**"),
        ("md", "## CFD cross-references", "## Continual improvement"),
    ]
    stockton, sea, cfd = cooling
    pins = [
        (
            stockton,
            f"a project estimate: about {MGD} million U.S. gallons a day, with the "
            f"effluent not expected to rise more than {est_f} F "
            f"({kelvin(est_f)} K) above the intake (p. 2) [F64].",
        ),
        (
            stockton,
            f"The discharge may not exceed the natural receiving water by more "
            f"than {limit_f} F ({kelvin(limit_f)} K), judged on the daily average at EFF-001 "
            "and the receiving water's daily average on the same day at INF-001 "
            "(p. 3, section V.A.5.d) [F64].",
        ),
        (
            stockton,
            "If both reference temperatures coincide and the rise is constant, "
            f"a {example_f} F rise would exceed the estimate but "
            "pass the temperature limit. Neither number establishes actual operation.",
        ),
        (
            sea,
            f"with assumed rho = {fmt(RHO)} kg/m3 and cp = {fmt(CP)} J/kg K, "
            f"removing the 7 MW design load [F1] at a {dt} K rise needs "
            f"{fmt(full_m3h)} m3/h, or {fmt(full_gpm)} U.S. gpm. The {dt} K is the project "
            f"estimate of {est_f} F [F64].",
        ),
        (
            sea,
            f"That is {fmt(over, 1)} percent above the eight pumps' approximate total "
            f"capacity of 12,000 gpm; at 12,000 gpm the same model removes {fmt(q_12k, 2)} "
            "MW [F58].",
        ),
        (
            sea,
            f"The typical raw-water flow is about 4,500 gpm ({fmt(4500 * GPM_M3H)} m3/h) "
            "[F58]. The project estimate in the amended permit notice is about "
            f"{MGD} million U.S. gallons a day, which is {fmt(gal_day / 1440)} gpm or {fmt(est_m3s * 3600)} "
            f"m3/h, at a rise of not more than {est_f} F [F64]. At that flow the heat "
            f"removed is about {fmt(q_est, 2)} MW at a {dt} K rise, or {fmt(q_exact, 2)} MW "
            f"at approximately {fmt(est_f * 5 / 9, 3)} K ({est_f} x 5/9 K exactly).",
        ),
        (
            sea,
            f"the amended notice limits the discharge to {limit_f} F "
            f"({kelvin(limit_f)} K) above the receiving water, compared as same-day daily "
            "averages at EFF-001 and INF-001 [F64].",
        ),
        (
            cfd,
            f"a hypothetical full-load case of {fmt(full_m3h)} m3/h at a {dt} K rise "
            "(computed, C01 in the records file). The project estimate in the amended "
            f"permit notice is about {fmt(est_m3s * 3600)} m3/h at up to {est_f} F "
            f"({kelvin(est_f)} K) over the intake [F64]. Neither is a measured operating "
            f"condition, and the permit's compliance limit is {limit_f} F "
            f"({kelvin(limit_f)} K) over the receiving water [F64];",
        ),
        (
            ("records", "P01", "cooling"),
            "typical raw flow about 4,500 gpm of an "
            "approximate 12,000 gpm total capacity from eight pumps [F58]; project estimate "
            f"in the amended permit notice about {MGD} million US gal/day ({fmt(gal_day / 1440)} "
            f"gpm), effluent not expected to rise more than {est_f} F ({kelvin(est_f)} K) "
            f"over intake [F64]; compliance limit {limit_f} F ({kelvin(limit_f)} K) over the "
            "receiving water, same-day daily averages at EFF-001 and INF-001 [F64]; neither "
            "is measured operation",
        ),
        (
            ("records", "C01", "quantity"),
            f"Water flow to remove 7 MW at {dt} K rise (hypothetical full-load case)",
        ),
        (
            ("records", "C01", "inputs"),
            f"7 MW heat (Nautilus design IT [F1]); {dt} K rise "
            f"(project estimate of {est_f} F over intake; {est_f} F x 5/9 = "
            f"{fmt(est_f * 5 / 9, 3)} K) [F64]; seawater density {RHO} kg/m3 and cp "
            f"{CP} J/kg K (assumed)",
        ),
        (
            ("records", "C01", "result"),
            f"7,000,000 / ({fmt(RHO)} x {fmt(CP)} x {dt}) = "
            f"{fmt(full_m3s, 3)} m3/s = {fmt(full_m3h)} m3/h = {fmt(full_gpm)} US gpm",
        ),
        (
            ("records", "C01", "check"),
            f"{fmt(over, 1)} percent above the approximate "
            "12,000 gpm total capacity of eight pumps; at 12,000 gpm the same model removes "
            f"{fmt(q_12k, 2)} MW [F58]. Typical raw flow about 4,500 gpm = "
            f"{fmt(4500 * GPM_M3H)} m3/h [F58]. Project estimate in the amended permit "
            f"notice {MGD} million US gal/day / 1,440 = {fmt(gal_day / 1440)} gpm; "
            f"{fmt(gal_day)} x "
            f"{US_GAL_M3} / 86,400 = {fmt(est_m3s, 5)} m3/s = {fmt(est_m3s * 3600)} m3/h, at "
            f"up to {est_f} F [F64]. That flow removes {fmt(est_m3s, 5)} x {fmt(RHO)} x "
            f"{fmt(CP)} x "
            f"{dt} / 1,000,000 = {fmt(q_est, 2)} MW at {dt} K, or {fmt(q_exact, 2)} MW at "
            f"approximately {fmt(est_f * 5 / 9, 3)} K ({est_f * 5}/9 K exactly). The permit's "
            f"compliance limit is {limit_f} F ({kelvin(limit_f)} K) over the receiving "
            "water [F64]. Establishes neither the operating outfall nor a pump shortfall "
            "in service.",
        ),
        (
            ("sources", "F64", "note"),
            f"Project description, p. 2, about {MGD} MGD, effluent not expected to rise "
            f"more than {est_f} F above intake. Compliance limit, section V.A.5.d, p. 3, discharge not more than "
            f"{limit_f} F above natural receiving water, compliance by the daily average at "
            "EFF-001 against the same-day daily average at INF-001.",
        ),
    ]
    out = [("cooling", loc, text) for loc, text in pins]

    # Texas: ERCOT counts data centres and crypto mining together [F51]; the 18 Dec
    # notice resumes only loads meeting all three conditions [F52]; the threshold is
    # aggregate site peak demand [F65].
    threshold, unit_it, other = 75, 50, 25
    assert unit_it + other >= threshold and 2 * unit_it >= threshold
    texas = ("md", "- Texas grid queue and pause:", "**Korean designs")
    pins = [
        (
            texas,
            f"ERCOT tracked about 474,000 MW ({fmt(474_000 / 1000)} GW) of large "
            "loads in its interconnection queue in June 2026. About 90 percent of those "
            "projects were data centres and crypto-mining facilities combined; no "
            "data-centre-only share is given [F51]. F31 reports the 90 percent as data "
            "centres alone, which ERCOT's figure does not support.",
        ),
        (
            texas,
            "A Large Load is one or more facilities at a single site with an "
            f"aggregate peak demand of {threshold} MW or more behind one or more "
            "common points of interconnection or service delivery points (Nodal Protocols "
            f"section 2, p. 2-48) [F65]. Either is enough: a site with {threshold} MW behind "
            "a common service delivery point qualifies even when no common point of "
            "interconnection is identified.",
        ),
        (
            texas,
            "On 18 December 2026 ERCOT resumed processing energization requests "
            "only for Large Loads that meet three conditions [F52]: they completed "
            "Planning Guide section 9.6; they passed Batch Zero eligibility verification; "
            "and Batch Zero classed them as Base Load not Subject to Additional Study. A "
            "verified load that still needs additional study does not qualify.",
        ),
        (
            texas,
            f"One {unit_it} MW IT unit with {other} MW of coincident cooling and other "
            f"load reaches {unit_it + other} MW exactly. Two units at full IT load behind a "
            "shared point of interconnection or service delivery point reach "
            f"{2 * unit_it} MW before auxiliaries. That a single unit falls outside the "
            "definition is therefore unproven.",
        ),
        (
            ("records", "P09", "grid_context"),
            "ERCOT large-load queue about "
            f"{fmt(474_000 / 1000)} GW (June 2026), about 90 percent data centres and crypto "
            f"mining combined [F51]; a Large Load is {threshold} MW or more of aggregate site "
            "peak demand behind one or more common points of interconnection or service "
            "delivery points, so a common service delivery point alone is enough [F65]; "
            "energization approvals for data-centre Large Loads paused after the letter of "
            "3 Aug 2026 (exact start not confirmed), resumed 18 Dec 2026 only for loads that "
            "completed Planning Guide 9.6, passed Batch Zero eligibility verification and "
            f"are classed Base Load not Subject to Additional Study [F51, F52]; {unit_it} MW "
            f"is critical IT [F29], so one unit plus {other} MW of coincident other load "
            f"reaches {unit_it + other} MW and two units at full IT load reach "
            f"{2 * unit_it} MW before auxiliaries; a single-unit exemption is unproven",
        ),
        (
            ("sources", "F51", "note"),
            "About 474,000 MW of large loads in the queue "
            "(June 2026); about 90 percent data centres and crypto-mining facilities "
            f"combined; pause covered data centres and crypto-mining facilities of "
            f"{threshold} MW or more.",
        ),
        (
            ("sources", "F52", "note"),
            "Processing resumed only for Large Loads that meet "
            "all three conditions. They completed Planning Guide section 9.6, are classified "
            "as Base Load not Subject to Additional Study in the Batch Zero Process, and "
            "passed Batch Zero eligibility verification.",
        ),
        (
            ("sources", "F65", "note"),
            "One or more facilities at a single site with an "
            f"aggregate peak demand of {threshold} MW or more "
            "behind one or more common points of interconnection or service delivery "
            "points.",
        ),
    ]
    out += [("texas", loc, text) for loc, text in pins]

    # Sale ratios, reduced from the F2 (Elah) and F4 amounts, which stay out of public
    # files: sale/asking = 5/9 on 6.5 MW; sale/adjusted EBITDA = 50/13; adjusted
    # EBITDA/revenue = 13/36; cash 40 percent + seller debt 60 percent = 100.
    sale_ask, multiple, margin = 5 / 9, 50 / 13, 13 / 36
    cash, debt = 40, 60
    assert cash + debt == 100
    below = 100 * (1 - sale_ask)
    assert cash < debt  # F2: the seller debt is the larger share
    installed_x10, serving_x10 = np.int32(65), np.int32(56)  # 6.5 MW, 5.6 MW [F2]
    installed, serving_mw = fmt(installed_x10 / 10, 1), fmt(serving_x10 / 10, 1)
    serving = installed_x10 / serving_x10
    pins = [
        (
            ("md", "## Executive summary", "## Findings"),
            "sold in December 2026 at "
            f"{fmt(below)} percent below its 2024 asking price [F1, F2, F4].",
        ),
        (
            ("md", "**Nautilus Stockton", "**Keppel"),
            f"paying {cash} percent of the price "
            f"in cash and {debt} percent as seller financing.",
        ),
        (
            ("md", "### Economic view", "- **Capex.**"),
            f"the 2026 sale price was "
            f"{fmt(below, 1)} percent below the 2024 asking price, on the same installed "
            f"basis of about {installed} MW [F2, F4]. Counted per MW serving customers "
            f"({serving_mw} MW) "
            f"instead, the sale price per MW is {fmt(serving, 3)} times the installed-basis "
            f"figure. The sale price is about {fmt(multiple, 2)} times run-rate EBITDA [F2].",
        ),
        (
            ("md", "### Economic view", "- **Capex.**"),
            "run-rate adjusted EBITDA, before "
            f"overhead and fees, is about {fmt(100 * margin, 1)} percent of run-rate revenue, "
            f"from company estimates at {serving_mw} MW [F2].",
        ),
        (
            ("md", "- **Risk to value.**", "## Open questions"),
            "The Nautilus discount, "
            f"{fmt(below)} percent below the asking price [F2, F4],",
        ),
        (
            ("records", "C06", "result"),
            f"sale / asking = {fmt(sale_ask, 4)} on the same "
            f"installed basis, so {fmt(below, 1)} percent below asking; per serving MW the "
            f"sale price per MW is {installed} / {serving_mw} = {fmt(serving, 3)} times "
            "the installed-basis figure",
        ),
        (
            ("records", "C06", "inputs"),
            f"2024 asking price, about {installed} MW of critical IT installed, 5.58 MW "
            f"leased [F4]; 2026 sale price, {cash} percent cash and {debt} percent seller "
            f"financing, {serving_mw} MW serving customers [F2]; the amounts are in the "
            "sources and are not repeated here (repository rule on prices)",
        ),
        (
            ("sources", "F2", "note"),
            f"{cash} percent cash and {debt} percent seller debt (shares derived from the "
            f"stated amounts), {installed} MW capacity with {serving_mw} MW serving "
            "customers",
        ),
        (
            ("records", "C07", "result"),
            "adjusted EBITDA before overhead and fees / "
            f"revenue = {fmt(margin, 3)} ({fmt(100 * margin, 1)} percent); sale price / "
            f"EBITDA = {fmt(multiple, 2)} times [F2]",
        ),
    ]
    out += [("ratios", loc, text) for loc, text in pins]
    return out


def load(markdown, records_text, sources_text):
    assert isinstance(markdown, str) and markdown.strip()
    sources = yaml.safe_load(sources_text)
    assert isinstance(sources, dict) and sources.get("sources")
    records = yaml.safe_load(records_text)
    projects = {p["id"]: p for p in records["records"]["projects"]}
    computed = {c["id"]: c for c in records["records"]["computed"]}
    assert len(projects) == len(records["records"]["projects"]) == 16
    assert len(computed) == len(records["records"]["computed"]) == 8
    return sources, projects, computed, markdown


def raw_texts():
    return {
        "md": (DOC_DIR / f"{STEM}.md").read_text("utf-8"),
        "records": (DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"),
        "sources": (DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8"),
    }


@pytest.fixture(scope="module")
def note():
    return load(*raw_texts().values())


def section(markdown, start, end):
    assert start in markdown and end in markdown.split(start, 1)[1], (start, end)
    return markdown.split(start, 1)[1].split(end, 1)[0]


def field(note, file, rid, name):
    """The text of one record field; missing records, fields and NaN give ''."""
    sources, projects, computed, _ = note
    assert file in ("records", "sources")
    if file == "sources":
        table = {s.get("id"): s for s in sources["sources"]}
    else:
        table = {**projects, **computed}
    value = (table.get(rid) or {}).get(name)
    if value is None or (isinstance(value, float) and not math.isfinite(value)):
        return ""
    assert isinstance(value, str), (rid, name)
    return value


def all_texts(note):
    """The markdown and every string value in both YAML files."""
    sources, projects, computed, markdown = note
    out = [markdown]

    def walk(node):
        if isinstance(node, dict):
            for v in node.values():
                walk(v)
        elif isinstance(node, list):
            for v in node:
                walk(v)
        elif node is not None:
            out.append(str(node))

    walk([sources, projects, computed])
    return out


def check_claims(note, group):
    """Each pinned statement of ``group`` is in place; nothing of its kind is outside."""
    pins = [(loc, text) for g, loc, text in claims() if g == group]
    for loc, text in pins:
        if loc[0] == "md":
            where = section(note[3], loc[1], loc[2])
        else:
            where = field(note, *loc)
        if loc[0] == "records" and loc[1].startswith("C"):
            assert where == text, loc
        else:
            assert text in where, (loc, text)
    for text in all_texts(note):
        for _, pinned in pins:
            text = text.replace(pinned, "")
        hits = LEFTOVER[group].findall(text)
        assert not hits, (group, hits)


def check_no_prices(raw):
    """No money amount, unit price or price in a link anywhere in the public files."""
    assert raw
    for name, text in raw.items():
        assert isinstance(text, str) and text.strip(), name
        hits = [ln.strip()[:100] for ln in text.splitlines() if PRICE.search(ln)]
        assert not hits, (name, hits)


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
    # A correct list of magnitudes can still have the wrong basis or direction.
    shi, sea, hull, press = written
    assert result == (
        f"SHI 50,000 kW / {190 * 60:,} m2 = {shi:.2f} kW/m2 of hull plan; "
        f"Keppel 19,200 kW / 7,580 m2 = {sea:.2f} kW/m2 of sea space and "
        f"19,200 / {101 * 57:,} = {hull:.2f} kW/m2 of hull plan. "
        f"Using the press figure of 25 MW would give {press:.2f} kW/m2 of sea space, "
        f"{100 * uplift:.1f} percent higher"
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


def test_helpers_handle_unusual_inputs():
    assert numbers_before("2,801 m3/h and 12,332.5 gpm", "gpm") == [12332.5]
    assert numbers_before("nan MW, inf MW and MW", "MW") == []
    assert numbers_before("", "MW") == [] and numbers_before(None, "MW") == []
    assert numbers_before("-3.34 kW/m2 and \u22122.5 kW/m2", "kW/m2") == [-3.34, -2.5]
    assert numbers_before("10-12 MW", "MW") == [12]
    assert not written_as(float("nan"), "nan MW", "MW")
    assert written_as(np.int32(7), "7 MW", "MW", places=0)
    assert not written_as(3.34, "-3.34 kW/m2", "kW/m2")
    assert fmt(np.int32(75)) == "75" and fmt(np.int64(2801)) == "2,801"
    assert (
        fmt(np.float32(2.2), 1) == "2.2"
        and fmt(np.int32(65) / np.int32(56), 3) == "1.161"
    )
    for bad in (float("nan"), float("inf"), np.float64("nan")):
        with pytest.raises(AssertionError):
            fmt(bad)
    assert kelvin(4) == "2.2" and kelvin(np.int32(20)) == "11.1"
    # Every way of writing a Fahrenheit figure counts as one.
    for text in (
        "4 F",
        "4 \u00b0F",
        "4\u00b0 F",
        "4 deg F",
        "4 degrees F",
        "4\u2109",
        "20 Fahrenheit",
    ):
        assert LEFTOVER["cooling"].search(text), text
    for text in ("[F64]", "F1, F64", "4 Fire", "5 K", "5 C"):
        assert not LEFTOVER["cooling"].search(text), text


def test_price_rule_handles_unusual_inputs():
    for priced in (
        "for USD 1 M",
        "at US$9m",
        "price $9m",
        "9.99 M/MW",
        "NOK 1 million",
        "EUR 3 M",
        "\u20ac5",
        "for 99 million USD",
        "for 99 million dollars",
        "for 99m USD",
        "  url: https://example.org/sale-at-99m/",
        "  url: https://example.org/bet-in-12m-ai",
        "  url: https://example.org/a-1.5bn.html",
    ):
        with pytest.raises(AssertionError):
            check_no_prices({"md": priced})
    check_no_prices(
        {
            "md": "44.4 percent below asking; 3.85 times EBITDA; 6.5 million US gal/day; "
            "7 MW; 101 m x 57 m; eight 1 m pipes from 150 m; millions of dollars a day; "
            "https://example.org/50mw-design/ and /page=128"
        }
    )


def test_missing_nan_or_int32_fields_fail_cleanly(note):
    sources, projects, computed, markdown = note
    # A field missing from one record, NaN, or a whole column missing.
    no_grid = {
        **projects,
        "P09": {k: v for k, v in projects["P09"].items() if k != "grid_context"},
    }
    nan_grid = {**projects, "P09": {**projects["P09"], "grid_context": float("nan")}}
    no_column = {
        k: {f: v for f, v in p.items() if f != "grid_context"}
        for k, p in projects.items()
    }
    int_grid = {**projects, "P09": {**projects["P09"], "grid_context": np.int32(75)}}
    for bad in (no_grid, nan_grid, no_column, int_grid):
        with pytest.raises(AssertionError):
            check_claims((sources, bad, computed, markdown), "texas")
    no_check = {
        k: {f: v for f, v in c.items() if f != "check"} for k, c in computed.items()
    }
    with pytest.raises(AssertionError):
        check_claims((sources, projects, no_check, markdown), "cooling")
    # The fields pinned in round 7: NaN quantity, whole inputs column gone, int32 note.
    nan_quantity = {**computed, "C01": {**computed["C01"], "quantity": float("nan")}}
    with pytest.raises(AssertionError):
        check_claims((sources, projects, nan_quantity, markdown), "cooling")
    no_inputs = {
        k: {f: v for f, v in c.items() if f != "inputs"} for k, c in computed.items()
    }
    for group in ("cooling", "ratios"):
        with pytest.raises(AssertionError):
            check_claims((sources, projects, no_inputs, markdown), group)
    int_f2 = {
        "sources": [
            {**s, "note": np.int32(40)} if s["id"] == "F2" else s
            for s in sources["sources"]
        ]
    }
    with pytest.raises(AssertionError):
        check_claims((int_f2, projects, computed, markdown), "ratios")
    no_c06 = {k: c for k, c in computed.items() if k != "C06"}
    with pytest.raises(AssertionError):
        check_claims((sources, projects, no_c06, markdown), "ratios")
    with pytest.raises(AssertionError):
        check_claims(
            (sources, projects, computed, markdown.replace("**Keppel", "**K")),
            "cooling",
        )
    with pytest.raises(AssertionError):
        check_c05({**computed, "C05": {**computed["C05"], "result": "nan kW/m2"}})
    with pytest.raises(AssertionError):
        check_c05({**computed, "C05": {"id": "C05"}})


# Every edit the second reader showed passing an earlier round's tests. Each must be
# rejected by the named check. "|" separates replacements made together.
MUTANTS = {
    "C05 footprint labels exchanged": (
        "records",
        "2.53 kW/m2 of sea space",
        "2.53 kW/m2 of hull plan",
        "c05",
    ),
    "C05 denominator changed": ("records", "19,200 / 5,757", "19,200 / 575", "c05"),
    "C05 direction reversed": (
        "records",
        "30.2 percent higher",
        "30.2 percent lower",
        "c05",
    ),
    "C01 negative heat input": (
        "records",
        "inputs: 7 MW heat",
        "inputs: -7 MW heat",
        "cooling",
    ),
    "C01 reversed sign": (
        "records",
        "result: 7,000,000",
        "result: -7,000,000",
        "cooling",
    ),
    "P09 qualifier negated": (
        "md",
        "resumed processing energization",
        "never resumed processing energization",
        "texas",
    ),
    "F65 negated definition": (
        "sources",
        "One or more facilities",
        "No facilities",
        "texas",
    ),
    # Rounds 3 and 4.
    "fire exclusion negated": (
        "md",
        "July 2026) excludes clean-agent",
        "July 2026) no longer excludes clean-agent",
        "fire",
    ),
    "C01 heat results exchanged": (
        "records",
        "= 2.56 MW at 2.2 K, or 2.59 MW",
        "= 2.59 MW at 2.2 K, or 2.56 MW",
        "cooling",
    ),
    "C01 estimated flow changed": (
        "records",
        "= 1,025 m3/h, at up to 4 F",
        "= 9,999 m3/h, at up to 4 F",
        "cooling",
    ),
    "estimate and limit exchanged": (
        "md",
        "4 F (2.2 K) above the intake|20 F (11.1 K), judged",
        "20 F (11.1 K) above the intake|4 F (2.2 K), judged",
        "cooling",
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
    # Round 5.
    "CFD flows exchanged": (
        "md",
        "full-load case of 2,801 m3/h|about 1,025 m3/h at up to 4 F",
        "full-load case of 1,025 m3/h|about 2,801 m3/h at up to 4 F",
        "cooling",
    ),
    "CFD estimate and limit exchanged, kelvin dropped": (
        "md",
        "about 1,025 m3/h at up to 4 F (2.2 K)|compliance limit is 20 F (11.1 K) over the receiving water [F64];",
        "about 1,025 m3/h at up to 20 F|compliance limit is 4 F over the receiving water [F64];",
        "cooling",
    ),
    "C01 limit reversed, kelvin dropped": (
        "records",
        "limit is 20 F (11.1 K)",
        "limit is 4 F",
        "cooling",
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
    # Round 6.
    "CFD rise changed to 5 K": (
        "md",
        "case of 2,801 m3/h at a 2.2 K rise",
        "case of 2,801 m3/h at a 5 K rise",
        "cooling",
    ),
    "cooling limit set to 4 degree F": (
        "md",
        "notice limits the discharge to 20 F (11.1 K)",
        "notice limits the discharge to 4 \u00b0F",
        "cooling",
    ),
    "cooling limit set to 4 deg F": (
        "md",
        "notice limits the discharge to 20 F (11.1 K)",
        "notice limits the discharge to 4 deg F",
        "cooling",
    ),
    "P09 verification failed": (
        "records",
        "passed Batch Zero eligibility verification",
        "failed Batch Zero eligibility verification",
        "texas",
    ),
    "F52 verification failed": (
        "sources",
        "passed Batch Zero eligibility verification",
        "failed Batch Zero eligibility verification",
        "texas",
    ),
    "P09 category narrowed": (
        "records",
        "90 percent data centres and crypto mining combined",
        "90 percent data centres alone",
        "texas",
    ),
    "worked sum changed": (
        "md",
        "load reaches 75 MW exactly",
        "load reaches 65 MW exactly",
        "texas",
    ),
    "C06 direction reversed": (
        "records",
        "44.4 percent below asking",
        "44.4 percent above asking",
        "ratios",
    ),
    "C07 multiple scaled": ("records", "3.85 times [F2]", "38.5 times [F2]", "ratios"),
    "price with currency suffix": (
        "md",
        "bought the asset",
        "bought the asset for 99 million USD",
        "prices",
    ),
    "price in a link slug": (
        "sources",
        "url: https://w.media/singapores",
        "url: https://w.media/sold-at-99m/singapores",
        "prices",
    ),
    # Round 7.
    "C01 quantity rise set to 5 K": (
        "records",
        "remove 7 MW at 2.2 K rise",
        "remove 7 MW at 5 K rise",
        "cooling",
    ),
    "Stockton estimate scaled tenfold": (
        "md",
        "estimate: about 6.5 million U.S. gallons",
        "estimate: about 65 million U.S. gallons",
        "cooling",
    ),
    "F64 estimate scaled tenfold": (
        "sources",
        "about 6.5 MGD",
        "about 65 MGD",
        "cooling",
    ),
    "C01 cp scaled down": ("records", "cp 3990 J/kg K", "cp 399 J/kg K", "cooling"),
    "economic threshold raised": (
        "md",
        "Large Loads, as defined under",
        "Large Loads (175 MW or more of aggregate site peak demand), as defined under",
        "texas",
    ),
    "economic condition count cut": (
        "md",
        "only for the loads described there",
        "only for loads meeting two conditions",
        "texas",
    ),
    "C06 financing split exchanged": (
        "records",
        "40 percent cash and 60 percent seller financing",
        "60 percent cash and 40 percent seller financing",
        "ratios",
    ),
    "F2 financing split exchanged": (
        "sources",
        "40 percent cash and 60 percent seller debt",
        "60 percent cash and 40 percent seller debt",
        "ratios",
    ),
    "C06 serving capacity scaled": (
        "records",
        "5.6 MW serving customers [F2]",
        "56 MW serving customers [F2]",
        "ratios",
    ),
}


def run_check(name, raw):
    note = load(raw["md"], raw["records"], raw["sources"])
    sources, projects, computed, markdown = note
    {
        "fire": lambda: check_fire(markdown, sources),
        "c05": lambda: check_c05(computed),
        "prices": lambda: check_no_prices(raw),
        "cooling": lambda: check_claims(note, "cooling"),
        "texas": lambda: check_claims(note, "texas"),
        "ratios": lambda: check_claims(note, "ratios"),
    }[name]()


@pytest.mark.parametrize("label", sorted(MUTANTS))
def test_review_mutations_are_rejected(label):
    target, old, new, check = MUTANTS[label]
    raw = raw_texts()
    run_check(check, raw)  # the real files pass
    text = raw[target]
    for before, after in zip(old.split("|"), new.split("|")):
        assert text.count(before) == 1, (label, before)
        text = text.replace(before, after)
    with pytest.raises(AssertionError):
        run_check(check, {**raw, target: text})


@pytest.mark.parametrize("group", sorted(LEFTOVER))
def test_pinned_statements_hold(note, group):
    check_claims(note, group)


def test_public_files_carry_no_prices():
    check_no_prices(raw_texts())


def test_every_cited_source_resolves_and_is_used(note):
    sources, projects, computed, markdown = note
    ids = [s["id"] for s in sources["sources"]]
    assert len(ids) == len(set(ids))
    text = markdown + yaml.safe_dump([projects, computed])
    cited = set(re.findall(r"\bF\d+\b", text))
    assert cited <= set(ids), sorted(cited - set(ids))
    assert set(ids) <= cited, sorted(set(ids) - cited)
    # Every source can be found: a link, or a locator where a link would show a price.
    for s in sources["sources"]:
        assert s.get("url") or s.get("locator"), s["id"]


def test_c01_is_a_hypothetical_full_load_case(note):
    _, _, computed, markdown = note
    c01 = computed["C01"]
    assert "hypothetical" in c01["quantity"].lower()
    assert "matches" not in markdown.split("**Seawater cooling.**")[1][:600]
    # Independent arithmetic, as checked by the second reader.
    flow_m3s = 7e6 / (RHO_CP * 2.2)
    assert flow_m3s * 3600 == pytest.approx(2800.794, abs=5e-4)
    assert flow_m3s * 3600 / GPM_M3H == pytest.approx(12331.523, abs=5e-4)
    est = 6.5e6 * US_GAL_M3 / 86_400
    assert est == pytest.approx(0.2847821365, abs=1e-10)
    assert est * RHO_CP * 2.2 / 1e6 == pytest.approx(2.562313, abs=5e-7)
    assert est * RHO_CP * 20 / 9 / 1e6 == pytest.approx(2.588195, abs=5e-7)


def test_stockton_estimate_is_kept_apart_from_the_permit_limit(note):
    sources, projects, computed, markdown = note
    by_id = {s["id"]: s for s in sources["sources"]}
    assert (
        "8 Jan 2024" in by_id["F64"]["citation"] and "supersede" in by_id["F64"]["note"]
    )
    assert "F64" in by_id["F59"]["note"]
    assert (
        "permitted discharge"
        not in (markdown + str(projects["P01"]) + str(computed["C01"])).lower()
    )


def test_keppel_it_load_uses_the_eia_value(note):
    _, projects, computed, _ = note
    p02 = projects["P02"]
    assert p02["it_capacity_mw"].startswith("up to 19.2 MW IT load per EIA [F8];")
    assert "retention pile" in p02["mooring"]
    assert "3.3 kW/m2 of sea space" not in computed["C05"]["result"]


def test_c05_densities_match_independent_arithmetic(note):
    check_c05(note[2])


def test_texas_single_unit_exemption_is_not_claimed(note):
    _, projects, _, markdown = note
    assert "90 percent of them from data centres" not in markdown
    for text in (markdown, projects["P09"]["grid_context"]):
        assert "below the 75 MW threshold" not in text and "is below 75 MW" not in text
    assert "not on a single unit" not in markdown


def test_yokohama_ratings_are_recorded(note):
    _, projects, _, markdown = note
    assert "No IT kW, solar kW or battery kWh has been published" not in markdown
    power = projects["P03"]["power"]
    assert numbers_before(power, "kW") == [44, 80]
    assert numbers_before(power, "kWh") == [358]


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
    assert power.startswith("200 MW offshore power station") and "F56" in power
    assert "F56" in it and "not stated" in it
    assert "power station" not in it
    assert "mutual" in p16["status"]
    risk = section(markdown, "- **Risk to value.**", "## Open questions")
    assert "mutual consent" in risk and "Orcadian's partner ended" not in risk


def test_stockton_approval_count(note):
    _, _, _, markdown = note
    assert "Eight agencies gave approvals" not in markdown
    assert (
        "eight approval items: one CEQA analysis and seven named agencies" in markdown
        and "F57" in markdown
    )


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


def test_dell_guide_is_dated_from_its_cover(note):
    # The R640 guide's cover (p. 1) reads "June 2021" and "Rev. A08".
    sources = {s["id"]: s for s in note[0]["sources"]}
    citation = sources["F44"]["citation"]
    assert "June 2021, Rev. A08" in citation and "May 2021" not in citation


def test_abs_scope_tracks_the_published_map(note):
    sources, _, _, markdown = note
    link = "abs-data-center-requirements-map.md"
    mapped = (DOC_DIR / link).read_text("utf-8")
    assert "October 2026" in mapped and "| N06 | 2/3 |" in mapped
    assert f"]({link})" in markdown and "October 2026" in markdown
    assert "no IT motion limit" in markdown
    assert not re.search(
        "cannot be built|values were not obtained|Obtain the ABS", markdown
    )
    assert any(
        s.get("locator") == link and s["status"] == "read" for s in sources["sources"]
    )
    assert "assumed" in section(markdown, "## Findings", "### Projects")


def test_site_and_ratings_are_qualified(note):
    _, _, _, markdown = note
    summary = section(markdown, "## Executive summary", "## Findings")
    assert "100 kW" not in summary or "press" in summary.split("Coupling")[1]
    assert "Every unit built or ordered" not in markdown
    assert "wave loads" in markdown and "not established" in section(
        markdown, "**Moorings.", "**Power cables."
    )
    assert "not established" in section(
        markdown, "**Power cables.", "**Seawater cooling."
    )
    assert f"range of {3 * 3} to {3 * 4} MW" in markdown  # F34
    assert "not established" in section(
        markdown, "- **Risk to value.", "## Open questions"
    )


def test_c02_flows_and_intake_share(note):
    _, _, computed, markdown = note
    # F28 design IT as heat, C01 properties, F45 intake and F8 outfall.
    flows = [50e6 * 3600 / (RHO_CP * rise) for rise in (5, 2.2)]
    assert flows == pytest.approx([8802.49, 20005.67], abs=0.005)
    low, high = (fmt(round(v, -2)) for v in flows)
    result = f"{low} m3/h at 5 K; {high} m3/h at 2.2 K"
    assert computed["C02"]["result"] == result
    assert f"{low} m3/h at a 5 K rise, and {high} m3/h at 2.2 K" in markdown
    assert f"{low} to {high} m3/h (C02)" in markdown
    heat = 4800 / 3600 * RHO_CP * 5 / 1e6
    assert heat == pytest.approx(27.265)
    for text in (computed["C02"]["compare"], markdown):
        assert f"{heat:.1f} MW of heat" in text
    lower, upper = (v / 50_000 * 100 for v in flows)
    assert f"{lower:.1f} to {upper:.1f} percent of the 50,000 m3/h" in markdown


def test_energy_and_power_ratios(note):
    _, _, computed, markdown = note
    # F28 tank capacities and ratings, C03 assumptions, 3.6 GJ per MWh.
    gj = 2 * 10_000 * 0.45 * 50 * 0.45
    mwh = gj / 3.6
    hours = mwh / 60
    assert (gj, mwh, hours) == pytest.approx((202_500, 56_250, 937.5))
    duration = f"about {hours / 24:.0f} days"
    assert (
        f"{gj:,.0f} GJ electric = {mwh:,.0f} MWh; / 60 MW = about {round(hours, -1):.0f} h = {duration}"
        in computed["C03"]["result"]
    )
    assert f"{round(mwh, -3):,.0f} MWh of electricity, or {duration}" in markdown
    assert computed["C04"]["result"].startswith(f"{80 / 50:.1f};")
    # F34 pairs the low and high ratings. PUE scales the IT load.
    ratio = 10 / 15
    assert ratio == 12 / 18
    demand = ratio * 1.08
    inputs = f"{10 * 1.08:g} / 15 = {12 * 1.08:g} / 18"
    assert f"10 / 15 = 12 / 18 = {ratio:.3f}" in computed["C08"]["result"]
    assert f"facility demand {inputs} = {demand:.2f}." in computed["C08"]["result"]
    assert f"IT capacity is {ratio:.2f} of turbine nameplate" in markdown
    assert (
        f"facility demand is {demand:.2f} of nameplate ({10 * 1.08:g}/15 and {12 * 1.08:g}/18)"
        in markdown
    )


def test_invalid_numeric_inputs_and_units():
    for bad in (True, False, np.bool_(True), "1", None, "", float("nan"), float("inf")):
        with pytest.raises(AssertionError):
            fmt(bad)
        with pytest.raises(AssertionError):
            kelvin(bad)
        assert not written_as(bad, "1 MW and 0 MW", "MW")
    assert fmt(1, 5) == "1.00000"
    assert not written_as(10**400, "1 MW", "MW")
    for places in (True, -1, 1.5, 6, 10**9):
        with pytest.raises(AssertionError):
            fmt(1, places)
        assert not written_as(1, "1 MW", "MW", places)
    assert not written_as(1, "1 MWh", "MW")
    assert not written_as(1, "1 MW", "")
    assert not written_as(1, "1", "MW")
    assert kelvin(0) == "0.0" and kelvin(-9) == "-5.0"
    assert math.isfinite(float(kelvin(1e308).replace(",", "")))


def test_bad_records_cannot_hide_claims():
    raw = raw_texts()
    for bad in (None, "", True, 0, -1, float("nan"), 1e308):
        with pytest.raises(AssertionError):
            load(bad, raw["records"], raw["sources"])
    duplicate = raw["records"].replace(
        "  - id: C01", "  - id: C01\n    result: invalid\n  - id: C01"
    )
    with pytest.raises(AssertionError):
        load(raw["md"], duplicate, raw["sources"])
    with pytest.raises(AssertionError):
        check_no_prices({})
    with pytest.raises(AssertionError):
        check_no_prices({"md": "USD  99 million"})
