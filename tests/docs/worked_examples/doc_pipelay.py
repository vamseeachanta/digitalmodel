"""Worked examples of docs/domains/installation/pipelay-screening.md, run on the current code (#5416)."""

# Synthetic citation metadata in a scratch wiki (as the repository test does); no source qualification.
import contextlib
import importlib.util
import os
import tempfile

DOCUMENT = "docs/domains/installation/pipelay-screening.md"


RECS = [
    dict(
        code_id="DNVGL-ST-F101",
        publisher="DNV",
        revision="2017",
        section="Sections 5.4.4-5.4.5",
        source_sibling="generic",
        wiki_path="wikis/engineering/wiki/standards/dnvgl-st-f101-2017.md",
    ),
    dict(
        code_id="BSEE-TAP-434",
        publisher="BSEE",
        revision="2003",
        section="External Overpressure",
        source_sibling="generic",
        wiki_path="wikis/engineering/wiki/sources/bsee-tap-434-2003.md",
    ),
    dict(
        code_id="DNV-OS-F101",
        publisher="DNV",
        revision="2013",
        section="Sec. 5 D",
        source_sibling="generic",
        wiki_path="wikis/engineering/wiki/standards/dnv-os-f101-2013.md",
    ),
]


@contextlib.contextmanager
def _synthetic_wiki():
    """A temporary wiki holding the citation front matter; LLM_WIKI_PATH is restored after."""
    old = os.environ.get("LLM_WIKI_PATH")
    with tempfile.TemporaryDirectory() as wiki:
        for r in RECS:
            path = os.path.join(wiki, r["wiki_path"])
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "w", encoding="utf-8") as f:
                f.write(
                    "---\n"
                    + "\n".join(f"{k}: {v}" for k, v in r.items() if k != "wiki_path")
                    + "\n---\n"
                )
        os.environ["LLM_WIKI_PATH"] = wiki
        try:
            yield
        finally:
            if old is None:
                os.environ.pop("LLM_WIKI_PATH", None)
            else:
                os.environ["LLM_WIKI_PATH"] = old


def cases():
    spec = importlib.util.spec_from_file_location(
        "ex", "examples/workflows/pipelay-screening/example.py"
    )
    m = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m)
    with _synthetic_wiki():
        r = m.worked_example()
    s, j, p, i, c = (
        r["s_lay"],
        r["j_lay"],
        r["pressure"],
        r["conditional_displacement_interaction"],
        r["ar_cable"],
    )
    c3 = lambda l, st, v: {"label": l, "stated": st, "computed": v, "tolerance": 0.0005}
    return [
        c3("S-lay top tension kN", 300.000, s["top_tension_n"] / 1e3),
        c3("J-lay top tension kN", 1050.000, j["top_tension_n"] / 1e3),
        c3("S-lay length m", 223.607, s["suspended_length_m"]),
        c3("J-lay length m", 1048.809, j["suspended_length_m"]),
        c3("S-lay offset m", 192.485, s["touchdown_offset_m"]),
        c3("J-lay offset m", 186.855, j["touchdown_offset_m"]),
        c3("S-lay sagbend strain %", 0.125, s["sagbend_strain"] * 100),
        c3("J-lay sagbend strain %", 0.500, j["sagbend_strain"] * 100),
        c3("S-lay overbend strain %", 0.100, s["overbend_strain"] * 100),
        {
            "label": "J-lay overbend",
            "stated": None,
            "computed": j["overbend_strain"],
            "tolerance": 0,
        },
        {
            "label": "Pc MPa",
            "stated": 22.9,
            "computed": p["collapse_pa"] / 1e6,
            "tolerance": 0.05,
        },
        {
            "label": "Ppr MPa",
            "stated": 4.48,
            "computed": p["propagation_pa"] / 1e6,
            "tolerance": 0.005,
        },
        c3("collapse utilisation", 0.110, p["collapse_utilisation"]),
        c3("propagation utilisation", 0.565, p["propagation_utilisation"]),
        c3("interaction U", 0.492, i["utilisation"]),
        {
            "label": "A&R static kN",
            "stated": 58.3,
            "computed": c["static_top_tension_n"] / 1e3,
            "tolerance": 0.05,
        },
        {
            "label": "A&R design kN",
            "stated": 70.0,
            "computed": c["design_top_tension_n"] / 1e3,
            "tolerance": 0.05,
        },
    ]
