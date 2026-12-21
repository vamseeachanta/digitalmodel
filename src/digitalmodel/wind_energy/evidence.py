"""Per-input evidence for the quantity build-up, without publishing rates."""

from __future__ import annotations

from numbers import Real
from urllib.parse import urlsplit


def numeric_inputs(value, path=""):
    """Yield numeric leaves, including nested operation lists; exclude switches."""
    if isinstance(value, dict):
        for key, child in value.items():
            yield from numeric_inputs(child, f"{path}.{key}" if path else key)
    elif isinstance(value, (list, tuple)):
        for i, child in enumerate(value):
            yield from numeric_inputs(child, f"{path}[{i}]")
    elif isinstance(value, Real) and not isinstance(value, bool):
        yield path, value


def input_evidence(config: dict, quantities: dict) -> list[dict]:
    """Inventory effective inputs and calculated quantities, omitting their values.

    A citation is attached to an exact input value, so a sensitivity cannot
    silently inherit evidence for another value. A public source citation
    establishes provenance only, not applicability to this hypothetical farm.
    Aggregate bibliographies and YAML comments are not per-input evidence.
    Derived quantities still need validation of their upstream assumptions.
    """
    sections = ("site", "turbine", "farm", "losses", "foundation", "electrical",
                "installation", "rates", "finance", "installation_reference")
    inputs = {key: config[key] for key in sections if key in config}
    inputs["quantities"] = quantities
    citations = config.get("input_evidence", {})
    rows = []
    for path, value in numeric_inputs(inputs):
        citation = citations.get(path, {})
        url = citation.get("url", "")
        parsed = urlsplit(url)
        cited = (parsed.scheme in {"http", "https"} and bool(parsed.hostname)
                 and bool(citation.get("locator")) and citation.get("value") == value)
        row = {"input": path, "status": "public source cited" if cited else "not established"}
        if cited:
            row.update(source=url, locator=citation["locator"])
        else:
            row["gap"] = ("Upstream assumptions and case validation are not established."
                          if path.startswith("quantities.") else
                          "An exact-value public citation and case applicability are not established.")
        rows.append(row)
    return rows
