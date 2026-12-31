# ABOUTME: Extract results from ANSYS output text files (.rst summaries, element tables)
# ABOUTME: Pure text parsing into DataFrames; no ANSYS software required

"""
Results Extractor
=================

Parses ANSYS output text files to extract structural analysis results:

    - Result summary files (max stress, displacement, reaction forces)
    - Element table outputs (ETABLE printed via PRETAB)
    - Nodal solution outputs (PRNSOL output blocks)
    - Convergence history from solve.out

All parsing is regex-based on ANSYS text output formats.
Returns results as dataclasses and pandas DataFrames.
"""

from __future__ import annotations

import re
import math
from collections.abc import Iterable
from dataclasses import dataclass
from decimal import Decimal
from numbers import Integral
from typing import Any, Optional

import json
import csv
import io

import pandas as pd

from digitalmodel.infrastructure.analysis_criteria import Criterion, Quantity

# The solver prints the force residual norm and its criterion in the model's force unit.
_FORCE_UNIT = "model force unit"
_FORCE_SOURCE = (
    "ANSYS MAPDL solve.out: FORCE CONVERGENCE VALUE against the CRITERION "
    "printed on the same line"
)


def _force_check(value_text: str, criterion_text: str):
    """|force residual - 0| <= |criterion| with the shared operator (#6999)."""
    printed = Quantity(criterion_text, _FORCE_UNIT)  # ValueError on malformed text
    limit = Quantity(printed.value.copy_abs(), _FORCE_UNIT)
    criterion = Criterion(
        operator="absolute_residual",
        comparator="<=",
        response_unit=_FORCE_UNIT,
        limit=limit,
        source=_FORCE_SOURCE,
    )
    # Zero is the residual origin in |value - 0|, not an engineering limit.
    return criterion.evaluate(
        Quantity(value_text, _FORCE_UNIT), Quantity("0", _FORCE_UNIT)
    )


# ---------------------------------------------------------------------------
# Result dataclasses
# ---------------------------------------------------------------------------

@dataclass
class NodalResult:
    """Single nodal result value."""
    node_id: int
    x: float = 0.0
    y: float = 0.0
    z: float = 0.0
    value: float = 0.0
    component: str = ""


@dataclass
class ElementResult:
    """Single element result value."""
    element_id: int
    value: float = 0.0
    label: str = ""
    centroid_x: float = 0.0
    centroid_y: float = 0.0
    centroid_z: float = 0.0


@dataclass
class ResultSummary:
    """Summary of analysis results."""
    max_von_mises_mpa: Optional[float] = None
    max_von_mises_node: Optional[int] = None
    max_displacement_mm: Optional[float] = None
    max_displacement_node: Optional[int] = None
    max_principal_stress_mpa: Optional[float] = None
    min_principal_stress_mpa: Optional[float] = None
    total_reaction_force_n: Optional[float] = None
    total_nodes: int = 0
    total_elements: int = 0
    converged: bool = False
    num_substeps: int = 0


@dataclass
class ConvergenceRecord:
    """Single convergence iteration record."""
    substep: int
    iteration: int
    force_convergence: float
    moment_convergence: float = 0.0
    displacement_convergence: float = 0.0
    converged: bool = False
    # CriterionResult.to_record() of the shared absolute_residual check (#6999).
    force_check: Optional[dict] = None



@dataclass
class StressSummary:
    """Summary of stress results for a single analysis."""
    max_von_mises_mpa: float = 0.0
    max_principal_mpa: float = 0.0
    min_principal_mpa: float = 0.0
    max_shear_mpa: float = 0.0
    location_node: int = 0


@dataclass
class DisplacementSummary:
    """Summary of displacement results for a single analysis."""
    max_total_mm: float = 0.0
    max_x_mm: float = 0.0
    max_y_mm: float = 0.0
    max_z_mm: float = 0.0
    location_node: int = 0


@dataclass
class ComparisonRow:
    """Single row in a multi-load-case comparison table."""
    load_case_name: str
    # None when the listing has no maximum line: a missing result is not zero.
    max_stress_mpa: float | None = None
    max_displacement_mm: float | None = None
    converged: bool = False
    total_nodes: int = 0
    total_elements: int = 0


# ---------------------------------------------------------------------------
# Regex patterns for ANSYS output parsing
# ---------------------------------------------------------------------------

# PRNSOL output: NODE    SX    SY    SZ    SXY   SYZ   SXZ
_PRNSOL_HEADER_RE = re.compile(r"^\s*NODE\s+[A-Z]", re.IGNORECASE)
_PRNSOL_PAGE_RE = re.compile(
    r"^\s*(?:\*+\s+POST1\s+NODAL\s+STRESS\s+LISTING\s+\*+\s*|"
    r"\*+\s+(?:MAPDL|ANSYS)\s+-\s+ENGINEERING\s+ANALYSIS\s+SYSTEM\b.*|"
    r"[0-9]+\s+VERSION=.*|"
    r"(?:LOAD\s+STEP|SUBSTEP|TIME)\s*=.*)$",
    re.IGNORECASE,
)
_PRNSOL_ELEMENT_RE = re.compile(
    r"\bELEMENT\s+NODAL\b.*\bLISTING\b|^\s*ELEMENT\s*=", re.IGNORECASE,
)
_PRNSOL_IDENTITY_RE = re.compile(
    r"\b(LOAD\s+STEP|SUBSTEP|TIME)\s*=\s*(\S+)", re.IGNORECASE,
)
# Intel Fortran Developer Guide, 2023.0, "E and D Editing": explicit E/D
# exponents and overflow asterisks. Exponent-letter omission is deliberately
# rejected here: without a verified field format its interpretation is ambiguous.
# https://www.intel.com/content/www/us/en/docs/fortran-compiler/developer-guide-reference/2023-0/e-and-d-editing.html
_PRNSOL_NUMBER_RE = re.compile(
    r"[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[ED][+-]?[0-9]+)?",
    re.IGNORECASE,
)

# Summary line patterns
_MAX_SEQV_RE = re.compile(
    r"MAXIMUM\s+(?:VALUE|SEQV)\s*=?\s*([-\d.E+]+)\s+(?:AT\s+)?NODE\s*=?\s*(\d+)",
    re.IGNORECASE,
)
_MAX_USUM_RE = re.compile(
    r"MAXIMUM\s+(?:USUM|DISPLACEMENT)\s*=?\s*([-\d.E+]+)\s+(?:AT\s+)?NODE\s*=?\s*(\d+)",
    re.IGNORECASE,
)
_TOTAL_NODES_RE = re.compile(
    r"(?:TOTAL\s+)?NUMBER\s+OF\s+NODES\s*=?\s*(\d+)", re.IGNORECASE
)
_TOTAL_ELEMENTS_RE = re.compile(
    r"(?:TOTAL\s+)?NUMBER\s+OF\s+ELEMENTS\s*=?\s*(\d+)", re.IGNORECASE
)
_CONVERGED_RE = re.compile(r"SOLUTION\s+(?:IS\s+)?CONVERGED", re.IGNORECASE)
_SUBSTEP_RE = re.compile(
    r"SUBSTEP\s*=?\s*(\d+).*?CUM\.?\s*ITER\.?\s*=?\s*(\d+)", re.IGNORECASE
)

# PRETAB element table: ELEM  label1  label2 ...
_PRETAB_HEADER_RE = re.compile(r"^\s*ELEM\s+", re.IGNORECASE)

# Reaction force: TOTAL VALUES
_REACTION_TOTAL_RE = re.compile(
    r"TOTAL\s+VALUES?\s*[:=]?\s*([-\d.E+]+)", re.IGNORECASE
)


# ---------------------------------------------------------------------------
# Extractor class
# ---------------------------------------------------------------------------

def _parse_prnsol_row(line: str, labels: list[str]) -> tuple[int, list[float]]:
    """Reject truncated, overflowed or ambiguous scalar listing rows."""
    tokens = line.split()
    # The retained native stress listing uses a 10-character node field and
    # E24.16 values. Adjacent negative fields can have no separating space.
    # Use only that complete observed layout, never guess exponent boundaries.
    native = line.rstrip()
    if len(tokens) != len(labels) and len(native) == 10 + 24 * (len(labels) - 1):
        tokens = [native[:10].strip()] + [
            native[start:start + 24].strip() for start in range(10, len(native), 24)
        ]
    if not re.fullmatch(r"[0-9]+", tokens[0]) or int(tokens[0]) <= 0:
        raise ValueError("PRNSOL row requires a positive integer node ID")
    if len(tokens) != len(labels):
        raise ValueError("PRNSOL row column count differs from its header")
    values = []
    for token in tokens[1:]:
        if not _PRNSOL_NUMBER_RE.fullmatch(token):
            raise ValueError(f"PRNSOL non-numeric or ambiguous numeric token {token!r}")
        value = float(token.upper().replace("D", "E"))
        if not math.isfinite(value):
            raise ValueError("PRNSOL result must be finite")
        values.append(value)
    return int(tokens[0]), values


def _check_prnsol_coverage(seen: set[int], expected_node_ids: Iterable[int]) -> None:
    """Compare against independently supplied nodes, never listing-derived IDs."""
    expected: set[int] = set()
    for node_id in expected_node_ids:
        if isinstance(node_id, bool) or not isinstance(node_id, Integral) or node_id <= 0:
            raise ValueError("PRNSOL expected node IDs must be positive integers")
        node_id = int(node_id)
        if node_id in expected:
            raise ValueError(f"PRNSOL duplicate expected node {node_id}")
        expected.add(node_id)
    if seen != expected:
        raise ValueError(
            f"PRNSOL node coverage mismatch: missing={sorted(expected - seen)}, "
            f"unexpected={sorted(seen - expected)}"
        )


def _listing_number(token: str, what: str) -> float:
    """Read one listing value with the PRNSOL grammar; refuse anything else."""
    if not _PRNSOL_NUMBER_RE.fullmatch(token):
        raise ValueError(f"{what}: non-numeric or ambiguous numeric token {token!r}")
    value = float(token.upper().replace("D", "E"))
    if not math.isfinite(value):
        raise ValueError(f"{what}: result must be finite")
    return value


def _largest_maximum(pattern: re.Pattern, text: str, what: str) -> tuple[float, int] | None:
    """Return the largest of every MAXIMUM line, with its node.

    A listing can carry one MAXIMUM line per page, load step or result set.
    Taking only the first would pass on a lower stress than a later line
    reports, so all lines are read and the largest value is kept.
    """
    best: tuple[float, int] | None = None
    for match in pattern.finditer(text):
        value = _listing_number(match.group(1), what)
        if best is None or value > best[0]:
            best = (value, int(match.group(2)))
    return best


class ResultsExtractor:
    """Extract and parse ANSYS output file results.

    All methods accept text content (str) rather than file paths,
    making them easy to test without file I/O.
    """

    def extract_summary(self, output_text: str) -> ResultSummary:
        """Extract a results summary from ANSYS output text.

        Parameters
        ----------
        output_text : str
            Content of ANSYS solve.out or result listing file.

        Returns
        -------
        ResultSummary
            Populated summary with extracted values.
        """
        summary = ResultSummary()

        peak = _largest_maximum(_MAX_SEQV_RE, output_text, "MAXIMUM SEQV")
        if peak:
            summary.max_von_mises_mpa, summary.max_von_mises_node = peak

        peak = _largest_maximum(_MAX_USUM_RE, output_text, "MAXIMUM USUM")
        if peak:
            summary.max_displacement_mm, summary.max_displacement_node = peak

        m = _TOTAL_NODES_RE.search(output_text)
        if m:
            summary.total_nodes = int(m.group(1))

        m = _TOTAL_ELEMENTS_RE.search(output_text)
        if m:
            summary.total_elements = int(m.group(1))

        if _CONVERGED_RE.search(output_text):
            summary.converged = True

        m = _REACTION_TOTAL_RE.search(output_text)
        if m:
            summary.total_reaction_force_n = float(m.group(1))

        # Count substeps
        substeps = _SUBSTEP_RE.findall(output_text)
        if substeps:
            summary.num_substeps = max(int(s[0]) for s in substeps)

        return summary

    def parse_prnsol_block(
        self, text_block: str, component: str = "SEQV", *,
        expected_node_ids: Iterable[int] | None = None,
    ) -> pd.DataFrame:
        """Parse a scalar PRNSOL listing by its explicit column labels.

        Source: ANSYS Mechanical APDL Command Reference, 2024 R2, PRNSOL,
        Notes and Table 223. PRNSOL can average results and omit interior
        nodes; this method does not establish unaveraged tensor, coordinate
        system or shell-surface identity. Explicit LOAD STEP, SUBSTEP and TIME
        values must agree across pages; missing values remain unverified.
        Repeated node IDs are rejected because this scalar interface cannot
        distinguish surfaces.
        Space-separated rows and the retained native 10-character node plus
        E24.16 field layout are supported; malformed rows raise ValueError.
        Recognized page banners allow non-row preamble text but require a fresh
        NODE header before more rows.

        Unlike the earlier last-column fallback, the requested component must
        appear in the header. The default SEQV therefore raises ValueError for
        PRNSOL,S,COMP listings without SEQV; pass an explicit component such as SX.

        Parameters
        ----------
        text_block : str
            Text block from PRNSOL output.
        component : str
            Result component name.
        expected_node_ids : Iterable[int] | None
            Independently supplied selected-node population. If supplied,
            require exact coverage, including rejection of an empty listing
            when nodes are expected. None leaves completeness unverified.

        Returns
        -------
        pd.DataFrame
            Columns: node_id, value. attrs["result_identity"] contains the
            explicitly captured LOAD STEP, SUBSTEP and TIME as Decimal values.
            Missing fields are omitted; identity completeness across pages is
            not established by this metadata.
        """
        records: list[dict] = []
        seen: set[int] = set()
        labels: list[str] = []
        component = component.upper()
        in_data = False
        awaiting_header = False
        page_identity: dict[str, Decimal] = {}

        for line in text_block.splitlines():
            if not line.strip():
                continue
            if _PRNSOL_ELEMENT_RE.search(line):
                raise ValueError("PRNSOL cannot parse an element listing")
            if _PRNSOL_HEADER_RE.match(line):
                labels = line.upper().split()
                if len(set(labels)) != len(labels):
                    raise ValueError("PRNSOL header has a duplicate column")
                if component not in labels[1:]:
                    raise ValueError(f"PRNSOL component {component!r} is absent")
                in_data = True
                awaiting_header = False
                continue
            if _PRNSOL_PAGE_RE.fullmatch(line):
                identity_line = re.match(
                    r"^\s*(?:LOAD\s+STEP|SUBSTEP|TIME)\s*=", line, re.IGNORECASE,
                )
                matches = _PRNSOL_IDENTITY_RE.finditer(line) if identity_line else ()
                for match in matches:
                    field = " ".join(match[1].upper().split())
                    token = match[2].upper().replace("D", "E")
                    pattern = _PRNSOL_NUMBER_RE if field == "TIME" else r"[0-9]+"
                    if not re.fullmatch(pattern, token):
                        raise ValueError(f"PRNSOL invalid {field} value")
                    identity_value = Decimal(token)
                    if field in page_identity and page_identity[field] != identity_value:
                        raise ValueError(f"PRNSOL {field} differs between pages")
                    page_identity.setdefault(field, identity_value)
                in_data = False
                awaiting_header = True
                continue
            if awaiting_header:
                if re.match(r"^\s*[+-]?[0-9]+(?:\s|$)", line):
                    raise ValueError("PRNSOL page requires a fresh NODE header")
                continue
            if in_data:
                if line.strip().upper().startswith(("MINIMUM", "MAXIMUM")):
                    in_data = False
                    continue
                node_id, values = _parse_prnsol_row(line, labels)
                if node_id in seen:
                    raise ValueError(f"PRNSOL duplicate node {node_id}; surface identity unknown")
                seen.add(node_id)
                value = values[labels.index(component) - 1]
                records.append({"node_id": node_id, "value": value})

        if expected_node_ids is not None:
            _check_prnsol_coverage(seen, expected_node_ids)
        result = pd.DataFrame(records, columns=["node_id", "value"])
        result.attrs["result_identity"] = page_identity.copy()
        return result

    def parse_element_table(
        self, text_block: str
    ) -> pd.DataFrame:
        """Parse PRETAB element table output into a DataFrame.

        Parameters
        ----------
        text_block : str
            Text block from PRETAB output.

        Returns
        -------
        pd.DataFrame
            Columns: element_id, then one column per table label.

        Raises
        ------
        ValueError
            If a data row is overflowed (asterisks), has an ambiguous or
            non-numeric value, a column count that differs from its header, or
            repeats an element. Such a row was skipped before, so the element
            and any peak it held dropped out of the table.
        """
        records: list[dict] = []
        headers: list[str] = []
        in_data = False
        seen: set[int] = set()

        for line in text_block.splitlines():
            if _PRETAB_HEADER_RE.match(line):
                headers = line.split()  # ELEM, label1, label2, ...
                in_data = True
                continue
            if in_data:
                tokens = line.split()
                if not tokens:
                    in_data = False
                    continue
                if tokens[0].upper().startswith(("MINIMUM", "MAXIMUM")):
                    in_data = False
                    continue
                if not tokens[0].isdigit():
                    raise ValueError(f"PRETAB row requires an element ID: {line.strip()!r}")
                if len(tokens) != len(headers):
                    raise ValueError("PRETAB row column count differs from its header")
                elem_id = int(tokens[0])
                if elem_id in seen:
                    raise ValueError(f"PRETAB duplicate element {elem_id}")
                seen.add(elem_id)
                row: dict[str, Any] = {"element_id": elem_id}
                for col, token in zip(headers[1:], tokens[1:]):
                    row[col] = _listing_number(token, "PRETAB")
                records.append(row)

        if records:
            return pd.DataFrame(records)
        return pd.DataFrame(columns=["element_id"])

    def parse_convergence_history(
        self, output_text: str
    ) -> list[ConvergenceRecord]:
        """Parse convergence iteration data from solve.out.

        Parameters
        ----------
        output_text : str
            Content of ANSYS solve.out file.

        Returns
        -------
        list[ConvergenceRecord]
            Convergence records for each iteration.
        """
        records: list[ConvergenceRecord] = []
        conv_pattern = re.compile(
            rf"FORCE\s+CONVERGENCE\s+VALUE\s*=\s*({_PRNSOL_NUMBER_RE.pattern})\s+"
            rf"CRITERION\s*=\s*({_PRNSOL_NUMBER_RE.pattern})(?=\s|$)",
            re.IGNORECASE,
        )

        current_substep = 0
        current_iter = 0

        for line in output_text.splitlines():
            m_sub = _SUBSTEP_RE.search(line)
            if m_sub:
                current_substep = int(m_sub.group(1))
                current_iter = int(m_sub.group(2))

            m_conv = conv_pattern.search(line)
            if m_conv:
                force, limit = (token.upper().replace("D", "E") for token in m_conv.groups())
                check = _force_check(force, limit)
                records.append(ConvergenceRecord(
                    substep=current_substep,
                    iteration=current_iter,
                    force_convergence=float(force),
                    converged=check.status == "PASS",
                    force_check=check.to_record(),
                ))

        return records

    def extract_max_values(
        self, df: pd.DataFrame, value_col: str = "value"
    ) -> dict[str, float]:
        """Extract max/min statistics from a results DataFrame.

        Parameters
        ----------
        df : pd.DataFrame
            Results DataFrame with numeric value column.
        value_col : str
            Column name to analyze.

        Returns
        -------
        dict[str, float]
            Dictionary with max, min, mean, std values. With no values they
            are NaN: a missing result is not a zero stress.

        Raises
        ------
        ValueError
            If the column holds a missing (NaN) value, which pandas would
            otherwise skip, hiding that node's result.
        """
        if df.empty or value_col not in df.columns:
            nan = float("nan")
            return {"max": nan, "min": nan, "mean": nan, "std": nan}
        if df[value_col].isna().any():
            raise ValueError(f"{value_col} has a missing value; its result is unknown")

        return {
            "max": float(df[value_col].max()),
            "min": float(df[value_col].min()),
            "mean": float(df[value_col].mean()),
            "std": float(df[value_col].std()),
        }

    def extract_stress_summary(self, output_text: str) -> "StressSummary":
        """Extract stress summary from ANSYS output text.

        Parameters
        ----------
        output_text : str
            ANSYS output text content.

        Returns
        -------
        StressSummary
            Populated stress summary.
        """
        summary = StressSummary()
        peak = _largest_maximum(_MAX_SEQV_RE, output_text, "MAXIMUM SEQV")
        if peak:
            summary.max_von_mises_mpa, summary.location_node = peak
        return summary

    def extract_displacements(self, output_text: str) -> "DisplacementSummary":
        """Extract displacement summary from ANSYS output text.

        Parameters
        ----------
        output_text : str
            ANSYS output text content.

        Returns
        -------
        DisplacementSummary
            Populated displacement summary.
        """
        summary = DisplacementSummary()
        peak = _largest_maximum(_MAX_USUM_RE, output_text, "MAXIMUM USUM")
        if peak:
            summary.max_total_mm, summary.location_node = peak
        return summary

    def compare_load_cases(
        self, results: list[tuple[str, str]]
    ) -> list["ComparisonRow"]:
        """Compare results across multiple load cases.

        Parameters
        ----------
        results : list[tuple[str, str]]
            List of (load_case_name, output_text) tuples.

        Returns
        -------
        list[ComparisonRow]
            Comparison table with one row per load case.
        """
        rows: list[ComparisonRow] = []
        for name, text in results:
            summary = self.extract_summary(text)
            rows.append(ComparisonRow(
                load_case_name=name,
                max_stress_mpa=summary.max_von_mises_mpa,
                max_displacement_mm=summary.max_displacement_mm,
                converged=summary.converged,
                total_nodes=summary.total_nodes,
                total_elements=summary.total_elements,
            ))
        return rows

    def parse_result_digest(self, csv_text: str) -> dict[str, float]:
        """Parse the ``*CFOPEN`` digest the screening decks emit (#2094).

        The decks write a single line of flat ``label,value`` pairs::

            max_seqv_mpa,  134.7185,allowable_mpa,  138.0000,uc,   0.97622

        Until this existed nothing in Python read the digest, so the decks
        computed their own acceptance quantity and discarded it. Trailing
        Fortran-style decimal points (``22.``) are accepted, since ``*VWRITE``
        emits integers through a float format.

        Raises
        ------
        ValueError
            If the digest is empty, has incomplete or blank fields, repeats a
            label ignoring case, or contains a number outside the bounded
            decimal grammar. Original label spelling is retained; required
            engineering fields and units remain the consumer's responsibility.
        """
        from digitalmodel.ansys.analysis_evidence import parse_digest

        return {label: float(value) for label, value in parse_digest(csv_text, set()).items()}

    def export_results(
        self, summary: "ResultSummary", format: str = "json"
    ) -> str:
        """Export a ResultSummary to JSON or CSV string.

        Parameters
        ----------
        summary : ResultSummary
            Results summary to export.
        format : str
            Export format: 'json' or 'csv'.

        Returns
        -------
        str
            Formatted result string.
        """
        data = {
            "max_von_mises_mpa": summary.max_von_mises_mpa,
            "max_von_mises_node": summary.max_von_mises_node,
            "max_displacement_mm": summary.max_displacement_mm,
            "max_displacement_node": summary.max_displacement_node,
            "max_principal_stress_mpa": summary.max_principal_stress_mpa,
            "min_principal_stress_mpa": summary.min_principal_stress_mpa,
            "total_reaction_force_n": summary.total_reaction_force_n,
            "total_nodes": summary.total_nodes,
            "total_elements": summary.total_elements,
            "converged": summary.converged,
            "num_substeps": summary.num_substeps,
        }

        if format == "json":
            return json.dumps(data, indent=2)
        else:
            output = io.StringIO()
            writer = csv.DictWriter(output, fieldnames=data.keys())
            writer.writeheader()
            writer.writerow(data)
            return output.getvalue()

    def export_comparison(
        self, rows: list["ComparisonRow"], format: str = "json"
    ) -> str:
        """Export comparison table to JSON or CSV.

        Parameters
        ----------
        rows : list[ComparisonRow]
            Comparison table rows.
        format : str
            Export format: 'json' or 'csv'.

        Returns
        -------
        str
            Formatted comparison string.
        """
        if format == "json":
            data = []
            for row in rows:
                data.append({
                    "load_case": row.load_case_name,
                    "max_stress_mpa": row.max_stress_mpa,
                    "max_displacement_mm": row.max_displacement_mm,
                    "converged": row.converged,
                    "total_nodes": row.total_nodes,
                    "total_elements": row.total_elements,
                })
            return json.dumps(data, indent=2)
        else:
            output = io.StringIO()
            fieldnames = [
                "load_case", "max_stress_mpa", "max_displacement_mm",
                "converged", "total_nodes", "total_elements",
            ]
            writer = csv.DictWriter(output, fieldnames=fieldnames)
            writer.writeheader()
            for row in rows:
                writer.writerow({
                    "load_case": row.load_case_name,
                    "max_stress_mpa": row.max_stress_mpa,
                    "max_displacement_mm": row.max_displacement_mm,
                    "converged": row.converged,
                    "total_nodes": row.total_nodes,
                    "total_elements": row.total_elements,
                })
            return output.getvalue()

