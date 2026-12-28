"""Standard-report adapter and reproducible generic berth worked example."""

from __future__ import annotations

import argparse
import csv
import hashlib
import json
import math
from pathlib import Path

from digitalmodel.hydrodynamics.berth_mooring import (
    SOURCE_URLS,
    build_campaign,
    drag_load,
    input_digest,
    load_spec,
    write_campaign,
)
from digitalmodel.reporting._metadata import package_code_edition
from digitalmodel.reporting import (
    DocumentMeta,
    Provenance,
    PublicWebCitation,
    ReportSpec,
    Section,
    TableBlock,
    TextBlock,
    render_html,
)
from digitalmodel.common.limits import display_round, within_limit
from digitalmodel.common import validate

NOT_EVALUATED_TEXT = "not evaluated"


def _ratio_text(value: float, digits: int = 2, limit: float = 1.0) -> str:
    """Utilisation for display; a value that would read as the limit gains digits."""
    shown = display_round(value, digits, limit)
    places = digits
    while places < 12 and round(value, places) != shown:
        places += 1
    return f"{value:.{places}f}"


def _response_summary(
    records: list[dict], expected: set[tuple[str, str]]
) -> tuple[str, str]:
    failures = [row for row in records if row["status"] == "FAIL"]
    if failures:
        governing = max(failures, key=lambda row: row["utilisation"])
        return "FAIL", (
            f" Governing case {governing['case']}, object {governing['object']}, "
            f"utilisation **{_ratio_text(governing['utilisation'])}**."
        )
    if len(records) != len(expected) or {
        (row["case"], row["object"]) for row in records
    } != expected:
        return "NOT_EVALUATED", ""
    if not records or any(
        row["status"] != "PASS"
        or row["peak_kn"] is None
        or row["allowable_kn"] is None
        or not row["criterion_source"]
        for row in records
    ):
        return "NOT_EVALUATED", ""
    return "PASS", ""


def _check_manifest(spec: dict, manifest: dict) -> None:
    """Refuse a manifest that does not belong to the input or contradicts itself.

    The stored criterion, utilisation and status of each row are recomputed from
    the input and the stored peak (HY-22). Applied magnitudes and supplied
    responses are finite nonnegative reals. Passage dimensions and supplied
    allowables are positive. Environmental switches are booleans.
    """
    if manifest["input_sha256"] != input_digest(spec):
        raise ValueError("manifest input digest does not match the report input")

    for case in manifest.get("cases", ()):
        for field in ("speed_m_s", "separation_m"):
            validate.positive(field, case[field])
        for field in ("wind", "current"):
            if not isinstance(case[field], bool):
                raise ValueError(f"{field} must be a boolean")
        peaks = case["peak_force_n"]
        for peak in (peaks["surge_n"], peaks["sway_n"], case["peak_yaw_nm"]):
            validate.non_negative("applied peak", peak)
    for row in manifest["response"]:
        label = f"response row {row['case']} / {row['object']}"
        peak = row["peak_kn"]
        if peak is not None:
            peak = validate.non_negative(f"{label}: peak_kn", peak)
        criterion = spec["criteria"].get(row["object"])
        allowable = None if criterion is None else criterion["allowable_kn"]
        source = None if criterion is None else criterion["source"]
        if row["allowable_kn"] is not None:
            validate.positive(f"{label}: allowable_kn", row["allowable_kn"])
        if row["allowable_kn"] != allowable or row["criterion_source"] != source:
            raise ValueError(f"{label}: criterion does not match the report input")
        if peak is None or allowable is None:
            status, utilisation = "NOT_EVALUATED", None
        else:
            status = "PASS" if within_limit(peak, allowable) else "FAIL"
            utilisation = peak / allowable
        if row["status"] != status:
            raise ValueError(f"{label}: stored status {row['status']}, recomputed {status}")
        stored = row["utilisation"]
        if stored is not None:
            stored = validate.non_negative(f"{label}: utilisation", stored)
        if (stored is None) != (utilisation is None) or (
            stored is not None and not math.isclose(stored, utilisation, rel_tol=1e-9)
        ):
            raise ValueError(f"{label}: stored utilisation does not match peak / allowable")


def build_report(spec: dict, manifest: dict) -> ReportSpec:
    """Build a standard report with a revision table directly after summary.

    Raises ValueError when the manifest was not produced from ``spec`` or a
    stored status differs from the one its own peak and allowable give.

    Native preparation is separate from coupled response. Force peaks are
    sampled applied-load peaks, not line/fender loads and not continuous peaks.
    A pass requires a validated berth specification and matching applied and
    response records for every planned case, with finite nonnegative peaks.
    """
    try:
        _check_manifest(spec, manifest)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    wind, current = drag_load(spec["wind"]), drag_load(spec["current"])
    total = [a + b for a, b in zip(wind, current)]

    # BIPM SI Brochure, 9th ed. (2019), SI prefixes: kilo=10^3.
    def kn(value):
        scaled = value / 1000
        if scaled == 0:
            return "0.00"
        exponent = math.floor(math.log10(abs(scaled)))
        if exponent < -2 or exponent >= 3:
            return f"{scaled:.2e}"
        return f"{scaled:.{2 - exponent}f}"

    def section(key, title, *blocks):
        return Section(key=key, title=title, blocks=list(blocks))

    rows = [
        [
            c["name"],
            str(float(c["speed_m_s"])),
            f"{c['separation_m']:.1f}",
            str(c["wind"]),
            str(c["current"]),
            kn(c["peak_force_n"]["surge_n"]),
            kn(c["peak_force_n"]["sway_n"]),
            kn(c["peak_yaw_nm"]),
            "NOT_EVALUATED",
        ]
        for c in manifest["cases"]
    ]
    source_lines = "\n\n".join(f"{key}: {url}" for key, url in SOURCE_URLS.items())
    assumptions = [[key, value] for key, value in spec["basis"].items()]
    response_rows = [
        [
            r["case"],
            r["object"],
            NOT_EVALUATED_TEXT if r["peak_kn"] is None else f"{r['peak_kn']:.1f}",
            "not supplied" if r["allowable_kn"] is None else f"{r['allowable_kn']:.1f}",
            NOT_EVALUATED_TEXT if r["utilisation"] is None else _ratio_text(r["utilisation"]),
            r["status"],
            r["criterion_source"] or "not supplied",
        ]
        for r in manifest["response"]
    ]
    version = manifest["solver_version"] or "not supplied"
    campaign = build_campaign(spec)
    expected = {
        (case["name"], item["name"])
        for case in campaign
        for item in spec["lines"] + spec["fenders"]
    }
    response_status, governing_response = _response_summary(manifest["response"], expected)
    # A known failure still governs incomplete evidence. A pass needs both
    # the applied cases and the independent case/object response inventory.
    fields = ("name", "speed_m_s", "separation_m", "wind", "current")
    planned = {tuple(c[k] for k in fields) for c in campaign}
    applied = {tuple(c[k] for k in fields) for c in manifest["cases"]}
    if response_status == "PASS" and (len(rows) != len(campaign) or applied != planned):
        response_status = "NOT_EVALUATED"
    revision_rows = [
        [
            "00", "2026-10-20",
            "Initial generic preparation to expose inputs, methods and pending response.",
        ],
        [
            "01", "2026-10-20",
            "Refined passage sampling, corrected response summary and clarified pending qualification.",
        ],
        [
            "02", "2026-10-25",
            "Registered public equation references and preserved small input factors in worked arithmetic.",
        ],
    ]
    calculations = []
    for key, load in (("wind", wind), ("current", current)):
        data = spec[key]
        speed = math.hypot(*data["velocity_m_s"])
        calculations.append(
            f"{key}: |F| = 0.5 x {data['density_kg_m3']} x {data['area_m2']} "
            f"x {data['coefficient']} x {speed} squared = "
            f"{kn(math.hypot(*load[:2]))} kN; "
            f"Mz = {data['application_m'][0]} x {kn(load[1])} "
            f"- {data['application_m'][1]} x {kn(load[0])} = {kn(load[2])} kN m."
        )
    return ReportSpec(
        document=DocumentMeta(
            number="B0000-RPT-013-02",
            revision="02",
            title="Generic berth mooring analysis",
            project="Generic example",
            client="Not applicable",
            date="2026-10-25",
            revision_history=[
                {"rev": rev, "date": date, "description": description}
                for rev, date, description in revision_rows
            ],
        ),
        citations=[
            PublicWebCitation(
                code_id="Drag Equation", publisher="NASA",
                revision="Public web edition", section="Drag equation",
                url=SOURCE_URLS["drag"], retrieved="2026-10-20",
                note="Dynamic-pressure relation only; no coefficient values adopted.",
            ),
            PublicWebCitation(
                code_id="Links: Data", publisher="Orcina",
                revision="Public web edition", section="Tethers and springs",
                url=SOURCE_URLS["links"], retrieved="2026-10-20",
                note="Tether and spring laws only; no stiffness or capacity values adopted.",
            ),
        ],
        provenance=Provenance(
            code_edition=package_code_edition(),
            units_system="SI",
            validated_path="screening",
        ).add(
            "calculation",
            "generic-berth-input",
            digest="sha256:" + manifest["input_sha256"],
            description="Explicit assumed inputs; no restricted model values",
        ),
        input_echo=spec,
        sections=[
            section(
                "summary",
                "Summary",
                TextBlock(
                    markdown=(
                        f"{len(manifest['cases'])} generic berth cases are prepared. Steady combined sway is **{kn(total[1])} kN** "
                        f"and yaw moment **{kn(total[2])} kN m**. These are applied loads. "
                        f"Line/fender response: **{response_status}**.{governing_response} Equilibrium and applied-load wiring "
                        "are **NOT_EVALUATED**. Preparation alone does not establish design acceptance."
                    )
                ),
            ),
            section(
                "revision",
                "Revision history",
                TableBlock(
                    title="Document revision history",
                    columns=["Revision", "Date", "What changed and why"],
                    rows=revision_rows,
                ),
            ),
            section(
                "objective",
                "Objective",
                TextBlock(
                    markdown=(
                        "Prepare a generic moored body at a berth with mooring links and fenders, "
                        "wind, current and a parallel passing-load history. The result is a "
                        "review package for later load wiring and licensed response analysis."
                    )
                ),
            ),
            section(
                "inputs",
                "Design data and assumptions",
                TableBlock(
                    title="Input assumptions and sources",
                    columns=["Input group", "Basis"], rows=assumptions
                ),
                TextBlock(
                    markdown=(
                        "The complete input echo follows the report. All physical inputs are "
                        "assumed, based on previous experience. No value from the provenance-unknown "
                        "mooring/fender model group is used. The vendor fender example was inspected "
                        "for object conventions only; no vendor model is redistributed. "
                        "The existing passing sample is a layout reference, not a parameter source."
                    )
                ),
            ),
            section(
                "method",
                "Analysis methodology",
                TextBlock(
                    markdown=(
                        "**Steady load:** F = rho Cd A |v| v / 2; Mz = x Fy - y Fx. "
                        "NASA Drag Equation, public web edition retrieved 2026-10-20. "
                        "The single supplied area and coefficient form an isotropic screen; "
                        "directional wind/current coefficients are not inferred. Velocity points toward the force.\n\n"
                        "**Passage:** stagger(t) = initial_stagger + speed t. The existing closed-form "
                        "passing-force implementation uses parabolic sectional areas and the finite-depth "
                        "image sum documented in the repository's 1975-method note. Its numerical settings "
                        "are explicit inputs. The passing track is +y and the quay is -y; yaw is right handed. "
                        "Forces are summed in a fixed initial body frame. Bank/channel effects, "
                        "current-passage interaction and moving-hull feedback are excluded.\n\n"
                        "**Passage sampling:** requested times are retained and time_step_s is an upper bound. "
                        "Faster cases are refined to the same target stagger increment as the slowest passage; "
                        "interval subdivision may produce smaller increments for irregular requested times. "
                        "This finer spatial sampling does not establish peak convergence.\n\n"
                        "**Mooring links:** T = EA (length - unstretched_length) / unstretched_length "
                        "in tension, otherwise zero. **Fenders:** linear interpolation of supplied "
                        "length/tension points, with negative tension indicating compression. Orcina Links: Data, "
                        "public web edition retrieved 2026-10-20. Zero damping is an explicit exclusion.\n\n"
                        "**Acceptance:** sampled maximum tensile/compressive magnitude divided by a supplied "
                        "allowable is utilisation. PASS requires peak <= allowable. Every allowable needs a "
                        "source. Missing allowable or response is NOT_EVALUATED. No licensed-standard limit is inferred."
                    )
                ),
            ),
            section(
                "answer",
                "Worked answer",
                TableBlock(
                    title="Steady applied-load contributions",
                    columns=["Steady contribution", "Surge kN", "Sway kN", "Yaw kN m"],
                    rows=[
                        [name, *[kn(x) for x in load]]
                        for name, load in [
                            ("Wind", wind),
                            ("Current", current),
                            ("Combined", total),
                        ]
                    ],
                ),
                TextBlock(
                    markdown=(
                        "Hand calculation from the supplied inputs (applied loads shown to three significant figures): "
                        + " ".join(calculations)
                        + f" Combined sway = {kn(total[1])} kN and yaw = {kn(total[2])} kN m. "
                        "All numbers are example inputs, not recommended coefficients. "
                        "The table below adds computed passing loads at the specified samples. "
                        "Each component peak may occur at a different time."
                    )
                ),
            ),
            section(
                "cases",
                "Case table and sampled applied loads",
                TableBlock(
                    title="Sampled applied-load peaks: unconverged sampling and image sum",
                    columns=[
                        "Case",
                        "Speed m/s",
                        "Separation m",
                        "Wind",
                        "Current",
                        "Peak surge kN",
                        "Peak sway kN",
                        "Peak yaw kN m",
                        "Coupled response",
                    ],
                    rows=rows,
                ),
            ),
            section(
                "response",
                "Stored line and fender loads",
                TextBlock(
                    markdown=f"Recorded solver version: {version}. Results are exported sample magnitudes."
                ),
                TableBlock(
                    title="Response against supplied criteria",
                    columns=[
                        "Case",
                        "Object",
                        "Peak kN",
                        "Allowable kN",
                        "Utilisation",
                        "Status",
                        "Criterion source",
                    ],
                    rows=response_rows,
                ),
            ),
            section(
                "validation",
                "Validation status",
                TextBlock(
                    markdown=(
                        "Independent hand checks cover steady drag, moment, time mapping, superposition "
                        "and utilisation. Passing-force symmetry and speed-squared scaling are checked; "
                        "the inherited module retains its existing regression tests. Generated native review "
                        "models pass repository structural YAML validation. This is not solver load attestation "
                        "or physical validation of the example. Sampling and image-sum convergence for this "
                        "example are NOT_EVALUATED. Stored results, when supplied, require the exact input digest "
                        "and one solver version; this checks consistency, not authenticity or solver convergence."
                    )
                ),
            ),
            section(
                "forward",
                "Way forward",
                TextBlock(
                    markdown=(
                        "Supply sourced allowable line tensions, fender reactions and any displacement or "
                        "compression limits. Qualify hydrodynamic inertia/damping and initial equilibrium. "
                        "Roll/pitch inertia is NOT_EVALUATED; the null placeholders must be replaced with "
                        "qualified values before solver loading. "
                        "Wire the CSV loads to vessel applied loads, converting N to kN and N m to kN m, "
                        "and retain the fixed global axes during rotations. Load and solve the twelve cases "
                        "only under separate authorisation on a recorded solver version. Export nonnegative "
                        "line tensile/fender compression magnitudes in kN for every case and object; the "
                        "stored-result evaluator checks completeness and supplied limits. Refine the target "
                        "stagger increment below the slowest passage's speed times time_step_s, keeping "
                        "time_step_s as an upper bound and refining faster cases to the same target increment. "
                        "Record peak convergence with finer spatial sampling and image sums before treating "
                        "sampled peaks as governing."
                    )
                ),
            ),
            section("refs", "Sources", TextBlock(markdown=source_lines)),
        ],
    )


def write_example(
    input_path: Path, destination: Path, *, stored: dict | None = None
) -> None:
    """Build the campaign, case table and report without any solver binding."""
    spec = load_spec(input_path)
    destination = Path(destination)
    names = ["manifest.json", "case-table.csv", "report.html"]
    for case in build_campaign(spec):
        names.extend([case["name"] + ".yml", case["name"] + ".csv"])
    source = Path(input_path).resolve()
    for name in names:
        target = destination / name
        if target.resolve() == source or (target.exists() and target.samefile(source)):
            raise ValueError(f"berth output {name} would overwrite the input")
    manifest = write_campaign(spec, destination, stored=stored)
    with (destination / "case-table.csv").open("w", newline="") as stream:
        fields = [
            "name",
            "speed_m_s",
            "separation_m",
            "wind",
            "current",
            "model",
            "history",
            "coupled_response",
            "applied_load_wiring",
        ]
        writer = csv.DictWriter(
            stream, fieldnames=fields, extrasaction="ignore", lineterminator="\n"
        )
        writer.writeheader()
        writer.writerows(manifest["cases"])
    (destination / "report.html").write_text(render_html(build_report(spec, manifest)))
    # The report and case table are also content-addressed; no absolute paths.
    for name in ("report.html", "case-table.csv"):
        manifest["artifacts"][name] = hashlib.sha256(
            (destination / name).read_bytes()
        ).hexdigest()
    (destination / "manifest.json").write_text(
        json.dumps(manifest, indent=2, allow_nan=False) + "\n"
    )


def main() -> None:
    """Write the example to an explicitly selected output folder."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("input", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument(
        "--results", type=Path, help="Exported result JSON; no solver is invoked"
    )
    args = parser.parse_args()
    stored = None if args.results is None else json.loads(args.results.read_text())
    write_example(args.input, args.output, stored=stored)


if __name__ == "__main__":
    main()
