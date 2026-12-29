"""Offline public incident sections for module reports. Never render free-form names."""

from __future__ import annotations

from datetime import date
from html import escape
from pathlib import Path
from typing import Annotated, Literal, NamedTuple

from pydantic import (
    BaseModel,
    ConfigDict,
    Field,
    NonNegativeInt,
    PositiveInt,
    field_validator,
    model_validator,
)

INPUTS = (
    "src/digitalmodel/reporting/public_incidents.py",
    "docs/reports/hse-incidents.json",
)
SNAPSHOT = Path(__file__).resolve().parents[3] / INPUTS[1]
# Recheck the full match sets before carrying exclusions into a new extract.
REVIEWED_TABLE = "58cb0379c36017aede0b47ad3588db8c86f77eac3f7d47f3af927e7b45ee4faf"
INVESTIGATED_GAPS = {
    "well_barriers": (
        "<p>The well-control count uses the BSEE list retrieved on 19 December 2026.</p>",
        "<p>The BSEE list downloaded on 22 October 2026 does not contain the blowout "
        "of 20 April 2010 in block MC 252, which was investigated separately "
        '(<a href="https://www.bsee.gov/sites/bsee.gov/files/reports/safety/dwhfinal.pdf">'
        "Report Regarding the Causes of the April 20, 2010 … Well Blowout</a>, "
        "BOEMRE, 2011).</p>",
        "<p>The count excludes the loss of well control on 23 July 2013 in block ST 220. "
        "The October list records only “Required Muster” "
        '(<a href="https://www.bsee.gov/sites/bsee.gov/files/panel-investigation/'
        'incident-and-investigations/st-220-panel-report9-8-2015.pdf">BSEE Panel 2015-02</a>).</p>',
    ),
    "subsea_pipeline": (
        "<p>The count excludes the subsea jumper leak of 11 May 2016 in block GC 248. "
        "The 22 October 2026 BSEE list records only “Pollution” on 12 May 2016 "
        '(<a href="https://www.bsee.gov/newsroom/latest-news/statements-and-releases/'
        'press-releases/bsee-releases-panel-investigation-2">BSEE panel findings, 2018</a>).</p>',
    ),
}
BSEE = "bsee_incident_investigations"
PHMSA = "phmsa_hazardous_liquid"
SOURCES = {
    BSEE: (
        "BSEE investigations",
        "https://www.data.bsee.gov/Other/Files/IncInvRawData.zip",
    ),
    PHMSA: (
        "PHMSA hazardous liquids (curated Kaggle copy)",
        "https://www.kaggle.com/datasets/usdot/pipeline-accidents",
    ),
}
CAUSES = {
    "not_stated": "Not stated",
    "material_weld_or_equipment_failure": "Material, weld or equipment failure",
    "corrosion_external": "External corrosion",
    "outside_force": "Outside force or third-party damage",
    "corrosion_internal": "Internal corrosion",
    "incorrect_operation": "Incorrect operation",
    "natural_force": "Natural force damage",
    "other": "Other",
    "unknown": "Unknown",
}
# A new phrase needs review before publication, even if the upstream field is public.
EVENT_TERMS = {
    "Pollution",
    "Incident >$25K",
    "BLACK OUT– DRIFT OFF- EDS",
    "Mooring line",
    "Capsized",
    "Mooring Failure",
    "Emergency Disconnect(Drift Off",
    "Riser Emergency Disconnect",
    "Riser Disconnect",
    "Blowout",
    "Accidental riser disconnect",
    "Accidental Riser Disconnect",
    "Subsea Leak",
    "Pipeline Leak",
    "Hazardous liquid pipeline accident report",
    "kick occurrence",
    "Well Control Event, shut-in",
    "Fatality",
    "Injury",
    "Other Injury",
    "Required Evacuation",
    "Crane",
    "RW/JT (>3 days)",
    "Other Lifting Device",
}


class Pilot(NamedTuple):
    mode: str
    scope: str
    check: str
    gap: str


PILOTS = {
    "mooring_analysis": Pilot(
        "mooring_station_keeping",
        "events coded as loss of station or mooring failure",
        "Table 7.2 compares minimum breaking load with peak line tension before and "
        "after line loss. The damaged case scales tension without solving for the "
        "new vessel position. A drift-off record alone cannot establish line fatigue.",
        "US Coast Guard MISLE casualty records could distinguish anchor drag from loss of position after a blackout.",
    ),
    "drilling_riser": Pilot(
        "riser_disconnect",
        "riser disconnect events",
        "The source does not always state whether a disconnect was planned. "
        "The selection excludes production risers and includes disconnects where the riser type is unknown. "
        "The drift-off check subtracts elapsed time and the emergency disconnect duration "
        "from the time to the watch circle. A negative margin leaves too little time to "
        "disconnect under the assumed drift. These events do not establish fatigue.",
        "IADC drilling incident records could distinguish a commanded disconnect from connector failure.",
    ),
    "subsea_pipeline": Pilot(
        "pipeline_damage",
        "offshore pipeline incidents and subsea leaks",
        "A subsea leak entry alone does not identify the leaking equipment. "
        "The pressure containment check uses wall thickness to calculate burst capacity. "
        "Using measured remaining wall for corrosion assumes uniform wall thickness. "
        "This screen cannot assess local defects, detect a leak or verify valve position.",
        "PHMSA offshore gas records and more recent hazardous liquid reports could add causes and equipment details.",
    ),
    "well_barriers": Pilot(
        "well_control",
        "kicks, blowouts and other well-control events",
        "The well-state check counts independent, verified barrier envelopes. "
        "Review shared elements on each path to surface when a barrier is unavailable. "
        "A kick alone does not identify a failed barrier.",
        "Blowout investigation files and IADC drilling records could identify the failed element and the well state.",
    ),
    "jumper_installation": Pilot(
        "lifting_rigging",
        "lifting, rigging and dropped-object events across equipment types",
        "Compare lift-off and splash-zone loads with crane safe working load, then check "
        "lowering tension against the wire limit. These checks omit slack wire and snap "
        "loads. The records do not identify jumper lifts specifically.",
        "IMCA lifting safety flashes could identify rigging, release and load-control failures.",
    ),
}


class _Record(BaseModel):
    model_config = ConfigDict(extra="forbid", strict=True)


Digest = Annotated[str, Field(pattern=r"^[0-9a-f]{64}$")]


class Source(_Record):
    url: str
    retrieved: date
    sha256: Digest
    records_read: PositiveInt
    first_date: date
    last_date: date


class Incident(_Record):
    line: Annotated[int, Field(ge=2)]
    source: str
    date: date
    place: Annotated[str, Field(pattern=r"^([A-Z]{2} [A-Z]?[0-9]{1,4}|offshore)$")]
    event: str
    cause: str
    cause_detail: Literal["INCORRECT OPERATION / INCORRECT VALVE POSITION"] | None = (
        None
    )
    fire: bool | None = None

    @field_validator("event")
    @classmethod
    def reviewed_event(cls, text):
        if not set(text.split(" - ")) <= EVENT_TERMS:
            raise ValueError("unreviewed incident wording")
        return text


class Matches(_Record):
    matched: dict[str, NonNegativeInt]
    first_date: date | None = None
    last_date: date | None = None
    newest: list[Incident] = []
    most_severe: list[Incident] = []
    causes: dict[str, PositiveInt] = {}


class Snapshot(_Record):
    worldenergydata_commit: Annotated[str, Field(pattern=r"^[0-9a-f]{40}$")]
    table_sha256: Digest
    sources: dict[str, Source]
    modes: dict[str, Matches]

    @model_validator(mode="after")
    def check_records(self):
        if self.sources.keys() != SOURCES.keys():
            raise ValueError("unexpected public sources")
        for key, source in self.sources.items():
            if (
                source.url != SOURCES[key][1]
                or not source.first_date <= source.last_date <= source.retrieved
            ):
                raise ValueError("invalid source or retrieval date")
        for group in self.modes.values():
            for key, count in group.matched.items():
                if key not in SOURCES or count > self.sources[key].records_read:
                    raise ValueError("invalid source count")
            if not group.causes.keys() <= CAUSES.keys():
                raise ValueError("unreviewed cause")
            for record in group.newest + group.most_severe:
                allowed = group.causes if record.source == PHMSA else {"not_stated"}
                if (record.source == PHMSA) != bool(record.cause_detail):
                    raise ValueError("missing or misattributed cause detail")
                if not group.matched.get(record.source) or record.cause not in allowed:
                    raise ValueError("unknown incident source or cause")
                if (
                    not group.first_date
                    or not group.last_date
                    or not group.first_date <= record.date <= group.last_date
                ):
                    raise ValueError("incident date outside matched period")
        for pilot in PILOTS.values():
            group = self.modes[pilot.mode]
            total = sum(group.matched.values())
            if (
                len(group.newest) != min(total, 2)
                or len(group.most_severe) != min(max(total - 2, 0), 2)
                or len({r.line for r in group.newest + group.most_severe})
                != min(total, 4)
                or sum(group.causes.values()) != group.matched.get(PHMSA, 0)
                or (total and group.newest[0].date != group.last_date)
            ):
                raise ValueError(f"inconsistent selections for {pilot.mode}")
        return self


def public_incident_record(module: str, snapshot: Path = SNAPSHOT) -> str:
    """Render a registered pilot name and a Path to a reviewed JSON snapshot."""
    if not isinstance(module, str) or module not in PILOTS:
        raise ValueError("module must name a public incident pilot")
    if not isinstance(snapshot, Path):
        raise TypeError("snapshot must be a Path")
    pilot = PILOTS[module]
    data = Snapshot.model_validate_json(snapshot.read_bytes())
    group = data.modes[pilot.mode]
    total = sum(group.matched.values())
    base = f"https://github.com/vamseeachanta/worldenergydata/blob/{data.worldenergydata_commit}"
    csv = f"{base}/data/modules/hse/equipment_failures/offshore_equipment_failures.csv?plain=1"
    noun = "record" if total == 1 else "records"
    parts = [
        '<section id="public-incident-record">',
        "<h3>Public incident record</h3>",
        f"<p><strong>{total} {noun} matched</strong> for {pilot.scope} "
        f"from {group.first_date} to {group.last_date}.</p>"
        if total
        else f"<p>No records matched for {pilot.scope}. The incident history is not established.</p>",
        *(
            INVESTIGATED_GAPS.get(module, ())
            if data.table_sha256 == REVIEWED_TABLE
            else ()
        ),
        "<table><thead><tr><th>Source</th><th>Period covered</th><th>Records read</th>"
        "<th>Matched</th><th>Retrieved</th></tr></thead><tbody>",
    ]
    for key, count in group.matched.items():
        src = data.sources[key]
        parts.append(
            f'<tr><td><a href="{escape(src.url)}">{SOURCES[key][0]}</a></td>'
            f"<td>{src.first_date} to {src.last_date}</td><td>{src.records_read}</td>"
            f"<td>{count}</td><td>{src.retrieved}</td></tr>"
        )
    parts.append(
        '</tbody></table><p class="caption">The period ends on the latest event date '
        "in each source. The retrieval date identifies the copy used.</p>"
    )
    if total:
        end = max(data.sources[key].last_date for key in group.matched)
        latest = group.last_date
        years = (
            end.year - latest.year - ((end.month, end.day) < (latest.month, latest.day))
        )
        if years >= 3:
            parts.append(
                f"<p>The source has no matching entry after {latest}, "
                "but this does not show that no further events occurred.</p>"
            )
        parts.append(
            "<table><thead><tr><th>Selection</th><th>Date</th><th>Block or place</th>"
            "<th>Event type as recorded</th><th>Recorded cause</th><th>Record</th></tr></thead><tbody>"
        )
        for label, picks in (
            ("Newest", group.newest),
            ("Most severe", group.most_severe),
        ):
            for r in picks:
                agency = "BSEE" if r.source == BSEE else "PHMSA"
                cause = (
                    r.cause_detail.capitalize() if r.cause_detail else CAUSES[r.cause]
                )
                selection = f"{label} (fire)" if r.fire else label
                parts.append(
                    f"<tr><td>{selection}</td><td>{r.date}</td><td>{escape(r.place)}</td>"
                    f"<td>{escape(r.event)}</td><td>{escape(cause)}</td>"
                    f'<td><a href="{csv}#L{r.line}">{agency} row {r.line}</a></td></tr>'
                )
        parts.append(
            '</tbody></table><p class="caption">The severity selection excludes the two newest records. '
            "Each event takes its highest matching rank. The order starts with fatality, "
            "then capsize, blowout or explosion, then fire. Next come lost time or required "
            "evacuation, followed by pollution, spill, H2S or gas release, then injury or RW/JT, "
            "then damage over $25,000, with other events last. Newer events break ties.</p>"
        )
    parts.append(
        "<p><strong>Recorded cause.</strong> BSEE lists event types without a cause field. "
        "The underlying cause is not established from those entries.</p>"
    )
    if group.causes:
        parts.append(
            "<table><thead><tr><th>PHMSA cause code</th><th>Offshore records</th></tr></thead><tbody>"
        )
        for code, n in group.causes.items():
            parts.append(f"<tr><td>{CAUSES[code]}</td><td>{n}</td></tr>")
        parts.append(
            '</tbody></table><p class="caption">Only offshore records enter the selection. '
            "PHMSA severity uses the coded consequences, including fire and pollution.</p>"
        )
    parts.extend(
        [
            f'<p><strong>Check in this module.</strong> {pilot.check} <a href="#s5">Worked calculation</a></p>',
            "<p><strong>Limits.</strong> Rules match recorded event types and equipment fields. "
            "Counts cover distinct source records. Generic injury or cost entries can omit the equipment.</p>",
            f"<p><strong>Sources not held.</strong> {pilot.gap} "
            f'<a href="{base}/docs/hse/source-inventory.md">Source inventory</a></p>',
            f"<p>Data and matching code from worldenergydata at <code>{data.worldenergydata_commit[:12]}</code>. "
            '<a href="../../hse-incidents.json">Records and source hashes</a></p>',
            "</section>",
        ]
    )
    return "\n".join(parts)
