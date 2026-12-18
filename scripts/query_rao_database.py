"""List the geometries and source workbooks in the persisted RAO database.

Run: PYTHONPATH=src uv run --no-sources python scripts/query_rao_database.py
"""

from pathlib import Path

from digitalmodel.hydrodynamics.hull_library.rao_database import RAODatabase


def main() -> int:
    db = RAODatabase()
    db.load_from_disk(Path(__file__).resolve().parents[1] / "data/rao_database.parquet")

    row = "{:<20}  {:>11}  {:>8}  {}"
    print(row.format("Variation ID", "Frequencies", "Headings", "Source workbooks"))
    for entry in db.query({}):
        data = entry.rao_data
        workbooks = ", ".join(
            Path(source["path"]).name for source in entry.metadata["sources"]
        )
        print(
            row.format(
                entry.variation_id, len(data.frequencies), len(data.directions), workbooks
            )
        )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
