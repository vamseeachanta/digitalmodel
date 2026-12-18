"""Publish the registered offline FFS campaign report under docs/api/ffs."""

from pathlib import Path

import yaml

from digitalmodel.asset_integrity.ffs_campaign import run_campaign

ROOT = Path(__file__).resolve().parents[2]


if __name__ == "__main__":
    source = ROOT / "examples/workflows/ffs-campaign-demo/input.yml"
    config = yaml.safe_load(source.read_text(encoding="utf-8"))
    report = run_campaign(config["ffs_campaign"])["report_html"]
    target = ROOT / "docs/api/ffs/ffs-campaign-demo.html"
    target.write_text(report, encoding="utf-8", newline="\n")
