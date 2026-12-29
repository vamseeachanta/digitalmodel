# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Invented example platform run through the air-gap screens (#3443).

``data/air_gap_example_platform.yml`` holds one invented, labelled platform:
deck and still-water elevations, a supplied subsidence history to the end of a
target life, a jacking capacity and a deck silhouette. Every value is
illustrative; none is a measurement or a code value.
:func:`screen_example_platform` runs it through
:func:`~digitalmodel.asset_integrity.air_gap.evaluate_sampled_air_gap`,
:func:`~digitalmodel.asset_integrity.air_gap.screen_wave_in_deck` at the last
sample of the target life, and
:func:`~digitalmodel.asset_integrity.air_gap.screen_remediation_options`.
The choice between continue, raise and decommission is not made here.
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

import yaml

from digitalmodel.asset_integrity.air_gap import (
    AirGapBasis,
    DeckSilhouette,
    Elevation,
    SubsidenceSample,
    evaluate_sampled_air_gap,
    screen_remediation_options,
    screen_wave_in_deck,
)

EXAMPLE_PATH = Path(__file__).parent / "data" / "air_gap_example_platform.yml"


class _PlatformLoader(yaml.SafeLoader):
    def construct_mapping(self, node, deep=False):
        self.flatten_mapping(node)
        seen = set()
        for key_node, _ in node.value:
            key = self.construct_object(key_node, deep=deep)
            if key in seen:
                raise ValueError(f"duplicate platform key: {key!r}")
            seen.add(key)
        return super().construct_mapping(node, deep=deep)


def load_example_platform(path: str | Path | None = None) -> dict[str, Any]:
    """Read the example platform; it must be labelled ``invented: true``."""
    with open(path or EXAMPLE_PATH, encoding="utf-8") as fh:
        platform = yaml.load(fh, Loader=_PlatformLoader)
    if not isinstance(platform, dict) or platform.get("invented") is not True:
        raise ValueError("the example platform must be labelled invented: true")
    return platform


def screen_example_platform(path: str | Path | None = None) -> dict[str, Any]:
    """Air-gap history, end-of-life wave-in-deck screen and remediation options."""
    p = load_example_platform(path)
    datum = p["datum"]
    basis = AirGapBasis(
        deck_underside=Elevation(p["deck_underside_m"], datum),
        still_water=Elevation(p["still_water_m"], datum),
        crest_height_m=p["crest_height_m"],
        required_clearance_m=p["required_clearance_m"],
    )
    samples = [SubsidenceSample(label, value) for label, value in p["subsidence_m"].items()]
    through = p["target_life_through"]
    end = next((s for s in samples if s.date_label == through), None)
    if end is None:
        raise ValueError("a subsidence sample must carry target_life_through")
    return {
        "platform": p,
        "history": evaluate_sampled_air_gap(basis, samples),
        "wave_in_deck": screen_wave_in_deck(basis, end.subsidence_m,
                                            DeckSilhouette(**p["deck_silhouette"])),
        "remediation": screen_remediation_options(basis, samples, through,
                                                  p["jacking"]["capacity_m"]),
    }
