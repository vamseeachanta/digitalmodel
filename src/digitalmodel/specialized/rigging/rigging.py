import json
from numbers import Integral
from pathlib import Path
from tempfile import TemporaryDirectory

from assetutilities.common.data import ReadFromExcel

from digitalmodel.common.workflow_inputs import inputs_not_used

from digitalmodel.specialized.rigging.rigging_components import Slings
from digitalmodel.specialized.rigging.rigging_components import Shackles

read_excel = ReadFromExcel()

slings = Slings()
shackles = Shackles()


class Rigging:
    def __init__(self):
        pass

    def get_rigging_groups(self, cfg=None):
        self.cfg = cfg
        rigging_groups = self.cfg.rigging["groups"]
        resolved_groups = []
        for rigging_group in rigging_groups:
            resolved_groups.append(self.get_rigging_group(rigging_group))
        # Store the resolved per-element vendor records back into the config
        # so the engine emits a meaningful, deterministic output (previously
        # the lookups ran and their results were discarded).
        self.cfg["rigging"]["resolved_groups"] = resolved_groups
        self.cfg["rigging"]["inputs_not_used"] = _inputs_not_used(rigging_groups)
        summary_path = self._write_summary(resolved_groups)
        if summary_path is not None:
            self.cfg["rigging"]["summary_json"] = summary_path
        # Return the cfg so the engine's `cfg_base = ...router/get_rigging_groups`
        # assignment doesn't null the config (was returning None).
        return self.cfg

    def get_rigging_group(self, rigging_group=None):
        rigging_elements = rigging_group["elements"]
        resolved_elements = []
        for rigging in rigging_elements:
            part = rigging.get("part_number")
            resolved = {
                "category": rigging.get("category"),
                "subcategory": rigging.get("subcategory"),
                "part_number": int(part) if isinstance(part, Integral) else part,
            }
            if rigging["category"] == "sling":
                sling, sling_model = self.get_sling(rigging)
                resolved["catalog_record"] = sling
                resolved["model"] = sling_model
            elif rigging["category"] == "shackle":
                resolved["catalog_record"] = self.get_shackle(rigging)
                resolved["model"] = {}
            resolved_elements.append(resolved)
        return {
            "label": rigging_group.get("label"),
            "elements": resolved_elements,
        }

    def get_sling(self, cfg=None):
        # ``Slings.get_sling`` returns a (sling, sling_model) tuple; surface
        # both so the resolved group carries the full vendor record plus the
        # normalised model.
        sling, sling_model = slings.get_sling(cfg)
        return sling, sling_model

    def get_shackle(self, cfg=None):
        return shackles.get_shackle(cfg)

    def _write_summary(self, resolved_groups):
        # Mirror the durable-workflow output convention: write a deterministic
        # JSON summary of the resolved vendor catalog entries to
        # ``results/rigging/`` resolved relative to the input file's directory.
        config_dir = self.cfg.get("_config_dir_path")
        if not config_dir:
            return None
        output_dir = Path(config_dir) / "results" / "rigging"
        output_dir.mkdir(parents=True, exist_ok=True)
        summary_path = output_dir / "rigging_summary.json"
        summary = {"groups": resolved_groups}
        text = json.dumps(summary, indent=2, sort_keys=True) + "\n"
        with TemporaryDirectory(dir=output_dir) as staging:
            staged = Path(staging) / summary_path.name
            staged.write_text(text, encoding="utf-8")
            staged.replace(summary_path)
        return str(summary_path)


# Each element is resolved to its vendor catalog record by category,
# subcategory and part number only; no load, rating check or sling geometry
# is computed (#5415).
ELEMENT_NOT_USED = {
    "wll_mt": (
        "the catalog WLL of the resolved part is reported; the supplied WLL "
        "is not compared with it and no load is checked against it"
    ),
    "length": (
        "no sling geometry or weight is computed; the catalog weight is per "
        "unit length and is not multiplied by the supplied length"
    ),
}


def _inputs_not_used(rigging_groups):
    not_used = []
    for group_index, group in enumerate(rigging_groups):
        label = group.get("label", group_index)
        for index, element in enumerate(group.get("elements") or []):
            not_used += inputs_not_used(
                f"rigging.groups[{label}].elements[{index}]",
                element,
                ELEMENT_NOT_USED,
            )
    return not_used
