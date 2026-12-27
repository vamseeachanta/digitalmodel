"""Safe YAML input for field data with unique mapping keys."""

import yaml


class UniqueKeyLoader(yaml.SafeLoader):
    def construct_mapping(self, node, deep=False):
        mapping = super().construct_mapping(node, deep=deep)
        if len(mapping) != len(node.value):
            raise ValueError(f"duplicate YAML key in mapping at line {node.start_mark.line + 1}")
        return mapping
