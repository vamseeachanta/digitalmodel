"""Validate workflow destinations before creating any output."""

from pathlib import Path


def output_paths(cfg, outputs, default_directory, default_summary, *, html=False):
    """Return distinct JSON and optional HTML paths, preserving the configuration."""
    def name(key, default):
        value = outputs.get(key, default)
        if not isinstance(value, str) or not value.strip():
            raise ValueError(f"{key} must be a nonempty path string")
        return value

    directory = Path(cfg.get("_config_dir_path", Path.cwd())) / name("directory", default_directory)
    summary = directory / name("summary_json", default_summary)
    report = directory / name("report_html", None) if html and "report_html" in outputs else None
    paths = [Path(cfg["_config_file_path"]).resolve()] if cfg.get("_config_file_path") else []
    for path in (summary, report):
        if path is None:
            continue
        target = path.resolve()
        if target.is_dir() or target == directory.resolve():
            raise ValueError(f"{path} must name a file")
        for other in paths:
            if (target == other or target in other.parents or other in target.parents
                    or (target.exists() and other.exists() and target.samefile(other))):
                raise ValueError("configuration and output paths must be distinct")
        paths.append(target)
    return summary, report
