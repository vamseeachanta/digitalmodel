"""Check a batch's destinations before any model is loaded or written."""

from pathlib import Path


def check_outputs(inputs, outputs):
    occupied = {Path(name).resolve() for name in inputs}
    for name in outputs:
        path = Path(name).resolve()
        if path in occupied:
            raise ValueError(f"Output would overwrite another input or output: {path}")
        occupied.add(path)


def check_analysis(files, config):
    for flag in ("static", "dynamic", "save_sim", "save_dat"):
        if flag in config and not isinstance(config[flag], bool):
            raise ValueError(f"{flag} must be a boolean")
    if not config.get("static", True) and not config.get("dynamic", False):
        raise ValueError("Enable static or dynamic analysis")

    outputs = []
    for path in map(Path, files):
        folder = Path(config.get("output_dir") or path.parent)
        if config.get("save_sim", True):
            outputs.append(folder / f"{path.stem}.sim")
        if config.get("save_dat", False):
            outputs.append(folder / f"{path.stem}_processed.dat")
    check_outputs(files, outputs)
