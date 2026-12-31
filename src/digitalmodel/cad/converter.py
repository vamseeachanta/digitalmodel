# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""An explicit, shell-free DWG-to-DXF converter interface; no bundled tool."""

import subprocess
import tempfile
import threading
from dataclasses import dataclass, replace
from pathlib import Path
from string import Formatter

from digitalmodel.common import validate

from .dxf import read_dxf
from .models import CadGeometry, CadReadError, LengthUnit


@dataclass(frozen=True)
class DwgConverter:
    """Caller-configured argument vector and retained conversion directory.

    ``command`` contains both ``{input}`` and ``{output}`` placeholders. Other
    fields, format specifications and conversions are refused. No shell is
    used. Supply an absolute executable path or an executable available on PATH.
    The caller supplies a writable scratch directory and a timeout in seconds:
    a real, finite value > 0 and <= ``threading.TIMEOUT_MAX``, the lock-wait
    limit, used as a safe bound for the subprocess wait (on Windows that wait
    takes slightly more, and a far larger value such as 1e300 s wrapped its
    millisecond count and timed out at once). Python and NumPy integers and floats are accepted;
    booleans, None, NaN, text, complex, masked and time values are refused.
    The tool must preserve coordinate values and units in its DXF output.
    """

    command: tuple[str, ...]
    timeout_seconds: float
    work_dir: Path

    def __post_init__(self) -> None:
        if (
            not isinstance(self.command, (tuple, list))
            or not self.command
            or any(
                not isinstance(arg, str) or not arg or "\0" in arg
                for arg in self.command
            )
        ):
            raise CadReadError("Converter command must be a nonempty argument vector")
        fields = set()
        try:
            for arg in self.command:
                for _, field, spec, conversion in Formatter().parse(arg):
                    if field is None:
                        continue
                    if field not in {"input", "output"} or spec or conversion:
                        raise ValueError
                    fields.add(field)
        except ValueError:
            raise CadReadError("Converter command has invalid placeholders") from None
        if fields != {"input", "output"}:
            raise CadReadError(
                "Converter command requires input and output placeholders"
            )
        try:
            timeout = validate.in_range(
                "timeout_seconds", self.timeout_seconds, 0, threading.TIMEOUT_MAX,
                low_inclusive=False,
            )
        except (TypeError, ValueError):
            raise CadReadError(
                "Converter timeout must be finite, positive and at most "
                "threading.TIMEOUT_MAX seconds"
            ) from None
        object.__setattr__(self, "timeout_seconds", timeout)
        object.__setattr__(self, "command", tuple(self.command))
        object.__setattr__(self, "work_dir", Path(self.work_dir))


def read_dwg(
    path: Path, units: LengthUnit | None, converter: DwgConverter
) -> CadGeometry:
    """Convert to a fresh retained DXF then apply the ordinary DXF unit gate.

    Converter diagnostics remain in the supplied scratch directory. Diagnostics
    and command arguments are never included in an exception message. A
    successful converter exit is not evidence of geometric fidelity.
    """
    return replace(read_dxf(convert_dwg(path, converter), units), format="dwg")


def convert_dwg(path: Path, converter: DwgConverter) -> Path:
    """Run the converter once into a fresh scratch subdirectory; return the DXF."""
    if not converter.work_dir.is_dir():
        raise CadReadError("Converter scratch directory does not exist")
    try:
        directory = Path(
            tempfile.mkdtemp(prefix="cad-converter-", dir=converter.work_dir)
        )
        output = directory / "converted.dxf"
        command = [
            arg.format(input=str(path.resolve()), output=str(output.resolve()))
            for arg in converter.command
        ]
        with (directory / "converter.log").open("wb") as log:
            result = subprocess.run(
                command,
                cwd=directory,
                stdin=subprocess.DEVNULL,
                stdout=log,
                stderr=subprocess.STDOUT,
                timeout=converter.timeout_seconds,
                check=False,
            )
    except subprocess.TimeoutExpired:
        raise CadReadError(
            "Converter timed out; inspect retained diagnostics"
        ) from None
    except OSError:
        raise CadReadError("Converter could not start or write its output") from None
    if result.returncode != 0:
        raise CadReadError("Converter failed; inspect retained diagnostics")
    if output.is_symlink() or not output.is_file():
        raise CadReadError("Converter did not create a regular DXF output")
    return output
