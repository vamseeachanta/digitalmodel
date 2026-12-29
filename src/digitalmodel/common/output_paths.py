"""Validate workflow destinations before creating any output."""

from collections.abc import Iterable
from pathlib import Path, PurePath


def _windows_key(path):
    """Name Windows uses for ``path``: case folded, trailing spaces and periods dropped per component.

    Microsoft, "Naming Files, Paths, and Namespaces": "Do not end a file or directory name with a
    space or a period" and NTFS case sensitivity "is not the default behavior".
    https://learn.microsoft.com/en-us/windows/win32/fileio/naming-a-file
    That Win32 drops the trailing characters, so ``case.json `` and ``case.json.`` open
    ``case.json``, is assumed from the second reader's reproduction, not from that page.
    """
    return tuple(part.rstrip(" .").casefold() for part in Path(path).parts)


def output_paths(cfg, outputs, default_directory, default_summary, *, html=False):
    """Return distinct JSON and optional HTML paths, preserving the configuration.

    cfg and outputs are mappings. Optional configuration paths must be nonempty
    strings or pathlib paths. Output names and their defaults must be nonempty
    strings. When html is True, report_html may name a second output.

    Check supplied names and assembled paths before resolving them. A relative
    name can inherit the configuration directory's Windows prefix. Components
    after the drive or root cannot contain colons or control characters (0–31)
    or end in a space or period, except for "." and "..". Destinations must be
    distinct from each other and the input, including under Windows name rules.

    Microsoft, "File Streams (Local File Systems)": "filename::$DATA" fully specifies the default
    data stream and "is the equivalent of "filename"", and a colon names an alternate stream.
    https://learn.microsoft.com/en-us/windows/win32/fileio/file-streams
    "Naming Files, Paths, and Namespaces" lists the colon, NUL and characters 1 through 31 as reserved.

    Names that start with a Win32 device or extended-length prefix (``\\\\?\\``, ``\\\\.\\`` or
    ``\\??\\``, with either slash) are refused: Windows skips name normalization for them, so
    ``\\\\?\\C:\\dir\\case.json`` opens ``C:\\dir\\case.json`` while ``Path.resolve`` keeps the prefix
    and the comparison below would see two names. Microsoft, "Maximum Path Length Limitation" and
    "Naming Files, Paths, and Namespaces" (section "Win32 Device Namespaces").
    https://learn.microsoft.com/en-us/windows/win32/fileio/maximum-file-path-limitation
    """
    base = output_destination(Path(), "_config_dir_path", cfg.get("_config_dir_path", Path.cwd()))
    directory = output_destination(base, "directory", outputs.get("directory", default_directory))
    summary = output_destination(directory, "summary_json", outputs.get("summary_json", default_summary))
    report = None
    if html and "report_html" in outputs:
        report = output_destination(directory, "report_html", outputs["report_html"])
    source = None
    if "_config_file_path" in cfg:
        source = output_destination(Path(), "_config_file_path", cfg["_config_file_path"])
    files = [summary] if report is None else [summary, report]
    check_distinct_outputs(directory, files, source=source)
    return summary, report


def output_destination(parent: Path, key: str, value: str | PurePath) -> Path:
    """Join a nonblank output name to its parent, refusing Windows aliases.

    Only configuration paths also accept pathlib objects. Check each component
    before resolving the path, including components supplied by the parent.
    """
    if key in ("_config_dir_path", "_config_file_path") and isinstance(value, PurePath):
        value = str(value)
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{key} must be a nonempty path string")
    path = parent / value
    prefixes = ("\\\\?\\", "\\\\.\\", "\\??\\")
    if any(text.replace("/", "\\").startswith(prefixes) for text in (value, str(path))):
        raise ValueError(f"{key} must not use a Windows device or extended-length prefix "
                         "(\\\\?\\, \\\\.\\ or \\??\\); it can alias another file")
    # Treat both separators as component boundaries even on a POSIX worker.
    portable = Path(str(path).replace("\\", "/"))
    for part in portable.parts[1 if portable.anchor else 0:]:
        if part not in (".", "..") and part != part.rstrip(" ."):
            raise ValueError(f"{key} component {part!r} ends in a space or a period, "
                             "which Windows drops; it can alias another file")
        if ":" in part or any(ord(ch) < 32 for ch in part):
            raise ValueError(f"{key} component {part!r} holds a colon or a control character; "
                             "Windows reserves them, and 'name::$DATA' opens 'name'")
    return path


def check_distinct_outputs(
    directory: Path, outputs: Iterable[Path], *, source: Path | None = None
) -> None:
    """Require distinct file paths, including hard links and Windows name aliases."""
    root = directory.resolve()
    paths = [] if source is None else [source.resolve()]
    for path in outputs:
        target = path.resolve()
        if target.is_dir() or target == root:
            raise ValueError(f"{path} must name a file")
        key = _windows_key(target)
        for other in paths:
            other_key = _windows_key(other)
            n = min(len(key), len(other_key))
            if (key[:n] == other_key[:n]
                    or (target.exists() and other.exists() and target.samefile(other))):
                raise ValueError(f"output paths collide: {path} and {other} must be distinct")
        paths.append(target)
