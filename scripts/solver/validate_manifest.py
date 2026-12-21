"""Validate or submit flat, portable solver bundles. No solver imports here."""

import argparse
import hashlib
import re
import shutil
import tempfile
from dataclasses import dataclass
from pathlib import Path, PureWindowsPath

import yaml

ROOT = Path(__file__).resolve().parents[2]
SCHEMA = yaml.safe_load((ROOT / "config/solver-queue/job-schema.yaml").read_bytes())


class ManifestLoader(yaml.SafeLoader):
    def construct_mapping(self, node, deep=False):
        result = super().construct_mapping(node, deep=deep)
        if len(result) != len(node.value):
            raise ValueError("duplicate key in job.yaml")
        return result


@dataclass(frozen=True)
class Job:
    solver: str
    input: str
    attachments: tuple[str, ...]

    @property
    def spec(self):
        return SCHEMA["solvers"][self.solver]

    @property
    def output(self):
        return Path(self.input).with_suffix(self.spec["output_extension"]).name

    @property
    def files(self):
        return ("job.yaml", self.input, *self.attachments)


def is_reserved(name):
    # PurePath.is_reserved is deprecated from Python 3.13; ntpath.isreserved replaces it.
    import ntpath

    if hasattr(ntpath, "isreserved"):
        return ntpath.isreserved(name)
    return PureWindowsPath(name).is_reserved()


def digest(file):
    return hashlib.sha256(file.read_bytes()).hexdigest()


def check_references(job, folder):
    """Refuse a text model that loads code or a file the bundle does not declare."""
    if Path(job.input).suffix.lower() not in (".yml", ".yaml"):
        return
    code = {key.lower() for key in SCHEMA["code_keys"]}
    include = {key.lower() for key in SCHEMA["include_keys"]}
    declared = {name.lower() for name in job.files}
    for name in job.files[1:]:
        if Path(name).suffix.lower() not in (".yml", ".yaml"):
            continue
        text = (folder / name).read_text(encoding="utf-8-sig", errors="replace")
        for key, value in re.findall(r"^[ \t-]*[\"']?(\w+)[\"']?[ \t]*:[ \t]*(.*)$", text, re.M):
            if key.lower() in code:
                raise ValueError(f"{name}: {key} loads code and is not allowed")
            value = value.split(" #")[0].strip().strip("\"'")
            if key.lower() in include and value.lower() not in declared:
                raise ValueError(f"{name}: {key} must name a declared file, not {value!r}")


def check_name(name, pattern):
    if (
        not isinstance(name, str)
        or not re.fullmatch(SCHEMA[pattern], name)
        or is_reserved(name)
    ):
        raise ValueError(f"invalid {pattern} {name!r} (expected {SCHEMA[pattern]})")


def validate_manifest(path: Path) -> Job:
    folder = path.parent
    check_name(folder.name, "job_id")
    if folder.is_symlink() or not folder.is_dir():
        raise ValueError("expected a job directory, no links")
    if path.name != "job.yaml" or path.is_symlink() or not path.is_file():
        raise ValueError("missing regular job.yaml")
    try:
        data = yaml.load(path.read_bytes(), Loader=ManifestLoader)
    except (yaml.YAMLError, RecursionError, OverflowError) as exc:
        raise ValueError(f"invalid job.yaml: {exc}") from exc
    if not isinstance(data, dict) or not set(SCHEMA["required"]) <= data.keys():
        raise ValueError("job.yaml requires solver and input")
    if data.keys() - set(SCHEMA["required"] + SCHEMA["optional"]):
        raise ValueError("only solver, input, attachments and sha256 are allowed")
    solver = data["solver"]
    if not isinstance(solver, str):
        raise ValueError("solver must be a string")
    solver = SCHEMA["aliases"].get(solver, solver)
    if solver not in SCHEMA["solvers"]:
        raise ValueError(f"unknown solver {solver!r}")
    attachments = data.get("attachments", [])
    if not isinstance(attachments, list):
        raise ValueError("attachments must be a list")
    job = Job(solver, data["input"], tuple(attachments))
    seen = {"job.yaml", "result.yaml"}
    for name in (job.input, *job.attachments):
        check_name(name, "filename")
        if name.lower() in seen:
            raise ValueError(f"duplicate or reserved filename {name!r}")
        seen.add(name.lower())
        extensions = (
            job.spec["input_extensions"]
            if name == job.input
            else SCHEMA["attachment_extensions"]
        )
        if Path(name).suffix.lower() not in extensions:
            raise ValueError(f"{name}: expected one of {extensions} for {solver}")
        file = folder / name
        if file.is_symlink() or not file.is_file() or not file.stat().st_size:
            raise ValueError(f"missing, empty or linked file {name!r}")
    if set(job.files) != {p.name for p in folder.iterdir()}:
        raise ValueError("bundle must contain exactly job.yaml and its declared files")
    digests = data.get("sha256", {})
    if not isinstance(digests, dict) or not set(digests) <= set(job.files[1:]):
        raise ValueError("sha256 must map declared files to digests")
    for name, expected in digests.items():
        if digest(folder / name) != str(expected).lower():
            raise ValueError(f"{name}: sha256 does not match, incomplete copy?")
    check_references(job, folder)
    return job


def submit(inbox, job_id, solver, files):
    check_name(job_id, "job_id")
    inbox.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix=".stage-", dir=inbox) as temp:
        bundle = Path(temp) / job_id
        bundle.mkdir()
        names = [file.name for file in files]
        for file in files:
            if file.is_symlink() or not file.is_file():
                raise ValueError(f"expected regular file {file}")
            shutil.copyfile(file, bundle / file.name)
        manifest = bundle / "job.yaml"
        manifest.write_text(
            yaml.safe_dump(
                dict(
                    solver=solver,
                    input=names[0],
                    attachments=names[1:],
                    sha256={name: digest(bundle / name) for name in names},
                )
            ),
            encoding="utf-8",
        )
        validate_manifest(manifest)
        bundle.rename(inbox / job_id)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("manifest", type=Path, nargs="?")
    parser.add_argument("--submit", nargs=2, metavar=("ID", "SOLVER"))
    parser.add_argument("--files", nargs="+", type=Path)
    parser.add_argument("--inbox", type=Path, default=ROOT / "queue/inbox")
    args = parser.parse_args()
    try:
        if args.submit and args.files:
            submit(args.inbox, *args.submit, args.files)
        elif args.manifest:
            validate_manifest(args.manifest)
        else:
            parser.error(
                "provide job.yaml or --submit ID SOLVER --files INPUT [ATTACHMENT ...]"
            )
    except (OSError, ValueError) as error:
        parser.error(str(error))
