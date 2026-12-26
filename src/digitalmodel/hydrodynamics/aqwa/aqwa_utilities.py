import hashlib
import logging
import os
import subprocess
import re
from pathlib import Path

from assetutilities.common.data import SaveData

from digitalmodel.ansys.runner import aqwa_license_failure_excerpt


save_data = SaveData()

# Third party imports
from assetutilities.common.file_management import FileManagement

fm = FileManagement()


class AqwaUtilities:
    def __init__(self) -> None:
        pass

    def is_license_available(self):
        # TODO
        try:
            import OrcFxAPI

            model = OrcFxAPI.Model()
            print("Orcaflex license is available")
            return True
        except:
            print("Orcaflex license is NOT available")
            raise Exception("Orcaflex license is NOT available .... FAIL")
            return False

    def get_aqwareader_exe(self, cfg):
        ANSYSInstallDir = cfg["software"]["ANSYSInstallDir"]
        aqwareader_exe = os.path.join(
            ANSYSInstallDir, "aisol", "bin", "winx64", "AqwaReader.exe"
        )
        if not os.path.isfile(aqwareader_exe):
            raise Exception(f"AqwaReader.exe not found in {aqwareader_exe}")

        self.aqwareader_exe = aqwareader_exe

        return aqwareader_exe

    def get_workbench_bat(self, cfg):
        ANSYSInstallDir = cfg["software"]["ANSYSInstallDir"]
        workbench_bat = os.path.join(ANSYSInstallDir, "aisol", "workbench.bat")
        if not os.path.isfile(workbench_bat):
            raise Exception(f"workbench.bat not found in {workbench_bat}")

        self.workbench_bat = workbench_bat

        return workbench_bat

    def get_aqwa_exe(self, cfg):
        ANSYSInstallDir = cfg["software"]["ANSYSInstallDir"]
        aqwa_exe = os.path.join(ANSYSInstallDir, "aqwa", "bin", "winx64", "aqwa.exe")
        if not os.path.isfile(aqwa_exe):
            raise Exception(f"aqwa.exe not found in {aqwa_exe}")

        self.aqwa_exe = aqwa_exe

        return aqwa_exe

    def run_aqwa_analysis_as_process(self, cfg):
        # TODO
        aqwa_exe = self.get_aqwa_exe(cfg)
        return aqwa_exe

    def run_aqwa_analysis_as_subprocess(self, cfg, input_file, process="subprocess"):
        """Return captured exit/MES evidence; execution requires explicit opt-in.

        ``failure_kind`` is ``"license"`` when stdout, stderr, or a .MES or .LIS
        file written by this run holds a licence denial (the ANSYS runner's shared
        class, #7050, without AQWA ``I?`` information lines such as the
        serial fall-back), checked ahead of the exit code; ``"solver_error"`` for
        any other non-zero exit or a MES status other than PASS; else None.
        ``license_failure`` holds the matched excerpt, or None.
        """
        if cfg.get("execution", {}).get("allow_solver") is not True:
            raise ValueError("Native execution is disabled; provide qualified external evidence")
        if process == "launch-only":
            return subprocess.Popen(
                [self.get_aqwa_exe(cfg), "/nowind", str(input_file)],
                creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0),
            )
        if process != "subprocess":
            raise ValueError("Detached execution cannot establish completion evidence")
        source = Path(input_file)
        source_digest = hashlib.sha256(source.read_bytes()).hexdigest()
        lis_path = source.with_suffix(".LIS")
        lis_before = lis_path.stat().st_mtime_ns if lis_path.exists() else None
        mes_path = source.with_suffix(".MES")
        before = mes_path.stat().st_mtime_ns if mes_path.exists() else None
        result = subprocess.run(
            [self.get_aqwa_exe(cfg), "/nowind", str(input_file)],
            capture_output=True, text=True, check=False,
            creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0),
        )
        errors, warnings = [], []
        status = "MISSING"
        mes_text = ""
        if mes_path.exists():
            mes_text = mes_path.read_text(encoding="utf-8", errors="strict")
            errors = [line for line in mes_text.splitlines() if re.search(r"\b(ERROR|FATAL)\b", line, re.I)]
            warnings = [line for line in mes_text.splitlines() if re.search(r"\bWARNING\b", line, re.I)]
            status = "FAIL" if errors or warnings else "PASS"
            if not mes_text.strip():
                status = "EMPTY"
            if before == mes_path.stat().st_mtime_ns:
                status = "STALE"
        if hashlib.sha256(source.read_bytes()).hexdigest() != source_digest:
            raise ValueError("AQ-04: input digest changed during native execution")
        input_sha256 = {"dat": source_digest}
        body_ids, lis_text = set(), ""
        if lis_path.exists() and lis_path.stat().st_mtime_ns != lis_before:
            lis_text = lis_path.read_text(encoding="utf-8", errors="replace")
            for line in lis_text.splitlines():
                match = re.search(r"HYDRODYNAMICPARAMETERSFORSTRUCTURE(\d+)",
                                  re.sub(r"\s+", "", line.upper()))
                if match:
                    body_ids.add(int(match[1]))
            input_sha256["lis"] = hashlib.sha256(lis_path.read_bytes()).hexdigest()
        license_failure = None
        for where, text in (("stdout", result.stdout), ("stderr", result.stderr),
                            ("MES", "" if status == "STALE" else mes_text), ("LIS", lis_text)):
            excerpt = aqwa_license_failure_excerpt(text or "")
            if excerpt is not None:
                license_failure = f"AQWA {where} reported a licence failure: {excerpt!r}"
                break
        if license_failure is not None:
            failure_kind = "license"
        elif result.returncode != 0 or status != "PASS":
            failure_kind = "solver_error"
        else:
            failure_kind = None
        body_count = len(body_ids) if body_ids and body_ids == set(range(1, max(body_ids)+1)) else None
        return {"body_count": body_count,
                "expected_body_count": cfg.get("execution", {}).get("expected_body_count"),
                "input_sha256": input_sha256,
                "returncode": result.returncode, "stdout": result.stdout,
                "stderr": result.stderr, "mes_status": status,
                "errors": errors, "warnings": warnings,
                "failure_kind": failure_kind, "license_failure": license_failure}
