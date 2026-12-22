"""Production defects in the OrcaWave MCP server tree named by #4980."""

from __future__ import annotations

import importlib
from unittest.mock import MagicMock

PKG = "digitalmodel.workflows.mcp_server.orcawave"


def test_screen_capture_imports_without_optional_vision_packages():
    # The dataclass annotation Optional[np.ndarray] raised NameError when
    # pyautogui, PIL or cv2 was missing, because numpy sat in the same try.
    module = importlib.import_module(f"{PKG}.vision.screen_capture")
    assert module.np.ndarray is not None


def test_hybrid_coordinator_default_verification_config():
    # verification_config=None used to be dereferenced in the init log line.
    from digitalmodel.workflows.mcp_server.orcawave.core.hybrid_coordinator import (
        HybridCoordinator,
        VerificationConfig,
    )

    coordinator = HybridCoordinator(
        api=MagicMock(), screen_capture=MagicMock(), vision_analyzer=MagicMock()
    )
    assert coordinator.verification_config.level == VerificationConfig().level
