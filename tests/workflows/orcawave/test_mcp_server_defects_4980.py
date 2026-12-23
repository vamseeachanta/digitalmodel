"""Production defects in the OrcaWave MCP server tree named by #4980."""

from __future__ import annotations

import importlib
import sys
from unittest.mock import MagicMock, patch

PKG = "digitalmodel.workflows.mcp_server.orcawave"


OPTIONAL_VISION = ("pyautogui", "PIL", "PIL.Image", "PIL.ImageGrab", "cv2")


def test_screen_capture_imports_without_optional_vision_packages(monkeypatch):
    # The dataclass annotation Optional[np.ndarray] raised NameError when
    # pyautogui, PIL or cv2 was missing, because numpy sat in the same try.
    # Force the missing case: a None entry in sys.modules makes the import
    # raise ImportError, and the cached module is dropped so it re-executes.
    name = f"{PKG}.vision.screen_capture"
    parent_name, _, attr = name.rpartition(".")
    # Keep the prior module and the parent-package attribute and restore both
    # explicitly: monkeypatch.delitem would put back nothing (or the stripped
    # copy) if the module was absent before the test (#5749 review).
    _missing = object()
    prior_module = sys.modules.get(name, _missing)
    parent = importlib.import_module(parent_name)
    prior_attr = getattr(parent, attr, _missing)
    for optional in OPTIONAL_VISION:
        monkeypatch.setitem(sys.modules, optional, None)
    sys.modules.pop(name, None)
    try:
        module = importlib.import_module(name)
        assert module.pyautogui is None and module.cv2 is None and module.PIL is None
        assert module.np.ndarray is not None
    finally:
        if prior_module is _missing:
            sys.modules.pop(name, None)
        else:
            sys.modules[name] = prior_module
        if prior_attr is _missing:
            if hasattr(parent, attr):
                delattr(parent, attr)
        else:
            setattr(parent, attr, prior_attr)


def test_registered_fastmcp_lifespan_runs_the_server_hooks():
    # Exercise the lifespan FastMCP registered on its low-level server (the
    # one a transport enters), not the bound method called directly.
    import asyncio

    from digitalmodel.workflows.mcp_server.orcawave.core import mcp_server as mod

    with patch.object(mod, "OrcaWaveAPI") as api_class:
        server = mod.OrcaWaveMCPServer()
        server.config.orcawave.auto_connect = True
        api = api_class.return_value
        low_level = server.mcp._mcp_server
        assert server.mcp._has_lifespan is True

        async def cycle():
            async with low_level.lifespan(low_level):
                assert server.is_connected
                api.connect.assert_called_once()
            api.disconnect.assert_called_once()
            assert not server.is_connected

        asyncio.run(cycle())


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
