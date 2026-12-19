#!/usr/bin/env python3
"""OrcaWave MCP server construction tests.

Split out of test_com_connection.py (#1923) so that file's COM API tests can run
in the suite while these stay in collect_ignore: OrcaWaveMCPServer targets an
older FastMCP API (``description=`` and ``on_startup``), so construction fails
with the pinned fastmcp 2.x.
"""

import unittest
from unittest.mock import patch

MCP_SERVER = 'digitalmodel.workflows.mcp_server.orcawave.core.mcp_server'


class TestMCPServer(unittest.TestCase):
    """Test MCP server functionality"""
    
    @patch(f'{MCP_SERVER}.OrcaWaveAPI')
    def test_server_initialization(self, mock_api_class):
        """Test MCP server initialization"""
        from digitalmodel.workflows.mcp_server.orcawave.core.mcp_server import OrcaWaveMCPServer
        
        # Create server
        server = OrcaWaveMCPServer()
        
        # Verify configuration loaded
        self.assertEqual(server.config.server.name, "orcawave-mcp-server")
        self.assertEqual(server.config.server.port, 3100)
        
        # Verify API initialized
        mock_api_class.assert_called_once()
    
    @patch(f'{MCP_SERVER}.OrcaWaveAPI')
    def test_server_tools_registered(self, mock_api_class):
        """Test that MCP tools are registered"""
        from digitalmodel.workflows.mcp_server.orcawave.core.mcp_server import OrcaWaveMCPServer
        
        server = OrcaWaveMCPServer()
        
        # Check tools are registered
        # Note: FastMCP stores tools internally
        # This is a simplified check
        self.assertIsNotNone(server.mcp)
        self.assertEqual(server.config.server.name, "orcawave-mcp-server")


if __name__ == "__main__":
    unittest.main()
