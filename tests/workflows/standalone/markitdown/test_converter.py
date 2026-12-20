"""
Tests for MarkItDown converter

The converter binds ``MarkItDown`` in its own namespace at import, so these
tests patch that binding (patching ``markitdown.MarkItDown`` afterwards had no
effect, #4982). A stand-in ``markitdown`` module is installed for the import:
no test needs the optional extra, and none converts a real document.
"""

import importlib
import sys
import types
from unittest.mock import Mock, patch

import pytest

CONVERTER = "digitalmodel.workflows.mcp_server.standalone.markitdown.core.converter"
PACKAGE = "digitalmodel.workflows.mcp_server.standalone.markitdown"


@pytest.fixture(autouse=True)
def converter_module(monkeypatch):
    """Import the converter against a stand-in markitdown, then forget it."""
    stand_in = types.ModuleType("markitdown")
    stand_in.MarkItDown = Mock(name="MarkItDown")
    monkeypatch.setitem(sys.modules, "markitdown", stand_in)
    for name in [n for n in sys.modules if n == PACKAGE or n.startswith(PACKAGE + ".")]:
        monkeypatch.delitem(sys.modules, name)
    module = importlib.import_module(CONVERTER)
    yield module
    for name in [n for n in sys.modules if n == PACKAGE or n.startswith(PACKAGE + ".")]:
        sys.modules.pop(name, None)


def DocumentConverter(*args, **kwargs):
    return sys.modules[CONVERTER].DocumentConverter(*args, **kwargs)


def _patch_markitdown():
    return patch(f"{CONVERTER}.MarkItDown")


class TestDocumentConverter:
    """Test document converter functionality"""
    
    def test_converter_initialization(self):
        """Test converter initialization"""
        converter = DocumentConverter()
        assert converter is not None
        assert converter.config == {}
    
    def test_converter_with_config(self):
        """Test converter with configuration"""
        config = {
            "markitdown": {
                "processing": {
                    "timeout": 600
                }
            }
        }
        converter = DocumentConverter(config)
        assert converter.config == config
    
    def test_convert_file_success(self):
        """Test successful file conversion"""
        # Setup mock
        mock_instance = Mock()
        mock_result = Mock()
        mock_result.text_content = "# Test Content"
        mock_instance.convert.return_value = mock_result

        # Test conversion
        with _patch_markitdown() as mock_markitdown:
            mock_markitdown.return_value = mock_instance
            converter = DocumentConverter()
            result = converter.convert_file("test.pdf")
        
        mock_instance.convert.assert_called_once_with("test.pdf")
        assert result["success"] is True
        assert result["content"] == "# Test Content"
        assert result["output_path"] is None
    
    def test_convert_file_with_output(self, tmp_path):
        """Test file conversion with output path"""
        # Setup mock
        mock_instance = Mock()
        mock_result = Mock()
        mock_result.text_content = "# Test Content"
        mock_instance.convert.return_value = mock_result

        # Test conversion with output
        output_path = tmp_path / "output.md"
        with _patch_markitdown() as mock_markitdown:
            mock_markitdown.return_value = mock_instance
            converter = DocumentConverter()
            result = converter.convert_file("test.pdf", str(output_path))
        
        assert result["success"] is True
        assert result["output_path"] == str(output_path)
        assert output_path.read_text(encoding="utf-8") == "# Test Content"
    
    def test_convert_file_failure(self):
        """Test file conversion failure"""
        # Setup mock to raise exception
        mock_instance = Mock()
        mock_instance.convert.side_effect = Exception("Conversion failed")

        # Test conversion failure
        with _patch_markitdown() as mock_markitdown:
            mock_markitdown.return_value = mock_instance
            converter = DocumentConverter()
            result = converter.convert_file("test.pdf")
        
        assert result["success"] is False
        assert "Conversion failed" in result["error"]
        assert result["file_path"] == "test.pdf"
    
    def test_extract_tables(self):
        """Test table extraction from markdown content"""
        converter = DocumentConverter()
        
        # Mock convert_file to return markdown with tables
        def mock_convert(file_path):
            return {
                "success": True,
                "content": """
# Document

Some text here.

| Column 1 | Column 2 |
|----------|----------|
| Value 1  | Value 2  |
| Value 3  | Value 4  |

More text.

| Another | Table |
|---------|-------|
| Data 1  | Data 2|
"""
            }
        
        converter.convert_file = mock_convert
        
        result = converter.extract_tables("test.md")
        assert result["success"] is True
        assert result["count"] == 2
        assert len(result["tables"]) == 2