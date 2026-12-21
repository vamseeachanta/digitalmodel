"""Report generation module for mooring analysis."""

from pathlib import Path
from typing import Dict, List
import logging

from .models import ComprehensiveResults

logger = logging.getLogger(__name__)


class ReportGenerator:
    """Generates reports in various formats."""
    
    def __init__(self, output_dir: Path):
        """Initialize report generator.
        
        Args:
            output_dir: Output directory for reports
        """
        self.output_dir = output_dir
        self.output_dir.mkdir(parents=True, exist_ok=True)
    
    # #4952: both reports were placeholders. The markdown one stated
    # "Analysis completed successfully." whatever the results held. They
    # refuse, and write no file, until the report content is implemented.
    _NOT_IMPLEMENTED = (
        "ReportGenerator.{} is not implemented and writes no report; "
        "see issue #4952."
    )

    def generate_markdown_report(self, results: ComprehensiveResults) -> Path:
        """Generate markdown report (not implemented).

        Raises:
            NotImplementedError: Always
        """
        raise NotImplementedError(self._NOT_IMPLEMENTED.format("generate_markdown_report"))

    def generate_html_report(self, results: ComprehensiveResults) -> Path:
        """Generate HTML report (not implemented).

        Raises:
            NotImplementedError: Always
        """
        raise NotImplementedError(self._NOT_IMPLEMENTED.format("generate_html_report"))
