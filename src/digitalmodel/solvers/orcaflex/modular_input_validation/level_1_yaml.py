"""
ABOUTME: Level 1 YAML syntax and structure validation
ABOUTME: Validates YAML files, includefile references, and module dependencies
"""

from pathlib import Path
from typing import Set
from .models import Level1Result, ValidationStatus, ValidationIssue, ValidationLevel, Severity
from .utils import load_yaml_file, extract_includefiles, is_include, resolve_include_path


class Level1YAMLValidator:
    """
    Level 1 validator for YAML syntax and structure.

    Validates:
    - YAML syntax correctness
    - File existence
    - Includefile reference resolution
    - Section structure
    - Module dependency graph
    """

    def __init__(self):
        """Initialize Level 1 validator."""
        self.issues = []

    def validate(self, file_path: Path) -> Level1Result:
        """
        Run Level 1 YAML validation.

        Args:
            file_path: Path to base YAML file

        Returns:
            Level1Result with validation findings
        """
        file_path = Path(file_path)
        result = Level1Result(
            yaml_valid=False,
            file_exists=file_path.exists(),
            includes_resolved=False
        )

        # Check file existence
        if not result.file_exists:
            result.syntax_errors.append(f"File not found: {file_path}")
            result.status = ValidationStatus.FAIL
            return result

        # Validate YAML syntax
        valid, content, error = load_yaml_file(file_path)
        result.yaml_valid = valid

        if not valid:
            result.syntax_errors.append(error)
            result.status = ValidationStatus.FAIL
            return result

        # An empty or scalar document holds no model
        if not content or not isinstance(content, (dict, list)):
            result.syntax_errors.append(
                f"No OrcaFlex sections found in {file_path.name}: "
                "the document is empty or is not a mapping"
            )
            result.status = ValidationStatus.FAIL
            return result

        # Extract sections
        if isinstance(content, dict):
            result.sections = [key for key in content if not is_include(key)]

        # Follow every includefile, including nested ones, and parse each
        # (#4955: only the base file used to be parsed).
        graph = self.build_dependency_graph(file_path)
        missing_includes: list = []
        seen_includes: set = set()
        for parent, children in graph.items():
            for child in children:
                if child in seen_includes:
                    continue
                seen_includes.add(child)
                child_path = Path(child)
                label = self._include_label(file_path, child_path)
                if not child_path.exists():
                    # Recorded ONLY in missing_includes (not duplicated into
                    # syntax_errors) so the issue is reported once.
                    missing_includes.append(label)
                    continue
                valid_child, _, child_error = load_yaml_file(child_path)
                if not valid_child:
                    result.syntax_errors.append(f"Include {label}: {child_error}")

        for cycle in self.detect_circular_dependencies(graph):
            chain = " -> ".join(self._include_label(file_path, Path(p)) for p in cycle)
            result.syntax_errors.append(f"Circular include: {chain}")

        result.total_modules = len(seen_includes)
        result.missing_includes = missing_includes
        result.includes_resolved = len(missing_includes) == 0

        # Determine overall status.  A missing include file, an include with a
        # syntax error and a circular include are each a guaranteed OrcaFlex
        # load failure, so they are FAIL (not WARN).
        if result.yaml_valid and result.includes_resolved and not result.syntax_errors:
            result.status = ValidationStatus.PASS
        else:
            result.status = ValidationStatus.FAIL

        return result

    @staticmethod
    def _include_label(base_file: Path, include_path: Path) -> str:
        """Include path relative to the base file's folder, for messages."""
        try:
            return str(include_path.relative_to(base_file.resolve().parent))
        except ValueError:
            return str(include_path)

    def validate_module(self, file_path: Path) -> dict:
        """
        Validate an individual module file.

        Args:
            file_path: Path to module YAML file

        Returns:
            Dictionary with validation results
        """
        result = {
            'file': str(file_path),
            'exists': file_path.exists(),
            'valid_syntax': False,
            'size_bytes': 0,
            'line_count': 0,
            'has_content': False,
            'nested_includes': [],
            'status': 'FAIL'
        }

        if not result['exists']:
            return result

        result['size_bytes'] = file_path.stat().st_size

        # Count lines
        try:
            with open(file_path, 'r', encoding='utf-8') as f:
                lines = f.readlines()
                result['line_count'] = len(lines)
                result['has_content'] = any(line.strip() for line in lines)
        except Exception as e:
            result['error'] = f"Could not read file: {str(e)}"
            return result

        # Validate YAML syntax
        valid, content, error = load_yaml_file(file_path)
        result['valid_syntax'] = valid

        if not valid:
            result['error'] = error
            return result

        # Check for nested includefiles
        if content:
            result['nested_includes'] = extract_includefiles(content)

        # Determine status
        if valid and result['has_content']:
            result['status'] = 'PASS'
        elif valid and not result['has_content']:
            result['status'] = 'WARN'

        return result

    def build_dependency_graph(self, base_file: Path) -> dict:
        """
        Build dependency graph of module includes.

        Keys and values are both resolved absolute path strings, so the graph
        can be searched for cycles (#4955: values used to be the raw include
        names, so no cycle could ever be found).  Missing or unparseable
        includes appear as values but have no entry of their own.

        Args:
            base_file: Path to base YAML file

        Returns:
            Dictionary mapping each file to the files it includes
        """
        graph: dict = {}

        def traverse(file_path: Path) -> None:
            file_key = str(file_path)
            if file_key in graph:
                return
            valid, content, _ = load_yaml_file(file_path)
            if not valid or not content:
                return
            children = [
                str(resolve_include_path(file_path, include))
                for include in extract_includefiles(content)
            ]
            graph[file_key] = children
            for child in children:
                if Path(child).exists():
                    traverse(Path(child))

        traverse(Path(base_file).resolve())
        return graph

    def detect_circular_dependencies(self, dependency_graph: dict) -> list:
        """
        Detect circular dependencies in module includes.

        Args:
            dependency_graph: Dependency graph from build_dependency_graph

        Returns:
            List of circular dependency chains
        """
        circular = []
        visited = set()
        path = []

        def dfs(node: str):
            """Depth-first search for cycles."""
            if node in path:
                # Found cycle
                cycle_start = path.index(node)
                circular.append(path[cycle_start:] + [node])
                return

            if node in visited:
                return

            visited.add(node)
            path.append(node)

            for neighbor in dependency_graph.get(node, []):
                dfs(neighbor)

            path.pop()

        for node in dependency_graph:
            if node not in visited:
                dfs(node)

        return circular
