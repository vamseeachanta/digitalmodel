# MANDATORY: All operations use parallel processing where applicable

.PHONY: all install install-test test fast-check lint format clean parallel-check

TEST_ARGS ?= tests/ -x --tb=short -q

# Default target runs everything in parallel
all: parallel-check
	@echo "🚀 Running all tasks in PARALLEL..."
	@$(MAKE) -j4 install test lint format

parallel-check:
	@echo "✓ Parallel processing is MANDATORY and enabled"

install:
	@echo "📦 Installing dependencies (parallel)..."
	@uv pip install -e . --compile

install-dev:
	@echo "📦 Installing dev dependencies (parallel)..."
	@uv pip install -e .[dev] --compile

install-test:
	@echo "Installing test dependencies..."
	@uv run --no-project --python 3.12 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' python -c "print('Test dependencies ready')"

test:
	@echo "Running tests..."
	@uv run --no-project --python 3.12 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' python -m pytest $(TEST_ARGS)

lint:
	@echo "Running linters..."
	@ruff check src/ && mypy src/

FORMAT_FILES = scripts/enforcement/check-engineering-register.py src/digitalmodel/__init__.py src/digitalmodel/marine_ops/marine_analysis/validation/validate_phase2.py tests/contracts/test_o04_ecosystem_config.py tests/contracts/test_o04_engineering_register.py

format:
	@echo "Formatting code..."
	@ruff check --select I --fix $(FORMAT_FILES) && ruff format $(FORMAT_FILES)

clean:
	@echo "🧹 Cleaning (parallel)..."
	@find . -type f -name "*.pyc" -delete & \
	find . -type d -name "__pycache__" -delete & \
	find . -type d -name ".pytest_cache" -exec rm -rf {} + 2>/dev/null & \
	find . -type d -name ".mypy_cache" -exec rm -rf {} + 2>/dev/null & \
	wait

# Parallel file processing example
process-files:
	@echo "📁 Processing files in parallel..."
	@python -c "from .common.parallel_utils import ParallelProcessor; \
	            p = ParallelProcessor(); \
	            p.process_files(['*.py'], lambda x: print(f'Processing {x}'))"

# Benchmark parallel vs sequential
benchmark:
	@echo "📊 Benchmarking parallel processing..."
	@time $(MAKE) all
	@echo "Parallel processing is MANDATORY for efficiency!"

# One command an agent runs before opening a pull request: the tests of the
# touched modules plus the smoke set, as the required PR fast gate runs them.
FAST_GATE_AU ?= assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1
fast-check: export UV_PYTHON = 3.12
FAST_BASE ?= origin/main
fast-check:
	@mkdir -p reports/fast-gate
	@uv run --no-project --python 3.12 --with pyyaml==6.0.2 python scripts/ci/fast_gate.py select --pr --base $(FAST_BASE) --head HEAD --out reports/fast-gate/selection.json
	@uv run --no-project --python 3.12 --with pyyaml==6.0.2 python scripts/ci/fast_gate.py run --enforce --workers logical \
	  --uv-with '$(FAST_GATE_AU)' --selection reports/fast-gate/selection.json \
	  --junit reports/fast-gate/junit.xml --out reports/fast-gate/result.json

# The PR gate selection for this branch, run locally (Linux and Git Bash on Windows).
.PHONY: test-changed
test-changed:
	@bash scripts/test_changed.sh

# The whole suite in about two minutes on four cores (the nightly run adds the
# tests listed in scripts/ci/nightly_only_tests.txt; FULL_ARGS=--all runs them too).
.PHONY: full-check
FULL_ARGS ?=
full-check:
	@uv run --python 3.12 --no-sources --extra test --with '$(FAST_GATE_AU)' python scripts/ci/full_suite.py run $(FULL_ARGS)

check-register:
	@python scripts/enforcement/check-engineering-register.py docs/ src/

check-register-self-test:
	@python scripts/enforcement/check-engineering-register.py --self-test

# Optional cross-check of the fast gate (issue #5806, docs/ci/testmon-cross-check.md).
# Not part of fast-check, full-check or CI, and not a dependency of the package.
# pytest-testmon needs coverage 7.10 or later while the test extra pins 7.3.2, so the
# check builds its own environment in $(TESTMON_VENV) with that pin overridden.
# The first run records .testmondata; later runs include previous failures
# and tests affected by Python changes. Run fast-check as well for data files.
# The nightly shadow job (.github/workflows/testmon-shadow.yml, #8761) runs it on main.
.PHONY: testmon-check
TESTMON_VENV ?= .venv-testmon
TESTMON_ARGS ?= tests
TESTMON_WORKERS ?= logical
testmon-check: export TESTMON_ENV_DIR = $(TESTMON_VENV)
testmon-check:
	@set -e; venv="$${TESTMON_ENV_DIR:?TESTMON_VENV cannot be empty}"; \
	  test -x "$$venv/bin/python" || uv venv -q --python 3.12 "$$venv"; \
	  test -f "$$venv/pyvenv.cfg"; \
	  if ! test -f "$$venv/.testmon-ready"; then \
	    printf 'coverage>=7.10\nwkhtmltopdf==0.2\n' > "$$venv/overrides.txt"; \
	    uv pip install -q --python "$$venv/bin/python" --no-sources --override "$$venv/overrides.txt" \
	      -e '.[test]' '$(FAST_GATE_AU)' 'pytest-testmon==2.4.2'; \
	    touch "$$venv/.testmon-ready"; \
	  fi; \
	  PATH="$$(cd "$$venv/bin" && pwd):$$PATH" "$$venv/bin/python" -m pytest --testmon-forceselect \
	    -m "not slow" -p no:randomly -n $(TESTMON_WORKERS) $(TESTMON_ARGS)

# Git Management Commands (MANDATORY)
.PHONY: git-sync git-commit git-push git-pr git-clean git-status git-flow

git-sync:
	@python .git-commands/slash_commands.py sync

git-commit:
	@python .git-commands/slash_commands.py commit

git-push:
	@python .git-commands/slash_commands.py push

git-pr:
	@python .git-commands/slash_commands.py pr

git-clean:
	@python .git-commands/slash_commands.py clean

git-status:
	@python .git-commands/slash_commands.py status

git-flow:
	@python .git-commands/slash_commands.py flow

# Parallel Git operations for efficiency
git-parallel: parallel-check
	@echo "🚀 Running Git operations in parallel..."
	@$(MAKE) -j3 git-sync git-status git-clean
