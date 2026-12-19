# Public read-only MCP server built from digitalmodel (one engine).
# Build from the repository root:
#   docker build -f config/deploy/mcp-public/Dockerfile --build-arg GIT_COMMIT_SHA=$(git rev-parse HEAD) .
# Run locally:
#   docker run -p 8080:8080 <image>   then POST http://localhost:8080/api/mcp
#
# Public data and methods only. Client and family data must never be copied
# into this image or read by it (ecosystem rule 5).
FROM python:3.12-slim

ENV PYTHONDONTWRITEBYTECODE=1 PYTHONUNBUFFERED=1 UV_LINK_MODE=copy
COPY --from=ghcr.io/astral-sh/uv:0.9 /uv /usr/local/bin/uv
RUN apt-get update && apt-get install -y --no-install-recommends git && rm -rf /var/lib/apt/lists/*
WORKDIR /build

# digitalmodel does not resolve with plain pip (assetutilities 0.2.0 on PyPI needs the
# yanked wkhtmltopdf 0.2), so install the locked set, which takes assetutilities from git,
# then override only what the MCP SDK v2 needs, then digitalmodel itself without deps.
COPY pyproject.toml uv.lock uv.toml README.md LICENSE MANIFEST.in ./
COPY config/deploy/mcp-public/requirements.txt config/deploy/mcp-public/overrides.txt ./server/
RUN uv export --frozen --no-dev --no-emit-project --no-hashes --format requirements-txt -o /tmp/locked.txt \
 && uv pip install --system -r /tmp/locked.txt -r server/requirements.txt --override server/overrides.txt
COPY src ./src
RUN uv pip install --system --no-deps . \
 && python -m compileall -q "$(python -c 'import sysconfig; print(sysconfig.get_paths()["purelib"])')" \
 && python -c "from digitalmodel.mcp_public.app import create_app; create_app()" \
 && rm -rf /build /root/.cache

ARG GIT_COMMIT_SHA=""
ENV GIT_COMMIT_SHA=${GIT_COMMIT_SHA}
RUN useradd --system --uid 10001 mcp
USER mcp
WORKDIR /srv
EXPOSE 8080
# Cloud Run sets PORT; default 8080 elsewhere.
CMD ["sh", "-c", "exec uvicorn digitalmodel.mcp_public.app:create_app --factory --host 0.0.0.0 --port ${PORT:-8080} --no-access-log"]
