- CI (c131): pull request jobs mount a CI image (`scripts/ci/ci_image.sh`, built by
  `.github/workflows/ci-image.yml`) holding Python 3.12, the bytecode-compiled test
  environment, the uv cache and a blob-less snapshot of main, instead of a 1.7 GB
  checkout and a 725 MB uv cache restore; without an image the previous path runs.
  Test selection reuses parse results by file content, the nightly budget is read in
  the background, and Text Encoding runs only when Python files change.
