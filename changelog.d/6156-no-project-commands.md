- Documented `uv run --no-project` commands that install digitalmodel or
  assetutilities now pin `wkhtmltopdf` to the locked version (#6156). The
  guard checks each invocation separately, including folded workflow steps.
