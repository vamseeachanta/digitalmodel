- tests (#5109): the historical-provenance child-run check compares the checkout's staged
  entries (`git ls-files --stage`) instead of the index bytes, which any `git status` in
  the checkout may rewrite. The motion-forecast layout tests skip and name the missing
  executable when Playwright's Chromium is not installed; the capabilities CI shard sets
  `BROWSER_LAYOUT_REQUIRED=1`, so there a missing browser fails.
