"""An audit does not own any pre-existing report."""
from digitalmodel.specialized.digitalmarketing.seo import seo_analysis


def test_saved_audits_survive(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    saved = [tmp_path / "seo_audit_saved.json", tmp_path / "seo_audit_previous.html"]
    for path in saved:
        path.write_bytes(b"previous")
    monkeypatch.setattr(seo_analysis, "SEOAuditor", object())
    audit = seo_analysis.SEOAnalysis()
    monkeypatch.setattr(audit, "get_seo_audit", lambda url: {})
    audit.perform_seo_analysis("https://example.org", {"seoaudit": True})
    assert all(path.read_bytes() == b"previous" for path in saved)
