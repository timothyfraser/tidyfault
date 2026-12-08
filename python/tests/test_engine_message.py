"""The note shown when the compiled engine is missing says what to do."""

import warnings

from tidyfault import _engine


def test_missing_core_message(monkeypatch):
    monkeypatch.setattr(_engine, "_core", None)
    monkeypatch.setattr(_engine, "_why", "the compiled engine is not available in this install.")
    monkeypatch.setattr(_engine, "_told", False)
    monkeypatch.delenv("TIDYFAULT_PURE_PYTHON", raising=False)
    with warnings.catch_warnings(record=True) as w:
        warnings.simplefilter("always")
        assert _engine.core() is None
    text = str(w[0].message)
    assert "pure-Python engine" in text
    assert "prebuilt wheel" in text
    assert "C++ compiler" in text
