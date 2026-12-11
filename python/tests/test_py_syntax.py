"""The package supports Python 3.10, whose f-strings cannot reuse their own
quote mark inside a replacement field (3.12 allows it). Python 3.12's tokenizer
shows such a quote, so this test catches one before 3.10 and 3.11 fail to import."""

import sys
import tokenize
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[1]


@pytest.mark.skipif(sys.version_info < (3, 12), reason="needs the f-string tokens of Python 3.12")
def test_no_fstring_reuses_its_quote():
    bad = []
    for path in sorted((ROOT / "src").rglob("*.py")) + sorted((ROOT / "tests").rglob("*.py")):
        quotes = []
        with open(path, "rb") as fh:
            for tok in tokenize.tokenize(fh.readline):
                if tok.type == tokenize.FSTRING_START:
                    q = tok.string.lstrip("rRfFbBuU")[:1]
                    if quotes and q == quotes[-1]:
                        bad.append(f"{path.name}:{tok.start[0]}")
                    quotes.append(q)
                elif tok.type == tokenize.FSTRING_END:
                    quotes.pop()
                elif tok.type == tokenize.STRING and quotes and tok.string.lstrip("rRfFbBuU")[:1] == quotes[-1]:
                    bad.append(f"{path.name}:{tok.start[0]}")
    assert not bad, "f-strings that Python 3.10 and 3.11 cannot read: " + ", ".join(bad)
