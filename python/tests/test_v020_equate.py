# One-pass equate(): shape, the max_terms limit, cycles, deep trees, the gate-text hook.
import json
from pathlib import Path

import pandas as pd
import pytest

import tidyfault as tf
import importlib
eq_mod = importlib.import_module("tidyfault.equate")
from tidyfault._options import options

REF = json.loads((Path(__file__).resolve().parent / "reference" / "r_reference.json").read_text(encoding="utf-8"))


def _table(rows):
    """rows: (gate, type, class, items)"""
    return pd.DataFrame([{"gate": g, "type": t, "class": c, "items": i,
                          "set": ""} for g, t, c, i in rows])


def test_fake_shape():
    n = pd.DataFrame({"id": [1, 2, 3, 4], "event": ["T", "G1", "A", "B"],
                      "type": ["top", "or", "basic", "basic"]})
    e = pd.DataFrame({"from": [1, 2, 2], "to": [2, 3, 4]})
    assert tf.equate(tf.curate(n, e)).strip() == "( (A + B) )"


def test_deep_tree_does_not_recurse():
    depth = 3000
    rows = [("T", "top", "top", ["G0"])]
    for i in range(depth):
        rows.append((f"G{i}", "and" if i % 2 else "or", "gate", [f"G{i+1}", f"E{i}"]))
    rows.append((f"G{depth}", "or", "gate", ["X", "Y"]))
    out = tf.equate(_table([(r[0], r[2] if r[2] == "top" else r[1], r[2], r[3]) for r in rows]))
    assert out.count("(") == depth + 2 and "G0" not in out


def test_shared_gates_hit_max_terms():
    rows = [("T", "top", "top", ["G0"])]
    for i in range(25):  # each gate uses the next one twice: 2**25 mentions
        rows.append((f"G{i}", "and", "gate", [f"G{i+1}", f"G{i+1}"] if i < 24 else ["A", "B"]))
    d = _table([(r[0], "and" if r[2] == "gate" else "top", r[2], r[3]) for r in rows])
    d["items"] = d["items"].apply(lambda x: list(x))
    with pytest.raises(ValueError, match="mention basic events"):
        tf.equate(d, form="full")
    old = options["max_terms"]
    options["max_terms"] = 1e9
    try:
        assert tf.equate(d).count("A") == 2 ** 24
    finally:
        options["max_terms"] = old


def test_cycle_is_named():
    d = _table([("T", "top", "top", ["G1"]), ("G1", "and", "gate", ["G2", "A"]),
                ("G2", "or", "gate", ["G1", "B"])])
    with pytest.raises(ValueError, match="G1 -> G2 -> G1"):
        tf.equate(d)


def test_gate_text_hook():
    assert eq_mod._gate_text("and", ["a", "b"]) == " (a * b) "
    assert eq_mod._gate_text("or", ["a", "b"], None) == " (a + b) "


def _chain(n=30):
    rows = [(f"G{i}", "and", "gate", [f"G{i+1}", f"G{i+1}"]) for i in range(1, n)]
    rows = [("T", "top", "top", ["G1"])] + rows + [(f"G{n}", "or", "gate", ["A", "B"])]
    d = _table(rows)
    d["items"] = d["items"].apply(list)
    return d


def test_chain_of_doubly_shared_gates_is_compact_in_auto():
    import time
    d = _chain()
    t = time.time()
    with pytest.raises(ValueError, match=r"times \(limit"):
        tf.equate(d, form="full")
    with pytest.warns(tf.normal_form.TidyfaultMessage, match="compact form") as w:
        eq = tf.equate(d)
    assert len(w) == 1 and time.time() - t < 2
    assert len(eq) == 30 and list(eq)[:2] == ["T", "G2"] or list(eq)[1] == "G2"
    f = tf.formulate(eq)
    assert f.args == ["A", "B"]
    assert tf.quantify_binary(f, {"A": 1, "B": 0}) and not tf.quantify_binary(f, {"A": 0, "B": 0})


def test_no_message_when_nothing_repeats():
    import warnings
    d = _table([("T", "top", "top", ["G1"]), ("G1", "and", "gate", ["A", "B"])])
    d["items"] = d["items"].apply(list)
    old = options["max_terms"]
    options["max_terms"] = 1
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            out = tf.equate(d)
        assert isinstance(out, str)
        assert tf.equate(d, form="compact") == out
    finally:
        options["max_terms"] = old
