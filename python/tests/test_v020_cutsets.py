# concentrate(method="bottomup", max_order=): same list as MOCUS and R, limits, deep trees.
import json
import random
from pathlib import Path

import pandas as pd
import pytest

import tidyfault as tf
from tidyfault._options import options

REF = json.loads((Path(__file__).resolve().parent / "reference" / "r_reference.json").read_text(encoding="utf-8"))
NAMES = {"fake": ("fakenodes", "fakeedges"), "db": ("db_nodes", "db_edges"),
         "ai": ("ai_nodes", "ai_edges"), "security": ("security_nodes", "security_edges"),
         "it_security": ("it_security_nodes", "it_security_edges"),
         "breach": ("breach_nodes", "breach_edges")}
METHODS = ("bottomup", "mocus_rcpp", "mocus_r", "mocus_original")


def _as_list(v):
    return v if isinstance(v, list) else [v]


def _gates(name):
    n, e = NAMES[name]
    return tf.curate(tf.load_data(n), tf.load_data(e))


def _random_tree(seed):
    rnd = random.Random(seed)
    ng, ne = rnd.randint(4, 12), rnd.randint(5, 14)
    gates = [f"G{i}" for i in range(1, ng + 1)]
    ev = [f"E{i:02d}" for i in range(ne)]
    rows = [("TOP", "top", "top", ["G1"])]
    for i, g in enumerate(gates):
        pool = ev + gates[i + 1:i + 3]
        rows.append((g, rnd.choice(["and", "or"]), "gate", rnd.sample(pool, rnd.randint(2, 3))))
    return pd.DataFrame([{"gate": g, "type": t, "class": c, "items": it, "set": ""}
                         for g, t, c, it in rows])


@pytest.mark.parametrize("name", list(NAMES))
def test_all_methods_match_r(name):
    rec = REF["trees"][name]
    for m in METHODS:
        assert tf.concentrate(_gates(name), method=m) == _as_list(rec["concentrate"]), (name, m)


@pytest.mark.parametrize("seed", range(20))
def test_random_trees_methods_agree(seed):
    d = _random_tree(seed)
    base = tf.concentrate(d, method="mocus_r")
    assert tf.concentrate(d) == base
    for k in (1, 2, 3):
        assert tf.concentrate(d, max_order=k) == [c for c in base if c.count("*") < k]


def test_default_method_is_bottomup_and_validation():
    g = _gates("fake")
    assert tf.concentrate(g) == tf.concentrate(g, method="bottomup")
    with pytest.raises(ValueError, match="method"):
        tf.concentrate(g, method="nope")
    for bad in (0, 1.5, -1, "2"):
        with pytest.raises(ValueError, match="max_order"):
            tf.concentrate(g, max_order=bad)
    assert tf.concentrate(g, max_order=1) == [c for c in tf.concentrate(g) if "*" not in c]


def test_max_order_leaves_none():
    d = pd.DataFrame([{"gate": "T", "type": "top", "class": "top", "items": ["G"], "set": ""},
                      {"gate": "G", "type": "and", "class": "gate", "items": ["A", "B"], "set": ""}])
    assert tf.concentrate(d, max_order=1) == []
    assert tf.concentrate(d) == ["A*B"]


def test_max_sets_limit_names_the_gate():
    d = pd.DataFrame([{"gate": "T", "type": "top", "class": "top", "items": ["G"], "set": ""},
                      {"gate": "G", "type": "and", "class": "gate", "items": ["O1", "O2"], "set": ""},
                      {"gate": "O1", "type": "or", "class": "gate", "items": ["A", "B", "C"], "set": ""},
                      {"gate": "O2", "type": "or", "class": "gate", "items": ["D", "E", "F"], "set": ""}])
    old = options["max_sets"]
    options["max_sets"] = 5
    try:
        with pytest.raises(ValueError, match="Gate G produced more than"):
            tf.concentrate(d)
        assert tf.concentrate(d, method="mocus_r")  # top-down is not limited
    finally:
        options["max_sets"] = old


def test_deep_tree():
    depth = 3000
    rows = [{"gate": "T", "type": "top", "class": "top", "items": ["G0"], "set": ""}]
    for i in range(depth):
        rows.append({"gate": f"G{i}", "type": "or", "class": "gate",
                     "items": [f"G{i+1}", f"E{i:04d}"], "set": ""})
    rows.append({"gate": f"G{depth}", "type": "or", "class": "gate", "items": ["X", "Y"], "set": ""})
    out = tf.concentrate(pd.DataFrame(rows))
    assert len(out) == depth + 2


def test_non_and_or_gate_is_refused():
    d = pd.DataFrame([{"gate": "T", "type": "top", "class": "top", "items": ["G"], "set": ""},
                      {"gate": "G", "type": "nand", "class": "gate", "items": ["A", "B"], "set": ""}])
    with pytest.raises(ValueError, match="AND and OR gates only"):
        tf.concentrate(d)
