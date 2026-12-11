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
METHODS = ("auto", "bottomup", "bdd", "mocus_rcpp", "mocus_r", "mocus_original")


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


def test_default_method_is_auto_and_validation():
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
            tf.concentrate(d, method="bottomup")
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


def _and_of_ors(k=3):
    rows = [{"gate": "T", "type": "top", "class": "top", "items": ["G"], "set": ""},
            {"gate": "G", "type": "and", "class": "gate", "items": ["O1", "O2"], "set": ""}]
    for i, o in enumerate(("O1", "O2")):
        rows.append({"gate": o, "type": "or", "class": "gate",
                     "items": [f"{'ABCDEF'[i * k + j]}" for j in range(k)], "set": ""})
    return pd.DataFrame(rows)


def _messages(fn):
    import warnings
    from tidyfault.normal_form import TidyfaultMessage
    with warnings.catch_warnings(record=True) as w:
        warnings.simplefilter("always")
        out = fn()
    return out, [str(x.message) for x in w if issubclass(x.category, TidyfaultMessage)]


@pytest.mark.parametrize("name", list(NAMES))
def test_bdd_equals_bottomup_on_bundled_trees(name):
    g = _gates(name)
    for k in (None, 1, 2, 3):
        assert tf.concentrate(g, method="bdd", max_order=k) == tf.concentrate(g, method="bottomup", max_order=k)


@pytest.mark.parametrize("seed", range(40))
def test_bdd_equals_bottomup_on_random_trees(seed):
    d = _random_tree(seed)
    for k in (None, 1, 2, 3):
        assert tf.concentrate(d, method="bdd", max_order=k) == tf.concentrate(d, method="bottomup", max_order=k)


def test_bdd_counts_by_size_match_the_list():
    from tidyfault.cutsets_bottomup import cutsets_dd
    from tidyfault.normal_form import as_and_or
    for name in NAMES:
        g = as_and_or(_gates(name))
        sets = tf.concentrate(_gates(name))
        tab = cutsets_dd(g, count_only=True)
        sizes = pd.Series([c.count("*") + 1 for c in sets]).value_counts().sort_index()
        assert tab["order"].tolist() == sizes.index.tolist()
        assert tab["n"].tolist() == sizes.tolist()


def test_bdd_refuses_not_and_xor_and_auto_keeps_bottomup():
    d = pd.DataFrame([{"gate": "T", "type": "top", "class": "top", "items": ["G"], "set": ""},
                      {"gate": "G", "type": "xor", "class": "gate", "items": ["A", "B"], "set": ""}])
    with pytest.raises(ValueError, match='reads trees without NOT or XOR gates'):
        tf.concentrate(d, method="bdd")
    out, msgs = _messages(lambda: tf.concentrate(d))
    assert out == ["A*!B", "!A*B"]
    assert len(msgs) == 1 and "NOT or XOR gates" in msgs[0]


def test_auto_switches_with_one_message_and_the_same_list():
    d = _and_of_ors()
    old = options["switch_sets"]
    options["switch_sets"] = 0
    try:
        out, msgs = _messages(lambda: tf.concentrate(d))
    finally:
        options["switch_sets"] = old
    assert out == tf.concentrate(d, method="bottomup")
    assert len(msgs) == 1
    assert msgs[0] == ("This tree is too large for the default method (a gate passed 0 candidate cut sets), "
                       "so the minimal cut sets were found with a binary decision diagram. "
                       "The list is the same. Choose with `method`.")
    assert _messages(lambda: tf.concentrate(d))[1] == []


def test_bdd_limits():
    d = _and_of_ors()
    old = dict(options)
    try:
        options["max_sets"] = 5
        with pytest.raises(ValueError, match=r"This tree has 9 minimal cut sets.*limit 5"):
            tf.concentrate(d, method="bdd")
        options["max_sets"] = old["max_sets"]
        options["max_nodes"] = 4
        with pytest.raises(ValueError, match="passed 4 rows"):
            tf.concentrate(d, method="bdd")
    finally:
        options.update(old)


def test_bdd_deep_tree():
    depth = 1500
    rows = [{"gate": "T", "type": "top", "class": "top", "items": ["G0"], "set": ""}]
    for i in range(depth):
        rows.append({"gate": f"G{i}", "type": "or", "class": "gate",
                     "items": [f"G{i+1}", f"E{i:04d}"], "set": ""})
    rows.append({"gate": f"G{depth}", "type": "or", "class": "gate", "items": ["X", "Y"], "set": ""})
    d = pd.DataFrame(rows)
    assert tf.concentrate(d, method="bdd") == tf.concentrate(d, method="bottomup")
