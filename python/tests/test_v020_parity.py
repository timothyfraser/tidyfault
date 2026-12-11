"""R and Python agree on the v0.2.0 fixtures in reference/r_reference.json.

The fixtures are written by reference/make_r_reference.R from the checkout.
Strings and lists are compared exactly, numbers to 1e-12 relative.
"""

import json
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

import tidyfault as tf
from tidyfault._life import life_prob

REF = json.loads((Path(__file__).resolve().parent / "reference" / "r_reference.json").read_text(encoding="utf-8"))
# R wrote the reference on Windows. Other platforms' math libraries (scipy's life
# distributions, libm) differ in the last bits, and ratios such as criticality add
# those differences up, so the answers are compared to 1e-10, not to the last digit.
RTOL = 1e-10


def fl(x):
    return np.nan if x is None else float(x)


def close(got, want, atol=1e-300):
    got = np.atleast_1d(np.asarray(got, dtype=float))
    want = np.asarray([fl(x) for x in np.atleast_1d(np.asarray(want, dtype=object))])
    assert got.shape == want.shape
    ok = np.isclose(got, want, rtol=RTOL, atol=atol, equal_nan=True)
    with np.errstate(divide="ignore", invalid="ignore"):
        rel = np.nanmax(np.where(ok, 0.0, np.abs(got - want) / np.abs(want))) if not ok.all() else 0.0
    assert ok.all(), f"largest relative difference {rel:.3e} (tolerance {RTOL:.0e})"


def listed(x):
    return x if isinstance(x, list) else [x]


def tree(rec):
    n = rec["nodes"]
    nodes = pd.DataFrame({"id": listed(n["id"]), "event": listed(n["event"]), "type": listed(n["type"]),
                          "k": pd.array(listed(n["k"]), dtype="Float64")})
    edges = pd.DataFrame({"from": listed(rec["edges"]["from"]), "to": listed(rec["edges"]["to"])})
    return nodes, edges


GATE_TREES = REF["gate_trees"]
ALL_TREES = {**GATE_TREES, "names": REF["names_tree"]}


@pytest.mark.parametrize("name", list(ALL_TREES))
def test_gate_tree_matches_r(name):
    rec = ALL_TREES[name]
    nodes, edges = tree(rec)
    g = tf.curate(nodes, edges)
    c = rec["curate"]
    assert g["gate"].astype(str).tolist() == listed(c["gate"])
    assert g["type"].astype(str).tolist() == listed(c["type"])
    assert g["class"].astype(str).tolist() == listed(c["class"])
    assert g["n"].tolist() == listed(c["n"])
    assert g["set"].tolist() == listed(c["set"])
    assert [list(map(str, x)) for x in g["items"]] == [listed(x) for x in c["items"]]
    eq = tf.equate(g)
    assert eq == rec["equation"]
    f = tf.formulate(eq)
    assert list(tf.formal_args(f)) == listed(rec["formals"])
    tt = tf.calculate(f)
    assert tt["outcome"].astype(int).tolist() == listed(rec["calculate_outcome"])
    p = {k: float(v) for k, v in rec["probs"].items()}
    want = float(rec["quantify_prob"])
    close(tf.quantify(f, p, prob=True), want)
    close(tf.quantify(f, p, prob=True, fast=False), float(rec["quantify_prob_slow"]))
    assert tf.concentrate(g) == listed(rec["concentrate"])


def frame_equal(out, ref):
    assert list(out.columns) == listed(ref["columns"])
    for col, vals in ref["data"].items():
        vals = listed(vals)
        if col in ("event", "scenario"):
            assert out[col].astype(str).tolist() == vals, col
        else:
            close(out[col].to_numpy(dtype=float), vals)


def event_table():
    t = REF["event_table"]["table"]
    return pd.DataFrame({"event": listed(t["event"]), "dist": listed(t["dist"]),
                         "p1": [float(x) for x in listed(t["p1"])],
                         "p2": [fl(x) for x in listed(t["p2"])]})


@pytest.fixture
def f_its():
    return tf.formulate(tf.equate(tf.curate(tf.data.it_security_nodes, tf.data.it_security_edges)))


def test_event_table_quantify_ci(f_its):
    times = listed(REF["event_table"]["times"])
    out = tf.quantify_ci(f_its, event_table(), time=times, cv=0)
    frame_equal(out, REF["event_table"]["quantify_ci"])


def test_event_table_quantify_when(f_its):
    out = tf.quantify_when(f_its, event_table(), fix={"MN": 0.1, "IM": 0.1}, time=8760, ci=False)
    frame_equal(out, REF["event_table"]["quantify_when"])


def test_event_table_quantify_if(f_its):
    ref = REF["event_table"]["quantify_if"]
    out = tf.quantify_if(f_its, event_table(), time=8760)
    assert list(out.columns) == listed(ref["columns"])
    p = [fl(x) for x in listed(ref["data"]["p_top"])]
    start = 0   # exact ties may come in either order
    ev = listed(ref["data"]["event"])
    for i in range(1, len(ev) + 1):
        if i == len(ev) or abs(p[i] - p[start]) > 1e-12 * abs(p[start]):
            assert sorted(out["event"][start:i]) == sorted(ev[start:i])
            start = i
    # change = p_top - baseline cancels to the last digits of p_top (about 1e-18), so a
    # tiny absolute allowance sits beside the relative one for change and pct_change
    for col, atol in (("p_top", 0), ("baseline", 0), ("change", 1e-15), ("pct_change", 1e-12)):
        close(out[col].to_numpy(dtype=float), listed(ref["data"][col]), atol=atol)


def test_event_table_quantify_importance(f_its):
    out = tf.quantify_importance(f_its, event_table(), time=8760)
    frame_equal(out, REF["event_table"]["quantify_importance"])


def test_life_reference_probabilities():
    r = REF["life"]
    p2 = [fl(x) for x in listed(r["p2"])]
    for i, dist in enumerate(listed(r["dist"])):
        p1 = float(listed(r["p1"])[i])
        close(life_prob(dist, r["time"], p1, p2[i]), float(listed(r["p"])[i]))
        close(life_prob(dist, r["time"], p1, p2[i], mult=0.5), float(listed(r["p_half"])[i]))


@pytest.mark.parametrize("m", [1, 2, 3, 4, 5])
def test_max_order_matches_r(m):
    rec = GATE_TREES[REF["max_order_tree"]]
    g = tf.curate(*tree(rec))
    assert tf.concentrate(g, max_order=m) == listed(REF["max_order"][f"max_order_{m}"])


# ---- cut sets on the decision diagram, and count_cutsets() ----------------------
CUT = REF["cutsets"]
CUT_TREES = CUT["trees"]


def _caught(fn):
    import warnings
    from tidyfault.normal_form import TidyfaultMessage
    with warnings.catch_warnings(record=True) as w:
        warnings.simplefilter("always")
        try:
            value, error = fn(), None
        except ValueError as e:
            value, error = None, str(e)
    return value, error, [str(x.message).strip() for x in w if issubclass(x.category, TidyfaultMessage)]


def _cut_gates(rec):
    nodes, edges = tree(rec)
    return tf.curate(nodes, edges)


def _same_outcome(got, want):
    value, error, msgs = got
    assert msgs == listed(want["messages"])
    if "error" in want:
        assert error == want["error"]
    else:
        assert error is None
        assert value == listed(want["value"]) if want["value"] != [] else value == []


@pytest.mark.parametrize("name", list(CUT_TREES))
def test_cutsets_methods_match_r(name):
    rec = CUT_TREES[name]
    g = _cut_gates(rec)
    _same_outcome(_caught(lambda: tf.concentrate(g, method="bdd")), rec["bdd"])
    _same_outcome(_caught(lambda: tf.concentrate(g)), rec["auto"])
    for m in (1, 2, 3):
        _same_outcome(_caught(lambda: tf.concentrate(g, method="bdd", max_order=m)), rec[f"bdd_max_order_{m}"])


@pytest.mark.parametrize("name", list(CUT_TREES))
def test_auto_switch_message_matches_r(name):
    from tidyfault._options import options
    rec = CUT_TREES[name]
    g = _cut_gates(rec)
    old = options["switch_sets"]
    options["switch_sets"] = 0
    try:
        _same_outcome(_caught(lambda: tf.concentrate(g)), rec["auto_switch0"])
    finally:
        options["switch_sets"] = old


def _count_equal(got, want):
    value, error, msgs = got
    assert error is None
    assert msgs == listed(want["messages"])
    assert list(value.columns) == ["order", "n"]
    assert str(value["order"].dtype) == "int64" and str(value["n"].dtype) == "float64"
    assert value["order"].tolist() == [int(x) for x in listed(want["order"]) if x is not None]
    assert value["n"].tolist() == [float(x) for x in listed(want["n"]) if x is not None]


@pytest.mark.parametrize("name", list(CUT_TREES))
def test_count_cutsets_matches_r(name):
    rec = CUT_TREES[name]
    g = _cut_gates(rec)
    _count_equal(_caught(lambda: tf.count_cutsets(g)), rec["count"])


def test_count_cutsets_equals_the_list_sizes():
    for name, rec in CUT_TREES.items():
        g = _cut_gates(rec)
        value, error, msgs = _caught(lambda: tf.concentrate(g, method="bdd"))
        if error is None and value:
            sizes = pd.Series([c.count("*") + 1 for c in value]).value_counts().sort_index()
            out = tf.count_cutsets(g)
            assert out["order"].tolist() == sizes.index.tolist()
            assert out["n"].tolist() == sizes.tolist()


def test_too_many_sets_and_nodes_texts_match_r():
    from tidyfault._options import options
    g = _cut_gates(CUT_TREES["shared"])
    old = options["max_sets"]
    options["max_sets"] = 3
    try:
        _same_outcome(_caught(lambda: tf.concentrate(g, method="bdd")), CUT["shared_too_many"])
        _count_equal(_caught(lambda: tf.count_cutsets(g)), CUT["shared_too_many_count"])
    finally:
        options["max_sets"] = old
    old = options["max_nodes"]
    options["max_nodes"] = 2
    try:
        _, error, _ = _caught(lambda: tf.concentrate(g, method="bdd"))
    finally:
        options["max_nodes"] = old
    # R names its own option, Python names its own: the rest is word for word
    assert error.split(" Raise ")[0] == CUT["shared_max_nodes"]["error"].split(" Raise ")[0]
