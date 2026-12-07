# Compact equations, the 0/1 evaluation on True/False, and the new options.
import numpy as np
import pandas as pd
import pytest

import tidyfault as tf
from tidyfault._options import options

SHARED = pd.DataFrame({
    "gate": ["T", "G1", "G2", "G3"], "type": ["and", "or", "or", "and"],
    "set": ["(G1 * G2)", "(G3 + A)", "(G3 + B)", "(C * D)"],
    "items": [["G1", "G2"], ["G3", "A"], ["G3", "B"], ["C", "D"]]})


def test_options_defaults():
    assert (options["switch_splits"], options["switch_sets"], options["max_nodes"]) == (5000, 1e5, 2e7)


def test_compact_form_shape_and_formulate():
    eq = tf.equate(SHARED, form="compact")
    assert list(eq) == ["T", "G3"]
    f = tf.formulate(eq)
    assert f.args == ["A", "B", "C", "D"]
    full = tf.formulate(tf.equate(SHARED, form="full"))
    grid = pd.DataFrame(np.array(np.meshgrid(*[[0, 1]] * 4)).reshape(4, -1).T, columns=list("ABCD"))
    assert (tf.quantify_binary(f, grid) == tf.quantify_binary(full, grid)).all()
    assert (f(**{c: grid[c].to_numpy() for c in "ABCD"}) >= 1).tolist() == tf.quantify_binary(f, grid).tolist()


def test_formulate_compact_errors():
    with pytest.raises(ValueError, match="never used"):
        tf.formulate({"T": "(A + B)", "G": "(C * D)"})
    with pytest.raises(ValueError, match="used by itself or by a part written before"):
        tf.formulate({"T": "(G + A)", "G": "(H + B)", "H": "(G * C)"})


def test_boolean_evaluation_does_not_overflow_and_keeps_missing():
    n = 40
    eq = " ( " + " * ".join(f"(A{i} + A{i+1})" for i in range(n)) + " ) "
    f = tf.formulate(eq)
    ones = pd.DataFrame({a: [1.0, 1.0] for a in f.args})
    assert tf.quantify_binary(f, ones).tolist() == [True, True]
    ones.loc[1, "A3"] = np.nan
    out = tf.quantify_binary(f, ones)
    assert out[0] and out[1] is pd.NA
    assert tf.quantify_binary(f, {a: np.nan if a == "A3" else 1 for a in f.args}) is pd.NA
    assert tf.quantify_binary(f, {a: 1 for a in f.args}) is True or tf.quantify_binary(f, {a: 1 for a in f.args})


def test_not_xor_vote_on_booleans():
    f = tf.formulate(" ( not(A) + xor(B, C) + vote(2, A, B, C) ) ")
    grid = pd.DataFrame(np.array(np.meshgrid(*[[0, 1]] * 3)).reshape(3, -1).T, columns=list("ABC"))
    assert (tf.quantify_binary(f, grid) == (f(**{c: grid[c].to_numpy() for c in "ABC"}) >= 1)).all()


# ---- box 2: the decision table and quantify(method =) ----

import warnings as _w

from tidyfault._options import options as _opt
from tidyfault import _engine
from tidyfault._prob_direct import TooManyNodes, prob_direct
from tidyfault.normal_form import TidyfaultMessage

_EQ = "((A + B) * (A + C)) + xor(B, D) + vote(2, A, C, D) + not(E * A)"


def _scenarios(f, n=4, seed=1):
    return pd.DataFrame(np.random.default_rng(seed).random((n, len(f.args))), columns=f.args)


def test_table_engine_matches_split_and_truth_table():
    f = tf.formulate(_EQ)
    nd = _scenarios(f)
    P = nd.to_numpy().copy()  # writable under pandas 3 copy-on-write
    split = prob_direct(f, f.args, P)
    table = prob_direct(f, f.args, P, engine="table")
    truth = tf.quantify_prob(f, nd, truth_table=tf.calculate(f))
    assert np.allclose(split, table, atol=1e-12) and np.allclose(truth, table, atol=1e-12)
    P[1, 0] = np.nan
    assert np.isnan(prob_direct(f, f.args, P, engine="table")[1])


def test_table_engine_on_compact_function_and_constants():
    f = tf.formulate(tf.equate(SHARED, form="compact"))
    full = tf.formulate(tf.equate(SHARED, form="full"))
    nd = _scenarios(f)
    split = prob_direct(f, f.args, nd.to_numpy())
    want = tf.quantify_prob(full, nd, truth_table=tf.calculate(full))
    if _engine.core() is None:  # the pure-Python split engine leaves compact functions to the truth table
        assert split is None
    else:  # the compiled split engine solves them, as R's does
        assert np.allclose(split, want, atol=1e-12)
    assert np.allclose(prob_direct(f, f.args, nd.to_numpy(), engine="table"), want, atol=1e-12)
    g = tf.formulate("(A * 1) + (B * 0)")
    assert np.allclose(prob_direct(g, g.args, np.array([[0.3, 0.9]]), engine="table"), [0.3])


def test_table_engine_deep_chain_and_node_limit():
    n = 1200
    f = tf.formulate(" * ".join(f"(A{i} + A{i + 1})" for i in range(n)))
    P = np.full((1, len(f.args)), 0.5)
    got = prob_direct(f, f.args, P, engine="table")
    assert 0 < got[0] < 1
    with pytest.raises(TooManyNodes):
        prob_direct(f, f.args, P, engine="table", max_nodes=50)
    with pytest.raises(ValueError, match="engine"):
        prob_direct(f, f.args, P, engine="x")


def test_method_arguments():
    f = tf.formulate(_EQ)
    nd = _scenarios(f)
    with _w.catch_warnings(record=True) as seen:
        _w.simplefilter("always")
        a = tf.quantify(f, nd, prob=True)
        b = tf.quantify(f, nd, prob=True, method="pivotal")
        c = tf.quantify(f, nd, prob=True, method="bdd")
    assert not [w for w in seen if issubclass(w.category, TidyfaultMessage)]
    assert np.allclose(a, b) and np.allclose(a, c, atol=1e-12)
    with pytest.raises(ValueError, match="needs `prob = TRUE` and `fast = TRUE`"):
        tf.quantify(f, nd, method="bdd")
    with pytest.raises(ValueError, match="needs `prob = TRUE` and `fast = TRUE`"):
        tf.quantify(f, nd, prob=True, fast=False, method="bdd")
    with pytest.raises(ValueError, match="method must be"):
        tf.quantify(f, nd, prob=True, method="mocus")


def test_auto_switches_with_one_message_on_compact_and_on_splits():
    f = tf.formulate(tf.equate(SHARED, form="compact"))
    nd = _scenarios(f)
    with pytest.warns(TidyfaultMessage, match="compact form") as seen:
        auto = tf.quantify(f, nd, prob=True)
    assert len(seen) == 1 and "Choose with `method`." in str(seen[0].message)
    with _w.catch_warnings(record=True) as seen:
        _w.simplefilter("always")
        assert np.allclose(tf.quantify(f, nd, prob=True, method="bdd"), auto)
        tf.quantify(f, nd, prob=True, method="pivotal")
    assert not [w for w in seen if issubclass(w.category, TidyfaultMessage)]

    g = tf.formulate(_EQ)
    old = _opt["switch_splits"]
    _opt["switch_splits"] = 0
    try:
        with pytest.warns(TidyfaultMessage, match=r"passed 0 splits\), so the exact probability") as seen:
            sw = tf.quantify(g, _scenarios(g), prob=True)
    finally:
        _opt["switch_splits"] = old
    assert len(seen) == 1 and np.allclose(sw, tf.quantify(g, _scenarios(g), prob=True, method="pivotal"))


def test_diagram_limit_falls_back_to_truth_table_for_small_trees():
    f = tf.formulate(_EQ)
    nd = _scenarios(f)
    old = _opt["max_nodes"]
    _opt["max_nodes"] = 2
    try:
        got = tf.quantify(f, nd, prob=True, method="bdd")
    finally:
        _opt["max_nodes"] = old
    assert np.allclose(got, tf.quantify(f, nd, prob=True, method="pivotal"))


# --- against R: the compact form, the three methods, the messages word for word ---

import json as _json
import warnings as _warnings
from pathlib import Path as _Path

_REF = _json.loads((_Path(__file__).resolve().parent / "reference" / "r_reference.json")
                   .read_text(encoding="utf-8"))
_C = _REF["compact"]
_METHOD_TREES = {"db": ("db_nodes", "db_edges"), "ai": ("ai_nodes", "ai_edges"),
                 "security": ("security_nodes", "security_edges"),
                 "it_security": ("it_security_nodes", "it_security_edges")}


def _texts(rec):
    return [str(w.message) for w in rec if issubclass(w.category, TidyfaultMessage)]


def _shared_gates():
    nodes = pd.DataFrame({"id": _C["nodes"]["id"], "event": _C["nodes"]["event"],
                          "type": pd.Categorical(_C["nodes"]["type"], categories=tf.NODE_TYPES)})
    edges = pd.DataFrame({"from": _C["edges"]["from"], "to": _C["edges"]["to"]})
    return tf.curate(nodes, edges)


def _floats(v):
    return np.array([float(x) for x in (v if isinstance(v, list) else [v])])


def test_compact_form_matches_r():
    g = _shared_gates()
    eq = tf.equate(g, form="compact")
    assert list(eq) == _C["compact_names"]
    assert list(eq.values()) == _C["compact"]
    assert tf.equate(g, form="full") == _C["full"]
    with _warnings.catch_warnings(record=True) as rec:
        _warnings.simplefilter("always")
        assert tf.equate(g) == _C["auto_below_limit"]
    assert _texts(rec) == []
    f = tf.formulate(eq)
    assert tf.formal_args(f) == _C["formals"]
    p = {k: float(v) for k, v in _C["probs"].items()}
    want = float(_C["probability"])
    assert float(_C["probability_full"]) == pytest.approx(want, abs=1e-12)
    for method in ("pivotal", "bdd"):
        assert tf.quantify(f, p, prob=True, method=method) == pytest.approx(want, abs=1e-12)


def test_m1_text_matches_r():
    old = options["max_terms"]
    options["max_terms"] = 3
    try:
        with _warnings.catch_warnings(record=True) as rec:
            _warnings.simplefilter("always")
            eq = tf.equate(_shared_gates())
    finally:
        options["max_terms"] = old
    assert list(eq) == _C["auto_over_limit_names"] and list(eq.values()) == _C["auto_over_limit"]
    assert _texts(rec) == _C["m1"]


def test_m3_text_and_value_match_r():
    f = tf.formulate(tf.equate(_shared_gates(), form="compact"))
    p = {k: float(v) for k, v in _C["probs"].items()}
    with _warnings.catch_warnings(record=True) as rec:
        _warnings.simplefilter("always")
        got = tf.quantify(f, p, prob=True)
    assert _texts(rec) == _C["m3"]
    assert got == pytest.approx(float(_C["probability_auto"]), abs=1e-12)


def test_m2_text_and_value_match_r():
    f = tf.formulate(tf.equate(_shared_gates(), form="full"))
    p = {k: float(v) for k, v in _C["probs"].items()}
    old = options["switch_splits"]
    options["switch_splits"] = 0
    try:
        with _warnings.catch_warnings(record=True) as rec:
            _warnings.simplefilter("always")
            got = tf.quantify(f, p, prob=True)
    finally:
        options["switch_splits"] = old
    assert _texts(rec) == _C["m2"]
    assert got == pytest.approx(float(_C["probability_budget0"]), abs=1e-12)


@pytest.mark.parametrize("name", list(_METHOD_TREES))
def test_three_methods_match_r(name):
    n, e = _METHOD_TREES[name]
    f = tf.formulate(tf.equate(tf.curate(tf.load_data(n), tf.load_data(e))))
    rec = _REF["methods"][name]
    nd = pd.DataFrame({k: _floats(v) for k, v in rec["scenarios"].items()})[tf.formal_args(f)]
    for method in ("auto", "pivotal", "bdd"):
        with _warnings.catch_warnings(record=True) as seen:
            _warnings.simplefilter("always")
            got = tf.quantify(f, nd, prob=True, method=method)
        assert np.allclose(got, _floats(rec[method]), rtol=0, atol=1e-12), method
        assert _texts(seen) == []
    old = options["switch_splits"]
    options["switch_splits"] = 0
    try:
        with _warnings.catch_warnings(record=True) as seen:
            _warnings.simplefilter("always")
            got = tf.quantify(f, nd, prob=True)
    finally:
        options["switch_splits"] = old
    assert _texts(seen) == rec["m2"]
    assert np.allclose(got, _floats(rec["auto_budget0"]), rtol=0, atol=1e-12)


def test_switch_message_class(monkeypatch):
    import warnings
    import tidyfault as tf
    assert issubclass(tf.TidyfaultSwitch, tf.TidyfaultMessage)
    monkeypatch.setitem(tf.options, "switch_splits", 0)
    f = tf.formulate(tf.equate(SHARED, form="full"))
    P = dict(zip(tf.formal_args(f), [0.1, 0.2, 0.3, 0.4]))
    with warnings.catch_warnings(record=True) as w:
        warnings.simplefilter("always")
        tf.quantify_prob(f, P)
    sw = [x for x in w if issubclass(x.category, tf.TidyfaultSwitch)]
    assert sw and all(issubclass(x.category, tf.TidyfaultMessage) for x in sw)
    with warnings.catch_warnings(record=True) as w:
        warnings.simplefilter("always")
        warnings.filterwarnings("ignore", category=tf.TidyfaultSwitch)
        tf.quantify_prob(f, P)
    assert not [x for x in w if issubclass(x.category, tf.TidyfaultSwitch)]


def test_max_splits_option_takes_effect(monkeypatch):
    import tidyfault as tf
    from tidyfault import _prob_direct
    f = tf.formulate(tf.equate(SHARED, form="full"))
    monkeypatch.setitem(tf.options, "max_splits", 0)
    with pytest.raises(_prob_direct.TooManySplits):
        _prob_direct.prob_direct(f, tf.formal_args(f), [[0.1, 0.2, 0.3, 0.4]])
