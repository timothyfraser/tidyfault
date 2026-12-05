"""NOT, XOR, voting gates and house events through curate(), equate(), formulate(), calculate()."""
import numpy as np
import pandas as pd
import pytest

import tidyfault as tf


def _tree():
    nodes = pd.DataFrame({
        "id": range(1, 13),
        "event": ["TOP", "G0", "V", "N", "X", "A", "B", "A-1", "D", "E", "H1", "H2"],
        "type": ["top", "or", "vote", "not", "xor", "basic", "basic", "basic", "basic", "basic",
                 "true", "false"],
        "k": [None, None, 2] + [None] * 9})
    edges = pd.DataFrame({"from": [1, 2, 2, 2, 3, 3, 3, 4, 5, 5, 2],
                          "to": [2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12]})
    return nodes, edges


def test_equation_text_matches_r():
    g = tf.curate(*_tree())
    sets = dict(zip(g["gate"], g["set"]))
    assert sets["V"] == " vote(2, A, B, `A-1`) "
    assert sets["N"] == " not(D) "
    assert sets["X"] == " xor(E, 1) "
    assert sets["G0"] == " (V + N + X + 0) "
    assert g["k"].dropna().tolist() == [2.0]
    assert tf.equate(g) == " ( ( vote(2, A, B, `A-1`)  +  not(D)  +  xor(E, 1)  + 0) ) "


def test_function_semantics_and_repr():
    f = tf.formulate(tf.equate(tf.curate(*_tree())))
    assert f.args == ["A", "A-1", "B", "D", "E"]
    assert repr(f).startswith("function (A, `A-1`, B, D, E)")
    assert f.body == "((vote(2, A, B, `A-1`) + not(D) + xor(E, 1) + 0))"
    assert f(1, 1, 0, 1, 1) == 1.0 and f(0, 0, 0, 1, 1) == 0.0
    assert f(0, 0, 0, 0, 1) >= 1                      # not(D) fails when D works
    assert tf.formulate("not(A)")(2) == 0.0           # 1 or more is a failure
    assert np.isnan(tf.formulate("not(A)")(np.nan))
    assert np.isnan(tf.formulate("xor(A, B)")(np.nan, 1))
    assert np.isnan(tf.formulate("vote(2, A, B, C)")(1, np.nan, 1))
    assert tf.calculate(f)["outcome"].isin([0.0, 1.0]).all()


def test_parse_tree_interface():
    t = tf.formulate(" ( not(A) + xor(A, `B-1`) + vote(2, A, B, C) * 1) ")._tree
    nodes = []
    stack = [t]
    while stack:
        n = stack.pop()
        nodes.append(n)
        stack += [c for c in (n[1:] if n[0] in ("+", "*") else [n[1]] if n[0] == "paren" else
                              n[-1] if n[0] == "call" else []) if isinstance(c, tuple)]
    assert ("call", "not", [("name", "A")]) in nodes
    assert ("call", "xor", [("name", "A"), ("name", "B-1")]) in nodes
    assert any(n[:3] == ("call", "vote", 2) for n in nodes)
    assert ("num", 1.0, "1") in nodes


def test_depth_500():
    eq = "A"
    for i in range(500):
        eq = f" ({eq} * B{i}) " if i % 2 else f" not({eq} + B{i}) "
    f = tf.formulate(eq)
    assert len(f.args) == 501 and f(**{a: 0 for a in f.args}) in (0.0, 1.0)


@pytest.mark.parametrize("types,msg", [
    (["top", "or", "not", "basic", "basic"], "needs exactly 1 input but has 2"),
    (["top", "or", "xor", "basic", "basic"], None),
])
def test_child_counts(types, msg):
    nodes = pd.DataFrame({"id": [1, 2, 3, 4, 5], "event": ["T", "G", "H", "A", "B"], "type": types})
    edges = pd.DataFrame({"from": [1, 2, 3, 3], "to": [2, 3, 4, 5]})
    if msg:
        with pytest.raises(ValueError, match=msg):
            tf.curate(nodes, edges)
    else:
        assert tf.curate(nodes, edges)["set"].tolist()[1] == " (H) "


def test_vote_needs_k_and_transfer_symbol():
    nodes, edges = _tree()
    with pytest.raises(ValueError, match="needs a whole number `k`"):
        tf.curate(nodes.assign(k=None), edges)
    t = pd.DataFrame({"id": [1, 2, 3, 4, 5], "event": ["T", "G", "A", "G", "B"],
                      "type": ["top", "or", "basic", "basic", "basic"]})
    e = pd.DataFrame({"from": [1, 2, 2], "to": [2, 3, 4]})
    assert tf.as_tree(t, e)["event"].tolist()[3] == "G"    # a transfer symbol, not an error
