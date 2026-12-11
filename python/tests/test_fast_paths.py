# python/tests/test_fast_paths.py
#
# Two speed-ups, tested against the code they replaced:
#   * concentrate(): bit-set absorption instead of pairwise comparison
#   * quantify_prob(): the formula evaluated on probability columns instead of
#     a 2^n truth table
# The old implementations are kept below as private reference functions.

import itertools
import random

import numpy as np
import pandas as pd
import pytest

import tidyfault as tf
from tidyfault import _options, _prob_direct
from tidyfault.concentrate import _minimal
from tidyfault.formulate import r_sort
from tidyfault.mocus import _mocus

BUNDLED = ["fake", "db", "ai", "security", "it_security", "breach"]
NAMES = {"fake": ("fakenodes", "fakeedges"), "db": ("db_nodes", "db_edges"),
         "ai": ("ai_nodes", "ai_edges"), "security": ("security_nodes", "security_edges"),
         "it_security": ("it_security_nodes", "it_security_edges"),
         "breach": ("breach_nodes", "breach_edges")}


# --- the old implementations (reference) -----------------------------------------

def _minimal_reference(cutsets):
    sets = []
    for cs in cutsets:
        s = frozenset(cs)
        if s not in sets:
            sets.append(s)
    return [s for s in sets if not any(o < s for o in sets)]


def _concentrate_reference(data):
    cutsets = _mocus(data)
    names = r_sort(list(dict.fromkeys(e for cs in cutsets for e in cs)))
    pos = {n: i for i, n in enumerate(names)}
    keyed = [sorted(s, key=pos.__getitem__) for s in _minimal_reference(cutsets)]
    keyed.sort(key=lambda s: (len(s), [pos[e] for e in s]))
    return ["*".join(s) for s in keyed]


def _prob_reference(f, P):
    """Sum over the failing rows of the full truth table; P is scenarios x events."""
    fargs = tf.formal_args(f)
    tt = tf.calculate(f)
    M = tt[fargs].to_numpy(dtype=float)
    terms = np.where(M[:, None, :] == 1, P[None, :, :], 1 - P[None, :, :])
    rows = np.prod(terms, axis=2)
    return rows[tt["outcome"].to_numpy() >= 1].sum(axis=0)


# --- helpers ---------------------------------------------------------------------

def _tree(nodes_spec, edges_spec):
    nodes = pd.DataFrame({"id": [n[0] for n in nodes_spec], "event": [n[1] for n in nodes_spec],
                          "type": pd.Categorical([n[2] for n in nodes_spec], categories=tf.NODE_TYPES)})
    edges = pd.DataFrame({"from": [e[0] for e in edges_spec], "to": [e[1] for e in edges_spec]})
    return tf.curate(nodes, edges)


def _and_of_ors(n_gates, width):
    """Top -> AND -> n_gates OR gates, each over `width` of its own basic events."""
    nodes = [(1, "T", "top"), (2, "AND", "and")]
    edges = [(1, 2)]
    nid = 3
    for g in range(n_gates):
        gid = nid
        nodes.append((gid, f"G{g:02d}", "or"))
        edges.append((2, gid))
        nid += 1
        for w in range(width):
            nodes.append((nid, f"E{g:02d}_{w}", "basic"))
            edges.append((gid, nid))
            nid += 1
    return _tree(nodes, edges)


def _random_formula(rng, events, depth):
    if depth == 0 or rng.random() < 0.2:
        return rng.choice(events)
    k = rng.randint(2, 3)
    op = rng.choice([" + ", " * "])
    return "(" + op.join(_random_formula(rng, events, depth - 1) for _ in range(k)) + ")"


# --- cut-set absorption ----------------------------------------------------------

@pytest.mark.parametrize("name", BUNDLED)
def test_minimal_equals_reference_on_bundled_trees(name):
    n, e = NAMES[name]
    data = tf.curate(tf.load_data(n), tf.load_data(e))
    cutsets = _mocus(data)
    assert set(_minimal(cutsets)) == set(_minimal_reference(cutsets))
    assert tf.concentrate(data) == _concentrate_reference(data)


def test_minimal_equals_reference_on_random_sets():
    rng = random.Random(7)
    pool = list("ABCDEFGHIJKL")
    for _ in range(200):
        sets = [rng.sample(pool, rng.randint(1, 6)) for _ in range(rng.randint(1, 40))]
        assert set(_minimal(sets)) == set(_minimal_reference(sets))
        assert len(_minimal(sets)) == len(set(_minimal(sets)))


def test_minimal_drops_duplicates_and_supersets():
    got = _minimal([["A", "B"], ["B", "A"], ["A", "B", "C"], ["C"], ["D", "C"]])
    assert set(got) == {frozenset("AB"), frozenset("C")}


def test_concentrate_1024_cut_sets():
    data = _and_of_ors(10, 2)
    got = tf.concentrate(data)
    assert len(got) == 1024
    assert got == _concentrate_reference(data)
    assert all(len(cs.split("*")) == 10 for cs in got)


# --- exact probability -----------------------------------------------------------

@pytest.mark.parametrize("name", BUNDLED)
def test_direct_probability_equals_truth_table_on_bundled_trees(name):
    n, e = NAMES[name]
    f = tf.formulate(tf.equate(tf.curate(tf.load_data(n), tf.load_data(e))))
    fargs = tf.formal_args(f)
    P = np.random.default_rng(3).uniform(0, 1, size=(5, len(fargs)))
    got = tf.quantify_prob(f, pd.DataFrame(P, columns=fargs))
    np.testing.assert_allclose(got, _prob_reference(f, P), rtol=0, atol=1e-12)
    single = tf.quantify_prob(f, dict(zip(fargs, P[0])))
    assert single == pytest.approx(_prob_reference(f, P[:1])[0], abs=1e-12)


def test_direct_probability_equals_truth_table_on_random_formulas():
    rng = random.Random(11)
    events = list("ABCDEFGH")
    checked = 0
    for _ in range(50):
        eq = _random_formula(rng, events, 4)
        f = tf.formulate(eq)
        fargs = tf.formal_args(f)
        if len(set(eq) & set(events)) < 3:
            continue
        P = np.random.default_rng(checked).uniform(0, 1, size=(4, len(fargs)))
        got = tf.quantify_prob(f, pd.DataFrame(P, columns=fargs))
        np.testing.assert_allclose(got, _prob_reference(f, P), rtol=0, atol=1e-12, err_msg=eq)
        checked += 1
    assert checked >= 40


def test_shared_event_formula_is_exact():
    f = tf.formulate("(A * B) + (A * C)")
    assert tf.quantify_prob(f, {"A": 0.5, "B": 0.5, "C": 0.5}) == pytest.approx(0.375, abs=1e-15)


def test_and_of_five_or_gates_over_25_events():
    n_gates = width = 5
    data = _and_of_ors(n_gates, width)
    f = tf.formulate(tf.equate(data))
    p = 0.1
    got = tf.quantify_prob(f, {a: p for a in tf.formal_args(f)})
    assert len(tf.formal_args(f)) == 25
    assert got == pytest.approx((1 - (1 - p) ** width) ** n_gates, abs=1e-14)


def test_missing_probability_gives_na_for_that_row_only():
    f = tf.formulate("(A * B) + (A * C)")
    df = pd.DataFrame({"A": [0.5, np.nan, 0.5], "B": [0.5, 0.5, 0.5], "C": [0.5, 0.5, np.nan]})
    got = tf.quantify_prob(f, df)
    assert got[0] == pytest.approx(0.375)
    assert np.isnan(got[1]) and np.isnan(got[2])


def test_split_cap_falls_back_to_truth_table_or_errors(monkeypatch):
    monkeypatch.setitem(_options.options, "max_splits", 0)
    f = tf.formulate("(A * B) + (A * C)")
    assert tf.quantify_prob(f, {"A": 0.5, "B": 0.5, "C": 0.5}) == pytest.approx(0.375)
    names = [f"E{i:02d}" for i in range(21)]
    big = tf.formulate(" + ".join(f"({a} * {names[0]})" for a in names[1:]) + f" + ({names[1]} * {names[2]})")
    with pytest.raises(ValueError, match="too many repeated basic events"):
        tf.quantify_prob(big, {a: 0.1 for a in names}, method="pivotal")


def test_unrecognised_function_uses_the_truth_table():
    def f(A, B):
        return A * B
    assert tf.quantify_prob(f, {"A": 0.5, "B": 0.4}) == pytest.approx(0.2)
