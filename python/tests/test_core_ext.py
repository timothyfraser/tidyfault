# python/tests/test_core_ext.py
#
# The engine switch (_engine.core()), the formula encoding for the compiled
# prob_direct, and the interrupt of the compiled cut-set builder.

import _thread
import itertools
import random
import threading
import time
import warnings

import numpy as np
import pytest

import tidyfault as tf
from tidyfault import _engine
from tidyfault.normal_form import TidyfaultMessage

try:
    from tidyfault import _core
except ImportError:
    _core = None

NAMES = [("fakenodes", "fakeedges"), ("db_nodes", "db_edges"), ("ai_nodes", "ai_edges"),
         ("security_nodes", "security_edges"), ("it_security_nodes", "it_security_edges"),
         ("breach_nodes", "breach_edges")]


# --- core() ----------------------------------------------------------------------

def test_missing_core_gives_one_message(monkeypatch):
    monkeypatch.setattr(_engine, "_core", None)
    monkeypatch.setattr(_engine, "_why", "a test")
    monkeypatch.setattr(_engine, "_told", False)
    monkeypatch.delenv("TIDYFAULT_PURE_PYTHON", raising=False)
    with warnings.catch_warnings(record=True) as got:
        warnings.simplefilter("always")
        assert _engine.core() is None
        assert _engine.core() is None
    msgs = [w for w in got if issubclass(w.category, TidyfaultMessage)]
    assert len(msgs) == 1
    assert "could not load its compiled engines" in str(msgs[0].message)


def test_pure_python_env_is_silent(monkeypatch):
    monkeypatch.setattr(_engine, "_told", False)
    monkeypatch.setenv("TIDYFAULT_PURE_PYTHON", "1")
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        assert _engine.core() is None


@pytest.mark.skipif(_core is None, reason="the compiled extension is not built")
def test_real_core_and_switch(monkeypatch):
    monkeypatch.delenv("TIDYFAULT_PURE_PYTHON", raising=False)
    assert _engine.core() is _core
    monkeypatch.setenv("TIDYFAULT_PURE_PYTHON", "1")
    assert _engine.core() is None


# --- formula_arrays --------------------------------------------------------------

def _from_data(n, e):
    return tf.formulate(tf.equate(tf.curate(tf.load_data(n), tf.load_data(e))))


def _run(arrs, x):
    """Evaluate the encoded gates on one 0/1 assignment x (one entry per event)."""
    typ, k, s, e, ck, cv = [a.tolist() for a in arrs]
    val = []
    for g in range(len(typ)):
        ins = [val[cv[j]] if ck[j] == 0 else x[cv[j]] if ck[j] == 1 else cv[j] for j in range(s[g], e[g])]
        t = typ[g]
        val.append(int(all(ins)) if t == 1 else int(any(ins)) if t == 2 else int(not ins[0]) if t == 3
                   else int(sum(ins) % 2 == 1) if t == 4 else int(sum(ins) >= k[g]))
    return val[-1]


def _check_structure(arrs):
    typ, k, s, e, ck, cv = arrs
    assert all(a.dtype == np.int32 for a in arrs)
    for g in range(len(typ)):
        for j in range(s[g], e[g]):
            if ck[j] == 0:
                assert cv[j] < g


def _same_as_formula(f):
    args = tf.formal_args(f)
    arrs = _engine.formula_arrays(f, args)
    _check_structure(arrs)
    for x in itertools.product([0, 1], repeat=len(args)):
        want = bool(f.evaluate_bool({a: np.array([bool(v)]) for a, v in zip(args, x)})[0])
        assert bool(_run(arrs, x)) == want, (f.body, x)


def test_chain_is_one_gate():
    f = tf.formulate("A*B*C")
    arrs = _engine.formula_arrays(f, tf.formal_args(f))
    assert list(arrs[0]) == [1] and list(arrs[4]) == [1, 1, 1] and list(arrs[5]) == [0, 1, 2]
    assert (arrs[2][0], arrs[3][0]) == (0, 3)


def test_vote_keeps_k():
    f = tf.formulate("vote(2, A, B, C) + D")
    arrs = _engine.formula_arrays(f, tf.formal_args(f))
    assert list(arrs[1][arrs[0] == 5]) == [2]
    assert arrs[0][-1] == 2 and list(arrs[1][arrs[0] != 5]) == [0] * (len(arrs[0]) - 1)
    _same_as_formula(f)


def test_compact_parts_encoded_once():
    f = tf.formulate({"T": "(G + A) * (G + B)", "G": "(C * D)"})
    arrs = _engine.formula_arrays(f, tf.formal_args(f))
    assert int((arrs[0] == 1).sum()) == 2  # the top AND and the part G, once
    assert int(((arrs[4] == 0) & (arrs[5] == 0)).sum()) == 2  # G feeds both ORs
    _same_as_formula(f)
    g = tf.formulate({"T": "xor(G, A) + not(H)", "G": "vote(2, B, C, H)", "H": "(C + D)"})
    _same_as_formula(g)


def test_leaf_root():
    for text in ("A", "1"):
        f = tf.formulate(text)
        arrs = _engine.formula_arrays(f, tf.formal_args(f))
        assert list(arrs[0]) == [2] and len(arrs[4]) == 1


def test_not_a_formula_is_none():
    assert _engine.formula_arrays(tf.formulate("A + B"), ["A"]) is None  # B is not in fargs
    assert _engine.formula_arrays(tf.formulate("A + 2"), ["A"]) is None


def test_cache_returns_same_object():
    f = tf.formulate("A*B + C")
    a = _engine.formula_arrays(f, ["A", "B", "C"])
    assert _engine.formula_arrays(f, ["A", "B", "C"]) is a


@pytest.mark.parametrize("n,e", NAMES)
def test_arrays_match_formula_on_bundled_trees(n, e):
    f = _from_data(n, e)
    if len(tf.formal_args(f)) > 12:
        pytest.skip("more than 12 events")
    _same_as_formula(f)


def test_arrays_match_on_random_formulas():
    rng = random.Random(3)
    ev = list("ABCDEF")

    def make(d):
        if d == 0 or rng.random() < 0.2:
            return rng.choice(ev)
        kind = rng.choice(["and", "or", "not", "xor", "vote"])
        a, b = make(d - 1), make(d - 1)
        return {"and": f"({a} * {b})", "or": f"({a} + {b})", "not": f"not({a})",
                "xor": f"xor({a}, {b})", "vote": f"vote(2, {a}, {b}, {rng.choice(ev)})"}[kind]

    for _ in range(40):
        _same_as_formula(tf.formulate(make(4)))


# --- interrupt -------------------------------------------------------------------

# Layers and width of the generated tree. It must take well over 2 s uninterrupted:
# 18 x 30 took 12.6 s on a 2026 Windows workstation (g++ -O2).
BIG_LAYERS, BIG_WIDTH = 18, 30


def _big_tree(n_layers, width, seed):
    """Layered random AND/OR gates over shared events. Returns the arguments of
    cutsets_dd before ``max_order``: (gate_type, child_flat, child_start,
    child_end, child_is_gate, order, names). Gates are listed children first and
    the last one is under the top."""
    rng = random.Random(seed)
    n_events = width * 3
    names = [f"E{i:03d}" for i in range(n_events)]
    gtype, flat, start, end, isg = [], [], [], [], []
    prev = None  # gate indices of the layer below
    for layer in range(n_layers):
        cur = []
        for j in range(width):
            if prev is None:
                kids = [(rng.randrange(n_events), 0) for _ in range(3)]
            else:
                kids = [(g, 1) for g in rng.sample(prev, min(2, len(prev)))] + [(rng.randrange(n_events), 0)]
            start.append(len(flat))
            flat.extend(k for k, _ in kids)
            isg.extend(g for _, g in kids)
            end.append(len(flat))
            gtype.append(1 if (layer + j) % 2 == 0 else 0)
            cur.append(len(gtype) - 1)
        prev = cur
    start.append(len(flat))
    flat.extend(prev)
    isg.extend([1] * len(prev))
    end.append(len(flat))
    gtype.append(0)

    def i32(a):
        return np.asarray(a, dtype=np.int32)

    return i32(gtype), i32(flat), i32(start), i32(end), i32(isg), i32(list(range(len(gtype)))), names


@pytest.mark.skipif(_core is None or not hasattr(_core, "cutsets_dd"),
                    reason="the compiled extension (cutsets_dd) is not built")
def test_keyboard_interrupt_stops_cutsets_dd():
    args = _big_tree(BIG_LAYERS, BIG_WIDTH, 1)
    fired = []

    def fire():
        fired.append(time.perf_counter())
        _thread.interrupt_main()

    timer = threading.Timer(0.5, fire)
    done = None
    try:
        timer.start()
        with pytest.raises(KeyboardInterrupt):
            _core.cutsets_dd(*args, 0, 1e30, 5e7, True)
        done = time.perf_counter()
    finally:
        timer.cancel()
    assert fired and done - fired[0] < 2.0
