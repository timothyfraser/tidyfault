# Cut sets for NOT, XOR, voting gates and house events (hand-built gate tables).
import itertools
import random
import warnings

import pandas as pd
import pytest

import tidyfault as tf
from tidyfault.normal_form import TidyfaultMessage, as_and_or, drop_contradictions

METHODS = ("bottomup", "mocus_rcpp", "mocus_r", "mocus_original")


def table(*rows):
    out = []
    for g, typ, items, *k in rows:
        out.append({"gate": g, "type": typ, "class": "top" if typ == "top" else "gate",
                    "items": items, "set": "", "k": k[0] if k else None})
    return pd.DataFrame(out)


def cuts(data, **kw):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", TidyfaultMessage)
        return tf.concentrate(data, **kw)


def test_voting_gate():
    d = table(("T", "top", ["V"]), ("V", "vote", ["A", "B", "C"], 2))
    for m in METHODS:
        assert cuts(d, method=m) == ["A*B", "A*C", "B*C"]


def test_xor_and_message():
    d = table(("T", "top", ["X"]), ("X", "xor", ["A", "B"]))
    for m in METHODS:
        assert cuts(d, method=m) == ["A*!B", "!A*B"]
    with pytest.warns(TidyfaultMessage, match="NOT or XOR"):
        tf.concentrate(d)


def test_constants_and_house_events():
    top = table(("T", "top", ["G"]), ("G", "or", ["A", "1"]))
    with pytest.warns(TidyfaultMessage, match="always happens"):
        assert tf.concentrate(top) == []
    never = table(("T", "top", ["G"]), ("G", "and", ["A", "0"]))
    with pytest.warns(TidyfaultMessage, match="can never happen"):
        assert tf.concentrate(never) == []
    one = table(("T", "top", ["G"]), ("G", "and", ["A", "1", "B"]))
    assert cuts(one) == ["A*B"]
    contradiction = table(("T", "top", ["G"]), ("G", "and", ["A", "N"]), ("N", "not", ["A"]))
    with pytest.warns(TidyfaultMessage, match="never happen"):
        assert tf.concentrate(contradiction) == []


def test_coherent_table_comes_back_as_is():
    d = table(("T", "top", ["G"]), ("G", "and", ["A", "B"]))
    assert as_and_or(d) is d


def test_tabulate_refuses_negated():
    with pytest.raises(ValueError, match="negated"):
        tf.tabulate(["A*!B"], tf.formulate("A * B"))


def test_bad_gate_rows():
    with pytest.raises(ValueError, match="exactly 2 inputs"):
        cuts(table(("T", "top", ["X"]), ("X", "xor", ["A", "B", "C"])))
    with pytest.raises(ValueError, match="`k`"):
        cuts(table(("T", "top", ["V"]), ("V", "vote", ["A", "B"], 3)))


def test_drop_contradictions_order():
    assert drop_contradictions(["!B*A", "A*!A", "B", "!A*B"]) == ["B", "A*!B", "!A*B"]


def _random_table(seed):
    rnd = random.Random(seed)
    ng, ne = rnd.randint(3, 8), rnd.randint(3, 6)
    ev = [f"E{i}" for i in range(ne)]
    gates = [f"G{i}" for i in range(1, ng + 1)]
    rows = [("TOP", "top", ["G1"])]
    for i, g in enumerate(gates):
        pool = ev + gates[i + 1:i + 3] + (["1", "0"] if rnd.random() < .15 else [])
        typ = rnd.choice(["and", "or", "not", "xor", "vote"])
        n = {"not": 1, "xor": 2}.get(typ, rnd.randint(2, 4))
        kids = rnd.sample(pool, min(n, len(pool)))
        if typ == "not" or typ == "xor":
            typ = typ if len(kids) == n else "or"
        k = rnd.randint(1, len(kids)) if typ == "vote" else None
        rows.append((g, typ, kids, k))
    return ev, table(*rows)


def _holds(d, ev, env):
    t = {r.gate: r for r in d.itertuples()}

    def val(x):
        if x in ("0", "1"):
            return int(x)
        if x not in t:
            return env[x]
        r = t[x]
        v = [val(c) for c in r.items]
        if r.type == "and" or r.type == "top":
            return int(all(v))
        if r.type == "or":
            return int(any(v))
        if r.type == "not":
            return 1 - v[0]
        if r.type == "xor":
            return v[0] ^ v[1]
        return int(sum(v) >= r.k)
    return val("TOP")


@pytest.mark.parametrize("seed", range(50))
def test_random_trees_products_equal_truth_table(seed):
    ev, d = _random_table(seed)
    base = cuts(d)
    for m in METHODS[1:]:
        assert cuts(d, method=m) == base, m
    seen = set()
    for bits in itertools.product((0, 1), repeat=len(ev)):
        env = dict(zip(ev, bits))
        hit = any(all(env[e.lstrip("!")] == (0 if e.startswith("!") else 1) for e in c.split("*"))
                  for c in base)
        seen.add(bool(_holds(d, ev, env)))
        if base:
            assert hit == bool(_holds(d, ev, env)), (seed, env, base)
    if not base:  # no cut sets: the top event is constant (a message says which)
        assert len(seen) == 1
