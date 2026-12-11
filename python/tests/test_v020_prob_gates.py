# Exact probability for NOT, XOR, voting gates and house events (hand-built trees).
import itertools
import random
from math import comb

import numpy as np
import pytest

import tidyfault as tf
from tidyfault.formulate import Formula


def N(name):
    return ("name", name)


def C(v):
    return ("num", float(v), str(v))


def NOT(x):
    return ("call", "not", [x])


def XOR(a, b):
    return ("call", "xor", [a, b])


def VOTE(k, xs):
    return ("call", "vote", k, list(xs))


def AND(a, b):
    return ("*", a, b)


def OR(a, b):
    return ("+", a, b)


def make(tree, args):
    f = Formula("A")
    f._tree, f.args = tree, sorted(args)
    f._trees = [tree]  # the engines read the formula's tree list
    return f


def truth(t, env):
    k = t[0]
    if k == "name":
        return env[t[1]]
    if k == "num":
        return int(t[1])
    if k == "paren":
        return truth(t[1], env)
    if k == "*":
        return truth(t[1], env) & truth(t[2], env)
    if k == "+":
        return truth(t[1], env) | truth(t[2], env)
    if t[1] == "not":
        return 1 - truth(t[2][0], env)
    if t[1] == "xor":
        return truth(t[2][0], env) ^ truth(t[2][1], env)
    return int(sum(truth(x, env) for x in t[3]) >= t[2])


def exact(t, p):
    names = sorted(p)
    total = 0.0
    for bits in itertools.product((0, 1), repeat=len(names)):
        env = dict(zip(names, bits))
        if truth(t, env):
            total += np.prod([p[n] if b else 1 - p[n] for n, b in env.items()])
    return total


def prob(tree, p):
    return tf.quantify_prob(make(tree, p), dict(p))


def test_named_cases():
    assert prob(XOR(N("A"), N("B")), {"A": .5, "B": .5}) == pytest.approx(0.5)
    assert prob(NOT(AND(N("A"), N("B"))), {"A": .5, "B": .5}) == pytest.approx(0.75)
    t = OR(AND(N("A"), N("B")), AND(NOT(N("A")), N("C")))
    assert prob(t, {"A": .3, "B": .5, "C": .2}) == pytest.approx(0.29)
    v = VOTE(2, [N("A"), N("B"), N("C")])
    assert prob(v, {"A": .1, "B": .1, "C": .1}) == pytest.approx(0.028)
    p = .2
    tail = sum(comb(5, j) * p**j * (1 - p) ** (5 - j) for j in range(3, 6))
    five = VOTE(3, [N(c) for c in "ABCDE"])
    assert prob(five, {c: p for c in "ABCDE"}) == pytest.approx(tail, abs=1e-15)
    assert prob(VOTE(2, [N("A"), N("A"), N("B")]), {"A": .3, "B": .6}) == pytest.approx(.3)


def test_house_events_and_constants():
    p = {"A": .4}
    assert prob(AND(N("A"), C(1)), p) == pytest.approx(.4)
    assert prob(OR(N("A"), C(1)), p) == pytest.approx(1.0)
    assert prob(VOTE(2, [N("A"), C(1), C(0)]), p) == pytest.approx(.4)
    assert prob(XOR(C(1), N("A")), p) == pytest.approx(.6)
    assert prob(NOT(C(0)), p) == 1.0


def test_or_keeps_tiny_probabilities():
    p = {"A": 1e-20, "B": 1e-20}
    assert prob(OR(N("A"), N("B")), p) == pytest.approx(2e-20, rel=1e-12)


def _rand(rnd, names, depth):
    if depth == 0 or rnd.random() < .25:
        return N(rnd.choice(names)) if rnd.random() < .9 else C(rnd.randint(0, 1))
    kind = rnd.choice(["and", "or", "not", "xor", "vote"])
    kid = lambda: _rand(rnd, names, depth - 1)
    if kind == "and":
        return AND(kid(), kid())
    if kind == "or":
        return OR(kid(), kid())
    if kind == "not":
        return NOT(kid())
    if kind == "xor":
        return XOR(kid(), kid())
    n = rnd.randint(2, 4)
    return VOTE(rnd.randint(1, n), [kid() for _ in range(n)])


@pytest.mark.parametrize("seed", range(100))
def test_random_formulas_match_truth_table(seed):
    rnd = random.Random(seed)
    names = list("ABCDEF")[: rnd.randint(2, 6)]
    t = _rand(rnd, names, 4)
    p = {n: rnd.random() for n in names}
    f = make(t, names)
    want = exact(t, p)
    assert tf.quantify_prob(f, dict(p)) == pytest.approx(want, abs=1e-12)
    import pandas as pd
    P = pd.DataFrame([p, {n: rnd.random() for n in names}])
    got = tf.quantify_prob(f, P)
    assert got[0] == pytest.approx(want, abs=1e-12)
    assert got[1] == pytest.approx(exact(t, P.iloc[1].to_dict()), abs=1e-12)
