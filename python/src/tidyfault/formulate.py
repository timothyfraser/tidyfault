"""R's formulate(): turn an equation string into a callable with one argument per
basic event. The equation is parsed by a small +/*/() grammar -- never eval()."""

from __future__ import annotations

import inspect
import keyword
import re

import numpy as np

from .equate import quote_event

_TOKEN = re.compile(
    r"\s*(?:(?P<name>[^\W\d_][\w.]*|\.(?!\d)[\w.]*)|`(?P<quoted>(?:[^`\\]|\\.)*)`"
    r"|(?P<num>\d+(?:\.\d*)?(?:[eE][+-]?\d+)?)|(?P<op>[()+*,]))")
_FUNCTIONS = ("not", "xor", "vote")


def r_sort(values):
    """Order strings the way R's sort() does under an English locale: letters
    compared case-insensitively, lowercase first on ties, punctuation and digits
    before letters. Exact for the names fault trees use (letters, digits, _ .)."""
    return sorted(values, key=lambda s: (s.lower(), s.swapcase()))


def _tokens(text):
    pos, out = 0, []
    text = text.rstrip()
    while pos < len(text):
        m = _TOKEN.match(text, pos)
        if not m or m.end() == pos:
            raise ValueError(f"formulate(): cannot parse {text[pos:].strip()[:20]!r} in the equation; "
                             "only event names, numbers, +, *, not(), xor(), vote() and "
                             "parentheses are allowed")
        kind = m.lastgroup
        val = m.group(kind)
        if kind == "quoted":
            out.append(("qname", re.sub(r"\\(.)", r"\1", val)))
        else:
            out.append((kind, val))
        pos = m.end()
    return out


def _parse(formula):
    """Parse an equation of any depth with an explicit stack (no recursion), so a
    tree 500 gates deep is no problem. Nodes: ``("name", n)``, ``("num", x, text)``,
    ``("paren", e)``, ``("+", a, b)``, ``("*", a, b)``, ``("call", "not", [a])``,
    ``("call", "xor", [a, b])``, ``("call", "vote", k, [nodes])``."""
    toks = _tokens(formula)
    prec = {"+": 1, "*": 2}
    frames = [{"call": None, "vals": [], "ops": [], "args": []}]
    want = True   # expecting an operand

    def reduce_to(f, level):
        while f["ops"] and prec[f["ops"][-1]] >= level:
            op = f["ops"].pop()
            right, left = f["vals"].pop(), f["vals"].pop()
            f["vals"].append((op, left, right))

    def close(f):
        reduce_to(f, 0)
        if len(f["vals"]) != 1:
            raise ValueError("formulate(): an operand is missing in the equation")
        return f["vals"].pop()

    i = 0
    while i < len(toks):
        kind, val = toks[i]
        f = frames[-1]
        nxt = toks[i + 1] if i + 1 < len(toks) else (None, None)
        if kind in ("name", "qname", "num"):
            if not want:
                raise ValueError(f"formulate(): unexpected {val!r} in the equation")
            if kind == "name" and nxt == ("op", "("):
                if val not in _FUNCTIONS:
                    raise ValueError(f"formulate(): unknown function {val!r} in the equation; "
                                     "only not(), xor() and vote() are allowed")
                frames.append({"call": val, "vals": [], "ops": [], "args": []})
                i += 2
                continue
            f["vals"].append(("num", float(val), val) if kind == "num" else ("name", val))
            want = False
        elif (kind, val) == ("op", "("):
            if not want:
                raise ValueError("formulate(): unexpected '(' in the equation")
            frames.append({"call": None, "vals": [], "ops": [], "args": []})
        elif (kind, val) in (("op", "+"), ("op", "*")):
            if want:
                raise ValueError(f"formulate(): unexpected {val!r} in the equation")
            reduce_to(f, prec[val])
            f["ops"].append(val)
            want = True
        elif (kind, val) == ("op", ","):
            if want or f["call"] is None:
                raise ValueError("formulate(): unexpected ',' in the equation")
            f["args"].append(close(f))
            want = True
        else:   # ")"
            if want or len(frames) == 1:
                raise ValueError("formulate(): unbalanced parentheses in the equation")
            frames.pop()
            expr = close(f)
            node = ("paren", expr) if f["call"] is None else _call(f["call"], f["args"] + [expr])
            frames[-1]["vals"].append(node)
            want = False
        i += 1
    if len(frames) > 1:
        raise ValueError("formulate(): unbalanced parentheses in the equation")
    if want:
        raise ValueError("formulate(): the equation ends too early")
    return close(frames[0])


def _call(name, args):
    if name == "not" and len(args) == 1:
        return ("call", "not", args)
    if name == "xor" and len(args) == 2:
        return ("call", "xor", args)
    if name == "vote" and len(args) >= 2:
        first = args[0]
        if first[0] == "num" and first[1] == int(first[1]) and first[1] >= 1:
            return ("call", "vote", int(first[1]), args[1:])
        raise ValueError("formulate(): the first argument of vote() must be a whole number of 1 or more")
    raise ValueError(f"formulate(): wrong number of arguments to {name}() in the equation")


def _children(node):
    kind = node[0]
    if kind == "paren":
        return [node[1]]
    if kind == "call":
        return node[-1]
    if kind in ("+", "*"):
        return [node[1], node[2]]
    return []


def _post(node):
    """The nodes in post-order (children first), with no recursion."""
    out, stack = [], [(node, False)]
    while stack:
        n, seen = stack.pop()
        if seen:
            out.append(n)
        else:
            stack.append((n, True))
            for c in reversed(_children(n)):
                stack.append((c, False))
    return out


def _not(x):
    return np.where(np.isnan(x), np.nan, (x < 1).astype(float))


def _xor(a, b):
    return np.where(np.isnan(a) | np.isnan(b), np.nan, ((a >= 1) != (b >= 1)).astype(float))


def _vote(k, xs):
    failed = sum((x >= 1).astype(float) for x in xs)
    missing = np.zeros(np.shape(failed), dtype=bool)
    for x in xs:
        missing = missing | np.isnan(x)
    return np.where(missing, np.nan, (failed >= k).astype(float))


def _eval(root, env, boolean=False):
    """Evaluate without recursion. Failure is a value of 1 or more; a missing input
    gives a missing result, as in R. With ``boolean`` the inputs are True/False
    arrays, ``+`` is or and ``*`` is and, and nothing is counted."""
    val = {}
    for n in _post(root):
        kind = n[0]
        if kind == "name":
            r = env[n[1]]
        elif kind == "num":
            r = (n[1] != 0) if boolean else n[1]
        elif kind == "paren":
            r = val[id(n[1])]
        elif kind == "+":
            r = (val[id(n[1])] | val[id(n[2])]) if boolean else val[id(n[1])] + val[id(n[2])]
        elif kind == "*":
            r = (val[id(n[1])] & val[id(n[2])]) if boolean else val[id(n[1])] * val[id(n[2])]
        elif boolean:
            xs = [np.asarray(val[id(c)], dtype=bool) for c in n[-1]]
            if n[1] == "not":
                r = ~xs[0]
            elif n[1] == "xor":
                r = xs[0] != xs[1]
            else:
                r = sum(x.astype(np.int32) for x in xs) >= n[2]
        else:
            xs = [np.asarray(val[id(c)], dtype=float) for c in n[-1]]
            r = _not(xs[0]) if n[1] == "not" else _xor(*xs) if n[1] == "xor" else _vote(n[2], xs)
        val[id(n)] = r
    out = val[id(root)]
    if boolean:
        return out
    return float(out) if np.ndim(out) == 0 else out


def _deparse(root):
    """R's ``deparse(body(f))``, without recursion."""
    text = {}
    for n in _post(root):
        kind = n[0]
        if kind == "name":
            t = quote_event(n[1])
        elif kind == "num":
            t = n[2]
        elif kind == "paren":
            t = "(" + text[id(n[1])] + ")"
        elif kind in ("+", "*"):
            t = text[id(n[1])] + f" {kind} " + text[id(n[2])]
        else:
            inner = [text[id(c)] for c in n[-1]]
            if n[1] == "vote":
                inner = [str(n[2])] + inner
            t = n[1] + "(" + ", ".join(inner) + ")"
        text[id(n)] = t
    return text[id(root)]


def _names(root):
    return list(dict.fromkeys(n[1] for n in _post(root) if n[0] == "name"))


def _compact_pairs(formula):
    """The (name, equation) pairs of a compact equation: a dict, a pandas Series, or a
    list of (name, equation) pairs, the top event first, then each part."""
    if hasattr(formula, "items"):
        pairs = [(k, v) for k, v in formula.items()]
    else:
        pairs = [tuple(p) for p in formula]
        if any(len(p) != 2 for p in pairs):
            raise ValueError("formulate(): a compact equation is a dict, or a list of (name, equation) pairs.")
    if any(k is None or str(k) == "" for k, _ in pairs):
        raise ValueError("formulate(): every element of a compact equation needs a name: "
                         "the top event, then each part.")
    return [(str(k), str(v)) for k, v in pairs]


class Formula:
    """What formulate() returns: call it like R's function, positionally in
    ``args`` order or by name, with 0/1 (or any numeric) scalars or arrays.
    ``repr()`` prints like R prints the function. A compact equation (a dict of the
    top event and its parts) gives a function that sets each part once, from the
    basic events up; its only arguments are the basic events."""

    def __init__(self, formula):
        self.formula = formula
        self.parts = []
        if isinstance(formula, str):
            self._trees = [_parse(formula)]
            self.args = r_sort(_names(self._trees[0]))
            self.body = _deparse(self._trees[0])
        else:
            self._compact(_compact_pairs(formula))
        self._tree = self._trees[0]
        if all(a.isidentifier() and not keyword.iskeyword(a) for a in self.args):
            self.__signature__ = inspect.Signature(
                [inspect.Parameter(a, inspect.Parameter.POSITIONAL_OR_KEYWORD) for a in self.args])

    def _compact(self, pairs):
        if len(pairs) == 1:
            self.__init__(pairs[0][1])
            return
        self.parts = [k for k, _ in pairs[1:]]
        dup = [p for i, p in enumerate(self.parts) if p in self.parts[:i]]
        if dup:
            raise ValueError(f"formulate(): the part {dup[0]} is defined twice.")
        trees = [_parse(v) for _, v in pairs]
        used = list(dict.fromkeys(n for t in trees for n in _names(t)))
        unused = [p for p in self.parts if p not in used]
        if unused:
            raise ValueError(f"formulate(): the part {unused[0]} is never used.")
        for j, part in enumerate(self.parts, start=1):
            if any(part in _names(t) for t in trees[j:]):
                raise ValueError(
                    f"formulate(): the part {part} is used by itself or by a part written before it. "
                    "Give it a name that no basic event has, and list each part after the "
                    "equations that use it.")
        if any(p in _FUNCTIONS for p in self.parts):
            raise ValueError("formulate(): a part has the name of a function of the package "
                             "(not, xor or vote).")
        self._trees = trees
        self.args = r_sort([n for n in used if n not in self.parts])
        steps = [f"{quote_event(k)} <- {_deparse(t)}" for (k, _), t in
                 zip(reversed(pairs[1:]), reversed(trees[1:]))]
        self.body = "{" + "".join(chr(10) + "    " + x for x in steps + [_deparse(trees[0])]) + chr(10) + "}"

    def _run(self, env, boolean):
        env = dict(env)
        for k in range(len(self.parts), 0, -1):
            env[self.parts[k - 1]] = _eval(self._trees[k], env, boolean)
        return _eval(self._trees[0], env, boolean)

    def evaluate_bool(self, env):
        """The top event on True/False arrays (one per basic event), with ``or`` and
        ``and`` instead of ``+`` and ``*``: nothing is counted, so nothing overflows."""
        return self._run(env, True)

    def __call__(self, *args, **kwargs):
        if len(args) > len(self.args):
            raise TypeError(f"unused argument(s): {len(args) - len(self.args)} extra positional value(s)")
        env = dict(zip(self.args, args))
        for k, v in kwargs.items():
            if k not in self.args:
                raise TypeError(f"unused argument ({k} = ...)")
            if k in env:
                raise TypeError(f"formal argument \"{k}\" matched by multiple actual arguments")
            env[k] = v
        missing = [a for a in self.args if a not in env]
        if missing:
            raise TypeError(f'argument "{missing[0]}" is missing, with no default')
        env = {k: (np.asarray(v, dtype=float) if np.ndim(v) else float(v)) for k, v in env.items()}
        out = self._run(env, False)
        return float(out) if np.ndim(out) == 0 else out

    def __repr__(self):
        return "function (" + ", ".join(quote_event(a) for a in self.args) + ") " + chr(10) + self.body


def formulate(formula) -> Formula:
    """Equation string (from equate()) -> callable with one argument per basic
    event, sorted like R's ``sort()``. ``*`` is AND and ``+`` is OR, evaluated as
    arithmetic exactly as R does (so a failure can evaluate to 2, 3, ...);
    ``not()``, ``xor()`` and ``vote()`` give 1 or 0 and count an input of 1 or more
    as failed. A missing input gives a missing result. Trees of any depth work: the
    parser and the evaluator use an explicit stack, not recursion.

    The compact equation of ``equate()`` (a dict: the top event, then each repeated
    part) is also accepted: each part is set once, from the basic events up."""
    return Formula(formula)


def formal_args(f):
    """R's ``formalArgs(f)``: argument names of a formulate() result or any function."""
    if isinstance(f, Formula):
        return list(f.args)
    return list(inspect.signature(f).parameters)
