"""R's as_and_or() and drop_contradictions() (R/normal_form.R): rewrite a gate
table from curate() so that only AND and OR gates are left, over events and
negated events (``!A``). House events are folded away, negation is pushed down
to the events, and voting gates become small AND and OR gates. A table that is
already AND/OR comes back as it was. A rewritten one carries ``attrs["coherent"]``
(False when the tree uses a NOT or XOR gate) and ``attrs["constant"]`` (True or
False when the top event always or never happens, else None).

Messages: like R's ``rlang::inform()``, a ``TidyfaultMessage`` (a UserWarning
subclass, so one ``warnings.filterwarnings`` call silences them); the notes that
say "auto" switched method are the subclass ``TidyfaultSwitch``."""

from __future__ import annotations

import re

import pandas as pd

from .formulate import r_sort
from .mocus import _gate_table


class TidyfaultMessage(UserWarning):
    """A note for the user, not a problem: what R's rlang::inform() says."""


class TidyfaultSwitch(TidyfaultMessage):
    """The note "auto" gives when it leaves its default way of working for a
    large tree (R's class ``tidyfault_switch``). Filter these alone with
    ``warnings.filterwarnings("ignore", category=TidyfaultSwitch)``."""


ON, OFF = "*1", "*0"  # no event name holds `*`, so these cannot be mistaken for one


def _k_of(data, i):
    if "k" not in data.columns:
        return None
    k = data["k"].iloc[i]
    if k is None or pd.isna(k):
        return None
    return k


def check_gate_row(gate, typ, n, k):
    """curate() only writes rows that pass; this guards hand-built gate tables."""
    whole = k is not None and float(k) == int(k) and 1 <= int(k) <= n
    problem = {
        "and": "has no children" if n < 1 else None,
        "or": "has no children" if n < 1 else None,
        "not": "is a NOT gate and needs exactly 1 input" if n != 1 else None,
        "xor": "is an XOR gate and needs exactly 2 inputs" if n != 2 else None,
        "vote": None if whole else
        "is a voting gate and needs a whole number `k`, from 1 to its number of inputs",
    }.get(typ, f'has the unknown type "{typ}"')
    if problem:
        raise ValueError(f"The gate `{gate}` {problem}. Build the gate table with curate().")


def as_and_or(data):
    typ = [str(t) for t in data["type"]]
    items = [[str(x) for x in ([it] if isinstance(it, str) else (it if it is not None else []))]
             for it in data["items"]]
    sets = data["set"].astype(str) if "set" in data.columns else []
    house = (any(x in ("0", "1") for it in items for x in it)
             and not any(re.search("`[01]`", s) for s in sets))
    if not house and not any(t in ("not", "xor", "vote") for t in typ):
        return data

    gates = [str(g) for g in data["gate"]]
    if house:
        items = [[ON if x == "1" else OFF if x == "0" else x for x in it] for it in items]
    first = {}
    for i, g in enumerate(gates):
        first.setdefault(g, i)
    pos = [[first.get(x) for x in it] for it in items]
    sep = "#"
    while any(sep in x for x in gates + [x for it in items for x in it]):
        sep += "#"

    r_gate, r_type, r_items = [], [], []

    def add(name, kind, x):
        decides = OFF if kind == "and" else ON
        if decides in x:
            return decides
        x = [e for e in dict.fromkeys(x) if e not in (ON, OFF)]
        if not x:
            return ON if kind == "and" else OFF
        if len(x) == 1:
            return x[0]
        r_gate.append(name)
        r_type.append(kind)
        r_items.append(x)
        return name

    def at_least(name, k, x):
        # At least k of x = (the first, and k - 1 of the rest) or (k of the rest),
        # filled from the last input back: about 2 * k * n gates, not choose(n, k).
        if k == 1:
            return add(name, "or", x)
        if k == len(x):
            return add(name, "and", x)
        part = [ON] + [OFF] * k  # part[r]: at least r of the inputs so far
        for i in range(len(x), 0, -1):
            for r in range(k, max(1, k - i + 1) - 1, -1):
                here = f"{name}{sep}{i}.{r}"
                with_i = add(here + "a", "and", [x[i - 1], part[r - 1]])
                part[r] = add(here, "or", [with_i, part[r]])
        return part[k]

    solved = {}  # (gate row, negated) -> what it became

    def inputs(i, negated):
        out = []
        for e, p in zip(items[i], pos[i]):
            if negated:
                e = OFF if e == ON else ON if e == OFF else "!" + e
            out.append(e if p is None else solved[(p, negated)])
        return out

    def build(i, negated):
        name = ("!" if negated else "") + gates[i]
        kind = typ[i]
        if kind == "and":
            return add(name, "or" if negated else "and", inputs(i, negated))
        if kind == "or":
            return add(name, "and" if negated else "or", inputs(i, negated))
        if kind == "not":
            return inputs(i, not negated)[0]
        if kind == "xor":
            yes, no = inputs(i, False), inputs(i, True)
            return add(name, "or", [
                add(f"{name}{sep}1", "and", [yes[0], yes[1] if negated else no[1]]),
                add(f"{name}{sep}2", "and", [no[0], no[1] if negated else yes[1]])])
        k = int(_k_of(data, i))
        return at_least(name, len(items[i]) - k + 1 if negated else k, inputs(i, negated))

    # Depth first with an explicit stack: trees can be too deep for recursion.
    start = gates.index(_gate_table(data)[1])
    is_open = set()
    stack = [(start, False)]
    while stack:
        key = stack[-1]
        i, negated = key
        if key in solved:
            stack.pop()
            continue
        check_gate_row(gates[i], typ[i], len(items[i]), _k_of(data, i))
        below = [p for p in pos[i] if p is not None]
        if typ[i] == "not":
            todo = [(p, not negated) for p in below]
        elif typ[i] == "xor":
            todo = [(p, False) for p in below] + [(p, True) for p in below]
        else:
            todo = [(p, negated) for p in below]
        todo = [t for t in todo if t not in solved]
        if not todo:
            solved[key] = build(i, negated)
        elif any(t in is_open for t in todo):
            loop = sorted({g for g, neg in is_open if (g, neg) not in solved})
            raise ValueError("These gates contain each other in a loop: "
                             + ", ".join(f"`{gates[g]}`" for g in loop) + ".")
        else:
            is_open.add(key)
            stack.extend(todo)

    top = solved[(start, False)]
    constant = (top == ON) if top in (ON, OFF) else None
    if constant is None and top not in r_gate:
        # The whole tree is one event: the top event still needs a gate below it
        r_gate.append(gates[start])
        r_type.append("or")
        r_items.append([top])
        top = gates[start]
    top_name = [g for g, c in zip(gates, data["class"].astype(str)) if c == "top"][0]
    out = pd.DataFrame({
        "gate": [top_name] + r_gate,
        "type": ["top"] + r_type,
        "class": ["top"] + ["gate"] * len(r_gate),
        "items": [[top]] + r_items,
    })
    used = {g for g, _ in solved}
    out.attrs["coherent"] = not any(typ[g] in ("not", "xor") for g in used)
    out.attrs["constant"] = constant
    return out


def drop_contradictions(cuts):
    """The products of a tree with NOT or XOR gates, found with ``A`` and ``!A`` as
    two unrelated events: drop those that need both. No other product can have been
    absorbed by one of these, so the rest are still minimal. Order: fewest events
    first, then by event name, ``A`` before ``!A``."""
    products = [c.split("*") for c in cuts]
    products = [p for p in products if len({e.lstrip("!") for e in p}) == len(p)]
    names = r_sort(list({e.lstrip("!") for p in products for e in p}))
    rank = {}
    for r, nm in enumerate(names):
        rank[nm] = 2 * r
        rank["!" + nm] = 2 * r + 1
    keyed = [sorted(p, key=rank.__getitem__) for p in products]
    keyed.sort(key=lambda p: (len(p), [rank[e] for e in p]))
    return ["*".join(p) for p in keyed]
