"""R's equate(): the boolean equation of the whole tree, from curate()'s output."""

from __future__ import annotations

import re

from ._options import options


def _gate_text(type, operands, k=None):
    """The text of one gate from its operands' finished text. ``k`` is a voting
    gate's threshold. Add new gate types here."""
    sep = {"and": " * ", "or": " + "}.get(str(type), "")
    return " (" + sep.join(operands) + ") "


def _items(data):
    if "items" in data.columns:
        return [[str(i) for i in (x if x is not None else [])] for x in data["items"]]
    return [[t.strip() for t in re.split(r"[*+|]", re.sub(r"^\s*\(|\)\s*$", "", str(s)))]
            for s in data["set"]]


def _gate_order(pos, gates):
    """Gate positions with every gate after the gates it uses. Depth first with an
    explicit stack, because trees can be too deep for recursion."""
    done = [False] * len(pos)
    order = []
    for root in range(len(pos)):
        stack = [] if done[root] else [root]
        on_stack = set(stack)
        while stack:
            i = stack[-1]
            todo = [j for j in pos[i] if j is not None and not done[j]]
            if not todo:
                done[i] = True
                order.append(i)
                on_stack.discard(stack.pop())
            elif todo[0] in on_stack:
                cycle = stack[stack.index(todo[0]):] + [todo[0]]
                raise ValueError("equate(): gates reference each other in a cycle: "
                                 + " -> ".join(gates[c] for c in cycle)
                                 + ". Remove the loop so every gate bottoms out in basic events.")
            else:
                stack.append(todo[0])
                on_stack.add(todo[0])
    return order


def equate(data) -> str:
    """Return the top event's boolean equation, built in one pass: gates are ordered
    children first, the written-out size is checked against
    ``options["max_terms"]``, then each gate's text is written from its operands'
    text. ``*`` is AND, ``+`` is OR, and every gate keeps its ``" (...) "``
    wrapping. The first row is the top event."""
    gates = [str(g) for g in data["gate"]]
    items = _items(data)
    index = {}
    for i, g in enumerate(gates):
        index.setdefault(g, i)  # like R's match(): the first row wins
    pos = [[index.get(x) for x in it] for it in items]
    order = _gate_order(pos, gates)

    mentions = [0] * len(gates)
    for i in order:
        mentions[i] = sum(1 if p is None else mentions[p] for p in pos[i])
    limit = options["max_terms"]
    if mentions[0] > limit:
        raise ValueError(
            f"The written-out equation of this tree would mention basic events {mentions[0]:,} "
            f"times (limit {limit:,.0f}) because gates are shared. Simplify the sharing, or "
            'raise the limit with options["max_terms"] = ....')

    types = [str(t) for t in data["type"]]
    ks = data["k"].tolist() if "k" in data.columns else [None] * len(gates)
    text = [""] * len(gates)
    for i in order:
        operands = [it if p is None else text[p] for it, p in zip(items[i], pos[i])]
        text[i] = _gate_text(types[i], operands, ks[i])
    return text[0]
