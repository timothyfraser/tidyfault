"""R's equate(): the boolean equation of the whole tree, from curate()'s output."""

from __future__ import annotations

import re
import warnings

from ._options import options


def equate_gate_text(type, operands, k=None):
    """The text of one gate from the finished text of its operands. ``k`` is the
    threshold of a voting gate. Same bytes as R's ``equate_gate_text()``."""
    type = str(type)
    name = type if type in ("not", "xor", "vote") else ""
    operands = list(operands)
    if type == "vote":
        operands = [str(int(k))] + operands
    sep = {"and": " * ", "or": " + ", "xor": ", ", "vote": ", "}.get(type, "")
    return " " + name + "(" + sep.join(operands) + ") "


_gate_text = equate_gate_text

_R_RESERVED = {"if", "else", "repeat", "while", "function", "for", "next", "break", "TRUE", "FALSE",
               "NULL", "Inf", "NaN", "NA", "NA_integer_", "NA_real_", "NA_character_", "in"}
_R_NAME = re.compile(r"(?:[^\W\d_]|\.(?!\d))[\w.]*")


def is_r_name(x):
    """``x == make.names(x)``: is this a name R writes without backticks?"""
    return bool(_R_NAME.fullmatch(x)) and x not in _R_RESERVED and not re.fullmatch(r"\.\.(\.|\d+)", x)


def quote_event(x):
    """An event name as the equation writes it: in backticks unless it is an R name."""
    x = str(x)
    return x if is_r_name(x) else "`" + x.replace("\\", "\\\\") + "`"


def _operand_text(items, set_):
    """The operands of each gate as text. An operand ``0`` or ``1`` is a house event,
    written as it is, unless ``set`` quotes it: then it is the name of an event."""
    quoted = any(re.search("`[01]`", str(s)) for s in set_)
    return [[x if (x in ("0", "1") and not quoted) else quote_event(x) for x in it] for it in items]


def _items(data):
    if "items" in data.columns:
        return [[str(i) for i in (x if x is not None else [])] for x in data["items"]]
    return [[t.strip() for t in re.split(r"[*+|]", re.sub(r"^\s*\(|\)\s*$|`", "", str(s)))]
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


def _reachable(pos, order):
    reach = [False] * len(pos)
    reach[0] = True
    for i in reversed(order):
        if reach[i]:
            for j in pos[i]:
                if j is not None:
                    reach[j] = True
    return reach


def _shared(pos, reach):
    """The reachable gates that are referenced two or more times, by one gate or by several."""
    uses = [0] * len(pos)
    for i, p in enumerate(pos):
        if reach[i]:
            for j in p:
                if j is not None:
                    uses[j] += 1
    return [reach[i] and uses[i] >= 2 for i in range(len(pos))]


def equate(data, form="auto"):
    """Return the top event's boolean equation, built in one pass: gates are ordered
    children first, the written-out size is checked against
    ``options["max_terms"]``, then each gate's text is written from its operands'
    text. ``*`` is AND, ``+`` is OR, and every gate keeps its ``" (...) "``
    wrapping. The first row is the top event.

    ``form`` is ``"auto"`` (full up to the limit; above it, compact, with a message),
    ``"full"`` (stops above the limit) or ``"compact"``. The compact form is a dict,
    in R's order: the top event, then each repeated part (a gate used two or more
    times), each part after the equations that use it. A tree with no repeated gate
    gives the full equation, as one string, in every form."""
    if form not in ("auto", "full", "compact"):
        raise ValueError('form must be one of "auto", "full" or "compact".')
    auto = form == "auto"
    gates = [str(g) for g in data["gate"]]
    items = _items(data)
    written = _operand_text(items, data["set"])
    index = {}
    for i, g in enumerate(gates):
        index.setdefault(g, i)  # like R's match(): the first row wins
    pos = [[index.get(x) for x in it] for it in items]
    order = _gate_order(pos, gates)

    mentions = [0] * len(gates)
    for i in order:
        mentions[i] = sum(1 if p is None else mentions[p] for p in pos[i])
    limit = options["max_terms"]
    big = mentions[0] > limit
    if form == "full" and big:
        raise ValueError(
            f"The written-out equation of this tree would mention basic events {mentions[0]:,} "
            f"times (limit {limit:,.0f}) because gates are shared. Simplify the sharing, or "
            'raise the limit with options["max_terms"] = ... or use `form = "compact"`.')

    types = [str(t) for t in data["type"]]
    ks = data["k"].tolist() if "k" in data.columns else [None] * len(gates)

    if form == "compact" or (auto and big):
        reach = _reachable(pos, order)
        named = _shared(pos, reach)
        if any(named):
            if auto:
                from .normal_form import TidyfaultMessage  # normal_form imports formulate
                warnings.warn(
                    "This tree is very large: written out in full, its equation would mention "
                    f"basic events {mentions[0]:,} times (limit {limit:,.0f}). equate() wrote the "
                    "compact form: each repeated part once, under its gate's name. "
                    'Use `form = "full"` to force the full equation.',
                    TidyfaultMessage, stacklevel=2)
            text = [""] * len(gates)
            for i in order:
                if reach[i]:
                    operands = [w if p is None else (quote_event(gates[p]) if named[p] else text[p])
                                for w, p in zip(written[i], pos[i])]
                    text[i] = equate_gate_text(types[i], operands, ks[i])
            parts = [i for i in reversed(order) if named[i]]
            return {gates[i]: text[i] for i in [0] + parts}

    text = [""] * len(gates)
    for i in order:
        operands = [w if p is None else text[p] for w, p in zip(written[i], pos[i])]
        text[i] = equate_gate_text(types[i], operands, ks[i])
    return text[0]
