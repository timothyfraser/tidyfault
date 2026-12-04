"""The tidyfault data model: a fault tree is two tidy tables.

``nodes``  one row per node: ``id`` (unique), ``event`` (name; a basic event may
           appear on several nodes, each with its own id), ``type`` (one of
           ``NODE_TYPES``: ``"top"``, ``"and"``, ``"or"``, ``"not"``, ``"xor"``,
           ``"vote"``, ``"basic"``, ``"true"``, ``"false"``). ``"basic"`` is a basic
           event; ``"not"`` is the NOT gate. A node typed ``"not"`` with no children
           is still read as a basic event (see :func:`as_tree`).
``edges``  one row per directed link, ``from`` (parent id) -> ``to`` (child id).

R stores ``type`` as a factor; a Categorical ``type`` stays a Categorical here
and text stays text.

The top event is not a gate (SPEC TF4.2): there is exactly one ``top`` node, it
has exactly one child, and that child is an ``and``/``or`` gate. R's
``curate()`` refuses anything else; :func:`top_problem` builds the same message
word for word, ``curate()`` raises it and :func:`validate_tree` lists it among
every other problem it finds.
"""

from __future__ import annotations

import re
import warnings

import numpy as np
import pandas as pd

NODE_COLUMNS = ("id", "event", "type")
EDGE_COLUMNS = ("from", "to")
NODE_TYPES = ("top", "and", "or", "not", "xor", "vote", "basic", "true", "false")
GATE_TYPES = ("top", "and", "or", "not", "xor", "vote")   # node types that have children
LEAF_TYPES = ("basic", "true", "false")                   # node types that never do

_LEGACY_WARNED = False   # one warning per process, like R's once-per-session message


def tree_types():
    """The node types a fault tree can have (R's ``tree_types()``)."""
    return list(NODE_TYPES)


def _reset_legacy_warning():
    global _LEGACY_WARNED
    _LEGACY_WARNED = False


def _frame(data, what):
    if isinstance(data, pd.DataFrame):
        return data.copy()
    try:
        return pd.DataFrame(data)
    except Exception as exc:  # pragma: no cover - pandas error text is enough
        raise TypeError(f"{what} must be a DataFrame or something pandas can build one from") from exc


def as_nodes(data, edges=None) -> pd.DataFrame:
    """Return ``data`` as a nodes table: columns ``id, event, type`` (extra columns
    kept), ``type`` in lower case and one of ``NODE_TYPES``. A Categorical ``type``
    stays Categorical; text stays text. With ``edges``, a node typed ``"not"`` that
    has no children is read as a basic event (``"basic"``), with one
    ``UserWarning`` per process."""
    global _LEGACY_WARNED
    df = _frame(data, "nodes")
    missing = [c for c in NODE_COLUMNS if c not in df.columns]
    if missing:
        raise ValueError(f"nodes is missing column(s) {missing}; need {list(NODE_COLUMNS)}")
    raw = df["type"]
    typ = raw.astype(object).map(lambda v: v.lower() if isinstance(v, str) else v)
    bad = sorted({str(v) for v in typ if not isinstance(v, str) or v not in NODE_TYPES})
    if bad:
        raise ValueError(f"unknown node type {bad}; `type` must be one of {list(NODE_TYPES)}")
    legacy = pd.Series(False, index=df.index)
    if edges is not None:
        n_child = df["id"].map(edges["from"].value_counts()).fillna(0).astype(int)
        legacy = (typ == "not") & (n_child == 0)
        if legacy.any():
            if not _LEGACY_WARNED:
                _LEGACY_WARNED = True
                warnings.warn('A node of type "not" with no children is read as a basic event '
                              '(type "basic"). "not" now names the NOT gate; use "basic" for '
                              "basic events.", UserWarning, stacklevel=3)
            typ = typ.where(~legacy, "basic")
    if isinstance(raw.dtype, pd.CategoricalDtype):
        old = [str(c).lower() for c in raw.cat.categories]
        if legacy.any() and "not" not in set(typ):
            old = ["basic" if c == "not" else c for c in old]
        cats = list(dict.fromkeys(old + list(typ.unique())))
        df["type"] = pd.Categorical(typ, categories=cats)
    else:
        df["type"] = typ.astype(str)
    df["event"] = df["event"].astype(str)
    return df


def as_tree(nodes, edges) -> pd.DataFrame:
    """Check and normalise the two tables of a tree (R's ``as_tree()``). Returns
    ``nodes`` with ``type`` in lower case and old basic events (type ``"not"``,
    no children) read as ``"basic"``. A tree with a voting gate gets a ``k`` column
    of whole numbers (missing on every other row). A basic event that carries a
    gate's name stands for that gate (a transfer symbol). Raises ``ValueError`` for
    an unknown type, a leaf with children, a gate or event name used with two types,
    a gate with the wrong number of inputs, or an event name that cannot appear in
    a cut set."""
    edges = as_edges(edges)
    df = as_nodes(nodes, edges)
    typ = df["type"].astype(str)
    n_child = df["id"].map(edges["from"].value_counts()).fillna(0).astype(int)
    event = df["event"]
    leaf = typ.isin(LEAF_TYPES)
    if (leaf & (n_child > 0)).any():
        i = int((leaf & (n_child > 0)).to_numpy().argmax())
        k = int(n_child.iloc[i])
        raise ValueError(f"tidyfault: the {typ.iloc[i]} event `{event.iloc[i]}` has {k} "
                         f"child{'ren' if k > 1 else ''} but a {typ.iloc[i]} event cannot have any. "
                         'Give it type "and" or "or" if it is a gate.')
    check_event_names(event.tolist(), typ.tolist())
    # A basic event that carries a gate's name stands for that gate
    gate_names = set(event[typ.isin(GATE_TYPES[1:])])
    transfer = (typ == "basic") & event.isin(gate_names)
    seen = list(dict.fromkeys(zip(event[~transfer], typ[~transfer])))
    names = [e for e, _ in seen]
    for nm in dict.fromkeys(names):
        if names.count(nm) > 1:
            kinds = [t for e, t in seen if e == nm]
            what = "event" if all(t in LEAF_TYPES for t in kinds) else "gate"
            raise ValueError(f"tidyfault: the {what} `{nm}` has more than one type ("
                             + ", ".join(f'"{t}"' for t in kinds) + "). Events and gates are "
                             "identified by name, so one name needs one type.")
    k = _vote_k(df["k"] if "k" in df.columns else None, event, typ)
    if (typ == "vote").any():
        df["k"] = k
    _check_children(event.tolist(), typ.tolist(), k, df["id"].tolist(), edges)
    return df


def _vote_k(k, event, typ):
    """The threshold of each voting gate; NaN on every other row."""
    vote = (typ == "vote").to_numpy()
    value = np.full(len(typ), np.nan)
    if k is not None:
        value[vote] = pd.to_numeric(k[vote], errors="coerce").to_numpy(dtype=float)
    bad = np.where(vote & (np.isnan(value) | (value != np.round(value)) | (value < 1)))[0]
    if len(bad):
        raise ValueError(f"tidyfault: the voting gate `{event.iloc[bad[0]]}` needs a whole number "
                         "`k` of 1 or more in the column `k` of `nodes`: the gate fails when at "
                         "least `k` of its inputs fail.")
    seen = list(dict.fromkeys((e, v) for e, v, m in zip(event, value, vote) if m))
    names = [e for e, _ in seen]
    for nm in names:
        if names.count(nm) > 1:
            raise ValueError(f"tidyfault: the voting gate `{nm}` has more than one `k`. Gates are "
                             "identified by name, so one name needs one `k`.")
    return value


def _check_children(event, typ, k, ids, edges):
    """The number of different inputs each kind of gate allows, counted by name over
    all nodes of the gate. The top event has its own check, :func:`top_problem`."""
    pos = {}
    for i, v in enumerate(ids):
        pos.setdefault(v, i)
    inputs = {}
    for a, b in zip(edges["from"].tolist(), edges["to"].tolist()):
        if a in pos:
            inputs.setdefault(event[pos[a]], {})[event[pos[b]] if b in pos else f"id {_fmt_id(b)}"] = None
    done = set()
    for i, (name, t) in enumerate(zip(event, typ)):
        if t not in GATE_TYPES or name in done:
            continue
        done.add(name)
        got = list(inputs.get(name, {}))
        n = len(got)
        if t in ("and", "or"):
            bad, need = n < 1, "at least 1 input"
        elif t == "not":
            bad, need = n != 1, "exactly 1 input"
        elif t == "xor":
            bad, need = n != 2, "exactly 2 different inputs"
        elif t == "vote":
            bad, need = n < k[i], f"at least `k` = {int(k[i])} different inputs"
        else:
            continue
        if bad:
            raise ValueError(f"tidyfault: the {t} gate `{name}` needs {need} but has {n}"
                             + (": " + ", ".join(f"`{x}`" for x in got) if got else "") + ".")


def check_event_names(event, type_) -> bool:
    """Refuse event names that would break a cut set (R's ``check_event_names()``)."""
    has_house = any(t in ("true", "false") for t in type_)
    for ev, t in zip(event, type_):
        reason = None
        if ev in ("not", "xor", "vote"):
            reason = "is reserved for a gate function"
        if ev.startswith("!"):
            reason = "starts with `!`, which marks a negated event in a cut set"
        if "*" in ev:
            reason = "contains `*`, the separator of cut sets"
        if "`" in ev:
            reason = "contains a backtick"
        if re.fullmatch(r"\.\.(\.|[0-9]+)", ev):
            reason = "is reserved by R"
        if ev.strip() == "" or ev == "nan":
            reason = "is empty or missing"
        if has_house and t not in ("true", "false") and ev in ("0", "1"):
            reason = 'stands for a house event (type "true" or "false") in this tree'
        if reason:
            raise ValueError(f'tidyfault: the event name "{ev}" {reason}. Rename the event.')
    return True


def as_edges(data) -> pd.DataFrame:
    """Return ``data`` as an edges table with columns ``from, to`` (extra columns kept)."""
    df = _frame(data, "edges")
    missing = [c for c in EDGE_COLUMNS if c not in df.columns]
    if missing:
        raise ValueError(f"edges is missing column(s) {missing}; need {list(EDGE_COLUMNS)}")
    return df


def _fmt_id(v):
    """An id as R's paste0() prints it: 5, not 5.0."""
    if isinstance(v, float) and v.is_integer():
        return str(int(v))
    return str(v)


def top_problem(nodes, edges):
    """The TF4.2 problem with this tree's top event, as R's ``curate()`` words it
    (without R's ``"curate(): "`` prefix), or ``None`` when the top event has
    exactly one child and that child is an ``and``/``or`` gate."""
    types = nodes["type"].astype(str).tolist()
    events = nodes["event"].astype(str).tolist()
    ids = nodes["id"].tolist()
    tops = [i for i, t in enumerate(types) if t == "top"]
    if len(tops) != 1:
        found = f"found {len(tops)}"
        if tops:
            found += ": " + ", ".join(f"`{events[i]}`" for i in tops)
        return ('a fault tree needs exactly one top event (type "top"), but ' + found +
                '. Give one node type "top" and connect it to the tree through one '
                "`and` or `or` gate.")
    top_id, top = ids[tops[0]], events[tops[0]]
    pos_of = {}
    for i, v in enumerate(ids):
        pos_of.setdefault(v, i)
    child_ids = [b for a, b in zip(edges["from"].tolist(), edges["to"].tolist()) if a == top_id]
    names = [events[pos_of[c]] if c in pos_of else f"id {_fmt_id(c)}" for c in child_ids]
    n = len(child_ids)
    listing = ", ".join(f"`{x}`" for x in names)
    head = f"the top event `{top}` must connect to the tree through exactly one gate, but "
    if n == 0:
        return head + f"it has 0 children. Add an edge from `{top}` to one `and` or `or` gate."
    if n > 1:
        return (head + f"it has {n} children: {listing}. The top event carries no logic of its "
                "own. Insert an `or` gate (any child fails the system) or an `and` gate (all "
                f"children must fail) between `{top}` and its {n} children.")
    child = child_ids[0]
    if child in pos_of and types[pos_of[child]] in GATE_TYPES[1:]:
        return None
    if child not in pos_of:
        what = "is not in `nodes`"
    elif types[pos_of[child]] == "basic":
        what = 'is a basic event (type "basic"), not a gate'
    else:
        what = f'is of type "{types[pos_of[child]]}", not a gate'
    return (head + f"its only child, {listing}, {what}. "
            f"Insert an `or` or `and` gate between `{top}` and {listing}.")


def validate_tree(nodes, edges) -> bool:
    """Check that ``nodes``/``edges`` describe a well-formed fault tree.

    Fails closed: raises ``ValueError`` listing every problem found, returns
    ``True`` otherwise. Checks: required columns and node types; unique node
    ids; exactly one ``top`` node, whose one child is an ``and``/``or`` gate
    (SPEC TF4.2, R's ``curate()`` message); every edge endpoint is a known id; every gate
    (``top``/``and``/``or``/...) has at least one child; basic events (``basic``)
    have no children; and the graph has no cycle. A basic event shared by two
    branches is modelled as in R: the same ``event`` name on two distinct ids.
    """
    edges = as_edges(edges)
    nodes = as_nodes(nodes, edges)
    problems = []

    dup = nodes["id"][nodes["id"].duplicated()].tolist()
    if dup:
        problems.append(f"duplicate node id(s): {dup}")

    top = top_problem(nodes, edges)
    if top is not None:
        problems.append(top)

    ids = set(nodes["id"].tolist())
    for col in EDGE_COLUMNS:
        unknown = sorted({v for v in edges[col].tolist() if v not in ids}, key=str)
        if unknown:
            problems.append(f"edges${col} refers to unknown node id(s): {unknown}")

    parents = set(edges["from"].tolist())
    type_of = dict(zip(nodes["id"].tolist(), nodes["type"].astype(str).tolist()))
    childless = [i for i, t in type_of.items() if t in GATE_TYPES and i not in parents]
    if childless:
        problems.append(f"gate/top node id(s) with no children: {childless}")
    leafy = sorted({i for i in parents if type_of.get(i) in LEAF_TYPES}, key=str)
    if leafy:
        problems.append(f"basic-event ('basic', 'true' or 'false') node id(s) with children: {leafy}")

    # cycle check (iterative DFS)
    children = {}
    for a, b in zip(edges["from"].tolist(), edges["to"].tolist()):
        children.setdefault(a, []).append(b)
    state = {}
    for start in children:
        if state.get(start):
            continue
        stack = [(start, iter(children.get(start, ())))]
        state[start] = 1
        while stack:
            node, it = stack[-1]
            nxt = next(it, None)
            if nxt is None:
                state[node] = 2
                stack.pop()
            elif state.get(nxt) == 1:
                problems.append(f"cycle through node id {nxt}")
                stack = []
            elif not state.get(nxt):
                state[nxt] = 1
                stack.append((nxt, iter(children.get(nxt, ()))))
        if problems and problems[-1].startswith("cycle"):
            break

    if problems:
        raise ValueError("invalid fault tree:\n  - " + "\n  - ".join(problems))
    return True
