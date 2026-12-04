"""R's curate(): one row per gate with the set of events immediately below it."""

from __future__ import annotations

import pandas as pd

from .equate import equate_gate_text, quote_event
from .tree import EDGE_COLUMNS, LEAF_TYPES, NODE_COLUMNS, _fmt_id, as_tree, top_problem


def curate(nodes, edges) -> pd.DataFrame:
    """Columns ``gate, type, class, n, set, items`` exactly as R returns them (plus
    ``k`` when the tree has a voting gate): top event first, then gates in (C-locale)
    alphabetical order; ``set`` is the gate's text as the equation writes it, such as
    `` (A * B) ``, `` not(A) `` or `` vote(2, A, B, C) ``; ``items`` is the list of input
    event names (a house event is ``"1"`` or ``"0"``).

    Raises ``ValueError`` with R's message unless there is exactly one top event
    whose one child is a gate (SPEC TF4.2)."""
    for col in NODE_COLUMNS:
        if col not in nodes.columns:
            raise ValueError(f"curate(): nodes is missing column '{col}'")
    for col in EDGE_COLUMNS:
        if col not in edges.columns:
            raise ValueError(f"curate(): edges is missing column '{col}'")
    nodes = as_tree(nodes, edges)
    problem = top_problem(nodes, edges)
    if problem is not None:
        raise ValueError("curate(): " + problem)
    _check_edges(nodes, edges)

    typ = nodes["type"].astype(str)
    has_k = "k" in nodes.columns
    cols = ["id", "event", "type"] + (["k"] if has_k else [])
    g = nodes.loc[~typ.isin(LEAF_TYPES), cols].copy()
    g["type"] = g["type"].astype(str)
    j = g.merge(edges[["from", "to"]], how="inner", left_on="id", right_on="from", sort=False)
    child = nodes[["id", "event", "type"]].rename(
        columns={"id": "to", "event": "child", "type": "child_type"})
    child["child_type"] = child["child_type"].astype(str)
    j = j.merge(child, how="left", on="to", sort=False)
    j["item"] = [("1" if t == "true" else "0" if t == "false" else c)
                 for c, t in zip(j["child"], j["child_type"])]
    j["text"] = [i if t in ("true", "false") else quote_event(c)
                 for i, c, t in zip(j["item"], j["child"], j["child_type"])]
    j = j.drop_duplicates(["event", "child"])

    rows = []
    for name in sorted(j["event"].unique()):
        sub = j[j["event"] == name]
        t = sub["type"].iloc[0]
        row = {"gate": name, "type": t, "class": "top" if t == "top" else "gate",
               "n": len(sub), "text": sub["text"].tolist(), "items": sub["item"].tolist()}
        if has_k:
            row["k"] = sub["k"].iloc[0]
        rows.append(row)
    out = pd.DataFrame(rows)
    out["_k"] = (out["class"] != "top").astype(int)
    out = out.sort_values(["_k", "gate"], kind="stable").drop(columns="_k").reset_index(drop=True)
    vote = bool((out["type"] == "vote").any())
    k = out["k"].astype(float).tolist() if vote else [None] * len(out)
    out["set"] = [equate_gate_text(t, tx, kk) for t, tx, kk in zip(out["type"], out["text"], k)]
    out["n"] = out["n"].astype("int64")
    out["class"] = pd.Categorical(out["class"], categories=["top", "gate"])
    if isinstance(nodes["type"].dtype, pd.CategoricalDtype):
        out["type"] = pd.Categorical(out["type"], categories=nodes["type"].cat.categories)
    out = out[["gate", "type", "class", "n", "set", "items"] + (["k"] if vote else [])]
    if vote:
        out["k"] = out["k"].astype(float)
    return out


def _check_edges(nodes, edges):
    """Every edge must end at a node; a gate would silently lose that input otherwise."""
    ids = set(nodes["id"].tolist())
    for a, b in zip(edges["from"].tolist(), edges["to"].tolist()):
        if a in ids and b not in ids:
            frm = nodes["event"][nodes["id"] == a].iloc[0]
            raise ValueError(f"curate(): `{frm}` has an edge to id {_fmt_id(b)}, which is not in "
                             "`nodes`. Add that node or remove the edge.")
