"""Whether the compiled engines are used, and a formula encoded for them
(internal).

``core()`` gives the compiled extension ``tidyfault._core`` or None. None means
the pure-Python engines run, which give the same answers more slowly. Set the
environment variable ``TIDYFAULT_PURE_PYTHON`` to anything but "" or "0" to
force them. ``formula_arrays()`` flattens a formula's graph (see ``_dd._dag``)
into six int32 arrays for the compiled ``prob_direct``.
"""

from __future__ import annotations

import os
import sys

import numpy as np

from . import _dd

CORE_VERSION = "1"

try:
    from . import _core
    _why = ""
except ImportError as e:  # not built for this platform, or built wrongly
    _core = None
    _why = ("the compiled engine is not available in this install. "
            f"[original error: {e}]")

if _core is not None and getattr(_core, "CORE_VERSION", None) != CORE_VERSION:
    _why = (f"the compiled engine in this install is version "
            f"{getattr(_core, 'CORE_VERSION', None)!r}, "
            f"but this tidyfault needs version {CORE_VERSION!r}.")
    _core = None

_HOW = ("tidyfault is using its pure-Python engine instead. The answers are the "
        "same, but large trees are slower. To get the compiled engine, install a "
        "prebuilt wheel, or install a C++ compiler and reinstall tidyfault.")

_told = False


def core():
    """The compiled extension, or None (also when TIDYFAULT_PURE_PYTHON asks for
    the pure-Python engines, or when it is missing: then one note per session)."""
    global _told
    if os.environ.get("TIDYFAULT_PURE_PYTHON", "") not in ("", "0"):
        return None
    if _core is None:
        if not _told and sys.platform != "emscripten":
            _told = True
            import warnings
            from .normal_form import TidyfaultMessage
            warnings.warn(f"tidyfault could not load its compiled engines: {_why} {_HOW}",
                          TidyfaultMessage, stacklevel=2)
        return None
    return _core


_KIND = {"*": 1, "+": 2, "!": 3, "x": 4, "k": 5}


def formula_arrays(f, fargs):
    """``(type, k, child_start, child_end, child_kind, child_val)``, int32 arrays.
    Gate g has type 1 AND, 2 OR, 3 NOT, 4 XOR or 5 at least ``k[g]``; its inputs
    are links ``child_start[g]:child_end[g]``, each kind 0 (gate ``val``), 1
    (event ``val``, an index into ``fargs``) or 2 (constant ``val``). Gates come
    inputs first and the root last, and only those the root reaches. None when
    ``f`` is not a formula the graph can hold. Cached on ``f`` per ``fargs``."""
    key = tuple(fargs)
    cache = f.__dict__.setdefault("_engine_arrays", {})
    if key in cache:
        return cache[key]
    try:
        nodes, root = _dd._dag(f, list(key))
    except _dd.NotAFormula:
        cache[key] = None
        return None
    if nodes[root][0] in ("e", "c"):  # a leaf alone: one OR gate with one input
        nodes = nodes + [("+", (root,))]
        root = len(nodes) - 1
    row, order, stack = {}, [], [root]
    while stack:  # iterative post-order from the root
        n = stack[-1]
        if n in row:
            stack.pop()
            continue
        pending = [c for c in _dd._kids(nodes[n]) if nodes[c][0] not in ("e", "c") and c not in row]
        if pending:
            stack.extend(pending)
        else:
            stack.pop()
            row[n] = len(order)
            order.append(n)
    typ, kk, start, end, ckind, cval = [], [], [], [], [], []
    for n in order:
        node = nodes[n]
        typ.append(_KIND[node[0]])
        kk.append(node[2] if node[0] == "k" else 0)
        start.append(len(ckind))
        for c in node[1]:
            leaf = nodes[c]
            if leaf[0] == "e":
                ckind.append(1)
                cval.append(leaf[1])
            elif leaf[0] == "c":
                ckind.append(2)
                cval.append(leaf[1])
            else:
                ckind.append(0)
                cval.append(row[c])
        end.append(len(ckind))
    out = tuple(np.asarray(a, dtype=np.int32) for a in (typ, kk, start, end, ckind, cval))
    cache[key] = out
    return out
