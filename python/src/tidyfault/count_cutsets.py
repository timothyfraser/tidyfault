"""R's count_cutsets(): minimal cut sets of a fault tree counted by size."""

from __future__ import annotations

import pandas as pd

from .concentrate import _inform_constant, concentrate
from .cutsets_bottomup import cutsets_dd
from .normal_form import as_and_or


def count_cutsets(data):
    """Count the minimal cut sets of a tree, by how many basic events each one holds,
    without listing them. This works on trees whose cut sets are too many to list
    with ``concentrate()``.

    ``data`` is a tree table from ``curate()``. Returns a DataFrame with one row for
    each size that occurs, smallest first: ``order`` (the number of events in a cut
    set, int64) and ``n`` (how many minimal cut sets have that size, float64, so that
    very large counts stay exact up to 2**53). A tree whose top event always or never
    happens gives no rows, with a message.

    A tree without NOT or XOR gates is counted from its decision diagram, without
    listing any cut set. A tree with NOT or XOR gates is counted from the list of
    ``concentrate()``, which gives its message; a negated event counts as one event.
    """
    tree = as_and_or(data)
    constant = tree.attrs.get("constant")
    if constant is not None:
        _inform_constant(constant)
        return pd.DataFrame({"order": pd.Series([], dtype="int64"), "n": pd.Series([], dtype="float64")})
    if tree.attrs.get("coherent") is False:
        sizes = pd.Series([c.count("*") + 1 for c in concentrate(data)], dtype="int64").value_counts().sort_index()
        return pd.DataFrame({"order": sizes.index.astype("int64"), "n": sizes.to_numpy().astype("float64")})
    return cutsets_dd(tree, count_only=True)
