import matplotlib
matplotlib.use("Agg")
import numpy as np
import pandas as pd

import tidyfault as tf


def test_new_shapes():
    assert len(tf.gate_vote(2, 10)) == 6
    assert len(tf.gate_house(2, 5)) == 5
    n = len(tf.gate_not(2, 20))
    assert n == 3 + 20 + 1
    for kind in ("not", "xor", "vote", "house"):
        g = tf.get_gate(1.0, 2.0, gate=kind, size=0.25, res=20)
        assert abs(g["x"].mean() - 1.0) < 0.3 and g["y"].notna().all()
    x = tf.gate_xor(2, 10)
    assert len(x) == 2 * 10 + 10 + 1 + 1 + 10


def test_plot_all_types():
    nodes = pd.DataFrame({"id": range(1, 8), "event": ["T", "G", "N", "V", "A", "B", "H"],
                          "type": ["top", "or", "not", "vote", "basic", "basic", "true"],
                          "k": [None, None, None, 1, None, None, None]})
    edges = pd.DataFrame({"from": [1, 2, 2, 3, 4, 4], "to": [2, 3, 4, 5, 6, 7]})
    ill = tf.illustrate(nodes, edges, type="both")
    assert set(ill["gates"]["gate"].astype(str)) == {"top", "or", "not", "vote"}
    fig = tf.plot(ill)
    labels = [t.get_text() for t in fig.axes[0].get_legend().get_texts()]
    assert "Voting Gate" in labels and "House Event (true)" in labels
