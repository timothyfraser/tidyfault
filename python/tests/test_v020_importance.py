"""quantify_importance() (tidyfault 0.2.0)."""

import numpy as np
import pandas as pd
import pytest

import tidyfault as tf
from tidyfault import _sim_engine


@pytest.fixture
def f():
    return tf.formulate(tf.equate(tf.curate(tf.data.it_security_nodes, tf.data.it_security_edges)))


@pytest.fixture
def rates():
    r = tf.data.it_security_outcomes_rates
    return dict(zip(r["event"], r["lambda"]))


def test_columns_order_and_formulas(f, rates):
    out = tf.quantify_importance(f, rates, time=8760)
    assert list(out.columns) == ["event", "p", "birnbaum", "criticality", "fussell_vesely",
                                 "raw", "rrw"]
    assert out["birnbaum"].is_monotonic_decreasing
    e = out["event"][0]
    base = tf.quantify_ci(f, rates, time=8760, n=1, cv=0)["p_top"][0]
    p1 = tf.quantify_ci(f, {**rates, e: 1e9}, time=8760, n=1, cv=0)["p_top"][0]
    p0 = tf.quantify_ci(f, {**rates, e: 0.0}, time=8760, n=1, cv=0)["p_top"][0]
    row = out.iloc[0]
    assert np.isclose(row["birnbaum"], p1 - p0)
    assert np.isclose(row["fussell_vesely"], (base - p0) / base)
    assert np.isclose(row["raw"], p1 / base) and np.isclose(row["rrw"], base / p0)
    assert np.isclose(row["criticality"], (p1 - p0) * row["p"] / base)


def test_probabilities_and_events_subset(f):
    out = tf.quantify_importance(f, tf.data.it_security_probs, events=["MN", "PO"])
    assert set(out["event"]) == {"MN", "PO"}


def test_event_table_and_errors(f, rates):
    tab = pd.DataFrame({"event": list(rates), "dist": "exponential", "p1": list(rates.values()),
                        "p2": np.nan})
    a = tf.quantify_importance(f, rates, time=8760)
    b = tf.quantify_importance(f, tab, time=8760)
    pd.testing.assert_frame_equal(a, b)
    with pytest.raises(ValueError, match="exactly one row"):
        tf.quantify_importance(f, pd.DataFrame([rates, rates]), time=8760)
    with pytest.raises(ValueError, match="`ci = TRUE` needs `time`"):
        tf.quantify_importance(f, tf.data.it_security_probs, ci=True)
    with pytest.raises(ValueError, match="not basic events"):
        tf.quantify_importance(f, rates, time=8760, events=["nope"])


def test_ci_columns_and_chunk_invariance(f, rates, monkeypatch):
    a = tf.quantify_importance(f, rates, time=8760, ci=True, n=40, seed=1)
    assert "rrw_lower" in a.columns and "birnbaum_upper" in a.columns
    monkeypatch.setattr(_sim_engine, "CHUNK_ROWS", 50)
    b = tf.quantify_importance(f, rates, time=8760, ci=True, n=40, seed=1)
    pd.testing.assert_frame_equal(a, b)
