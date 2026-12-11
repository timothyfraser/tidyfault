"""The event table, the life distributions and quantify_sim() (tidyfault 0.2.0)."""

import warnings

import numpy as np
import pandas as pd
import pytest

import tidyfault as tf
from tidyfault import _sim_engine
from tidyfault._life import life_prob

T = np.array([0, 100, 1000, 8760, 30000], dtype=float)

# Values from base R (pweibull, pgamma, plnorm, pnorm, pexp), 17 significant digits.
R_REF = {
    "weibull": (1.7, 12000.0, 1.3, [0, 0.0004560332779683391, 0.022601685667119505,
                                           0.59942554383080449, 0.99939877800981369]),
    "gamma": (2.5, 2e-4, 1.3, [0, 3.2195736087411712e-05, 0.0086273444641746279,
                               0.52746798893727009, 0.99191608633989892]),
    "lognormal": (0.6, 9000, 0.8, [0, 1.7508286643885966e-15, 2.7423860883487308e-05,
                                   0.33835613467187131, 0.9489456409534236]),
    "normal": (5000, 20000, 1.5, [3.1671241833119924e-05, 3.5936315902853785e-05,
                                  0.00010779973347738828, 0.085031718906563664,
                                  0.99999971334842808]),
}


@pytest.mark.parametrize("dist", list(R_REF))
def test_life_matches_r(dist):
    p2, p1, a, ref = R_REF[dist]
    p2 = float(p2)
    got = life_prob(dist, T, p1, p2, mult=a)
    assert np.allclose(got, ref, rtol=1e-12, atol=0)


def test_exponential_matches_r():
    ref = [0, 0.0023073340032126327, 0.022835237588950709, 0.18319590608058312,
           0.49992640430423235]
    assert np.allclose(life_prob("exponential", T, 3e-5, mult=0.7, K=1.1), ref, rtol=1e-12, atol=0)


def test_factor_zero_never_fails():
    assert np.all(life_prob("weibull", T, 1000.0, 2.0, mult=0.0) == 0)


@pytest.fixture
def tree():
    nodes = pd.DataFrame({"id": ["T", "A", "B", "G"], "type": ["top", "basic", "basic", "basic"]})
    nodes = tf.data.it_security_nodes
    f = tf.formulate(tf.equate(tf.curate(tf.data.it_security_nodes, tf.data.it_security_edges)))
    return f


@pytest.fixture
def f():
    return tf.formulate(tf.equate(tf.curate(tf.data.it_security_nodes, tf.data.it_security_edges)))


@pytest.fixture
def rates():
    r = tf.data.it_security_outcomes_rates
    return dict(zip(r["event"], r["lambda"]))


def _table(rates, dist="exponential"):
    return pd.DataFrame({"event": list(rates), "dist": dist, "p1": list(rates.values()),
                         "p2": np.nan})


def test_event_table_exponential_equals_wide(f, rates):
    a = tf.quantify_ci(f, rates, time=8760, n=50, seed=1)
    b = tf.quantify_ci(f, _table(rates), time=8760, n=50, seed=1)
    pd.testing.assert_frame_equal(a, b)


def test_event_table_errors(f, rates):
    tab = _table(rates)
    with pytest.raises(ValueError, match="needs `time`"):
        tf.quantify_ci(f, tab)
    with pytest.raises(ValueError, match="no row for these basic events"):
        tf.quantify_ci(f, tab.iloc[1:], time=1)
    bad = tab.copy()
    bad.loc[0, "dist"] = "cauchy"
    with pytest.raises(ValueError, match="Unknown `dist`"):
        tf.quantify_ci(f, bad, time=1)
    bad = tab.copy()
    bad["dist"] = "weibull"
    with pytest.raises(ValueError, match="`p2` must be finite"):
        tf.quantify_ci(f, bad, time=1)


def test_chunk_size_changes_nothing(f, rates, monkeypatch):
    t = [0, 4380, 8760]
    a = tf.quantify_sim(f, rates, time=t, n=30, seed=2, binomial=True, keep_events=True)
    c = tf.quantify_ci(f, rates, time=t, n=30, seed=2)
    for rows in (40, 7):  # 7: a block smaller than one cell, which is then sliced by draw
        monkeypatch.setitem(tf.options, "chunk_rows", rows)
        b = tf.quantify_sim(f, rates, time=t, n=30, seed=2, binomial=True, keep_events=True)
        d = tf.quantify_ci(f, rates, time=t, n=30, seed=2)
        pd.testing.assert_frame_equal(a, b)
        pd.testing.assert_frame_equal(c, d)


@pytest.mark.parametrize("block", [7, 30, 1000])  # smaller than, equal to, larger than n
def test_draw_block_changes_nothing(f, rates, monkeypatch, block):
    t = [0, 4380, 8760]
    kw = dict(time=t, n=30, seed=2)
    a = tf.quantify_sim(f, rates, binomial=True, keep_events=True, **kw)
    a2 = tf.quantify_sim(f, rates, **kw)
    c = tf.quantify_ci(f, rates, **kw)
    monkeypatch.setattr(_sim_engine, "DRAW_BLOCK", block)
    pd.testing.assert_frame_equal(a, tf.quantify_sim(f, rates, binomial=True, keep_events=True, **kw),
                                  check_exact=True)
    pd.testing.assert_frame_equal(a2, tf.quantify_sim(f, rates, **kw), check_exact=True)
    pd.testing.assert_frame_equal(c, tf.quantify_ci(f, rates, **kw), check_exact=True)


def test_blocked_draws_are_the_one_call_draws():
    rng = np.random.default_rng(3)
    z = rng.standard_normal(size=(25, 4))
    u = rng.random(size=(25, 4))
    s = _sim_engine._StreamDraws(25, 4, 1.0, np.random.default_rng(3), None)
    got = np.vstack([s.take(m)[0] for m in (10, 10, 5)])
    assert np.array_equal(got, np.maximum(z + 1, 0))
    r = np.random.default_rng(3)
    r.standard_normal(size=(25, 4))
    s = _sim_engine._StreamDraws(25, 4, 1.0, np.random.default_rng(3), r)
    assert np.array_equal(np.vstack([s.take(m)[1] for m in (10, 10, 5)]), u)


def test_quantify_sim_shape_and_columns(f, rates):
    out = tf.quantify_sim(f, rates, time=[100, 8760], n=20, seed=1)
    assert list(out.columns) == ["time", "sim", "p_top"]
    assert len(out) == 40 and list(out["sim"][:3]) == [1, 2, 3]
    b = tf.quantify_sim(f, rates, time=[100, 8760], n=20, seed=1, binomial=True, keep_events=True)
    assert list(b.columns)[:3] == ["time", "sim", "top"] and b["top"].dtype == bool
    assert set(list(rates)) <= set(b.columns)


def test_quantify_sim_errors(f, rates):
    with pytest.raises(ValueError, match="needs `time`"):
        tf.quantify_sim(f, rates)
    with pytest.raises(ValueError, match="needs `binomial = TRUE`"):
        tf.quantify_sim(f, rates, time=1, keep_events=True)


def test_failed_event_stays_failed(f, rates):
    b = tf.quantify_sim(f, rates, time=[1000, 8760, 87600], n=50, seed=3, binomial=True,
                        keep_events=True)
    ev = [c for c in b.columns if c in rates]
    w = b.pivot(index="sim", columns="time", values=ev[0])
    assert (w[8760] >= w[1000]).all() and (w[87600] >= w[8760]).all()


def test_binomial_mean_near_exact(f, rates):
    t = 87600
    b = tf.quantify_sim(f, rates, time=t, n=4000, cv=0, seed=5, binomial=True)
    exact = tf.quantify_ci(f, rates, time=t, n=1, cv=0)["p_top"][0]
    assert abs(b["top"].mean() - exact) < 5 * np.sqrt(exact * (1 - exact) / 4000)


def test_when_event_table_scenarios(f, rates):
    out = tf.quantify_when(f, _table(rates), {"Fix": {"MN": 0.1}}, time=[0, 8760], ci=False)
    wide = tf.quantify_when(f, rates, {"Fix": {"MN": 0.1}}, time=[0, 8760], ci=False)
    pd.testing.assert_frame_equal(out, wide)


def test_no_time_warning_once(f):
    _sim_engine.reset_session_flags()
    probs = tf.data.it_security_probs
    with warnings.catch_warnings(record=True) as w:
        warnings.simplefilter("always")
        tf.quantify_ci(f, probs, n=5, seed=1)
        tf.quantify_ci(f, probs, n=5, seed=1)
    assert sum(issubclass(x.category, FutureWarning) for x in w) == 1


def test_draw_bytes_changes_nothing(f, rates, monkeypatch):
    kw = dict(time=[0, 4380], n=30, seed=2)
    a = tf.quantify_sim(f, rates, binomial=True, keep_events=True, **kw)
    monkeypatch.setitem(tf.options, "draw_bytes", 16 * 3)  # a block of a few draws
    assert _sim_engine._draw_block(30, 3) == 1
    pd.testing.assert_frame_equal(
        a, tf.quantify_sim(f, rates, binomial=True, keep_events=True, **kw), check_exact=True)


def test_memory_option_defaults():
    assert tf.options["chunk_rows"] == 1e5
    assert tf.options["draw_bytes"] == 256e6
    assert tf.options["max_splits"] == 2_000_000
