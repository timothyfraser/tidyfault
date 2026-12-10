# tidyfault (Python)

A Python port of **tidyfault**, the R package for tidy fault tree analysis by
Timothy Fraser and Jingyao Tong (GPL-3; <https://github.com/timothyfraser/tidyfault>).
It depends on pandas, numpy, scipy, igraph and matplotlib. Its engines are the same
C++ code the R package uses, compiled into the prebuilt wheels; without them it uses
pure-Python engines that give the same answers more slowly.
Requires Python 3.10 or newer; `scipy` (1.10 or newer) supplies the life distributions.

**Design rule: R is the reference.** Function names, argument names, column
names, column order, row order and return shapes match R. Where the two
disagree, the Python is the bug, with the deliberate exceptions listed below.
Every ported function is tested against output produced by R itself
(`python/tests/test_core.py`, `python/tests/test_mocus.py`).

## Install and import

```
pip install tidyfault
```

Prebuilt wheels cover CPython 3.10 to 3.14 on Linux x86_64, Windows x64 and
macOS (Apple silicon and Intel), so no compiler is needed there.

The development version installs from GitHub:

```
pip install "git+https://github.com/timothyfraser/tidyfault#subdirectory=python"
```

From a clone of the repository, `pip install "./python[test]"` also installs
pytest, and `python -m pytest python/tests -q` runs the suite.

Installing from source compiles tidyfault's engines, the C++ code the R package
uses, so it needs a C++ compiler (on Windows without Visual Studio, see the note
at the top of `python/CMakeLists.txt`). Without one, pip installs the
pure-Python engines, which give the same answers more slowly, and tidyfault says
so once per session. Set `TIDYFAULT_PURE_PYTHON=1` to use them on purpose.

### Which engine is running

A prebuilt wheel includes the compiled engine and needs no compiler; a build
from source, such as the development-version line above, gets it only when a C++ compiler is
available. The package exposes no engine flag. Instead, when the compiled engine
is missing, the first call that needs it emits a one-time `TidyfaultMessage`
warning that tidyfault is using its pure-Python engine, with the original import
error in brackets. No message means the compiled engine is in use.

Seeded random draws in Python do not reproduce R's draws for the same seed,
because the two random number generators differ; the summaries agree within
Monte Carlo error.

```python
import tidyfault as tf

nodes, edges = tf.data.fakenodes, tf.data.fakeedges
gates = tf.curate(nodes, edges)          # R: curate(nodes = fakenodes, edges = fakeedges)
equation = tf.equate(gates)              # " ( ( (B *  (C + D) )  *  (A +  (B * C) ) ) ) "
f = tf.formulate(equation)               # function (A, B, C, D)
truth = tf.calculate(f)                  # 16-row truth table, failures first
tf.quantify_prob(f, [0.10, 0.20, 0.05, 0.15])   # 0.01285
tf.tabulate(["B*C", "A*B*D"], formula=f) # coverage 0.8 and 0.4
tf.concentrate(gates)                    # ["B*C", "A*B*D"], the minimal cut sets
tf.quantify(f, [True, True, True, False])            # True: the top event occurs
tf.quantify(f, [0.10, 0.20, 0.05, 0.15], prob=True)  # 0.01285
sim = tf.simulate(n_gates=3, n_basic=8, seed=1)      # {"nodes", "edges", "prob"}
```

## The data model

A fault tree is two tables, exactly as in R:

| table | columns | meaning |
|---|---|---|
| `nodes` | `id`, `event`, `type` | one row per node; `type` is `top`, `basic` (a basic event), `and`, `or`, `not`, `xor`, `vote`, `true` or `false`, a Categorical with R's factor levels in R's order |
| `edges` | `from`, `to` | one row per link, parent id to child id |

A basic event that feeds two branches appears twice in `nodes`, same `event`,
different `id`. Basic events have `type = "basic"`. Trees from 0.1.0 that typed
them `"not"` still load: a `not` node with no children is read as a basic
event, with one message per session. A `not` gate has one child, an `xor` gate
exactly two, and a `vote` gate needs `k` (at least `k` of its inputs fail) in a
`k` column of `nodes`. The house events `true` and `false` are conditions fixed
on or off. Event names may hold spaces and hyphens (`Pump 1`, `A-1`). The top event is not a gate: there is exactly one `top` node,
it has exactly one child, and that child is a gate (`and`, `or`, `not`, `xor` or `vote`). `curate()`
refuses anything else with R's message, word for word, which names the top
event and its children and asks for an `or` or `and` gate between them.
`tf.validate_tree(nodes, edges)` (Python only) checks a tree and names every
problem it finds, including that one.

## R | Python

| R | Python | status |
|---|---|---|
| `curate(nodes, edges)` | `curate(nodes, edges)` | ported; tested against R on 7 trees |
| `equate(data)` | `equate(data)` | ported; tested against R on 7 trees |
| `formulate(formula)` | `formulate(formula)` returns a callable `Formula` | ported; arguments and printed body match R |
| `formalArgs(f)` | `formal_args(f)` | helper |
| `calculate(f)` | `calculate(f)` | ported; full truth tables match R row for row |
| `quantify_prob(f, newdata, truth_table)` | `quantify_prob(f, newdata, truth_table=None)` | ported (top-event probability); matches R to 1e-9 |
| `tabulate(data, formula, method, query)` | `tabulate(data, formula, method="mocus_rcpp", query=False)` | ported; matches R |
| `populate(binary_outcomes, event_probs)` | `populate(binary_outcomes, event_probs)` | ported; matches R |
| `gate(data, group, gate, size, res)` | `gate(data, group="id", gate="type", size=1, res=50)` | ported; polygons match R |
| `gate_and(size, res)`, `gate_or`, `gate_top` | same names | ported; coordinates match R to 1e-12 |
| `get_gate(x, y, gate, size, res)` | `get_gate(x, y, gate, size=1, res=50)` | ported |
| `data("fakenodes")` and the other 26 datasets | `tf.data.fakenodes`, `tf.load_data("fakenodes")` | all 27 bundled as CSV |
| `mocus(data, method)` | `mocus(data, method="mocus_rcpp")` | ported, pure Python (no Rcpp); the cut sets equal R's `mocus_r()` and `mocus_rcpp()` element for element on 7 trees |
| `mocus_r(data)`, `mocus_rcpp(data)`, `mocus_cpp(data)` | same names | ported; one pure-Python queue algorithm behind all of them |
| `concentrate(data, method)` | `concentrate(data, method="mocus_rcpp")` | ported; equals R on 7 trees for all three methods |
| `quantify(f, newdata, prob, fast)` | `quantify(f, newdata, prob=False, fast=True)` | ported; reproduces R on the `*_outcomes_binary` datasets and on 3 probability scenarios per tree to 1e-9 |
| `quantify_binary(f, newdata)` | `quantify_binary(f, newdata)` | ported; DataFrame in, bool array out; one scenario in, one bool out |
| `quantify_binary_fast()`, `quantify_prob_fast()` | same names | aliases of `quantify_binary()` and `quantify_prob()`; R's fast paths return the same values |
| `quantify_if(f, data, cut, time, events, ci, n, cv, level, seed)` | `quantify_if(f, data, cut=0.05, time=None, events=None, ci=False, n=1000, cv=0.2, level=0.90, seed=None)` | ported; equals R to 1e-9 on 4 cases (`event, p_top, baseline, change, pct_change`, biggest drop first); `ci=True` adds `lower`, `upper` from `quantify_ci()` |
| `quantify_when(f, data, ..., time, baseline, ci, n, cv, level, seed)` | `quantify_when(f, data, /, scenarios=None, time=<0 to 87600 by 4380>, baseline="Neither", ci=True, n=1000, cv=0.2, level=0.90, seed=None, **kwargs)`; scenarios as `{"Fix A": {"MN": 0.1}}` | ported; with `ci=False` equals R to 1e-9 on 3 cases; `scenario` is a Categorical with R's factor levels |
| `quantify_ci(f, data, n, cv, time, level, seed, draws)` | `quantify_ci(f, data, n=1000, cv=0.2, time=None, level=0.90, seed=None, draws=False)`; `seed` may be a numpy `Generator` | ported; same shape, statistics and common random numbers as R; draws differ from R's (see deviation); evaluates in chunks of 1,000 rows to spare memory |
| `quantify_sim(f, data, time, n, cv, seed, binomial, keep_events)` | `quantify_sim(f, data, time=None, n=1000, cv=0.2, seed=None, binomial=False, keep_events=False)` | new in 0.2.0; one row per draw, with `p_top`; with `binomial=True` one simulated system per row, with `top` (`True` or `False`: each basic event has failed by `time`, or has not) |
| `quantify_importance(f, data, time, events, ci, n, cv, level, seed)` | `quantify_importance(f, data, time=None, events=None, ci=False, n=1000, cv=0.2, level=0.90, seed=None)` | new in 0.2.0; Birnbaum, criticality, Fussell-Vesely, `raw` and `rrw` per basic event, biggest first |
| `simulate(n_gates, n_basic, p_range, seed)` | `simulate(n_gates=3, n_basic=8, p_range=(0.01, 0.2), seed=None)` | ported; returns `{"nodes", "edges", "prob"}`, R's list shape; seeded draws differ from R's (see deviation) |
| `illustrate(nodes, edges, type, node_key, layout = "tree", size, scale_size, res)` | `illustrate(nodes, edges, type="nodes", node_key="id", layout="tree", size=0.25, scale_size=False, res=50)` returns a DataFrame or a dict of `nodes`/`edges`/`gates`(/`pairwise`) | ported (igraph Reingold-Tilford tree layout); coordinates match R to 1e-9 on 5 trees; only `layout="tree"` |
| `plot(x, ...)` (ggplot) | `plot(ill, ...)` returns a matplotlib `Figure`; `to_png(fig, path, dpi=300)` | ported; same shapes, viridis fills, labels and legend as R |

## Event tables and the three layers of uncertainty

`quantify_ci()`, `quantify_sim()`, `quantify_when()`, `quantify_if()` and
`quantify_importance()` accept an **event table** in place of one row of rates:
a DataFrame with one row per basic event and the columns `event`, `dist`, `p1`
and `p2`. `dist` is `"exponential"`, `"weibull"`, `"gamma"`, `"lognormal"` or
`"normal"`. The numbers are in the units of `time`.

| `dist` | `p1` | `p2` | probability of failing by `t` |
|---|---|---|---|
| `exponential` | failure rate | not used | `1 - exp(-p1 * t)` |
| `weibull` | characteristic life | shape | `1 - exp(-(t / p1) ** p2)` |
| `gamma` | rate | shape | gamma CDF, shape `p2`, rate `p1` |
| `lognormal` | median life | sigma | normal CDF of `log(t / p1) / p2` |
| `normal` | mean life | sigma | normal CDF of `(t - p1) / p2` |

Chance enters in three layers. Layer 1 is optional: the numbers are uncertain,
a Normal band of `cv` (default 0.2, an assumption; `cv=0` turns it off) around
each. Layer 2 is always on: each event has some probability of failing by
`time`. Layer 3 is optional: `quantify_sim(binomial=True)` simulates systems in
which each event has failed by `time`, or has not. Count the systems; never
take percentiles of `top`. A what-if multiplier multiplies a rate and divides a
life, so 0.1 means the event fails ten times more slowly. Passing probabilities
with no `time` to `quantify_ci()` is deprecated, as in R.

```python
import numpy as np
import pandas as pd
import tidyfault as tf

nodes = tf.data.load_data("it_security_nodes")
edges = tf.data.load_data("it_security_edges")
f = tf.formulate(tf.equate(tf.curate(nodes, edges)))
probs = tf.data.load_data("it_security_probs")   # probabilities at 10,000 hours
rates = -np.log(1 - probs) / 10000                # exponential rates per hour

events = pd.DataFrame({"event": rates.columns, "dist": "exponential",
                       "p1": rates.iloc[0].to_numpy(), "p2": np.nan})
events.loc[events.event == "MN", ["dist", "p1", "p2"]] = ["weibull", 30000, 3]

tf.quantify_ci(f, events, time=[8760, 43800], seed=1)     # p_top, lower, upper
sims = tf.quantify_sim(f, events, time=8760, n=5000, seed=2, binomial=True)
sims["top"].mean()                                         # share of systems failed
tf.quantify_importance(f, rates, time=8760).head(3)
```

## Deliberate deviations from R

1. **`formulate()` never calls `eval()`.** The equation is parsed by a small
   `+` / `*` / parentheses grammar, so a malformed or hostile string raises
   `ValueError` and is never executed. Argument order follows R's `sort()` under
   an English locale: case-insensitive, lowercase first on ties.
2. **`simulate(seed=)` and `quantify_ci(seed=)` draw from numpy, not R's random
   stream** (and so do `quantify_if(ci=True)` and `quantify_when(ci=True)`).
   Same arguments, checks and return shape; a seed reproduces Python runs but
   not the tree (or the draws) R makes for the same seed.
3. **`quantify_when()` takes its scenarios as a dict.** R's `...` becomes a
   dict, `quantify_when(f, data, scenarios={"Fix A only": {"MN": 0.1}})`
   (names with spaces), or keyword arguments (`fix_a={"MN": 0.1}`); the result
   is the same table.

Whole-number columns in the datasets (ids, 0/1 indicators) load as `int64`. R
stores them as double, but the values are identical.

## Reference outputs

`python/tests/reference/make_r_reference.R` sources the R functions straight
from this repository's R package, runs them on every bundled tree and writes
`python/tests/reference/r_reference.json`. The tests compare against that file.
To regenerate it, from the repository root:

```
Rscript python/tests/reference/make_r_reference.R . python/tests/reference/r_reference.json
```

The MOCUS and `concentrate()` fixtures cover the minimal tree and all six
bundled trees; the `quantify()` fixtures cover `db`, `ai` and `security`. The
file also records `curate()`'s refusal messages for malformed tops, which the
Python must reproduce word for word. A full run takes a few seconds.

`data/*.csv` were converted from the R package's `data/*.rda` with `pyreadr`;
the tree tables changed by the repair of `db`, `ai` and `security` were
rewritten from R with `write.csv(d, path, row.names = FALSE, quote = FALSE)`
(factors as character), which reproduces the other tree CSVs byte for byte.
