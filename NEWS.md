# tidyfault 0.2.1

* The tests no longer overflow an integer on purpose, which the M1-SAN sanitizer check on CRAN reported as undefined behavior.

* `quantify()` with `fast = TRUE` (`quantify_binary_fast()`) on a function not made by `formulate()` now counts in doubles, as the other paths already did, so a tree whose count passes 2^31 gives the right outcome instead of NA.

* `quantify()` no longer stops with "C stack usage is too close to the limit" on trees hundreds of gates deep when R has a small C stack, as R 4.3 on Linux did for a chain of 500 gates at the default 8 MB. When evaluating the tree runs out of stack, the tree is evaluated again with an explicit stack, which gives the same result at no cost to ordinary trees.

# tidyfault 0.2.0

## Trees

* Basic events now have `type = "basic"`. The type `"not"` is now a NOT gate. Trees that use `"not"` for basic events, as 0.1.0 did, still work: a node typed `"not"` with no children is read as a basic event, with one message per session. The bundled trees use `"basic"`.

* Event names no longer have to be R names: `A-1`, `Pump 1` and `2B` work like any other. Before, `A-1` was read as "A minus 1" and the event disappeared from the tree. Only names that hold a backtick or a `*`, start with `!`, or are `not`, `xor` or `vote` are refused.

* New gate types: `"not"`, `"xor"` (exactly one of two inputs fails) and `"vote"` (at least `k` of the inputs fail, with `k` in a column of `nodes`). New house events, `"true"` and `"false"`, for a condition that is fixed on or off. They work in `curate()`, `equate()`, `formulate()`, `quantify()`, `concentrate()` and `plot()`.

* Trees can be hundreds of gates deep. Before, `formulate()` failed at about 48 levels.

## Cut sets

* `concentrate()` gains `max_order`, which lists only the cut sets with at most that many events. Large trees can have millions of cut sets, nearly all of which need many failures at once.

* `concentrate()` has a new method, `"bottomup"`, the first one tried by default. It returns the same cut sets in the same order and finishes on trees with shared gates and repeated events where the older methods could not. It also returns large results much faster: 100,000 cut sets take a fraction of a second.

* `concentrate()` works on trees with NOT and XOR gates. A cut set can then hold a negated event, written `!A`, and a message says that a shorter list may exist.

## Probability and uncertainty

* `quantify()` with `prob = TRUE` solves trees with many repeated events in compiled code, without a truth table, and keeps its precision for very small probabilities. This also speeds up `quantify_ci()`, `quantify_if()` and `quantify_when()`.

* `quantify_ci()` with probabilities and no `time` is deprecated. It still works, with one warning per session, and will be removed in a later release. Give failure rates, or an event table, and a `time`.

* `quantify_ci()`, `quantify_if()` and `quantify_when()` accept an event table: one row per basic event, with columns `event`, `dist`, `p1` and `p2`. Each basic event can follow its own life distribution, `"exponential"`, `"weibull"`, `"gamma"`, `"lognormal"` or `"normal"`. A what-if multiplier or a cut multiplies a rate and divides a life, so a multiplier of 0.1 always means the event fails ten times more slowly.

* `quantify_ci()`, `quantify_if()` and `quantify_when()` use far less memory on large runs, and warn when `cv` is above about 1/3, where the Normal draws start to go below zero.

* `quantify_importance()` is new. It ranks basic events by the Birnbaum, criticality and Fussell-Vesely measures, risk achievement worth and risk reduction worth, with optional uncertainty intervals.

* `quantify_sim()` is new. It returns the simulated draws behind `quantify_ci()`. With `binomial = TRUE` it simulates systems in which each basic event has failed by each time or has not, so failures can be counted.

## Large trees

* tidyfault now moves to a large-tree method by itself when a tree is too large for the default one, and says so in one message (class `tidyfault_switch`, silenced like any message). It counts work, never seconds: terms of the equation, splits of the probability, candidate cut sets. A method you name is never replaced, and the answer does not depend on the method. The new limits are the options `tidyfault.switch_splits`, `tidyfault.switch_sets`, `tidyfault.max_nodes` and `tidyfault.draw_bytes`; the README and the core workflow vignette have a section "Large trees". On the 43 benchmark trees of the Aralia set, with a 60-second limit per calculation, the exact probability is found on 42 and agrees with SCRAM's on every tree where SCRAM also gives one.

* `concentrate()` gains `method = "auto"` as its default: it runs the bottom-up search and, when a gate passes `tidyfault.switch_sets` (default 100,000) candidate cut sets, says so and finds the same cut sets with a binary decision diagram (a compact graph of the tree's logic with one yes/no question per basic event). `method = "bottomup"` is unchanged apart from a classed error.

* `concentrate()` gains `method = "bdd"`, which finds the minimal cut sets from a binary decision diagram of the tree and says how many there are when they are too many to list (`tidyfault.max_sets`, `tidyfault.max_nodes`).

* `count_cutsets()` counts the minimal cut sets of a tree by size without listing them, as a tibble with columns `order` and `n`, so trees with billions of cut sets can be summarized in a fraction of a second.

* `equate()` gains `form = c("auto", "full", "compact")`: above `tidyfault.max_terms` it now writes each repeated part once under its gate's name (a named character vector) instead of stopping, and `formulate()` reads that form; a tree with nothing used twice always gives the full string.

* `quantify()` and `quantify_prob_fast()` get `method = c("auto", "pivotal", "bdd")`: `"auto"` keeps pivotal decomposition and, for a very large tree or a compact equation, switches to a binary decision diagram with one message (`tidyfault.switch_splits`, `tidyfault.max_nodes`). They also read formulas written as a block of named parts (`{ G3 <- (C * D); ((G3 + A) * (G3 + B)) }`).

* `quantify()` with `fast = FALSE` and 0/1 inputs counts failures in doubles, not integers, so a large tree no longer gives `NA` with integer-overflow warnings (a 323-event tree gave `NA` where `fast = TRUE` gave `TRUE`).

* `quantify_binary_fast()` evaluates the functions from `formulate()` with `TRUE`/`FALSE`, so large trees no longer give `NA` from integer overflow.

* `quantify_sim(binomial = TRUE)` with a very large number of systems times events (`tidyfault.draw_bytes`, default 256 MB) draws one event at a time and keeps one byte per system and event, giving the same results and random state with far less memory.

## Other changes

* `citation("tidyfault")` now gives the title of the article that describes tidyfault, in preparation for the Journal of Quality Technology.

* `curate()` stops when an edge points to an `id` that is not in `nodes`, or when a gate has no inputs, instead of dropping the input silently.

* `equate()` is much faster on large trees, and stops with a clear message when a tree's written-out equation would be impractically long.

* `gate_house()`, `gate_not()`, `gate_vote()` and `gate_xor()` are new shape functions for `plot()`.

* `quantify_if()` keeps the order of `events` when two what-ifs give exactly the same result, as its help page says.

* `tabulate()` takes the same methods as `concentrate()`.

* The Python twin has all of the above, with the same names, arguments and results. It now needs `scipy`. Its `quantify_sim()` and `quantify_ci()` draw and evaluate simulations in blocks of rows, so one million simulated systems on a 122-event tree need about 240 MB, not 2.3 GB, with identical results for every seed.

* The Python twin now runs the same compiled engines as R for cut sets (`concentrate()`, `count_cutsets()`) and exact probabilities (`quantify()` and the functions built on it), from the same C++ source. Installing it from source needs a C++ compiler; without one, pip installs the pure-Python engines, which give the same answers more slowly, and the package says so once per session, with how to get the compiled engines. Seeded random draws in Python do not reproduce R's draws for the same seed, because the two random number generators differ; the summaries agree within Monte Carlo error. Two Python behaviors now match R: the point where `method = "auto"` moves from pivotal decomposition to a decision diagram, and `method = "pivotal"` on an equation in compact form, which is now solved instead of handed to the truth table. Ctrl+C stops a long call. Set the environment variable `TIDYFAULT_PURE_PYTHON=1` to use the pure-Python engines.

# tidyfault 0.1.0

* First CRAN release.

* tidyfault now declares `R (>= 4.1)`; its dependencies (purrr, scales, stringr) already required it, so the earlier `R (>= 3.5)` was never true.

* tidyfault now ships a Python twin in `python/` with the same function names, arguments and return shapes, tested against R's own output; install it with `pip install "git+https://github.com/timothyfraser/tidyfault#subdirectory=python"`.

* Figures in the README and the vignettes now render at 300 dpi (the README tree figure is 1800x1200 px) with the gate palette.

* tidyfault no longer depends on admisc or QCA.

* `it_security_outcomes_rates` is now per hour, the reliability-engineering convention: `lambda` is the old per-year rate divided by 8,760 and `time_unit` is `"hours"`, so `pexp(8760, lambda)` gives the same one-year probabilities as before. The examples and the IT security case study now use time in hours (8,760 hours is one year).

* The bundled `db_nodes`/`db_edges`, `ai_nodes`/`ai_edges` and `security_nodes`/`security_edges` trees gain an OR gate `G0` between the top event `T` and its former children, so each top event has exactly one gate child. Their minimal cut sets are now `AF`, `AUF`, `DC`, `NF`, `BF*SF`, `HF*MF` (db), `AF`, `CWE`, `RL`, `TO` (ai) and `MW`, `PH`, `UA`, `ES*VE`, `N2F*WP` (security), which agree with `equate()`; previously MOCUS read these tops as AND and returned four 6-event (db) and three 5-event (security) cut sets. The `*_probs` and `*_outcomes_*` datasets are unchanged.

* The compiled `src/*.o` and `src/*.dll` files are no longer tracked; they were Windows build objects that broke `devtools::load_all()` on Linux and macOS.

* `concentrate()` minimizes the MOCUS cut sets by absorption (dropping duplicate and superset cut sets, fewest events first, then by sorted event position). This fixes empty results when a variable named `outcome` exists in the session, removes an undeclared runtime dependency on QCA, and lets `concentrate()` finish on `it_security_nodes`.

* `curate()` now stops when the tree does not have exactly one top event, or when the top event does not have exactly one child that is an `and` or `or` gate. The top event carries no logic of its own: a top event with several children used to be read as OR by `curate()`/`equate()` but as AND by MOCUS, so `concentrate()` and the equation disagreed. The error names the top event and its children and asks you to insert an `or` or `and` gate between them; MOCUS now starts from the top event's one gate.

* `equate()` matches gate names only as whole tokens, so a gate named `T` no longer matches inside a basic event named `TO` (which made it loop forever on `ai_nodes`), and it stops with an error naming the gates when a gate references itself directly or through other gates.

* `illustrate()` returns a `tidyfault_tree` object for `type = "both"` and `type = "all"`, and `plot()` is now its S3 method, so tidyfault no longer masks `base::plot()` (the generic is re-exported, so `tidyfault::plot(x)` works as before); the default palette follows the gate colors and gains an `edge_colour` argument.

* `illustrate()` computes its layout with igraph directly instead of `ggraph::create_layout()`, so tidyfault no longer imports ggraph (or, through it, ggforce); coordinates are unchanged for every layout, and `type = "nodes"` now returns a plain tibble. Layouts only ggraph provides, such as `"dendrogram"`, still work when ggraph is installed (it moves to Suggests).

* quantify() gains a `fast` argument (default `TRUE`) that dispatches to `quantify_binary_fast()` or `quantify_prob_fast()` instead of the legacy pure-R implementations.

* quantify_binary_fast() evaluates binary scenarios with the same semantics as `quantify_binary()` using streamlined coercion for larger batches.

* `quantify_ci()` is new: it puts an uncertainty interval around the probability of the top event. It draws `n` plausible values per basic event from a Normal around each rate or probability (`sd = cv * value`, floored at zero), once, and reuses those draws for every row of `data` (common random numbers), evaluates all of them in one `quantify()` call, and returns the median `p_top` with the central `level` interval (`lower`, `upper`), or every draw with `draws = TRUE`. It is the uncertainty engine behind `quantify_if(ci = TRUE)` and `quantify_when(ci = TRUE)`.

* `quantify_if()` is new: it cuts each basic event's failure rate (or probability) by `cut` in turn, evaluates the top event for all of them in one `quantify()` call, and returns `event`, `p_top`, `baseline`, `change` and `pct_change`, biggest drop first, answering "which fix buys the most?". With `ci = TRUE` it adds `lower` and `upper` from `quantify_ci()`.

* quantify_prob_fast() computes top-event probabilities with the same exact truth-table method as `quantify_prob()` using a compiled inner loop for faster multi-scenario evaluation.

* `quantify_when()` is new: it builds what-if scenarios from one row of failure rates and named multipliers, such as `quantify_when(f, rates, "Fix A" = c(MN = 0.1))`, with an unchanged baseline first, and follows the probability of the top event over `time` (hours; by default 0 to 87,600, ten years in half-year steps). It returns `scenario`, `time`, `p_top`, `lower`, `upper` and `reliability`, with every scenario and time sharing the same draws (`ci = TRUE`, the default), or the exact `p_top` and `reliability` with `ci = FALSE`.

* `simulate()` gives the top event exactly one gate: with two or more gates (or none) it adds an OR gate `G0`, with the last node id, between the top event and the other gates. No random draw is added, so a seed gives the same gates, basic events and probabilities as before.
