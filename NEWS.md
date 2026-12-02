# tidyfault (development version)

* `concentrate()` is much faster on trees with many cut sets: duplicate and superset cut sets are now removed in compiled code using bit sets, so a tree with 1,024 minimal cut sets takes a fraction of a second instead of seconds, and trees with hundreds of thousands of MOCUS products now finish; the results are unchanged, and long runs can be interrupted.

* `quantify()` with `prob = TRUE` (and so `quantify_if()`, `quantify_when()` and `quantify_ci()`) no longer builds the full truth table: it applies the tree's formula to the probability columns directly, AND as a product and OR as one minus the product of complements, and splits on any basic event that appears more than once, so the exact probability of a tree with hundreds of basic events takes a fraction of a second instead of running out of memory beyond about 22 events; the results are unchanged.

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
