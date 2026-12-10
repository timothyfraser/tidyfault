
<!-- README.md is generated from README.Rmd. Please edit README.Rmd. -->

# tidyfault

<!-- badges: start -->

[![R-CMD-check](https://github.com/timothyfraser/tidyfault/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/timothyfraser/tidyfault/actions/workflows/R-CMD-check.yaml)
[![python-tests](https://github.com/timothyfraser/tidyfault/actions/workflows/python-tests.yaml/badge.svg)](https://github.com/timothyfraser/tidyfault/actions/workflows/python-tests.yaml)
[![CRAN status](https://www.r-pkg.org/badges/version/tidyfault)](https://CRAN.R-project.org/package=tidyfault)
[![PyPI](https://img.shields.io/pypi/v/tidyfault)](https://pypi.org/project/tidyfault/)
<!-- badges: end -->

<img src="man/figures/logo.png" align="right" width="120" style="float: right; margin-left: 1rem;" alt="tidyfault logo" />

## Fault Tree Analysis at Scale

**`tidyfault`** uses `tidyverse`, `tidygraph`, and related tools to
visualize fault trees, identify minimal cut sets, and evaluate failure
outcomes. A **fault tree** shows how basic events (small failures)
combine, through gates, into one top event (the large failure). A **cut
set** is a group of basic events that, failing together, cause the top
event.

Fault tree methods are used in aerospace, energy, safety, and security
contexts. The package keeps trees in rectangular **nodes** and **edges**
tables so you can combine FTA with familiar data manipulation and
plotting tools in R.

------------------------------------------------------------------------

## Applications

<div class="tf-mood-grid">

<img src="https://images.unsplash.com/photo-1517976487492-5750f3195933?ixlib=rb-4.0.3&amp;auto=format&amp;fit=crop&amp;w=520&amp;q=70" width="48%" alt="View from an aircraft window over clouds"/>

<img src="https://images.unsplash.com/photo-1451187580459-43490279c0fa?ixlib=rb-4.0.3&amp;auto=format&amp;fit=crop&amp;w=520&amp;q=70" width="48%" alt="Satellite view of night lights on Earth"/>

<img src="https://images.unsplash.com/photo-1473341304170-971dccb5ac1e?ixlib=rb-4.0.3&amp;auto=format&amp;fit=crop&amp;w=520&amp;q=70" width="48%" alt="Wind turbines in a rural landscape"/>

<img src="https://images.unsplash.com/photo-1550751827-4bd374c3f58b?ixlib=rb-4.0.3&amp;auto=format&amp;fit=crop&amp;w=520&amp;q=70" width="48%" alt="Close-up of a printed circuit board"/>

<details>

<summary>

Image Sources
</summary>

All photographs are served from the [Unsplash](https://unsplash.com/)
CDN and are subject to the [Unsplash
License](https://unsplash.com/license).
</details>

</div>

------------------------------------------------------------------------

## Key capabilities

| Capability | What tidyfault provides |
|----|----|
| Tidy inputs | Fault trees as [`nodes` / `edges`](https://tidyfault.netlify.app/reference/curate.html) tables: one row per gate or basic event, and one row per link from a gate to its input. |
| Core pipeline | [`curate()`](https://tidyfault.netlify.app/reference/curate.html) → [`equate()`](https://tidyfault.netlify.app/reference/equate.html) → [`formulate()`](https://tidyfault.netlify.app/reference/formulate.html) → [`calculate()`](https://tidyfault.netlify.app/reference/calculate.html) → [`concentrate()`](https://tidyfault.netlify.app/reference/concentrate.html) → [`tabulate()`](https://tidyfault.netlify.app/reference/tabulate.html). |
| Gate types | AND, OR, voting (“2 of 3”), NOT and XOR gates, plus house events, in the [gate types](https://tidyfault.netlify.app/articles/gate-types.html) article. |
| Minimal cut sets | [`concentrate()`](https://tidyfault.netlify.app/reference/concentrate.html) lists them, with `max_order` to keep only the small ones. It works on deep trees with shared gates and repeated events. |
| Visualization | [`illustrate()`](https://tidyfault.netlify.app/reference/illustrate.html) and [`plot()`](https://tidyfault.netlify.app/reference/plot.html) for **ggplot2** / **igraph** fault tree layouts. |
| Quantification | [`quantify()`](https://tidyfault.netlify.app/reference/quantify.html) for binary scenarios or top-event probabilities over many rows at once, and [`quantify_ci()`](https://tidyfault.netlify.app/reference/quantify_ci.html) for uncertainty intervals. |
| Documentation | [Articles](https://tidyfault.netlify.app/articles/index.html) on workflows, plotting, `quantify()`, and simulation. |

------------------------------------------------------------------------

## Installation

``` r
# R, from CRAN
install.packages("tidyfault")

# R, development version from GitHub
remotes::install_github("timothyfraser/tidyfault")
```

``` sh
# Python, from PyPI (prebuilt wheels for CPython 3.10 to 3.14 on Linux x86_64,
# Windows x64 and macOS, so no compiler is needed)
pip install tidyfault

# Python, development version from GitHub
pip install "git+https://github.com/timothyfraser/tidyfault#subdirectory=python"
```

On Linux, `igraph` (used directly and through `tidygraph`) needs the
GLPK library: `sudo apt-get install libglpk40` on Ubuntu or Debian.

## Basic Usage

How do we use `tidyfault` to analyze fault trees?

### Load Packages and Data

Let’s start by loading our dependencies!

``` r
# Load dependencies
library(tidyfault)
library(tidyverse)
```

Next, let’s get some fake data to work with, including **nodes** and
**edges** in our fault tree. `nodes` has one row per event, with its
`id`, `event` name and `type` (`"top"`, `"and"`, `"or"`, or `"basic"`).
`edges` links a gate’s `id` (`from`) to an input’s `id` (`to`).

``` r
#Load example data into our environment
data("fakenodes")
data("fakeedges")
```

### Workflow (Step-by-Step)

Finally, let’s demonstrate the basic workflow for `tidyfault`!

First, we…

1.  `curate()` a list of **gates** in the fault tree;

``` r
mygates = curate(nodes = fakenodes, edges = fakeedges)
mygates
#> # A tibble: 6 × 6
#>   gate  type  class     n set           items    
#>   <chr> <fct> <fct> <int> <chr>         <list>   
#> 1 T     top   top       1 " (G1) "      <chr [1]>
#> 2 G1    and   gate      2 " (G2 * G3) " <chr [2]>
#> 3 G2    and   gate      2 " (B * G5) "  <chr [2]>
#> 4 G3    or    gate      2 " (A + G4) "  <chr [2]>
#> 5 G4    and   gate      2 " (B * C) "   <chr [2]>
#> 6 G5    or    gate      2 " (C + D) "   <chr [2]>
```

2.  use `equate()` to find the boolean equation for the fault tree;

``` r
myequation = mygates %>% equate()
myequation
#> [1] " ( ( (B *  (C + D) )  *  (A +  (B * C) ) ) ) "
```

3.  `formulate()` that equation into an `R` function we can use;

``` r
myfunction = myequation %>% formulate()
myfunction
#> function (A, B, C, D) 
#> (((B * (C + D)) * (A + (B * C))))
#> <environment: namespace:tidyfault>
```

4.  `calculate()` the full truth table of all possible combinations of
    events and the `outcome` each leads to.

``` r
mycombos = myfunction %>% calculate()
head(mycombos)
#> # A tibble: 6 × 5
#>       A     B     C     D outcome
#>   <dbl> <dbl> <dbl> <dbl>   <dbl>
#> 1     0     1     1     0       1
#> 2     0     1     1     1       1
#> 3     1     1     0     1       1
#> 4     1     1     1     0       1
#> 5     1     1     1     1       1
#> 6     0     0     0     0       0
```

5.  `concentrate()` our gate structure into the minimal cut sets, the
    smallest sets of events necessary to cause system failure. Large
    trees can have millions of cut sets; `max_order = 2` lists only
    those with at most two events.

``` r
mymin = mygates %>% concentrate()
mymin
#> [1] "B*C"   "A*B*D"
```

6.  `tabulate()` the minimal cut sets and how much coverage they have
    over the total paths to failure found with `calculate()`.
    `tabulate()` needs both the minimum cutsets and the formula
    (function from step 3).

``` r
mytable = tabulate(mymin, formula = myfunction)
mytable
#> # A tibble: 2 × 4
#>   mincut cutsets failures coverage
#>   <chr>    <int>    <int>    <dbl>
#> 1 A*B*D        2        5      0.4
#> 2 B*C          4        5      0.8
```

7.  `illustrate()` + `plot()` to visualize the fault tree structure.

``` r
myviz <- illustrate(nodes = fakenodes, edges = fakeedges, type = "both")
myplot <- plot(
  myviz,
  gate_fill = c(top = "#382a54", and = "#395d9c", or = "#3eb4ad", "basic event" = "#def5e5")
)
myplot
```

<img src="man/figures/README-visualize-1.png" alt="Fault tree diagram for the fakenodes and fakeedges example: gates and basic events laid out as a directed graph." width="100%" />

8.  `quantify()` to evaluate specific scenarios (binary) or top-event
    probabilities. Give it a table with one row per scenario to evaluate
    many at once.

``` r
# Binary scenario evaluation
quantify(myfunction, c(TRUE, FALSE, TRUE, FALSE))
#> [1] FALSE

# Probabilistic evaluation
quantify(myfunction, c(0.10, 0.20, 0.05, 0.15), prob = TRUE)
#> [1] 0.01285

# Many scenarios at once: one row each
scenarios = tibble(A = c(0.1, 0.2, 0.3), B = 0.2, C = 0.05, D = 0.15)
quantify(myfunction, scenarios, prob = TRUE)
#> [1] 0.01285 0.01570 0.01855
```

9.  `quantify_ci()` with an event table (one row per basic event, with
    its life distribution) to get an uncertainty interval for the top
    event’s probability at a given time.

``` r
events = tibble(
  event = c("A", "B", "C", "D"),
  dist = c("exponential", "exponential", "weibull", "lognormal"),
  p1 = c(0.001, 0.002, 400, 600), # a failure rate, or a life in hours
  p2 = c(NA, NA, 2, 0.5)          # the shape, where there is one
)
quantify_ci(myfunction, events, time = 100, n = 500, seed = 1)
#> # A tibble: 1 × 4
#>    time  p_top   lower  upper
#>   <dbl>  <dbl>   <dbl>  <dbl>
#> 1   100 0.0105 0.00482 0.0196
```

### More gate types

Besides AND and OR, trees can have voting gates (“2 of 3 pumps”), NOT
and XOR gates, and house events (a condition fixed on or off). A voting
gate takes its threshold `k` from a column of `nodes`.

``` r
vnodes = tibble(
  id = 1:5,
  event = c("Pumping fails", "2 of 3 pumps fail", "Pump A", "Pump B", "Pump C"),
  type = c("top", "vote", "basic", "basic", "basic"),
  k = c(NA, 2, NA, NA, NA)
)
vedges = tibble(from = c(1, 2, 2, 2), to = c(2, 3, 4, 5))
curate(vnodes, vedges) %>% concentrate()
#> [1] "Pump A*Pump B" "Pump A*Pump C" "Pump B*Pump C"
```

### Workflow (All at Once!)

Or, we can do this all in one fell swoop!

Let’s extract the minimum cutsets from our fault tree data!

``` r
# Build gates and formula once (needed for tabulate)
mygates = curate(nodes = fakenodes, edges = fakeedges)
myfunction = mygates %>%
  equate() %>%
  formulate()

# Run the full pipeline; tabulate() needs the formula for coverage stats
mytable = mygates %>%
  concentrate() %>%
  tabulate(formula = myfunction)
```

------------------------------------------------------------------------

## Large trees

Most trees are small, and tidyfault handles them with the methods
described above. A few real trees are huge: gates shared by many
parents, and billions of minimal cut sets. For those, tidyfault can
switch to a **binary decision diagram**, a compact graph that asks one
yes/no question per basic event (“did this event fail?”) and so avoids
writing out every combination.

The rule is the same in three places. Each step starts on its default
method, counts its own work as it runs (terms, splits or candidate cut
sets, never seconds, so the switch does not depend on your computer),
and moves to the large-tree method past a fixed count, with one message.
The answer does not depend on the method.

| Function | Choose with | Starts with | Moves on when | Large-tree method |
|----|----|----|----|----|
| `equate()` | `form = "auto"` | the equation written in full | the full equation would mention basic events more than 1,000,000 times | each repeated part written once, under its gate’s name |
| `quantify(prob = TRUE)` | `method = "auto"` | pivotal decomposition | the equation is in compact form, or pivotal decomposition passes 5,000 splits | binary decision diagram |
| `concentrate()` | `method = "auto"` | the bottom-up search | one gate passes 100,000 candidate cut sets | binary decision diagram |

On the 43 benchmark trees of the Aralia set, with a 60-second limit per
calculation, this finds the exact probability of 42 trees, counts the
minimal cut sets of 39 and lists them all for 32. Where SCRAM, an
open-source fault tree program, also answered, every answer agrees with
it: cut-set counts exactly, probabilities to the six digits SCRAM
prints.

### One example of each message

The example tree has one shared gate, `G3`, used by both `G1` and `G2`.
To see each message without waiting for a huge tree, we lower the limit.

``` r
shared_nodes = tibble::tribble(
  ~id, ~event, ~type,
  1, "T", "top", 2, "G0", "and", 3, "G1", "or", 4, "G2", "or", 5, "G3", "and",
  6, "A", "basic", 7, "B", "basic", 8, "C", "basic", 9, "D", "basic")
shared_edges = tibble::tribble(
  ~from, ~to,
  1, 2, 2, 3, 2, 4, 3, 5, 3, 6, 4, 5, 4, 7, 5, 8, 5, 9)
shared = curate(nodes = shared_nodes, edges = shared_edges)
scenario = tibble::tibble(A = 0.1, B = 0.2, C = 0.3, D = 0.4)
```

`equate()` writes the compact form when the full equation passes
`tidyfault.max_terms`. The result is a named character vector: the top
event first, then each repeated part once. `formulate()` reads it.

``` r
options(tidyfault.max_terms = 5)
compact = equate(shared)
#> This tree is very large: written out in full, its equation would mention basic
#> events 6 times (limit 5). equate() wrote the compact form: each repeated part
#> once, under its gate's name. Use `form = "full"` to force the full equation.
compact
#>                                 T                                G3 
#> " ( ( (G3 + A)  *  (G3 + B) ) ) "                       " (C * D) "
options(tidyfault.max_terms = NULL)
```

`quantify()` uses the diagram for a compact equation, or when pivotal
decomposition passes `tidyfault.switch_splits`.

``` r
quantify(formulate(compact), scenario, prob = TRUE)
#> The equation of this tree is in compact form (a very large tree), so the exact
#> probability was found with a binary decision diagram. The answer is the same.
#> Choose with `method`.
#> [1] 0.1376

options(tidyfault.switch_splits = 0)
quantify(formulate(equate(shared)), scenario, prob = TRUE)
#> This tree is too large for the default method (pivotal decomposition passed 0
#> splits), so the exact probability was found with a binary decision diagram. The
#> answer is the same. Choose with `method`.
#> [1] 0.1376
options(tidyfault.switch_splits = NULL)
```

`concentrate()` uses the diagram when a gate passes
`tidyfault.switch_sets` candidate cut sets. `count_cutsets()` counts the
minimal cut sets by size without listing them, which works even when
there are billions.

``` r
options(tidyfault.switch_sets = 1)
concentrate(shared)
#> This tree is too large for the default method (a gate passed 1 candidate cut
#> sets), so the minimal cut sets were found with a binary decision diagram. The
#> list is the same. Choose with `method`.
#> [1] "A*B" "C*D"
options(tidyfault.switch_sets = NULL)

count_cutsets(shared)
#> # A tibble: 1 × 2
#>   order     n
#>   <int> <dbl>
#> 1     2     2
```

### Choosing a method yourself

A method you name is used as named, never replaced, and prints no
message. Name it with the argument in the table:

``` r
equate(shared, form = "full")
#> [1] " ( ( ( (C * D)  + A)  *  ( (C * D)  + B) ) ) "
quantify(formulate(equate(shared)), scenario, prob = TRUE, method = "bdd")
#> [1] 0.1376
concentrate(shared, method = "bdd")
#> [1] "A*B" "C*D"
```

### Limits

Every limit is an option. When a limit stops a function, its message
names the option.

| Option | Default | What it does |
|----|----|----|
| `tidyfault.max_terms` | 1e6 | Above it, `equate()` writes the compact form (`"auto"`) or stops (`"full"`). |
| `tidyfault.switch_splits` | 5000 | Splits after which `quantify(method = "auto")` leaves pivotal decomposition. |
| `tidyfault.max_splits` | 2e6 | Splits after which `method = "pivotal"` stops. |
| `tidyfault.switch_sets` | 1e5 | Candidate cut sets at one gate after which `concentrate(method = "auto")` leaves the bottom-up search. |
| `tidyfault.max_sets` | 2e7 | Cut sets that `concentrate()` may hold or list; use `max_order` or `count_cutsets()` above it. |
| `tidyfault.max_nodes` | 2e7 | Rows of the decision diagram (about 0.5 GB). |
| `tidyfault.chunk_rows` | 1e5 | Rows per block in simulations. |
| `tidyfault.draw_bytes` | 256e6 | Bytes above which `quantify_sim(binomial = TRUE)` draws one event at a time. |

------------------------------------------------------------------------

## Credits and license

- **Software:** [GPL-3](https://CRAN.R-project.org/web/licenses/GPL-3) (full
  text in
  [LICENSE.md](https://github.com/timothyfraser/tidyfault/blob/main/LICENSE.md)).
  The documentation site is built with
  [pkgdown](https://pkgdown.r-lib.org/).
- **Images above:** Unsplash-hosted stock photos; see the [Unsplash
  License](https://unsplash.com/license). When redistributing or
  cropping, follow Unsplash attribution guidance.
- **Favicons:** Generated with
  [RealFaviconGenerator](https://realfavicongenerator.net/) from the
  package logo.

------------------------------------------------------------------------

## Questions?

Contact: Timothy Fraser, PhD (<tmf77@cornell.edu>)
