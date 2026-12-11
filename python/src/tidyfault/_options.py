"""Module-level limits, the Python names of R's tidyfault.* options."""

options = {
    "max_terms": 1e6,       # basic-event mentions in a written-out equation
    "max_sets": 2e7,
    "switch_splits": 5000,  # splits after which "auto" leaves pivotal decomposition
    "switch_sets": 1e5,     # candidate cut sets at one gate after which "auto" leaves bottom-up
    "max_nodes": 2e7,       # rows of the decision table
    "max_splits": 2_000_000,  # splits of the pivotal method before it gives up
    "chunk_rows": 1e5,      # rows (cells x draws) evaluated at once in a simulation
    "draw_bytes": 256e6,    # bytes of random numbers made at once in a simulation
}
