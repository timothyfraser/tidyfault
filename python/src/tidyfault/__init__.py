"""tidyfault for Python: a faithful port of Tim Fraser and Jingyao Tong's R
package tidyfault (GPL-3). R is the reference: function names, column names and
return shapes match R. See README.md for the R | Python table."""

from . import data
from .calculate import calculate
from .concentrate import concentrate
from .count_cutsets import count_cutsets
from .curate import curate
from .data import load_data
from .equate import equate
from .formulate import Formula, formal_args, formulate
from ._options import options
from .normal_form import TidyfaultMessage, TidyfaultSwitch
from .gates import gate, gate_and, gate_house, gate_not, gate_or, gate_top, gate_vote, gate_xor, get_gate
from .mocus import mocus, mocus_cpp, mocus_r, mocus_rcpp
from .populate import populate
from .quantify import quantify, quantify_binary, quantify_binary_fast, quantify_prob_fast
from .quantify_ci import quantify_ci
from .quantify_if import quantify_if
from .quantify_importance import quantify_importance
from .quantify_sim import quantify_sim
from .quantify_prob import quantify_prob
from .quantify_when import quantify_when
from .simulate import simulate
from .tabulate import tabulate
from .tree import GATE_TYPES, NODE_TYPES, as_edges, as_nodes, as_tree, tree_types, validate_tree

__version__ = "0.2.0"  # tracks the R package version it was ported from

__all__ = [
    # R exports ported so far (same names as R)
    "calculate", "concentrate", "count_cutsets", "curate", "equate", "formulate", "gate", "gate_and",
    "gate_or", "gate_top", "get_gate", "mocus", "mocus_cpp", "mocus_r", "mocus_rcpp",
    "populate", "quantify", "quantify_binary", "quantify_binary_fast", "quantify_prob",
    "quantify_prob_fast", "simulate", "tabulate", "quantify_ci", "quantify_if", "quantify_when", "quantify_sim",
    "quantify_importance",
    # Python-side helpers
    "Formula", "formal_args", "as_nodes", "as_edges", "validate_tree",
    "load_data", "NODE_TYPES", "GATE_TYPES", "as_tree", "tree_types", "options", "TidyfaultMessage", "TidyfaultSwitch",
    "gate_not", "gate_xor", "gate_vote", "gate_house",
]
from .illustrate import illustrate
from .plot import plot, to_png
__all__ += ["illustrate", "plot", "to_png"]
