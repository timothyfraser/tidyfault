// Python bindings for the two cut-set engines in src/core: the bottom-up one
// (cutsets_bottomup.h) and the decision-diagram one (cutsets_dd.h). They read
// the gate table as integer arrays and hand back what the R wrappers
// (src/cutsets_bottomup_impl.cpp, src/cutsets_dd_impl.cpp) hand back.
#include <pybind11/pybind11.h>
#include <pybind11/numpy.h>
#include <pybind11/stl.h>

#include <cstdint>
#include <string>
#include <vector>

#include "common.h"
#include "cutsets_bottomup.h"
#include "cutsets_dd.h"
#include "bindings.h"
#include "py_interrupt.h"

namespace py = pybind11;

typedef py::array_t<int32_t, py::array::c_style | py::array::forcecast> int_array;

// Checks the lengths and the order entries, then points a GateTable at the
// arrays' data. The caller keeps the arrays alive while the table is used.
// Links in child_flat are not bounds-checked: callers pass -1 for the links
// of gates that cannot be reached, and only reachable gates are read.
static tfcore::GateTable make_table(const int_array& gate_type,
                                    const int_array& child_flat,
                                    const int_array& child_start,
                                    const int_array& child_end,
                                    const int_array& child_is_gate,
                                    const int_array& order, int n_events) {
  const py::ssize_t n_gates = gate_type.size();
  if (child_start.size() != n_gates) {
    throw py::value_error("child_start must have the length of gate_type");
  }
  if (child_end.size() != n_gates) {
    throw py::value_error("child_end must have the length of gate_type");
  }
  if (child_is_gate.size() != child_flat.size()) {
    throw py::value_error("child_is_gate must have the length of child_flat");
  }
  if (order.size() == 0) {
    throw py::value_error("order must not be empty");
  }
  const int32_t* o = order.data();
  for (py::ssize_t i = 0; i < order.size(); i++) {
    if (o[i] < 0 || o[i] >= n_gates) {
      throw py::value_error("order has an entry outside [0, len(gate_type))");
    }
  }

  tfcore::GateTable t;
  t.gate_type = gate_type.data();
  t.n_gates = (int)n_gates;
  t.child_flat = child_flat.data();
  t.child_is_gate = child_is_gate.data();
  t.child_start = child_start.data();
  t.child_end = child_end.data();
  t.order = order.data();
  t.n_order = (int)order.size();
  t.n_events = n_events;
  return t;
}

// The sets as strings such as "A*B", in the listing's order; events are
// numbered in the order of `names`.
static py::list listing_to_list(const Listing& L,
                                const std::vector<std::string>& names) {
  const int n_events = (int)names.size();
  std::vector<int> rank(n_events);
  for (int e = 0; e < n_events; e++) rank[e] = e;
  py::list out(L.ord.size());
  paste(L, rank, names, [&](size_t q, const std::string& s) {
    out[q] = py::str(s);
  });
  return out;
}

void bind_cutsets(py::module_& m) {
  m.def(
      "cutsets_bottomup",
      [](const int_array& gate_type, const int_array& child_flat,
         const int_array& child_start, const int_array& child_end,
         const int_array& child_is_gate, const int_array& order,
         const std::vector<std::string>& names,
         const std::vector<std::string>& gate_names, int max_order,
         double max_sets) -> py::object {
        const tfcore::GateTable t =
            make_table(gate_type, child_flat, child_start, child_end,
                       child_is_gate, order, (int)names.size());
        tfcore::InterruptScope scope(py_check);
        const tfcore::CutsetResult res =
            tfcore::cutsets_bottomup(t, max_order, max_sets);
        if (res.status == tfcore::TOO_MANY_SETS) {
          py::dict d;
          d["status"] = tfcore::status_text(res.status);
          d["gate"] = gate_names.at((size_t)res.gate);
          d["limit"] = res.limit;
          return d;
        }
        return listing_to_list(res.listing, names);
      },
      "Internal: minimal cut sets by the bottom-up engine.",
      py::arg("gate_type"), py::arg("child_flat"), py::arg("child_start"),
      py::arg("child_end"), py::arg("child_is_gate"), py::arg("order"),
      py::arg("names"), py::arg("gate_names"), py::arg("max_order"),
      py::arg("max_sets"));

  m.def(
      "cutsets_dd",
      [](const int_array& gate_type, const int_array& child_flat,
         const int_array& child_start, const int_array& child_end,
         const int_array& child_is_gate, const int_array& order,
         const std::vector<std::string>& names, int max_order, double max_sets,
         double max_nodes, bool count_only) -> py::object {
        const tfcore::GateTable t =
            make_table(gate_type, child_flat, child_start, child_end,
                       child_is_gate, order, (int)names.size());
        tfcore::InterruptScope scope(py_check);
        const tfcore::CutsetResult res =
            tfcore::cutsets_dd(t, max_order, max_sets, max_nodes, count_only);
        if (res.status == tfcore::TOO_MANY_NODES) {
          py::dict d;
          d["status"] = tfcore::status_text(res.status);
          return d;
        }
        if (res.status == tfcore::TOO_MANY_SETS) {
          py::dict d;
          d["status"] = tfcore::status_text(res.status);
          d["total"] = res.total;
          return d;
        }
        if (count_only) {
          py::dict d;
          d["order"] = py::array_t<int32_t>(res.sizes.size(), res.sizes.data());
          d["n"] = py::array_t<double>(res.n.size(), res.n.data());
          return d;
        }
        return listing_to_list(res.listing, names);
      },
      "Internal: minimal cut sets by the decision-diagram engine.",
      py::arg("gate_type"), py::arg("child_flat"), py::arg("child_start"),
      py::arg("child_end"), py::arg("child_is_gate"), py::arg("order"),
      py::arg("names"), py::arg("max_order"), py::arg("max_sets"),
      py::arg("max_nodes"), py::arg("count_only"));
}
