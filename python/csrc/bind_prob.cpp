// bind_prob.cpp: the Python wrapper of the direct probability core
// (src/core/prob_direct.h), mirroring prob_direct_cpp_impl in
// src/prob_direct_impl.cpp. The gate encoding is that of tfcore::prob::read_gates.
#include <pybind11/pybind11.h>
#include <pybind11/numpy.h>

#include <cstdint>
#include <cstring>
#include <string>

#include "common.h"
#include "prob_direct.h"
#include "bindings.h"
#include "py_interrupt.h"

namespace py = pybind11;

typedef py::array_t<int32_t, py::array::c_style | py::array::forcecast> IntArray;
typedef py::array_t<double, py::array::f_style | py::array::forcecast> DblMatrix;

// Reject any encoding that read_gates could read out of bounds.
static void check_encoding(const IntArray& type, const IntArray& k, const IntArray& cs,
                    const IntArray& ce, const IntArray& kind, const IntArray& val,
                    int n_events) {
  const py::ssize_t n = type.size();
  const py::ssize_t m = kind.size();
  if (k.size() != n) throw py::value_error("k must have one entry per gate");
  if (cs.size() != n) throw py::value_error("child_start must have one entry per gate");
  if (ce.size() != n) throw py::value_error("child_end must have one entry per gate");
  if (val.size() != m) throw py::value_error("child_val must have one entry per link (same length as child_kind)");
  const int32_t* t = type.data();
  const int32_t* s = cs.data();
  const int32_t* e = ce.data();
  const int32_t* kd = kind.data();
  const int32_t* v = val.data();
  for (py::ssize_t g = 0; g < n; ++g) {
    if (t[g] < 1 || t[g] > 5)
      throw py::value_error("gate " + std::to_string(g) + ": type must be 1 to 5");
    if (s[g] < 0 || e[g] < s[g] || e[g] > m)
      throw py::value_error("gate " + std::to_string(g) + ": its links [child_start, child_end) lie outside the link arrays");
    for (int32_t j = s[g]; j < e[g]; ++j) {
      if (kd[j] == 0) {
        if (v[j] < 0 || v[j] >= g)
          throw py::value_error("link " + std::to_string(j) + ": a gate input must be an earlier gate (0 <= child_val < gate row)");
      } else if (kd[j] == 1) {
        if (v[j] < 0 || v[j] >= n_events)
          throw py::value_error("link " + std::to_string(j) + ": event index out of range (0 <= child_val < n_events)");
      } else if (kd[j] == 2) {
        if (v[j] != 0 && v[j] != 1)
          throw py::value_error("link " + std::to_string(j) + ": a constant input must be 0 or 1");
      } else {
        throw py::value_error("link " + std::to_string(j) + ": child_kind must be 0 (gate), 1 (event) or 2 (constant)");
      }
    }
  }
}


void bind_prob(py::module_& m) {
  m.def(
      "prob_direct",
      [](IntArray type, IntArray k, IntArray child_start, IntArray child_end,
         IntArray child_kind, IntArray child_val, int n_events, DblMatrix P,
         double max_splits, std::string engine, double max_nodes) -> py::dict {
        if (P.ndim() != 2) throw py::value_error("P must be a 2-D array (n_rows, n_events)");
        if (n_events < 0 || P.shape(1) != n_events)
          throw py::value_error("P must have n_events columns");
        if (engine != "split" && engine != "table")
          throw py::value_error("engine must be \"split\" or \"table\"");
        check_encoding(type, k, child_start, child_end, child_kind, child_val, n_events);

        const int n_rows = static_cast<int>(P.shape(0));
        const int n_gates = static_cast<int>(type.size());
        py::dict out;
        tfcore::prob::Result r;
        {
          tfcore::InterruptScope scope(py_check);
          tfcore::prob::Formula F(n_events);
          const int root = tfcore::prob::read_gates(
              F, type.data(), k.data(), child_start.data(), child_end.data(),
              child_kind.data(), child_val.data(), n_gates);
          if (root < 0) {
            out["status"] = "not a formula";
            return out;
          }
          r = tfcore::prob::prob_direct(F, root, n_events, P.data(), n_rows,
                                        max_splits, engine == "table", max_nodes);
        }
        out["status"] = std::string(tfcore::status_text(r.status));
        if (r.status == tfcore::TOO_MANY_SPLITS) {
          out["splits"] = r.splits;
          return out;
        }
        if (r.status == tfcore::TOO_MANY_NODES) {
          out["nodes"] = r.nodes;
          return out;
        }
        py::array_t<double> prob(n_rows);
        if (n_rows > 0 && r.prob.size() >= static_cast<size_t>(n_rows))
          std::memcpy(prob.mutable_data(), r.prob.data(), sizeof(double) * n_rows);
        out["prob"] = prob;
        out["splits"] = r.splits;
        out["nodes"] = r.nodes;
        return out;
      },
      py::arg("type"), py::arg("k"), py::arg("child_start"), py::arg("child_end"),
      py::arg("child_kind"), py::arg("child_val"), py::arg("n_events"), py::arg("P"),
      py::arg("max_splits"), py::arg("engine"), py::arg("max_nodes"),
      "Internal: probability of a gate encoding for each row of P (split or table engine).");
}
