#include <pybind11/pybind11.h>
#include "common.h"
#include "bindings.h"
PYBIND11_MODULE(_core, m) {
  m.doc() = "tidyfault's compiled engines: the C++ core shared with the R package.";
  m.attr("CORE_VERSION") = TFCORE_VERSION;
  bind_cutsets(m);
  bind_prob(m);
}
