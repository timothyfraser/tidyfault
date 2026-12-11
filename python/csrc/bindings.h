// The parts of the tidyfault._core module, one function per source file.
#ifndef TIDYFAULT_PY_BINDINGS_H
#define TIDYFAULT_PY_BINDINGS_H

#include <pybind11/pybind11.h>

void bind_cutsets(pybind11::module_& m);  // bind_cutsets.cpp
void bind_prob(pybind11::module_& m);     // bind_prob.cpp

#endif
