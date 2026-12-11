// Python's interrupt hook for the core, which calls it every few thousand
// steps. It first lets other Python threads run for a moment (a timer that
// calls _thread.interrupt_main() needs the GIL to do so), then raises a
// pending signal, such as Ctrl+C, as the exception its handler sets
// (KeyboardInterrupt). Each binding opens tfcore::InterruptScope(py_check)
// for the length of one call.
#ifndef TIDYFAULT_PY_INTERRUPT_H
#define TIDYFAULT_PY_INTERRUPT_H

#include <pybind11/pybind11.h>
#include "common.h"

inline void py_check() {
  { pybind11::gil_scoped_release let_others_run; }
  if (PyErr_CheckSignals() != 0) throw pybind11::error_already_set();
}

#endif
