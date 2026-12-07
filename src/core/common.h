// common.h: what every core header shares. No R or Python include; C++11.
#ifndef TIDYFAULT_CORE_COMMON_H
#define TIDYFAULT_CORE_COMMON_H
#define TFCORE_VERSION "1"
namespace tfcore {
// Interrupts. Each wrapper sets the hook for the length of one call. The hook
// returns, or throws its language's interrupt; the core never catches that.
typedef void (*InterruptHook)();
inline InterruptHook& interrupt_hook() { static InterruptHook h = 0; return h; }
inline void check_interrupt() { InterruptHook h = interrupt_hook(); if (h) h(); }
struct InterruptScope {
  InterruptHook saved;
  explicit InterruptScope(InterruptHook h) : saved(interrupt_hook()) { interrupt_hook() = h; }
  ~InterruptScope() { interrupt_hook() = saved; }
};
// Limits leave the core as statuses, never as exceptions.
enum Status { OK = 0, TOO_MANY_SETS, TOO_MANY_NODES, TOO_MANY_SPLITS, NOT_A_FORMULA };
inline const char* status_text(Status s) {
  return s == OK ? "ok" : s == TOO_MANY_SETS ? "too many sets" : s == TOO_MANY_NODES ? "too many nodes"
       : s == TOO_MANY_SPLITS ? "too many splits" : "not a formula";
}
// The gate table of R's cutset_arrays() (R/cutsets_bottomup.R:28-32), 0-based.
struct GateTable {
  const int* gate_type; int n_gates;                 // 1 OR, 0 AND
  const int* child_flat; const int* child_is_gate;   // one entry per link
  const int* child_start; const int* child_end;      // per gate: links [start, end)
  const int* order; int n_order;                     // gates children first; the last is under the top event
  int n_events;                                      // events numbered in the order their names sort
};
}  // namespace tfcore
#endif
