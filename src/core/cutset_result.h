// What the cut-set engines hand back: a status and, when it is OK, the sets.
#ifndef TIDYFAULT_CORE_CUTSET_RESULT_H
#define TIDYFAULT_CORE_CUTSET_RESULT_H

#include <vector>
#include "common.h"
#include "bitset.h"

namespace tfcore {

struct CutsetResult {
  Status status;
  int gate;       // bottom-up TOO_MANY_SETS: the gate row that passed the limit
  double limit;   // bottom-up: max_sets as used
  double total;   // diagram TOO_MANY_SETS: the number of sets within max_order
  std::vector<int> sizes;
  std::vector<double> n;  // diagram, count_only
  Listing listing;        // OK and not count_only: the sets
  CutsetResult() : status(OK), gate(-1), limit(0), total(0) {}
};

}  // namespace tfcore
#endif
