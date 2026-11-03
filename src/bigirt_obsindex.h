// Person -> response-row index, as compressed sparse rows.
//
// Every kernel groups the responses by person. It used to do so with a
// std::vector<std::vector<int>> built on every call: one heap allocation per
// person and a push_back per response, serially, before the parallel loop,
// and twice per objective evaluation. A counting sort does the same in two
// passes and two allocations, and the rows of person s are then the span
// order[start[s] .. start[s + 1]).
//
// Even the counting sort is two serial passes over every response: 15.6 ms
// at four million of them, twice per evaluation, which at 16 threads was a
// third of the evaluation. The row context builds the same index once per
// fit (person_row_order, person_row_start: R's stable order() and a cumsum
// of the counts, so the same rows in the same order), and a kernel handed it
// borrows it instead (bigirt_obs_index below).
#ifndef BIGIRT_OBSINDEX_H
#define BIGIRT_OBSINDEX_H

#include <vector>
#include <cstddef>

struct BigIRTObsSpan {
  const int* p = nullptr;
  std::size_t n = 0;
  inline std::size_t size() const { return n; }
  inline bool empty() const { return n == 0; }
  inline const int& operator[](const std::size_t i) const { return p[i]; }
  inline const int* begin() const { return p; }
  inline const int* end() const { return p + n; }
};

struct BigIRTObsIndex {
  // Owned storage when built here; the views below point at it, or at
  // arrays the caller keeps alive for the index's lifetime.
  std::vector<int> order, start;
  const int* order_p = nullptr;
  const int* start_p = nullptr;
  std::size_t n_subj = 0;
  // `id` is 1-based person per response. Returns false if an id is out of
  // 1..N, leaving the index empty.
  template <typename IdVec>
  bool build(const IdVec& id, const int Nobs, const int N) {
    start.assign(static_cast<std::size_t>(N) + 1, 0);
    for (int o = 0; o < Nobs; ++o) {
      const int s = id[o] - 1;
      if (s < 0 || s >= N) { start.clear(); order.clear(); return false; }
      ++start[static_cast<std::size_t>(s) + 1];
    }
    for (int s = 0; s < N; ++s) start[static_cast<std::size_t>(s) + 1] += start[static_cast<std::size_t>(s)];
    order.assign(static_cast<std::size_t>(Nobs), 0);
    std::vector<int> fill(start.begin(), start.end() - 1);
    for (int o = 0; o < Nobs; ++o) order[static_cast<std::size_t>(fill[static_cast<std::size_t>(id[o] - 1)]++)] = o;
    order_p = order.data(); start_p = start.data(); n_subj = static_cast<std::size_t>(N);
    return true;
  }
  // Borrow an index built elsewhere: `ord` (length Nobs, 0-based rows) and
  // `st` (length N + 1). Checked in O(N), not O(Nobs): the offsets must run
  // from 0 to Nobs without decreasing, and each person's first row must
  // carry that person's id -- which an index built for other rows, or for
  // the same rows in another order, fails almost surely. Returns false on a
  // mismatch, leaving the index empty.
  template <typename IdVec>
  bool borrow(const IdVec& id, const int Nobs, const int N,
              const int* ord, const std::size_t n_ord, const int* st, const std::size_t n_st) {
    if (n_ord != static_cast<std::size_t>(Nobs) || n_st != static_cast<std::size_t>(N) + 1) return false;
    if (st[0] != 0 || st[N] != Nobs) return false;
    for (int s = 0; s < N; ++s) {
      if (st[s + 1] < st[s]) return false;
      if (st[s + 1] > st[s]) {
        const int o = ord[st[s]];
        if (o < 0 || o >= Nobs || id[o] != s + 1) return false;
      }
    }
    order_p = ord; start_p = st; n_subj = static_cast<std::size_t>(N);
    return true;
  }
  inline std::size_t size() const { return n_subj; }
  inline BigIRTObsSpan operator[](const std::size_t s) const {
    BigIRTObsSpan sp;
    sp.p = order_p + start_p[s];
    sp.n = static_cast<std::size_t>(start_p[s + 1] - start_p[s]);
    return sp;
  }
};

#endif
