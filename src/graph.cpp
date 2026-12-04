// Constraint graph operations for depth sorting
//
// Nodes are primitives (0-based); a directed edge from -> to means `from` is
// behind `to` and must be drawn first. Edges carry a strength (the magnitude
// of the depth difference behind the constraint) and a locked flag (set for
// constraints decided exactly from 3D geometry).

#include <cpp11.hpp>
#include <vector>
#include <queue>
#include <algorithm>
#include <functional>
#include <tuple>
#include <cmath>

using namespace cpp11;

namespace {

struct Graph {
      int n;
      std::vector<std::vector<int>> out;   // edge ids leaving each node
      std::vector<int> from, to;
      std::vector<bool> alive;
};

Graph make_graph(int n, const integers& from, const integers& to) {
      Graph g;
      g.n = n;
      g.out.assign(n, {});
      R_xlen_t m = from.size();
      g.from.resize(m); g.to.resize(m); g.alive.assign(m, true);
      for (R_xlen_t e = 0; e < m; e++) {
            g.from[e] = from[e];
            g.to[e] = to[e];
            g.out[from[e]].push_back(e);
      }
      return g;
}

// Tarjan's strongly connected components (iterative), over the given nodes
// only, which must all be marked in `active`, following live edges between
// active nodes. Scratch arrays are sized to the whole graph and reset for the
// given nodes only, so a run costs time in proportion to the nodes and edges
// it covers. Component ids are numbered from 0 within each run.
struct SCC {
      std::vector<int> index, low, comp;
      std::vector<char> on_stack;
      std::vector<int> stack;
      std::vector<std::pair<int, size_t>> call;   // (node, next edge position)

      explicit SCC(int n) : index(n, -1), low(n, 0), comp(n, -1), on_stack(n, 0) {}

      void run(const Graph& g, const std::vector<int>& nodes, const std::vector<char>& active) {
            for (int v : nodes) { index[v] = -1; comp[v] = -1; }
            int counter = 0, ncomp = 0;
            for (int s : nodes) {
                  if (index[s] >= 0) continue;
                  call.push_back({s, 0});
                  index[s] = low[s] = counter++;
                  stack.push_back(s); on_stack[s] = 1;
                  while (!call.empty()) {
                        int u = call.back().first;
                        size_t& pos = call.back().second;
                        if (pos < g.out[u].size()) {
                              int e = g.out[u][pos++];
                              if (!g.alive[e]) continue;
                              int v = g.to[e];
                              if (!active[v]) continue;
                              if (index[v] < 0) {
                                    index[v] = low[v] = counter++;
                                    stack.push_back(v); on_stack[v] = 1;
                                    call.push_back({v, 0});
                              } else if (on_stack[v]) {
                                    low[u] = std::min(low[u], index[v]);
                              }
                        } else {
                              call.pop_back();
                              if (!call.empty()) {
                                    int parent = call.back().first;
                                    low[parent] = std::min(low[parent], low[u]);
                              }
                              if (low[u] == index[u]) {
                                    int w;
                                    do {
                                          w = stack.back(); stack.pop_back();
                                          on_stack[w] = 0;
                                          comp[w] = ncomp;
                                    } while (w != u);
                                    ncomp++;
                              }
                        }
                  }
            }
      }
};

std::vector<int> iota_nodes(int n) {
      std::vector<int> v(n);
      for (int i = 0; i < n; i++) v[i] = i;
      return v;
}

// Removal key: unlocked before locked, then weaker before stronger, then
// smallest `to`, then smallest `from`, then smallest edge id
struct EdgeKey {
      const Graph& g;
      const std::vector<char>& locked;
      const std::vector<double>& strength;
      std::tuple<char, double, int, int, int> operator()(int e) const {
            return std::make_tuple(locked[e], strength[e], g.to[e], g.from[e], e);
      }
};

// Cycle breaking by repeated search: within each cyclic component, finds the
// weakest on-cycle edge by scanning, removes it, and recomputes components.
// Used when strengths include NaN, which the sorted version can't order.
void break_cycles_scan(Graph& g, const EdgeKey& key) {
      int n = g.n;
      SCC s(n);
      std::vector<char> active(n, 1);
      std::vector<int> all = iota_nodes(n);
      s.run(g, all, active);
      std::fill(active.begin(), active.end(), 0);

      std::vector<std::vector<int>> work;
      {
            std::vector<std::vector<int>> members(n);
            for (int i = 0; i < n; i++) members[s.comp[i]].push_back(i);
            for (auto& mb : members) if (mb.size() > 1) work.push_back(mb);
      }

      while (!work.empty()) {
            std::vector<int> nodes = std::move(work.back());
            work.pop_back();
            for (int v : nodes) active[v] = 1;
            s.run(g, nodes, active);

            std::vector<std::vector<int>> by;
            {
                  std::vector<int> slot;
                  for (int v : nodes) {
                        int cid = s.comp[v];
                        if (cid >= (int) slot.size()) slot.resize(cid + 1, -1);
                        if (slot[cid] < 0) { slot[cid] = by.size(); by.push_back({}); }
                        by[slot[cid]].push_back(v);
                  }
            }
            for (int v : nodes) active[v] = 0;
            std::vector<std::vector<int>> parts;
            for (auto& b : by) if (b.size() > 1) parts.push_back(std::move(b));
            if (parts.empty()) continue;
            if (parts.size() > 1) {
                  for (auto& p : parts) work.push_back(std::move(p));
                  continue;
            }

            // One cyclic component: remove its weakest on-cycle edge. NaN
            // strengths compare as ties here, as they always have.
            std::vector<int>& mem = parts[0];
            for (int v : mem) active[v] = 1;
            int best = -1;
            for (int v : mem) {
                  for (int e : g.out[v]) {
                        if (!g.alive[e]) continue;
                        int w = g.to[e];
                        if (!active[w] || s.comp[w] != s.comp[v]) continue;
                        if (best < 0) { best = e; continue; }
                        auto ke = key(e), kb = key(best);
                        if (std::make_tuple(std::get<0>(ke), std::get<1>(ke), std::get<2>(ke), std::get<3>(ke)) <
                            std::make_tuple(std::get<0>(kb), std::get<1>(kb), std::get<2>(kb), std::get<3>(kb))) best = e;
                  }
            }
            for (int v : mem) active[v] = 0;
            if (best < 0) continue;
            g.alive[best] = false;
            work.push_back(std::move(mem));
      }
}

} // namespace


[[cpp11::register]]
integers scc_cpp(int n, integers from, integers to) {
      Graph g = make_graph(n, from, to);
      std::vector<char> active(n, 1);
      SCC s(n);
      s.run(g, iota_nodes(n), active);
      writable::integers out(n);
      for (int i = 0; i < n; i++) out[i] = s.comp[i] + 1;
      return out;
}

// Removes constraints until the graph is acyclic. Only edges joining two
// members of the same strongly connected component lie on a cycle and are
// candidates. Within a component, unlocked edges go before locked ones, then
// weaker before stronger; ties go to the edge with the smallest `to`, then
// smallest `from` (the order R's column-major `which()` gave). After each
// removal, components are recomputed and the weakest remaining on-cycle edge
// goes next. Returns a logical vector of edges kept.
//
// Components are independent, so each is processed on its own. A component's
// on-cycle edges are sorted once. While it stays strongly connected, every
// live edge in it is on a cycle, so the next to go is next in sorted order.
// Removing u -> v leaves it strongly connected exactly when u still reaches v;
// otherwise it is split, and each piece keeps the rest of the sorted edges
// joining its own members (removing edges never merges components, so edges
// passed over never become candidates again).
[[cpp11::register]]
logicals break_cycles_cpp(int n, integers from, integers to, doubles strength, logicals locked) {
      Graph g = make_graph(n, from, to);
      R_xlen_t m = from.size();
      std::vector<double> str(strength.begin(), strength.end());
      std::vector<char> lck(m);
      for (R_xlen_t e = 0; e < m; e++) lck[e] = locked[e] == TRUE;
      EdgeKey key{g, lck, str};

      bool has_nan = std::any_of(str.begin(), str.end(), [](double x) { return std::isnan(x); });
      if (has_nan) {
            break_cycles_scan(g, key);
      } else {
            // A strongly connected node set with its live internal edges,
            // weakest first
            struct Item { std::vector<int> nodes, edges; };
            std::vector<Item> work;
            SCC s(n);
            std::vector<char> active(n, 0);
            std::vector<int> slot(n, -1);

            // Splits `nodes` into components, handing each nontrivial one the
            // edges from `edges[pos]` on that join two of its members
            auto split = [&](const std::vector<int>& nodes, const std::vector<int>& edges, size_t pos) {
                  for (int v : nodes) active[v] = 1;
                  s.run(g, nodes, active);
                  for (int v : nodes) active[v] = 0;
                  std::vector<Item> by;
                  std::vector<int> used;
                  for (int v : nodes) {
                        int cid = s.comp[v];
                        if (slot[cid] < 0) { slot[cid] = by.size(); used.push_back(cid); by.push_back({}); }
                        by[slot[cid]].nodes.push_back(v);
                  }
                  for (size_t i = pos; i < edges.size(); i++) {
                        int e = edges[i];
                        if (!g.alive[e]) continue;
                        int a = s.comp[g.from[e]];
                        if (a != s.comp[g.to[e]]) continue;
                        Item& it = by[slot[a]];
                        if (it.nodes.size() > 1) it.edges.push_back(e);
                  }
                  for (int cid : used) slot[cid] = -1;
                  for (auto& it : by) if (it.nodes.size() > 1) work.push_back(std::move(it));
            };

            std::vector<int> all = iota_nodes(n);
            for (int v : all) active[v] = 1;
            s.run(g, all, active);
            for (int v : all) active[v] = 0;
            std::vector<int> size(n, 0);
            for (int v : all) size[s.comp[v]]++;
            std::vector<int> cand;
            for (R_xlen_t e = 0; e < m; e++) {
                  int a = s.comp[g.from[e]];
                  if (a == s.comp[g.to[e]] && size[a] > 1) cand.push_back(e);
            }
            if (!cand.empty()) {
                  std::sort(cand.begin(), cand.end(), [&](int a, int b) { return key(a) < key(b); });
                  split(all, cand, 0);
            }

            std::vector<int> mark(n, -1);
            int stamp = 0;
            std::vector<int> queue;
            while (!work.empty()) {
                  Item item = std::move(work.back());
                  work.pop_back();
                  for (int v : item.nodes) active[v] = 1;
                  size_t i = 0;
                  bool connected = true;
                  for (; i < item.edges.size(); i++) {
                        int e = item.edges[i];
                        g.alive[e] = false;
                        int u = g.from[e], target = g.to[e];
                        bool reached = u == target;
                        stamp++;
                        queue.clear(); queue.push_back(u); mark[u] = stamp;
                        for (size_t h = 0; h < queue.size() && !reached; h++) {
                              for (int f : g.out[queue[h]]) {
                                    if (!g.alive[f]) continue;
                                    int w = g.to[f];
                                    if (!active[w] || mark[w] == stamp) continue;
                                    if (w == target) { reached = true; break; }
                                    mark[w] = stamp; queue.push_back(w);
                              }
                        }
                        if (!reached) { connected = false; break; }
                  }
                  for (int v : item.nodes) active[v] = 0;
                  if (!connected) split(item.nodes, item.edges, i + 1);
            }
      }

      writable::logicals keep(m);
      for (R_xlen_t e = 0; e < m; e++) keep[e] = g.alive[e] ? TRUE : FALSE;
      return keep;
}

// Topological order (0-based), drawing the farthest available node first.
// Ties in depth go to the node that became available first, and nodes
// becoming available at the same step enter in increasing index order (as
// the stable re-sorting of the R implementation). Nodes left over by a cycle
// are appended in index order, with `complete` set to FALSE.
[[cpp11::register]]
list topological_sort_cpp(int n, integers from, integers to, doubles depth) {
      std::vector<std::vector<int>> out(n);
      std::vector<int> indeg(n, 0);
      for (R_xlen_t e = 0; e < from.size(); e++) {
            out[from[e]].push_back(to[e]);
            indeg[to[e]]++;
      }
      for (auto& o : out) std::sort(o.begin(), o.end());

      // Min-heap on (-depth, insertion sequence)
      typedef std::tuple<double, long, int> Item;
      std::priority_queue<Item, std::vector<Item>, std::greater<Item>> heap;
      long seq = 0;
      for (int i = 0; i < n; i++) if (indeg[i] == 0) heap.emplace(-depth[i], seq++, i);

      writable::integers order;
      std::vector<char> done(n, 0);
      while (!heap.empty()) {
            int u = std::get<2>(heap.top());
            heap.pop();
            order.push_back(u);
            done[u] = 1;
            for (int v : out[u]) {
                  if (--indeg[v] == 0) heap.emplace(-depth[v], seq++, v);
            }
      }
      bool complete = order.size() == n;
      for (int i = 0; i < n; i++) if (!done[i]) order.push_back(i);
      return writable::list({"order"_nm = order, "complete"_nm = complete});
}
