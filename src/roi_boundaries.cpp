#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <map>
#include <set>
#include <unordered_map>
#include <utility>
#include <vector>

using namespace Rcpp;

namespace {

// Splits an undirected graph into trails that use every edge exactly once:
// simple cycles (each vertex once) and open chains. Open chains arise where
// the boundary edges of an ROI dead-end: at the rim of an open mesh, and at
// one-vertex-wide spurs, which have no edges leading back.
class TrailTracer {
 public:
  TrailTracer(const NumericMatrix& vertices,
              const std::set<std::pair<int, int>>& edges)
      : vertices_(vertices) {
    for (const auto& e : edges) {
      adj_[e.first].push_back(e.second);
      adj_[e.second].push_back(e.first);
    }
    for (auto& a : adj_) std::sort(a.second.begin(), a.second.end());
  }

  void trace() {
    // Trails can only end at odd-degree vertices. Dead ends go first so a spur
    // is one chain, then other odd vertices, then the remaining closed loops.
    trace_from([](std::size_t degree) { return degree == 1; });
    trace_from([](std::size_t degree) { return degree % 2 == 1; });
    trace_from([](std::size_t degree) { return degree > 0; });
  }

  std::vector<std::vector<int>> loops;   // closing vertex not repeated
  std::vector<std::vector<int>> chains;

 private:
  template <typename Eligible>
  void trace_from(Eligible eligible) {
    for (auto& a : adj_) {
      while (eligible(a.second.size())) walk(a.first);
    }
  }

  void walk(int start) {
    std::vector<int> path(1, start);
    std::map<int, std::size_t> position;
    position[start] = 0;
    while (true) {
      const int cur = path.back();
      std::vector<int>& nbrs = adj_[cur];
      if (nbrs.empty()) break;
      const int next =
          path.size() < 2 ? nbrs.front() : straightest(path[path.size() - 2], cur);
      erase(nbrs, next);
      erase(adj_[next], cur);

      const auto seen = position.find(next);
      if (seen == position.end()) {
        position[next] = path.size();
        path.push_back(next);
        continue;
      }
      // The walk met itself: cut the cycle off and carry on from its root.
      const std::size_t root = seen->second;
      loops.emplace_back(path.begin() + root, path.end());
      for (std::size_t k = root + 1; k < path.size(); ++k) {
        position.erase(path[k]);
      }
      path.resize(root + 1);
    }
    if (path.size() > 1) chains.push_back(path);
  }

  static void erase(std::vector<int>& values, int value) {
    values.erase(std::find(values.begin(), values.end(), value));
  }

  // Unused neighbour of `cur` that turns least from the direction prev -> cur.
  int straightest(int prev, int cur) {
    const std::vector<int>& nbrs = adj_[cur];
    int best = nbrs.front();
    double best_dot = -2.0;
    for (int nbr : nbrs) {
      double dot = 0.0, in = 0.0, out = 0.0;
      for (int a = 0; a < 3; ++a) {
        const double x = vertices_(cur, a) - vertices_(prev, a);
        const double y = vertices_(nbr, a) - vertices_(cur, a);
        dot += x * y;
        in += x * x;
        out += y * y;
      }
      const double scale = std::sqrt(in) * std::sqrt(out);
      dot = scale > 0.0 ? dot / scale : -1.0;
      if (dot > best_dot) {
        best_dot = dot;
        best = nbr;
      }
    }
    return best;
  }

  const NumericMatrix& vertices_;
  std::map<int, std::vector<int>> adj_;
};

}  // namespace

// [[Rcpp::export]]
List roi_boundary_loops_cpp(const NumericMatrix& vertices,
                            const IntegerMatrix& faces,
                            const IntegerVector& vertex_id) {

  const int nV = vertices.nrow();
  const int nF = faces.nrow();
  if (vertices.ncol() != 3 || faces.ncol() != 3 || vertex_id.size() != nV) {
    stop("vertices, faces and vertex_id have inconsistent dimensions");
  }

  List empty = List::create(
    _["boundary"]        = List::create(),
    _["boundary_roi_id"] = IntegerVector(),
    _["roi_components"]  = IntegerVector(),
    _["boundary_verts"]  = List::create(),
    _["closed"]          = LogicalVector(),
    _["roi_ids"]         = IntegerVector()
  );

  if (nV == 0 || nF == 0) return empty;

  // ---------------------------------------------------------------
  // Step 1: collect boundary edges, grouped by ROI.
  //
  // A face is "mixed" when its three vertices don't all share the
  // same ROI label.  For each edge of a mixed face whose two
  // endpoints belong to the *same* ROI, that edge is a boundary
  // segment for that ROI.  We collect canonical (v1 < v2) pairs
  // into per-ROI sets so duplicates are automatically removed.
  // ---------------------------------------------------------------
  std::map<int, std::set<std::pair<int,int>>> roi_edges;

  for (int f = 0; f < nF; ++f) {
    int a = faces(f, 0) - 1;
    int b = faces(f, 1) - 1;
    int c = faces(f, 2) - 1;
    if (a < 0 || b < 0 || c < 0 || a >= nV || b >= nV || c >= nV) continue;

    int ra = vertex_id[a], rb = vertex_id[b], rc = vertex_id[c];
    if (ra == rb && rb == rc) continue; // interior face – skip

    int ev[3][2] = {{a, b}, {b, c}, {c, a}};
    int er[3][2] = {{ra, rb}, {rb, rc}, {rc, ra}};
    for (int e = 0; e < 3; ++e) {
      if (er[e][0] == er[e][1]) { // both endpoints in the same ROI
        int v1 = ev[e][0], v2 = ev[e][1];
        if (v1 > v2) std::swap(v1, v2);
        roi_edges[er[e][0]].insert({v1, v2});
      }
    }
  }

  // ---------------------------------------------------------------
  // Step 2: sorted unique ROI ids for the roi_components output.
  // ---------------------------------------------------------------
  std::vector<int> all_rois;
  {
    std::set<int> s(vertex_id.begin(), vertex_id.end());
    all_rois.assign(s.begin(), s.end());
  }
  const int nRoi = static_cast<int>(all_rois.size());
  std::unordered_map<int,int> roi_idx_map;
  roi_idx_map.reserve(nRoi * 2);
  for (int i = 0; i < nRoi; ++i) roi_idx_map[all_rois[i]] = i;
  std::vector<int> roi_components(nRoi, 0);

  // ---------------------------------------------------------------
  // Step 3: trace each ROI's boundary edges, closed loops before chains.
  // ---------------------------------------------------------------
  std::vector<NumericMatrix> out_boundary;
  std::vector<IntegerVector> out_verts;
  std::vector<int> out_roi;
  std::vector<int> out_closed;

  auto emit = [&](const std::vector<int>& path, bool closed, int roi) {
    const int K = static_cast<int>(path.size());
    const int L = closed ? K + 1 : K;  // closed loops repeat their first vertex
    NumericMatrix coords(L, 3);
    IntegerVector ids(L);
    for (int k = 0; k < L; ++k) {
      const int v = path[k % K];
      ids[k] = v + 1;
      for (int a = 0; a < 3; ++a) coords(k, a) = vertices(v, a);
    }
    out_boundary.push_back(coords);
    out_verts.push_back(ids);
    out_roi.push_back(roi);
    out_closed.push_back(closed);
  };

  for (const auto& kv : roi_edges) {
    Rcpp::checkUserInterrupt();
    TrailTracer tracer(vertices, kv.second);
    tracer.trace();
    for (const auto& path : tracer.loops) emit(path, true, kv.first);
    for (const auto& path : tracer.chains) emit(path, false, kv.first);
    roi_components[roi_idx_map[kv.first]] =
        static_cast<int>(tracer.loops.size() + tracer.chains.size());
  }

  IntegerVector roi_comp_R(nRoi);
  for (int i = 0; i < nRoi; ++i) roi_comp_R[i] = roi_components[i];

  return List::create(
    _["boundary"]        = wrap(out_boundary),
    _["boundary_roi_id"] = wrap(out_roi),
    _["roi_components"]  = roi_comp_R,
    _["boundary_verts"]  = wrap(out_verts),
    _["closed"]          = LogicalVector(out_closed.begin(), out_closed.end()),
    _["roi_ids"]         = wrap(all_rois)
  );
}
