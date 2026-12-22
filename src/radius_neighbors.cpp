#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <functional>
#include <limits>
#include <queue>
#include <utility>
#include <vector>

using namespace Rcpp;

namespace {

// Calls R's interrupt handler once per `kInterval` units of work.
class InterruptTicker {
 public:
  void tick() {
    if (++count_ >= kInterval) {
      count_ = 0;
      Rcpp::checkUserInterrupt();
    }
  }

 private:
  static constexpr int kInterval = 1 << 18;
  int count_ = 0;
};

// Radius-limited Dijkstra on an undirected weighted graph. Work per source is
// proportional to the vertices reached, not to the size of the graph.
class RadiusDijkstra {
 public:
  // from/to are 1-based endpoint indices.
  RadiusDijkstra(int n, const IntegerVector& from, const IntegerVector& to,
                 const NumericVector& weights)
      : start_(static_cast<std::size_t>(n) + 1, 0),
        dist_(n, std::numeric_limits<double>::infinity()) {
    const R_xlen_t m = from.size();
    if (to.size() != m || weights.size() != m) {
      stop("edge endpoints and weights must have the same length");
    }
    for (R_xlen_t e = 0; e < m; ++e) {
      if (from[e] == NA_INTEGER || to[e] == NA_INTEGER || from[e] < 1 ||
          to[e] < 1 || from[e] > n || to[e] > n) {
        stop("edge endpoint out of range");
      }
      if (ISNAN(weights[e]) || weights[e] < 0.0) {
        stop("edge weights must be non-negative and non-missing");
      }
      ++start_[from[e]];
      ++start_[to[e]];
    }
    for (int v = 0; v < n; ++v) start_[v + 1] += start_[v];
    std::vector<std::size_t> fill(start_.begin(), start_.end() - 1);
    head_.resize(2 * static_cast<std::size_t>(m));
    cost_.resize(head_.size());
    for (R_xlen_t e = 0; e < m; ++e) {
      const int a = from[e] - 1, b = to[e] - 1;
      head_[fill[a]] = b;
      cost_[fill[a]++] = weights[e];
      head_[fill[b]] = a;
      cost_[fill[b]++] = weights[e];
    }
  }

  // Visit every vertex with distance < radius from `source` (0-based), source
  // first and then by increasing distance.
  template <typename Visit>
  void run(int source, double radius, InterruptTicker& ticker, Visit visit) {
    dist_[source] = 0.0;
    touched_.assign(1, source);
    visit(source, 0.0);
    relax(source, 0.0, radius);
    while (!queue_.empty()) {
      const std::pair<double, int> top = queue_.top();
      queue_.pop();
      ticker.tick();
      if (top.first > dist_[top.second]) continue;
      visit(top.second, top.first);
      relax(top.second, top.first, radius);
    }
    for (int v : touched_) dist_[v] = std::numeric_limits<double>::infinity();
  }

 private:
  void relax(int v, double d, double radius) {
    for (std::size_t k = start_[v]; k < start_[v + 1]; ++k) {
      const int u = head_[k];
      const double candidate = d + cost_[k];
      if (candidate < radius && candidate < dist_[u]) {
        if (std::isinf(dist_[u])) touched_.push_back(u);
        dist_[u] = candidate;
        queue_.emplace(candidate, u);
      }
    }
  }

  std::vector<std::size_t> start_;
  std::vector<int> head_;
  std::vector<double> cost_;
  std::vector<double> dist_;
  std::vector<int> touched_;
  std::priority_queue<std::pair<double, int>,
                      std::vector<std::pair<double, int>>,
                      std::greater<std::pair<double, int>>>
      queue_;
};

int checked_source(int source, int n) {
  if (source == NA_INTEGER || source < 1 || source > n) {
    stop("node index out of range");
  }
  return source - 1;
}

// Compressed neighbour lists: neighbours of source s occupy
// offset[s] .. offset[s + 1] - 1 (0-based) of `j` and `d`.
struct NeighborLists {
  NeighborLists(R_xlen_t n_sources, bool keep_distance)
      : offset(n_sources + 1), keep(keep_distance) {}

  void add(int vertex, double distance) {
    j.push_back(vertex + 1);
    if (keep) d.push_back(distance);
  }
  void close(R_xlen_t source) {
    offset[source + 1] = static_cast<double>(j.size());
  }
  List as_list() const {
    return List::create(_["offset"] = offset, _["j"] = wrap(j),
                        _["d"] = wrap(d));
  }

  NumericVector offset;
  bool keep;
  std::vector<int> j;
  std::vector<double> d;
};

}  // namespace

// [[Rcpp::export]]
List geodesic_radius_cpp(int n, const IntegerVector& from,
                         const IntegerVector& to,
                         const NumericVector& weights,
                         const IntegerVector& sources, double radius,
                         bool keep_distance) {
  RadiusDijkstra search(n, from, to, weights);
  NeighborLists out(sources.size(), keep_distance);
  InterruptTicker ticker;
  for (R_xlen_t s = 0; s < sources.size(); ++s) {
    ticker.tick();
    search.run(checked_source(sources[s], n), radius, ticker,
               [&out](int v, double d) { out.add(v, d); });
    out.close(s);
  }
  return out.as_list();
}

// Mean of `values` over the vertices within `radius` of each source. Vertices
// with present == FALSE carry no data and are skipped; missing values at
// present vertices propagate.
// [[Rcpp::export]]
NumericVector geodesic_mean_cpp(int n, const IntegerVector& from,
                                const IntegerVector& to,
                                const NumericVector& weights,
                                const IntegerVector& sources, double radius,
                                const NumericVector& values,
                                const LogicalVector& present) {
  if (values.size() != n || present.size() != n) {
    stop("values and present must have one entry per vertex");
  }
  RadiusDijkstra search(n, from, to, weights);
  NumericVector out(sources.size());
  InterruptTicker ticker;
  for (R_xlen_t s = 0; s < sources.size(); ++s) {
    ticker.tick();
    double sum = 0.0;
    double count = 0.0;
    bool missing = false;
    search.run(checked_source(sources[s], n), radius, ticker,
               [&](int v, double) {
                 if (present[v] != TRUE) return;
                 if (R_IsNA(values[v])) missing = true;
                 sum += values[v];
                 count += 1.0;
               });
    out[s] = (missing || count == 0.0) ? NA_REAL : sum / count;
  }
  return out;
}

// Straight-line radius search on a uniform grid.
// [[Rcpp::export]]
List euclidean_radius_cpp(const NumericMatrix& points,
                          const IntegerVector& sources, double radius,
                          bool keep_distance) {
  const int n = points.nrow();
  if (points.ncol() != 3) stop("points must have three columns");

  // At most ~cbrt(n) cells per axis, so the grid never outgrows the data.
  const int max_cells =
      std::max(1, static_cast<int>(std::cbrt(static_cast<double>(n))));
  double lower[3], width[3];
  int cells[3];
  for (int a = 0; a < 3; ++a) {
    double lo = R_PosInf, hi = R_NegInf;
    for (int v = 0; v < n; ++v) {
      if (!std::isfinite(points(v, a))) stop("points must be finite");
      lo = std::min(lo, points(v, a));
      hi = std::max(hi, points(v, a));
    }
    const double extent = n > 0 ? hi - lo : 0.0;
    lower[a] = lo;
    width[a] = std::max(radius, extent / max_cells);
    cells[a] = std::min(max_cells, static_cast<int>(extent / width[a])) + 1;
  }
  auto cell_of = [&](double x, int a) {
    const int c = static_cast<int>((x - lower[a]) / width[a]);
    return std::min(std::max(c, 0), cells[a] - 1);
  };
  auto cell_index = [&](int i, int j, int k) {
    return static_cast<std::size_t>(i) +
           static_cast<std::size_t>(cells[0]) *
               (j + static_cast<std::size_t>(cells[1]) * k);
  };

  std::vector<std::size_t> id(n);
  std::vector<int> start(
      static_cast<std::size_t>(cells[0]) * cells[1] * cells[2] + 1, 0);
  for (int v = 0; v < n; ++v) {
    id[v] = cell_index(cell_of(points(v, 0), 0), cell_of(points(v, 1), 1),
                       cell_of(points(v, 2), 2));
    ++start[id[v] + 1];
  }
  for (std::size_t c = 1; c < start.size(); ++c) start[c] += start[c - 1];
  std::vector<int> fill(start.begin(), start.end() - 1);
  std::vector<int> member(n);
  for (int v = 0; v < n; ++v) member[fill[id[v]]++] = v;

  NeighborLists out(sources.size(), keep_distance);
  InterruptTicker ticker;
  std::vector<std::pair<double, int>> found;
  for (R_xlen_t s = 0; s < sources.size(); ++s) {
    ticker.tick();
    const int src = checked_source(sources[s], n);
    int lo[3], hi[3];
    for (int a = 0; a < 3; ++a) {
      // One extra cell each way covers rounding in the cell assignment.
      const int c = cell_of(points(src, a), a);
      const int reach = width[a] > radius ? 1 : 2;
      lo[a] = std::max(0, c - reach);
      hi[a] = std::min(cells[a] - 1, c + reach);
    }
    found.clear();
    for (int k = lo[2]; k <= hi[2]; ++k) {
      for (int j = lo[1]; j <= hi[1]; ++j) {
        for (int i = lo[0]; i <= hi[0]; ++i) {
          const std::size_t c = cell_index(i, j, k);
          for (int m = start[c]; m < start[c + 1]; ++m) {
            ticker.tick();
            const int v = member[m];
            if (v == src) continue;
            const double dx = points(v, 0) - points(src, 0);
            const double dy = points(v, 1) - points(src, 1);
            const double dz = points(v, 2) - points(src, 2);
            const double d = std::sqrt(dx * dx + dy * dy + dz * dz);
            if (d < radius) found.emplace_back(d, v);
          }
        }
      }
    }
    std::sort(found.begin(), found.end());
    out.add(src, 0.0);
    for (const auto& f : found) out.add(f.second, f.first);
    out.close(s);
  }
  return out.as_list();
}

// Expand compressed neighbour lists to one (i, j, d) matrix per source.
// [[Rcpp::export]]
List neighbor_matrices_cpp(const IntegerVector& sources,
                           const NumericVector& offset, const IntegerVector& j,
                           const NumericVector& d) {
  const R_xlen_t n = sources.size();
  if (offset.size() != n + 1 || j.size() != d.size() ||
      offset[n] > static_cast<double>(j.size())) {
    stop("inconsistent neighbour lists");
  }
  const List names =
      List::create(R_NilValue, CharacterVector::create("i", "j", "d"));
  List out(n);
  for (R_xlen_t s = 0; s < n; ++s) {
    if (s % 1024 == 0) Rcpp::checkUserInterrupt();
    const R_xlen_t begin = static_cast<R_xlen_t>(offset[s]);
    const int size = static_cast<int>(offset[s + 1] - offset[s]);
    NumericMatrix m(size, 3);
    for (int r = 0; r < size; ++r) {
      m(r, 0) = sources[s];
      m(r, 1) = j[begin + r];
      m(r, 2) = d[begin + r];
    }
    m.attr("dimnames") = names;
    out[s] = m;
  }
  return out;
}
