#include <Rcpp.h>
#include <numeric>
#include <utility>
#include <vector>
using namespace Rcpp;

// Connectivity loss when removing the vertices in `ord` one after another:
// res[i] = tot - (ordered connected pairs after removing ord[0..i]).
// The graph is rebuilt in reverse order, tracking components with union-find.
// [[Rcpp::export(rng = false)]]
NumericVector connectivityLoss(const std::vector<std::vector<int> >& adj,
                               IntegerVector ord,
                               double tot) {
  int n = ord.size();
  std::vector<int> parent(n);
  std::iota(parent.begin(), parent.end(), 0);
  std::vector<double> size(n, 1);
  std::vector<char> present(n, 0);
  auto find = [&](int x) {
    while (parent[x] != x) {
      parent[x] = parent[parent[x]];
      x = parent[x];
    }
    return x;
  };

  NumericVector res(n);
  double connected = 0;
  for (int i = n - 1; i >= 0; --i) {
    res[i] = tot - connected;
    int v = ord[i];
    present[v] = 1;
    for (int u : adj[v]) {
      if (!present[u]) {
        continue;
      }
      int a = find(u), b = find(v);
      if (a == b) {
        continue;
      }
      connected += 2 * size[a] * size[b];
      if (size[a] < size[b]) {
        std::swap(a, b);
      }
      parent[b] = a;
      size[a] += size[b];
    }
  }
  return res;
}
