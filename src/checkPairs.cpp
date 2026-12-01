#include <Rcpp.h>
#include <algorithm>
#include <numeric>
#include <vector>
using namespace Rcpp;

// number of pairs i < j with v[i] == v[j]; v must be sorted
static double tied_pairs(const std::vector<double>& v) {
  double pairs = 0, run = 1;
  for (size_t i = 1; i <= v.size(); ++i) {
    if (i < v.size() && v[i] == v[i - 1]) {
      run += 1;
    } else {
      pairs += run * (run - 1) / 2;
      run = 1;
    }
  }
  return pairs;
}

// sorts v[lo, hi) and returns the number of pairs i < j with v[i] > v[j]
static double count_inversions(std::vector<double>& v, std::vector<double>& buf, size_t lo, size_t hi) {
  if (hi - lo < 2) {
    return 0;
  }
  size_t mid = lo + (hi - lo) / 2;
  double inv = count_inversions(v, buf, lo, mid) + count_inversions(v, buf, mid, hi);
  size_t i = lo, j = mid, k = lo;
  while (i < mid && j < hi) {
    if (v[j] < v[i]) {
      inv += mid - i;
      buf[k++] = v[j++];
    } else {
      buf[k++] = v[i++];
    }
  }
  while (i < mid) buf[k++] = v[i++];
  while (j < hi) buf[k++] = v[j++];
  std::copy(buf.begin() + lo, buf.begin() + hi, v.begin() + lo);
  return inv;
}

// Classifies all pairs of x and y in O(n log n) (Knight, 1966).
// Counts are doubles: the number of pairs exceeds the int range for n > 65536.
// [[Rcpp::export(rng = false)]]
Rcpp::List checkPairs(NumericVector x, NumericVector y) {
  size_t n = x.size();
  std::vector<size_t> ord(n);
  std::iota(ord.begin(), ord.end(), 0);
  std::sort(ord.begin(), ord.end(), [&](size_t a, size_t b) {
    return x[a] < x[b] || (x[a] == x[b] && y[a] < y[b]);
  });
  std::vector<double> xs(n), ys(n);
  for (size_t i = 0; i < n; ++i) {
    xs[i] = x[ord[i]];
    ys[i] = y[ord[i]];
  }

  // pairs tied in both x and y are adjacent after sorting by (x, y)
  double tie_xy = 0, run = 1;
  for (size_t i = 1; i <= n; ++i) {
    if (i < n && xs[i] == xs[i - 1] && ys[i] == ys[i - 1]) {
      run += 1;
    } else {
      tie_xy += run * (run - 1) / 2;
      run = 1;
    }
  }
  double tie_x = tied_pairs(xs);
  // pairs tied in x are sorted by y, so every inversion of y is a discordant pair
  std::vector<double> buf(n);
  double discordant = count_inversions(ys, buf, 0, n);
  double tie_y = tied_pairs(ys);  // ys is sorted now
  double total = double(n) * (double(n) - 1) / 2;

  return Rcpp::List::create(Rcpp::Named("concordant") = total - discordant - tie_x - tie_y + tie_xy,
                            Rcpp::Named("discordant") = discordant,
                            Rcpp::Named("ties") = tie_xy,
                            Rcpp::Named("left") = tie_x - tie_xy,
                            Rcpp::Named("right") = tie_y - tie_xy);
}
