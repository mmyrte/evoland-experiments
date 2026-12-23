#include <Rcpp.h>
using namespace Rcpp;

/**
 * Neighborhood memberships for the fuzzy map comparisons in R/metrics_fuzzy.R.
 *
 * The membership of cell i in category c is the largest weight among the cells of category c in
 * i's window, 0 if there is none:
 *   m[i, c] = max_{j in window(i), map[j] == c} w(j - i)
 * This is the distance-decayed nearest-neighbor membership of Hagen (2003,
 * https://doi.org/10.1080/13658810210157822) with a crisp category similarity matrix, for all
 * categories in one pass over the window.
 *
 * @param map Categories 1..n_categories in row-major cell order, NA outside the domain.
 * @param nrow,ncol Dimensions of the map.
 * @param n_categories Number of categories.
 * @param weights Weight matrix centered on each cell, with odd dimensions.
 * @return Matrix of memberships, cells x categories; NA outside the domain.
 */
// [[Rcpp::export]]
NumericMatrix neighborhood_membership_cpp(IntegerVector map, int nrow, int ncol,
                                          int n_categories,
                                          NumericMatrix weights) {
  if (map.size() != (R_xlen_t)nrow * ncol)
    stop("map must have nrow * ncol cells");
  const int wr = weights.nrow(), wc = weights.ncol();
  if (wr % 2 != 1 || wc % 2 != 1) stop("weights must have odd dimensions");
  const int hr = wr / 2, hc = wc / 2;
  const R_xlen_t n = map.size();
  NumericMatrix out(n, n_categories);
  for (int r = 0; r < nrow; ++r) {
    checkUserInterrupt();
    for (int c = 0; c < ncol; ++c) {
      const R_xlen_t i = (R_xlen_t)r * ncol + c;
      if (map[i] == NA_INTEGER) {
        for (int k = 0; k < n_categories; ++k) out(i, k) = NA_REAL;
        continue;
      }
      for (int dr = -hr; dr <= hr; ++dr) {
        const int rr = r + dr;
        if (rr < 0 || rr >= nrow) continue;
        for (int dc = -hc; dc <= hc; ++dc) {
          const int cc = c + dc;
          if (cc < 0 || cc >= ncol) continue;
          const double w = weights(dr + hr, dc + hc);
          if (w <= 0) continue;
          const int k = map[(R_xlen_t)rr * ncol + cc];
          if (k == NA_INTEGER) continue;
          if (k < 1 || k > n_categories)
            stop("category codes must be in 1..n_categories");
          if (w > out(i, k - 1)) out(i, k - 1) = w;
        }
      }
    }
  }
  return out;
}
