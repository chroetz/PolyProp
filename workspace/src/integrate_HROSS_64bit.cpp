#include <Rcpp.h>
#include <vector>
#include "deriv_HROSS.h"
#include "rk4_nd.h"

using namespace Rcpp;
using std::vector;

// [[Rcpp::export]]
NumericMatrix integrate_HROSS_64bit(NumericVector start, double dt, size_t nOut) {
  if (start.size() != 4) {
    stop("Start vector must have exactly 4 elements: x, y, z, w.");
  }

  vector<double> state(4);
  for (size_t j = 0; j < 4; ++j)
    state[j] = static_cast<double>(start[j]);

  auto f = [](const vector<double>& s) {
    return hrossler<double>(s);
  };

  auto result = rk4_nd<double>(state, dt, nOut, f);

  NumericMatrix out(nOut, 5);
  for (size_t i = 0; i < nOut; ++i)
    for (size_t j = 0; j < 5; ++j)
      out(i, j) = result[i][j];

  return out;
}
