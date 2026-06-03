#include <Rcpp.h>
#include <vector>
#include "deriv_HROSS.h"
#include "rk4_nd.h"

using namespace Rcpp;
using std::vector;

// [[Rcpp::export]]
NumericMatrix integrate_HROSS_32bit(NumericVector start, float dt, size_t nOut) {
  if (start.size() != 4) {
    stop("Start vector must have exactly 4 elements: x, y, z, w.");
  }

  vector<float> state(4);
  for (size_t j = 0; j < 4; ++j)
    state[j] = static_cast<float>(start[j]);

  auto f = [](const vector<float>& s) {
    return hrossler<float>(s);
  };

  auto result = rk4_nd<float>(state, dt, nOut, f);

  NumericMatrix out(nOut, 5);
  for (size_t i = 0; i < nOut; ++i)
    for (size_t j = 0; j < 5; ++j)
      out(i, j) = result[i][j];

  return out;
}
