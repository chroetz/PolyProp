#ifndef DERIV_HCHEN_H
#define DERIV_HCHEN_H

#include <vector>

// Li, Tang & Chen (2005) four-dimensional hyperchaotic Chen system
template <typename T>
inline std::vector<T> hchen(const std::vector<T>& state) {
  const T a = T(35.0);
  const T b = T(3.0);
  const T c = T(12.0);
  const T d = T(7.0);
  const T r = T(0.5);

  const T& x = state[0];
  const T& y = state[1];
  const T& z = state[2];
  const T& w = state[3];

  std::vector<T> dxdt(4);
  dxdt[0] = a * (y - x);
  dxdt[1] = d * x - x * z + c * y - w;
  dxdt[2] = x * y - b * z;
  dxdt[3] = x * z + r * w;
  return dxdt;
}

#endif
