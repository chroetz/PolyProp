#ifndef DERIV_HROSS_H
#define DERIV_HROSS_H

#include <vector>

// Roessler 1979 four-dimensional hyperchaotic system
template <typename T>
inline std::vector<T> hrossler(const std::vector<T>& state) {
  const T a = T(0.25);
  const T b = T(3.0);
  const T c = T(0.5);
  const T d = T(0.05);

  const T& x = state[0];
  const T& y = state[1];
  const T& z = state[2];
  const T& w = state[3];

  std::vector<T> dxdt(4);
  dxdt[0] = -y - z;
  dxdt[1] = x + a * y + w;
  dxdt[2] = b + x * z;
  dxdt[3] = -c * z + d * w;
  return dxdt;
}

#endif
