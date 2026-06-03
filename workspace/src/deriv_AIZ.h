#ifndef DERIV_AIZ_H
#define DERIV_AIZ_H

#include <array>

template <typename T>
inline std::array<T, 3> aizawa(const std::array<T, 3>& state) {
  const T a = T(0.95);
  const T b = T(0.7);
  const T c = T(0.6);
  const T d = T(3.5);
  const T e = T(0.25);
  const T f = T(0.1);

  const T& x = state[0];
  const T& y = state[1];
  const T& z = state[2];

  return {
    (z - b) * x - d * y,
    d * x + (z - b) * y,
    c + a * z - (z * z * z) / T(3.0) - (x * x + y * y) * (T(1.0) + e * z) + f * z * (x * x * x)
  };
}

#endif
