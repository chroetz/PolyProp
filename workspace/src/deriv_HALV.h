#ifndef DERIV_HALV_H
#define DERIV_HALV_H

#include <array>

template <typename T>
inline std::array<T, 3> halvorsen(const std::array<T, 3>& state) {
  const T a = T(1.4);

  const T& x = state[0];
  const T& y = state[1];
  const T& z = state[2];

  return {
    -a * x - T(4.0) * y - T(4.0) * z - y * y,
    -a * y - T(4.0) * z - T(4.0) * x - z * z,
    -a * z - T(4.0) * x - T(4.0) * y - x * x
  };
}

#endif
