#ifndef DERIV_CHEN_H
#define DERIV_CHEN_H

#include <array>

template <typename T>
inline std::array<T, 3> chen(const std::array<T, 3>& state) {
  const T a = T(35.0);
  const T b = T(3.0);
  const T c = T(28.0);

  const T& x = state[0];
  const T& y = state[1];
  const T& z = state[2];

  return {
    a * (y - x),
    (c - a) * x - x * z + c * y,
    x * y - b * z
  };
}

#endif
