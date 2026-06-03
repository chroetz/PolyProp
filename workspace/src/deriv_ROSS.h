#ifndef DERIV_ROSS_H
#define DERIV_ROSS_H

#include <array>

template <typename T>
inline std::array<T, 3> rossler(const std::array<T, 3>& state) {
  const T a = T(0.2);
  const T b = T(0.2);
  const T c = T(5.7);

  const T& x = state[0];
  const T& y = state[1];
  const T& z = state[2];

  return {
    -y - z,
    x + a * y,
    b + z * (x - c)
  };
}

#endif
