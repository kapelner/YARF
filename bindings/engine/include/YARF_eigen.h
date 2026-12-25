// Eigen as a system header: compilers do not show warnings about its own code (GCC has dozens, -Wignored-attributes), neither
// for the package nor for custom functions. Warnings about YARF and custom functions are still shown.
#ifndef YARF_EIGEN_H
#define YARF_EIGEN_H

#if defined(__GNUC__)
#pragma GCC system_header
#endif

#include <Eigen/Core>

#endif
