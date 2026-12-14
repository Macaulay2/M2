// Tests for solveSquareNoAlloc, the allocation-free linear solver of the
// path tracker (SLP/SLP-imp.hpp): pivot choice and zero-pivot detection for
// badly scaled matrices over CC_53, where |a|^2 under/overflows.

#include <cmath>
#include <vector>
#include <gtest/gtest.h>

#include "basic-rings/aring-CC.hpp"
#include "mutable-matrices/mutablemat.hpp"

namespace {
using M2::ARingCC;

// Solve A x = b, A = s * a (n x n, real entries), b = s * bb; returns
// whether a nonzero pivot was found each time, and the solution in x.
bool solve(double s,
           const std::vector<std::vector<double>>& a,
           const std::vector<double>& bb,
           std::vector<double>& x)
{
  ARingCC C;
  const size_t n = a.size();
  DMat<ARingCC> A(C, n, n), b(C, n, 1), xm(C, n, 1), LU(C, n, n);
  for (size_t i = 0; i < n; i++)
    {
      for (size_t j = 0; j < n; j++)
        C.set_from_doubles(A.entry(i, j), s * a[i][j], 0);
      C.set_from_doubles(b.entry(i, 0), s * bb[i], 0);
    }
  std::vector<size_t> perm(n);
  ARingCC::RealRingType::Element absP(C.real_ring()), absMax(C.real_ring());
  bool ok = solveSquareNoAlloc(C, A, b, xm, LU, perm, absP, absMax);
  x.resize(n);
  for (size_t i = 0; i < n; i++) x[i] = xm.entry(i, 0).re;
  return ok;
}
}  // namespace

// |1e-170|^2 underflows to 0; the pivot is nonzero all the same.
TEST(SolveSquareNoAlloc, tinyPivotIsNotZero)
{
  std::vector<double> x;
  EXPECT_TRUE(solve(1e-170, {{1}}, {1}, x));
  EXPECT_NEAR(x[0], 1, 1e-14);
}

// Column (1e-20, 1) * s: the pivot must be the second entry. Taking the first
// (as when all |a|^2 underflow or overflow and tie) gives x1 = 0, not 1.
TEST(SolveSquareNoAlloc, largestPivotForBadlyScaledColumns)
{
  for (double s : {1.0, 1e-170, 1e-200, 1e155, 1e200})
    {
      std::vector<double> x;
      EXPECT_TRUE(solve(s, {{1e-20, 1}, {1, 1}}, {1, 2}, x)) << "s = " << s;
      EXPECT_NEAR(x[0], 1, 1e-12) << "s = " << s;
      EXPECT_NEAR(x[1], 1, 1e-12) << "s = " << s;
    }
}

TEST(SolveSquareNoAlloc, zeroColumnIsSingular)
{
  std::vector<double> x;
  EXPECT_FALSE(solve(1, {{0, 1}, {0, 1}}, {1, 1}, x));
}
