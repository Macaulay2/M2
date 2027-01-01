// Copyright 2013 Michael E. Stillman

#include "rings/tower.hpp"

#include <gtest/gtest.h>

#include <string>
#include <vector>

#include "unit-tests/RingTest.hpp"
#include "util.hpp"
#include "interface/ring.h"
#include "exceptions.hpp"
#include "unit-tests/util-polyring-creation.hpp"

TEST(RingTower, create)
{
  // Construction retains both variable names and the prime coefficient field.
  const Tower* R = Tower::create(101, stdvector_to_M2_ArrayString({"a", "b"}));
  ASSERT_NE(R, nullptr);
  EXPECT_EQ(ringName(*R), "Tower[ZZ/101[a,b]]");
  EXPECT_EQ(R->n_vars(), 2);
  EXPECT_EQ(R->characteristic(), 101);
}

TEST(RingTower, elems)
{
  // Expand (a+b+2)^2 with independently specified coefficients in
  // characteristic 101.
  const Tower* R = Tower::create(101, stdvector_to_M2_ArrayString({"a", "b"}));
  ASSERT_NE(R, nullptr);
  const auto a = RingElem::var(R, 0);
  const auto b = RingElem::var(R, 1);
  const auto two = RingElem::fromInt(R, 2);
  const auto four = RingElem::fromInt(R, 4);

  EXPECT_EQ((a + b + two).power(2),
            a.power(2) + b.power(2) + 2 * (a * b) + 4 * a + 4 * b + four);
}

// DPoly::add_term takes the outermost variable at index 0, the reverse of the
// variable-indexed order varpower::to_expvector produces, so makeTerm has to
// reverse.  x^2*y^3 must not come back as x^3*y^2.
TEST(RingTower, makeTerm)
{
  std::vector<std::string> vars = {"x", "y"};
  M2_ArrayString varnames = stdvector_to_M2_ArrayString(vars);
  const Tower* R = Tower::create(101, varnames);
  ASSERT_NE(R, nullptr);
  const Ring* kk = IM2_Ring_ZZp(101);
  ring_elem one = kk->from_long(1);

  std::vector<int> vp = varpowerOf({{1, 3}, {0, 2}});
  EXPECT_TRUE(R->is_equal(R->makeTerm(kk, one, vp.data()),
                          monomialOf(R, {{0, 2}, {1, 3}})));

  // one variable at a time, to pin down which is which
  std::vector<int> justX = varpowerOf({{0, 1}});
  EXPECT_TRUE(R->is_equal(R->makeTerm(kk, one, justX.data()), R->var(0)));
  std::vector<int> justY = varpowerOf({{1, 1}});
  EXPECT_TRUE(R->is_equal(R->makeTerm(kk, one, justY.data()), R->var(1)));

  // the coefficient is carried
  EXPECT_TRUE(R->is_equal(R->makeTerm(kk, kk->from_long(5), justX.data()),
                          R->mult(R->from_long(5), R->var(0))));
}

TEST(RingTower, makeTermRejectsBadInput)
{
  std::vector<std::string> vars = {"x", "y"};
  M2_ArrayString varnames = stdvector_to_M2_ArrayString(vars);
  const Tower* R = Tower::create(101, varnames);
  ASSERT_NE(R, nullptr);
  const Ring* kk = IM2_Ring_ZZp(101);
  ring_elem one = kk->from_long(1);

  // exponents index a dense array, so negatives are never legal here
  std::vector<int> negative = varpowerOf({{0, -1}});
  EXPECT_THROW(R->makeTerm(kk, one, negative.data()), exc::engine_error);

  // a variable the ring does not have
  std::vector<int> tooMany = varpowerOf({{2, 1}});
  EXPECT_THROW(R->makeTerm(kk, one, tooMany.data()), exc::engine_error);

  // the coefficient ring must be the prime field of the same characteristic
  const Ring* wrong = IM2_Ring_ZZp(7);
  std::vector<int> vp = varpowerOf({{0, 1}});
  EXPECT_THROW(R->makeTerm(wrong, wrong->from_long(1), vp.data()),
               exc::engine_error);
}

// Local Variables:
// compile-command: "make -C $M2BUILDDIR/Macaulay2/e/unit-tests check  "
// indent-tabs-mode: nil
// End:
