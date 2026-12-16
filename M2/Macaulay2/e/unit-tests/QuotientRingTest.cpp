// Copyright 2026, The Macaulay2 Authors.
// Tests for ideal creation, Groebner bases, and quotient rings.

#include <gtest/gtest.h>
#include "unit-tests/util-polyring-creation.hpp"
#include "unit-tests/RingElem.hpp"
#include "matrices/matrix.hpp"
TEST(IdealCreation, fromStrings)
{
  // Parsing preserves the ordered generators as entries in a one-row matrix.
  const PolynomialRing* R = simplePolynomialRing(101, {"x", "y", "z"});
  ASSERT_NE(R, nullptr);
  const Matrix* I = idealFromStrings(R, {"x^2+y", "y^2-z"});
  ASSERT_NE(I, nullptr);
  EXPECT_EQ(I->n_rows(), 1);
  ASSERT_EQ(I->n_cols(), 2);
  EXPECT_EQ(RingElem(R, I->elem(0, 0)), RingElem::fromString(R, "x^2+y"));
  EXPECT_EQ(RingElem(R, I->elem(0, 1)), RingElem::fromString(R, "y^2-z"));
}

TEST(GroebnerBasis, simple)
{
  // The reduced grevlex basis adds y^2-x to the two input relations.
  const PolynomialRing* R = simplePolynomialRing(101, {"x", "y"});
  ASSERT_NE(R, nullptr);
  const Matrix* I = idealFromStrings(R, {"x^2-y", "x*y-1"});
  ASSERT_NE(I, nullptr);
  const Matrix* gb = computeGB(I);
  ASSERT_NE(gb, nullptr);
  ASSERT_EQ(gb->n_rows(), 1);
  ASSERT_EQ(gb->n_cols(), 3);
  for (const auto& expected : {"x^2-y", "x*y-1", "y^2-x"})
    {
      SCOPED_TRACE(expected);
      const auto relation = RingElem::fromString(R, expected);
      bool found = false;
      for (int column = 0; column < gb->n_cols(); ++column)
        found |= RingElem(R, gb->elem(0, column)) == relation;
      EXPECT_TRUE(found);
    }
}

TEST(QuotientRing, arithmetic)
{
  // Squaring the generator reduces to one modulo the defining quadratic.
  const PolynomialRing* R = simplePolynomialRing(101, {"x", "y"});
  ASSERT_NE(R, nullptr);
  const Ring* Q = simpleQuotientRing(R, {"x^2-1"});
  ASSERT_NE(Q, nullptr);
  auto x = RingElem::var(Q, 0);
  auto one = RingElem::fromInt(Q, 1);
  EXPECT_EQ(x * x, one);  // x^2 == 1 in Q
}

TEST(QuotientRing, sphere)
{
  // The sphere relation and its square-of-a-sum consequence reduce over QQ.
  const PolynomialRing* R = simplePolynomialRing(0, {"x", "y", "z"});
  ASSERT_NE(R, nullptr);
  const Ring* Q = simpleQuotientRing(R, {"x^2+y^2+z^2-1"});
  ASSERT_NE(Q, nullptr);

  auto x = RingElem::var(Q, 0);
  auto y = RingElem::var(Q, 1);
  auto z = RingElem::var(Q, 2);
  auto one = RingElem::fromInt(Q, 1);

  // The defining relation: x^2 + y^2 + z^2 == 1
  EXPECT_EQ(x * x + y * y + z * z, one);

  // Consequence: (x+y+z)^2 == 1 + 2*(x*y + x*z + y*z)
  auto lhs = (x + y + z).power(2);
  auto rhs = one + 2 * (x * y + x * z + y * z);
  EXPECT_EQ(lhs, rhs);
}

// makeTerm reduces the term modulo the quotient ideal.
TEST(QuotientRing, makeTerm)
{
  const PolynomialRing* A = simplePolynomialRing(101, {"x", "y"});
  const Ring* R = simpleQuotientRing(A, {"x^2-y"});
  ASSERT_NE(R, nullptr);
  const Ring* kk = R->cast_to_PolynomialRing()->getCoefficients();

  // x^3*y reduces to x*y^2 modulo x^2-y
  std::vector<int> vp = varpowerOf({{1, 1}, {0, 3}});
  ring_elem t = R->makeTerm(kk, kk->from_long(1), vp.data());
  EXPECT_TRUE(R->is_equal(t, monomialOf(R, {{0, 1}, {1, 2}})));
}

// A variable that is a unit in the quotient may have a negative exponent.
TEST(QuotientRing, makeTermUnit)
{
  const PolynomialRing* A = simplePolynomialRing(101, {"x", "y"});
  const Ring* R = simpleQuotientRing(A, {"x*y-1"});
  ASSERT_NE(R, nullptr);
  const Ring* kk = R->cast_to_PolynomialRing()->getCoefficients();

  // x^(-1) == y modulo x*y-1
  std::vector<int> vp = varpowerOf({{0, -1}});
  ring_elem t = R->makeTerm(kk, kk->from_long(1), vp.data());
  EXPECT_TRUE(R->is_equal(t, monomialOf(R, {{1, 1}})));

  // x is not a unit modulo x^2-y
  const Ring* S = simpleQuotientRing(A, {"x^2-y"});
  ASSERT_NE(S, nullptr);
  EXPECT_THROW(S->makeTerm(kk, kk->from_long(1), vp.data()), exc::engine_error);

  // in the zero ring, 0 is the inverse of x
  const Ring* Z = simpleQuotientRing(A, {"1"});
  ASSERT_NE(Z, nullptr);
  EXPECT_TRUE(Z->is_zero(Z->makeTerm(kk, kk->from_long(1), vp.data())));
}

// A quotient of a skew commutative ring is a PolyRingQuotient rather than a
// SkewPolynomialRing, but it still carries the skew information, so makeTerm
// must zero out squares of skew variables there too.
TEST(QuotientRing, makeTermSkew)
{
  const PolynomialRing* E =
      simpleSkewPolynomialRing(101, {"e0", "e1", "e2"}, {0, 1, 2});
  ASSERT_NE(E, nullptr);
  const Ring* R = simpleQuotientRing(E, {"e0*e1"});
  ASSERT_NE(R, nullptr);
  const Ring* kk = R->cast_to_PolynomialRing()->getCoefficients();
  ring_elem one = kk->from_long(1);

  std::vector<int> square = varpowerOf({{2, 2}});
  EXPECT_TRUE(R->is_zero(R->makeTerm(kk, one, square.data())));

  // a variable not involved in the quotient ideal still behaves
  std::vector<int> squarefree = varpowerOf({{2, 1}});
  EXPECT_FALSE(R->is_zero(R->makeTerm(kk, one, squarefree.data())));
}

// Local Variables:
// indent-tabs-mode: nil
// End:
