doc ///
  Key
    Gamma
   (Gamma,InexactNumber)
   (Gamma,InexactNumber,InexactNumber)
  Headline
    Gamma function
  Usage
    Gamma x
    Gamma(s, x)
  Inputs
    s:RR
    x:RR
  Outputs
    :RR
  Description
    Text
      With one argument, this is the @wikipedia "gamma function"@
      \(\Gamma(x) = \int_0^\infty t^{x-1}e^{-t}\,dt\).
    Example
      Gamma 6
    Text
      With two arguments, it is the (upper)
      @wikipedia "incomplete gamma function"@
      \(\Gamma(s, x) = \int_x^\infty t^{s-1}e^{-t}\,dt\).
    Example
      Gamma(3, 7)
  SeeAlso
    regularizedGamma
    inverseRegularizedGamma
///

doc ///
  Key
    regularizedGamma
   (regularizedGamma,InexactNumber,InexactNumber)
  Headline
    upper regularized gamma function
  Usage
    regularizedGamma(s, x)
  Inputs
    s:RR
    x:RR
  Outputs
    :RR
  Description
    Text
      This is the (upper) regularized gamma function
      \(Q(s, x) = \frac{\Gamma(s,x)}{\Gamma(s)}\).
    Example
      regularizedGamma(3, 7)
      Gamma(3, 7) / Gamma 3
  SeeAlso
    Gamma
    inverseRegularizedGamma
///

doc ///
  Key
    inverseRegularizedGamma
   (inverseRegularizedGamma,InexactNumber,InexactNumber)
  Headline
    inverse of the upper regularized gamma function
  Usage
    inverseRegularizedGamma(s, q)
  Inputs
    s:RR
    q:RR
  Outputs
    :RR
  Description
    Text
      This is the inverse of @TO regularizedGamma@ with respect to the second
      argument.  The shape parameter @TT "s"@ must be finite and positive,
      and @TT "q"@ must lie in the interval from zero to one.
      At @TT "q = 0"@ the result is positive infinity, and at @TT "q = 1"@
      it is zero.  The result has the minimum precision of the arguments.
      FLINT computes an enclosure and an error is reported if it cannot
      determine the result at that precision.
    Example
      regularizedGamma(3, 7)
      inverseRegularizedGamma(3, oo)
  SeeAlso
    Gamma
    regularizedGamma
///

doc ///
  Key
    lngamma
    (lngamma, RR)
    (lngamma, CC)
    (lngamma, CCi)
    (lngamma, RRi)
    (lngamma, Number)
  Headline
    logarithm of the Gamma function
  Usage
    lngamma x
  Inputs
    x:RR
  Outputs
    :{RR, CC}
      the logarithm of the @TO Gamma@ function of @TT "x"@ as a real
      or complex number.
  Description
    Example
      lngamma 2.1
      lngamma(-1.1)
      lngamma(-2.1)
      lngamma (-2.000000000000000000000000000000001p120)
  SeeAlso
    Gamma
///
