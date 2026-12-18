-- TraceObj => true replaces a given objective, with a warning when both are
-- given (the behaviour itself: semantics.m2).
R = QQ[x][t];
(err, out) = capture "solveSOS(x^2 + t*x + 1, t, RoundTol => 12, TraceObj => true)";
assert(not err and match("(?i)warning", out) and match("TraceObj", out))
-- no warning without an objective
(err, out) = capture "solveSOS(x^2 + t*x + 1, RoundTol => 12, TraceObj => true)";
assert(not err and not match("(?i)warning.*TraceObj", out))
