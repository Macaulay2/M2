-- Benchmark-like tests for changes in sort, made between 1.26.11, and 1.27.01

-- count the comparisons sort makes on a list of lists
countComparisons = L -> (
    oldCmp := lookup(symbol ?, List, List);   -- Core's List ? List
    ncomp := 0;
    List ? List := (s, t) -> (ncomp = ncomp + 1; oldCmp(s, t));
    S := sort L;
    List ? List := oldCmp;                    -- put Core's method back
    assert(S == sort L);
    ncomp)

n = 1000;
L = apply(n, i -> sort take(shuffle toList(0..29), 4));
S = sort L;
bound = 2 * n * log(2, n)                     -- 19932
assert(countComparisons L <= bound)           -- random order
assert(countComparisons S <= bound)           -- already sorted
assert(countComparisons reverse S <= bound)   -- reversed
assert(countComparisons apply(n, i -> {1,2,3,4}) <= bound)  -- all equal
assert(countComparisons apply(n, i -> {i % 2}) <= bound)    -- two values

countComparisons L
countComparisons S -- huge on 1.26.11
countComparisons reverse S -- huge on 1.26.11
countComparisons (L | reverse L)
countComparisons (reverse L | L) -- as this has length 2*n, compare to
2 * 2 * n * log(2, 2*n)

-- Stable sort?
P = new Type of List
P ? P := (a,b) -> a#0 ? b#0
setRandomSeed 42
L = for i from 1 to 100 list new P from {random 5, random 100}
Ls = sort L
Lss = sort Ls
assert(Ls === Lss) -- most of the time fails for quicksort

-- Stable sort? (From PR review).
assert(sort(toList(a..z), x -> 1_(randomElement {ZZ, QQ, RR, CC})) === toList(a..z))
assert(rsort(toList(a..z), x -> 1_(randomElement {ZZ, QQ, RR, CC})) === toList(a..z))

-- Here are some other tests that won't be run on versions of M2 <= 1.26.11 automatically, as the
-- above code will give an error in that case.

N = 50000 -- times below are for N = 50000
-- For shorter tests though, we set
N = 2000
L = toList(1..N);
elapsedTime L1 = sort L; -- 1.26.11: 17.6 sec on my M4 MBP
L2 = reverse L;
elapsedTime sort L2; -- 1.26.11: 11.0 sec

L = apply(N, i -> random 5); -- for i from 1 to N list random 5;
elapsedTime L1 = sort L; -- 1.26.11: 4.2 sec
elapsedTime L2 = sort reverse L1; -- 1.26.11: 12.3 sec

-- Check for stable: in 1.26.11, stable sort is not guaranteed.
L = {set{1,3}, set{0}, set{2}, set{1,2,3}}
L1 = sort L
L2 = sort L1
L3 = sort L2
assert(L1 === L2) -- only true after 1.26.11

-- random integers
L = apply(N, i -> random ZZ);
elapsedTime sort L; -- 1.26.11: 2.0 sec

-- random small lists
L = apply(10000, i -> {random ZZ, random ZZ});
elapsedTime sort L; -- 2.07 sec (.14 seconds with 5000 elements)

L = apply(20000, i -> {1,2});
elapsedTime sort L; -- 1.26.11: 28.3 sec

elapsedTime L = for i from 1 to 100 list take(shuffle toList(0..29), 4);  -- 2.0 sec to construct if 100 is replaced with 50000
elapsedTime Ls = sort L; -- 1.26.11: .22 sec
elapsedTime sort Ls; -- 1.26.11: wow, takes a long time... > 185 sec

-- this doesn't work on M2 versions <= 1.26.11, as sort does not take a Stable option.
countComparisonsQuicksort = L -> (
    oldCmp := lookup(symbol ?, List, List);   -- Core's List ? List
    ncomp := 0;
    List ? List := (s, t) -> (ncomp = ncomp + 1; oldCmp(s, t));
    S := sort(L, Stable => false);
    List ? List := oldCmp;                    -- put Core's method back
    assert(S == sort(L, Stable => false));
    ncomp)

n = 1000;
L = apply(n, i -> sort take(shuffle toList(0..29), 4));
S = sort L;
bound = 2 * n * log(2, n)                     -- 19932
assert(countComparisonsQuicksort L <= bound)           -- random order
assert(countComparisonsQuicksort S <= bound)           -- already sorted
assert(countComparisonsQuicksort reverse S <= bound)   -- reversed
assert(countComparisonsQuicksort apply(n, i -> {1,2,3,4}) <= bound)  -- all equal
assert(countComparisonsQuicksort apply(n, i -> {i % 2}) <= bound)    -- two values

countComparisonsQuicksort L
countComparisonsQuicksort S -- huge on 1.26.11
countComparisonsQuicksort reverse S -- huge on 1.26.11
countComparisonsQuicksort (L | reverse L)
countComparisonsQuicksort (reverse L | L) -- as this has length 2*n, compare to
2 * 2 * n * log(2, 2*n)

end--

