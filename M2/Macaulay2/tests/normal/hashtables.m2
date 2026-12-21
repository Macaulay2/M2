importFrom_Core "BinaryPowerMethod"
plus' = (x,y) -> ( z := x+y ; if z == 0 then continue ; z )
Poly = new Type of HashTable
assert( (one = new Poly from {1 => 1}) === new Poly from {1 => 1} )
Poly#1 = x -> one
assert( (T = new Poly from {2 => 1}) === new Poly from {2 => 1} )
- Poly := (f) -> applyValues(f,minus);
Poly + Poly := (f,g) -> merge(f,g,plus');
Poly - Poly := (f,g) -> f + -g;
Poly * Poly := (f,g) -> combine(f,g,times,times,plus');
Poly ^ ZZ := BinaryPowerMethod
assert( (f = T^0+T^1+T^2+T^3+T^4+T^5) === new Poly from {32 => 1, 16 => 1, 8 => 1, 1 => 1, 2 => 1, 4 => 1} )
assert( ((T-one)*f) === new Poly from {64 => 1, 1 => -1} )
assert( (f - (T^3 + T^5)) === new Poly from {16 => 1, 1 => 1, 2 => 1, 4 => 1} )
assert( (tally {1,1,1,2,4} - tally {1,2}) === new Tally from {4 => 1, 1 => 2} )
assert( (tally {1,1,1,2,4} ? tally {1,2}) === symbol > )
assert( (tally {1,2} ? tally {1,1,1,2,4}) === symbol < )
assert( (tally {1,1,1,2,4,10} ? tally {1,2,11}) === incomparable )
assert( (tally {1,2,10} ? tally {1,1,1,2,4,11}) === incomparable )
assert( (tally {1,1,1,2,4} ? tally {1,1,1,2,4}) === symbol == )
assert( ( - (new VirtualTally from tally {1,2,3,4})) === new VirtualTally from {1 => -1, 2 => -1, 3 => -1, 4 => -1} )
assert( (r = (new VirtualTally from tally {1,1,1,2,4}) - (new VirtualTally from tally {1,2,3,4})) === new VirtualTally from {1 => 2, 3 => -1} )
assert( (r + new VirtualTally from tally {1,1,4}) === new VirtualTally from {4 => 1, 1 => 4, 3 => -1} )

assert( class(tally{1,2,3}+set{3,4,5}) === Tally )
assert( mutable( merge(new Type of List, new Type of Ring, first) ) )
assert( class((new VirtualTally from {1 => -1, 2 => -2, 3 => -3}) + tally {1,2,3}) === VirtualTally )

t = hashTable{(1, 1), (2, 1), (3, 2), (4, 3), (5, 5), (6, 8)}
assert(selectKeys(t, odd) === hashTable {(1, 1), (3, 2), (5, 5)})
assert(selectKeys(2, t, odd) === hashTable {(1, 1), (3, 2)})
assert(selectValues(t, odd) === hashTable {(1, 1), (2, 1), (4, 3), (5, 5)})
assert(selectValues(2, t, odd) === hashTable {(1, 1), (2, 1)})
assert(select(t, odd) === hashTable {(1, 1), (2, 1), (4, 3), (5, 5)})
assert(select(2, t, odd) === hashTable {(1, 1), (2, 1)})
assert(selectPairs(t, (k,v) -> odd(k+v)) === hashTable {(2, 1), (3, 2), (4, 3)})
assert(selectPairs(2, t, (k,v) -> odd(k+v)) === hashTable {(2, 1), (3, 2)})
assert(applyKeys(t, k -> k + 1) === hashTable{(2, 1), (3, 1), (4, 2), (5, 3), (6, 5), (7, 8)})
assert(applyValues(t, v -> v + 1) === hashTable{(1, 2), (2, 2), (3, 3), (4, 4), (5, 6), (6, 9)})
assert(applyPairs(t, (k, v) -> (k + 1, v + 1)) === hashTable{(2, 2), (3, 2), (4, 3), (5, 4), (6, 6), (7, 9)})
i = 0
scanKeys(t, k -> i += k)
assert Equation(i, 21)
scanValues(t, v -> i += 2*v)
assert Equation(i, 61)
scanPairs(t, (k, v) -> i += 3*k + 4*v)
assert Equation(i, 204)
assert any(t, (k, v) -> k == v)
assert not any(t, (k, v) -> k + v > 14)

ht = x -> new HashTable from x
t = new MutableHashTable from t
assert(ht selectKeys(t, odd) === hashTable {(1, 1), (3, 2), (5, 5)})
assert(ht selectKeys(2, t, odd) === hashTable {(1, 1), (3, 2)})
assert(ht selectValues(t, odd) === hashTable {(1, 1), (2, 1), (4, 3), (5, 5)})
assert(ht selectValues(2, t, odd) === hashTable {(1, 1), (2, 1)})
assert(ht select(t, odd) === hashTable {(1, 1), (2, 1), (4, 3), (5, 5)})
assert(ht select(2, t, odd) === hashTable {(1, 1), (2, 1)})
assert(ht selectPairs(t, (k,v) -> odd(k+v)) === hashTable {(2, 1), (3, 2), (4, 3)})
assert(ht selectPairs(2, t, (k,v) -> odd(k+v)) === hashTable {(2, 1), (3, 2)})
assert(ht applyKeys(t, k -> k + 1) === hashTable{(2, 1), (3, 1), (4, 2), (5, 3), (6, 5), (7, 8)})
assert(ht applyValues(t, v -> v + 1) === hashTable{(1, 2), (2, 2), (3, 3), (4, 4), (5, 6), (6, 9)})
assert(ht applyPairs(t, (k, v) -> (k + 1, v + 1)) === hashTable{(2, 2), (3, 2), (4, 3), (5, 4), (6, 6), (7, 9)})
i = 0
scanKeys(t, k -> i += k)
assert Equation(i, 21)
scanValues(t, v -> i += 2*v)
assert Equation(i, 61)
scanPairs(t, (k, v) -> i += 3*k + 4*v)
assert Equation(i, 204)
assert any(t, (k, v) -> k == v)
assert not any(t, (k, v) -> k + v > 14)

-- the function may modify the mutable hash table without affecting the result
u = new MutableHashTable from apply(10, i -> i => i)
assert(ht applyValues(u, v -> (u#14 = 14; v)) === hashTable apply(10, i -> i => i))
assert(#u == 11)
u = new MutableHashTable from apply(10, i -> i => i)
assert(ht selectPairs(u, (k, v) -> (u#14 = 14; even k)) === hashTable apply(0..4, i -> 2*i => 2*i))
assert(#u == 11)
u = new MutableHashTable from apply(10, i -> i => i)
i = 0
scanPairs(u, (k, v) -> (u#14 = 14; i += 1))
assert Equation(i, 10)
assert Equation(#u, 11)
u = new MutableHashTable from apply(10, i -> i => i)
i = 0
assert not any(u, (k, v) -> (u#14 = 14; i += 1; false))
assert Equation(i, 10)
assert Equation(#u, 11)
u = new MutableHashTable from apply(10, i -> i => i)
i = 0
assert BinaryOperation(symbol ===,
    ht combine(u, hashTable {0 => 1}, (a, b) -> (u#14 = 14; i += 1; a), times, plus),
    hashTable apply(10, i -> i => i))
assert Equation(i, 10)
assert Equation(#u, 11)
u = new MutableHashTable from apply(10, i -> i => i)
i = 0
assert BinaryOperation(symbol ===,
    combine(hashTable {0 => 1}, u, (a, b) -> (u#14 = 14; i += 1; b),
	(a, b) -> 1, times, plus),
    hashTable apply(10, i -> i => i))
assert Equation(i, 10)
assert Equation(#u, 11)
u = new MutableHashTable from {1 => 2}
assert BinaryOperation(symbol ===,
    merge(hashTable {1 => 1}, u, (a, b) -> (u#5 = 0; a + b)),
    hashTable {1 => 3})
assert Equation(#u, 2)
u = new MutableHashTable from {1 => 1}
assert BinaryOperation(symbol ===,
    merge(u, hashTable apply(10, i -> i => i), (a, b) -> (u#5 = 0; a + b)),
    hashTable apply(10, i -> i => if i == 1 then 2 else i))
assert Equation(#u, 2)

x = set(1..10)
assert(select(x, odd) === set {1, 3, 5, 7, 9})
assert(select(2, x, odd) == set {1, 3})

assert(hashTable ((0, 1), (1, 2)) === hashTable {(0, 1), (1, 2)})

-- Local Variables:
-- compile-command: "make -C $M2BUILDDIR/Macaulay2/packages/Macaulay2Doc/test hashtables.out"
-- End:
