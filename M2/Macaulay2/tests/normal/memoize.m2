fib = memoize( n -> if n <= 1 then 1 else fib(n-1) + fib(n-2) )
assert ( fib 10 == 89 )

a = 0
f = memoize ( x -> ( a = a + 1; true ))
f 1
f 2
f 3
f 1
f 2
f 3
f 1
f 2
f 3
assert( a == 3 )
assert instance(memoizeValues f, MutableHashTable)
assert (# (memoizeValues f) === 3)
memoizeClear f
assert (# (memoizeValues f) === 0)
