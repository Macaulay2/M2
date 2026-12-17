assert ( class (x->x) === FunctionClosure )
assert ( class any === CompiledFunction )
assert ( class depth === MethodFunction )

stream = (action,state) -> () -> (state, stream(action, action state))
fib = stream( (i,j) -> (j,i+j), (0,1))
scan(1 .. 22, i -> fib = last fib())
assert( first fib() === (17711, 28657) )
