assert ( class (x->x) === FunctionClosure )
assert ( class any === CompiledFunction )
assert ( class depth === MethodFunction )

stream = (action,state) -> () -> stream(action, action state)
fib = stream( (i,j) -> (j,i+j), (0,1))
scan(1 .. 22, i -> fib = fib())
