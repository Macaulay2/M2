isBimodule = method()
isBimodule Module := Boolean => (M) -> M.cache.isBimodule ??= (
    R := ring M;
    if isCommutative R then return true;
    if isSkewCommutative R and isHomogeneous M then return true;

    mrels := image relations M;
    mgens := image generators M;
    all(generators ring M, r -> isSubset(mrels*r, mrels) and isSubset(mgens * r, mgens))
);

-- compute the natural right multiplication product m * r
rightmultiply = method()
rightmultiply(Matrix, RingElement) := Matrix => (m, r) -> (
    M := target m;
    if not isBimodule M then error "rightmultiply: requires a bimodule";

    -- in general this is not well-defined
    ambientMap := inducedMap(ambient M, M, Verify => false);
    -- using this map is ok becuase the ambiguity introduced is immediately quotiented away
    (ambientMap * m) * r // ambientMap
)
