isBimodule = method()
isBimodule Module := Boolean => (M) -> M.cache.isBimodule ??= (
    R := ring M;
    if isCommutative R then return true;

    mrels := image relations M;
    mgens := image generators M;
    all(generators ring M, r -> isSubset(mrels*r, mrels) and isSubset(mgens * r, mgens))
);

-- compute the natural right multiplication product m * r
rightmultiply = method()
rightmultiply(Matrix, RingElement) := Matrix => (m, r) -> (
    M := target m;
    if not isBimodule M then error "rightmultiply: requires a bimodule";

    -- in general this is not well-defined but we quotient the ambiguity away below
    ambientMap := inducedMap(ambient M, M, Verify => false);
    -- the correct multiplication comes from working in the image it is not
    -- enough to work in the cover with just the coefficients
    (ambientMap * m) * r // ambientMap
)