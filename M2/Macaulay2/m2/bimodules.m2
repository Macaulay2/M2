isBimodule = method()
isBimodule Module := Boolean => (M) -> M.cache.isBimodule ??= (
    R := ring M;
    if isCommutative R or isFreeModule M then return true;

    mrels := relations M;
    relentries := entries mrels;
    mgens := generators M;
    genentries := entries mgens;

    -- all multiplications are between ring elements so no tensor products are involved
    all(generators ring M, r -> (
        (mrels == 0 or isSubset(image matrix(relentries * r), image mrels)) and
            (mgens == 0 or isSubset(image matrix(genentries * r), image mgens))
    ))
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