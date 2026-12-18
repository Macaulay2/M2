-- A finite cutoff is the last known ambient term. The zero returned by
-- Complex outside its displayed range is usable at a genuine endpoint.
equivalenceDegrees := E -> (
    C := E#"complex";
    V := E#"target";
    (min(min C,min V),min(max(max C,max V),E#"sourceThrough",E#"targetThrough")))

equationResult := residual -> if residual == 0 then true else residual

homotopyEquation := (X,j,composite,H,bound,side,name) -> (
    if X_j == 0 then return true;
    if j == bound then return (
        "needs d_" | side | " in degree " | toString(j+1) |
        " and " | name | " in degree " | toString j);
    equationResult(id_(X_j) - composite - X.dd_(j+1)*H_j - H_(j-1)*X.dd_j))

equivalenceEquations := (E,j) -> (
    C := E#"complex";
    V := E#"target";
    p := E#"p";
    i := E#"i";
    hashTable {
        "p" => equationResult(V.dd_j*p_j - p_(j-1)*C.dd_j),
        "i" => equationResult(C.dd_j*i_j - i_(j-1)*V.dd_j),
        "sourceHomotopy" => homotopyEquation(C,j,i_j*p_j,E#"h",E#"sourceThrough","C","h"),
        "targetHomotopy" => homotopyEquation(V,j,p_j*i_j,E#"k",E#"targetThrough","V","k")
    })

checkHomotopyEquivalence = method(TypicalValue => HashTable)
checkHomotopyEquivalence(HomotopyEquivalence,ZZ) := HashTable => (E,j) -> (
    -- The constructor checks component types even with Check=>false.
    -- A one-degree query only needs the maps occurring in these equations.
    if j > min(E#"sourceThrough",E#"targetThrough") then
        error "requested degree exceeds the available homotopy equivalence data";
    equivalenceEquations(E,j))

equivalenceFirstFailure = E -> (
    (lo,hi) := equivalenceDegrees E;
    for j from lo to hi do (
        eqs := equivalenceEquations(E,j);
        for name in {"p","i","sourceHomotopy","targetHomotopy"} do
            if instance(eqs#name,Matrix) then return (j,name));
    null)

isWellDefined HomotopyEquivalence := Boolean => E ->
    equivalenceDataValid E and equivalenceFirstFailure E === null

isNormalizedContraction = method(TypicalValue => Boolean)
isNormalizedContraction HomotopyEquivalence := Boolean => E -> (
    if not isWellDefined E then return false;
    V := E#"target";
    p := E#"p";
    i := E#"i";
    h := E#"h";
    k := E#"k";
    s := E#"sourceThrough";
    t := E#"targetThrough";
    (lo,hi) := equivalenceDegrees E;
    for j from lo to hi do (
        if p_j*i_j != id_(V_j) then return false;
        if j+1 <= t and k_j != 0 then return false;
        if j+1 <= s and h_j*i_j != 0 then return false;
        if j+1 <= min(s,t) and p_(j+1)*h_j != 0 then return false;
        if j+2 <= s and h_(j+1)*h_j != 0 then return false);
    true)
