-- An ordinary coefficient module lies in homological degree zero.  Each
-- action acts on the original inputs and leaves the final coefficient alone.
tensorCoefficientModule := (F,N) -> (
    A := F#"algebra";
    if ring N =!= A#"ring" then error "expected a coefficient module over the base ring of the A-infinity algebra";
    C := F#"natural";
    V := complex(for j from min C to max C list C_j ** N, Base => min C);
    shifted := class F === SAInfMod;
    ops := applyPairs(F#"mm",(k,f) -> (
        -- The old operation tensored with id_N uses (A ** F) ** N.
        -- Identify its ordered generators with those of A ** (F ** N).
        inputs := apply(drop(k,-1),j -> A#"natural"_j) | {V_(last k)};
        out := sum k + (if shifted then -1 else #k-2);
        (k,map(V_out,tensor inputs,f ** N,Degree => degree f))));
    new (class F) from {"algebra" => A, "natural" => V, "mm" => ops, cache => scalarExtensionCache F})

AInfMod ** Module := AInfMod => tensorCoefficientModule
SAInfMod ** Module := SAInfMod => tensorCoefficientModule
AInfAlg ** Module := AInfMod => (A,N) -> (aInfMod A) ** N
SAInfAlg ** Module := SAInfMod => (A,N) -> (sAInfMod A) ** N

Module ** AInfMod := Module ** AInfAlg := AInfMod => (N,X) -> X ** N
Module ** SAInfMod := Module ** SAInfAlg := SAInfMod => (N,X) -> X ** N
