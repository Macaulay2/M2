TEST /// -- c.f. https://github.com/Macaulay2/M2/issues/1358
  R = QQ[x,y,z]
  I = ideal(z^2-y,y*z-x,y^2-x*z)
  M = coker (res I).dd_2
  F = sheaf(Spec R, M)
  assert(M == HH^0(F))
  assert(0 == HH^1(F))
///

TEST /// -- dual maps on named endpoints, including a proper tail and a nonzero degree
    R=QQ[x,y,z]; X=Proj R; F=sheaf(X,R^{1,0}); G=sheaf(X,R^{2,1,0})
    a=map(module G,module F,{{x,x*y},{1,y},{0,2}},Degree=>{0}); f=sheaf(X,a)
    T=truncate(3,module F,MinimalGenerators=>false); ft=map(G,F,a*inducedMap(module F,T),3)
    h=dual ft; assert(source h===dual G and target h===dual F)
    assert(h==map(dual F,dual G,transpose a) and h==dual f and isWellDefined h)
    g=z*id_G; assert(degree dual g=={1} and dual(g*ft)==h*dual g)
    assert(dual(id_F)==id_(dual F) and dual(h)==ft)
    P=sheaf(X,comodule ideal(x,y)); v=dual(z*id_P)
    assert(source v===dual P and target v===dual P and v==0 and degree v=={1})
///

TEST /// -- evaluate the dual of a nonfree map and invert a genuine tail on a double point
    S=QQ[x,t]; R=S/ideal(x^2); X=Proj R; P=sheaf(X,comodule ideal R_0); L=P(-1)
    E=P++P; M=module E; a=map(M,M,{{1,2},{3,4}}); f=sheaf(X,a); h=dual f
    assert(dual P!=0 and source h===dual E and target h===dual E)
    -- Pulling back each functional evaluates it on the columns of a.
    B=gens module dual E; j=inducedMap(module dual E,source matrix h)
    assert(B*cover(matrix h)==transpose(cover a)*B*cover j)
    d=dual(f,MinimalGenerators=>false); assert(source d===dual E and target d===dual E and d==h)
    d=dual(f,DegreeLimit=>6,Strategy=>Syzygies); assert(source d===dual E and target d===dual E and d==h)
    assert(try (dual(id_P,DegreeLimit=>0,Strategy=>Syzygies); false) else true)
    assert(dual(id_P,DegreeLimit=>1,Strategy=>Syzygies)==id_(dual P))
    -- The inverse of multiplication by t exists only on Proj.
    u=map(P,L,map(module P,module L,{{R_1}},Degree=>{0})); v=inverse u
    assert(numcols basis(0,Hom(module P,module L))==0)
    assert(source dual v===dual L and target dual v===dual P)
    assert(dual(v)*dual(u)==id_(dual P) and dual(u)*dual(v)==id_(dual L))
    O=OO_X^1; c=inducedMap(dual P,sheafHom(P,O)); e=inducedMap(dual L,sheafHom(L,O))
    assert((dual v)*e==c*sheafHom(v,O))
///

TEST /// -- the order of bounded Hom strategies preserves the requested sheaf action
    checkOrder=(R,strategies)->(
        X:=Proj R; P:=sheaf(X,comodule ideal R_0); O:=OO_X^1; f:=id_P; g:=id_O;
        scan(strategies,s->(
            H:=sheafHom(P,O,DegreeLimit=>0,Strategy=>s);
            h:=sheafHom(f,g,DegreeLimit=>0,Strategy=>s);
            assert(source h===H and target h===H and h==id_H);
            assert((h==0)===(s===Syzygies)))))
    A=QQ[x,t]; B=QQ[u,v]
    checkOrder(A/ideal x^2,{Default,Syzygies,Default})
    checkOrder(B/ideal u^2,{Syzygies,Default,Syzygies})
///
