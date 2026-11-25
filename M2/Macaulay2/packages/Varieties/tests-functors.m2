-- TODO: perhaps move these to the documentation
TEST ///
  -- The following examples appear in:
  -- Gregory G. Smith, Computing global extension modules,
  -- Journal of Symbolic Computation, 29 (2000) 729-746.

  -- Example 4.1: the bounds can be sharp.
  S = QQ[w,x,y,z];
  X = Proj S;
  I = monomialCurveIdeal(S,{1,3,4})
  N = S^1/I;
  assert(Ext^1(OO_X,N^~(>=-1)) == prune truncate(-1,Ext^1(truncate(1,S^1),N)))
  assert(Ext^1(OO_X,N^~(>= 0)) == prune truncate(0,Ext^1(truncate(2,S^1),N)))
  assert(Ext^1(OO_X,N^~(>= 0)) != prune truncate(0,Ext^1(truncate(1,S^1),N)))

  -- Example 4.2: locally free sheaves and global Ext.
  S = ZZ/32003[u,v,w,x,y,z];
  I = minors(2,genericSymmetricMatrix(S,u,3));
  X = variety I;
  R = ring X;
  Omega = cotangentSheaf X;
  OmegaDual = dual Omega;
  assert(Ext^1(OmegaDual, OO_X^1(>= 0)) == Ext^1(OO_X^1, Omega(>= 0)))

  -- Example 4.3: Serre-Grothendieck duality.
  S = QQ[v,w,x,y,z];
  X = variety ideal(w*x+y*z,w*y+x*z);
  R = ring X;
  omega = OO_X^{-1};
  G = sheaf cokernel genericSymmetricMatrix(R,R_0,2);
  assert(Ext^2(G,omega) == dual HH^0(G))
  assert(Ext^1(G,omega) == dual HH^1(G))
  assert(Ext^0(G,omega) == dual HH^2(G))
///

TEST /// -- Ext^1 transports the nonsplit extension on a double point
  S=QQ[x,t]; R=S/(x^2); X=Proj R
  O=OO_X^1; K=sheaf(X,R^1/ideal R_0); L=K(-1)
  i=map(O,L,map(module O,module L,{{R_0}}))
  p=map(K,O,map(module K,module O,1))
  f=2*id_K; g=3*id_L; V=Ext^1(K,L)
  exact=(p,i)->isInjective i and isSurjective p and p*i==0 and homology(p,i)==0
  assert(rank V==1 and exact(p,i))
  -- For a lift w of 1 in K, x*w is the kernel generator times the class.
  relation=map(R^1,R^{-1},{{R_0}})
  classOf=(w,j)->(
      b:=w*relation; c:=b // matrix j;
      assert(matrix j*c==b); sub(c_(0,0),QQ))
  one=id_(module O)
  assert(classOf(one,i)==1)

  P=pullback(p,f); (a,b)=toSequence P.cache.pullbackMaps
  assert(p*a==f*b)
  liftOne=matrix p // matrix b
  legs=matrix a || matrix b
  inj=matrix i || map(module K,module L,0)
  ip=map(P,L,inj // legs)
  assert(matrix b*liftOne==matrix p and legs*matrix ip==inj and exact(b,ip))
  pushClass=(j,proj,w,g)->(
      Q:=pushout(j,g); (u,v):=toSequence Q.cache.pushoutMaps;
      q:=quotient'(proj | map(K,L,0),u | v);
      assert(u*j==v*g and q*u==proj and exact(q,v)); classOf(matrix u*w,v))
  pull=classOf(liftOne,ip); post=pushClass(i,p,one,g); both=pushClass(ip,b,liftOne,g)
  assert(pushClass(i,p,one,0*g)==0 and Ext^1(K,0*g)==0)
  assert((pull,post,both)==(2,3,6))
  assert(Ext^1(f,L)==pull*id_V and Ext^1(K,g)==post*id_V and Ext^1(f,g)==both*id_V)
///
