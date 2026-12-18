-- sosdecTernary of the zero form is an error.
R = QQ[x,y,z];
assert(try (sosdecTernary(0_R); false) else true);
