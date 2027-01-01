--		Copyright 1994 by Daniel R. Grayson

use arithmetic;
use system;

export concatenate(x:array(string)):string := (
     n := 0;
     foreach y in x do n = n + length(y);
     new string len n do foreach y in x do foreach z in y do provide z);
export between(s:string,x:array(string)):string := (
     if length(x) == 0
     then ""
     else if length(x) == 1 then x.0
     else concatenate(new array(string) len 2*length(x)-1 do foreach y in x do (provide y; provide s)));

export (s:string) + (t:string) : string := join(s,t);
export (s:string) + (c:char) : string := join(s,string(c));
export (c:char) + (t:string) : string := join(string(c),t);

export reverse(s:string):string := (
	n := length(s);
	new string len n do ( n = n-1 ; provide s.n));
export newstring(i:int):string := new string len i do provide ' ';
export (s:string) === (t:string) : bool := (
     if s==t then return true;
     if length(s) != length(t) then return false;
     foreach c at i in s do if c != t.i then return false;
     return true;
     );
export strchr(s:string,c:char):bool := (
     foreach b in s do if b == c then return true;
     false);

export (s:string) < (t:string) : bool := strcmp(s,t) == -1;
export (s:string) >= (t:string) : bool := !(s<t);
export (s:string) > (t:string) : bool := t<s;
export (s:string) <= (t:string) : bool := !(t<s);
export hash(s:string):hash_t := (
     h := hash_t(0);
     foreach c in s do h = 31*h + int(c);
     h & 0x7fffffff
     );

export index(s:string,offset:int):int := (
     i := offset;
     while i < length(s) do if '\n' == s.i then return i else i=i+1;
     -1);     
export index(s:string,offset:int,c:char):int := (
     i := offset;
     while i < length(s) do if c == s.i then return i else i=i+1;
     -1);     
export match(s:string,i:int,t:string):bool := (
     m := length(s);
     n := length(t);
     j := 0;
     while i < m && j < n do if s.i != t.j then return false else (i=i+1; j=j+1);
     j == n);
export index(s:string,offset:int,sep:string):int := (
     i := offset;
     while i < length(s) do if match(s,i,sep) then return i else i=i+1;
     -1);
export index(s:string,offset:int,c:char,d:char):int := (
     i := offset;
     while i+1 < length(s) do if c == s.i && d==s.(i+1) then return i else i=i+1;
     -1);     

export utf8charlength(c0:char):int := (
    c := int(uchar(c0));
    if (c & 0x80) == 0 then 1
    else if (c & 0xe0) == 0xc0 then 2
    else if (c & 0xf0) == 0xe0 then 3
    -- else if (c & 0xf8) == 0xf0 then 4
    else 4
);

export UTF8_VALID ::= 0;
export UTF8_INVALID ::= 1;
export UTF8_TRUNCATED ::= 2;

export checkUTF8(s:string):int := (
     n := length(s);
     i := 0;
     while i < n do (
	  c := int(uchar(s.i));
	  if c < 0x80 then i = i + 1
	  else (
	       if c < 0xc2 || c > 0xf4 then return UTF8_INVALID;
	       width := utf8charlength(s.i);
	       if n - i < width then return UTF8_TRUNCATED;
	       -- Exclude overlong encodings, surrogates, and values above U+10FFFF.
	       lo := if c == 0xe0 then 0xa0 else if c == 0xf0 then 0x90 else 0x80;
	       hi := if c == 0xed then 0x9f else if c == 0xf4 then 0x8f else 0xbf;
	       d := int(uchar(s.(i+1)));
	       if d < lo || d > hi then return UTF8_INVALID;
	       for j from 2 to width-1 do (
		    d = int(uchar(s.(i+j)));
		    if (d & 0xc0) != 0x80 then return UTF8_INVALID;
		    );
	       i = i + width;
	       )
	  );
     UTF8_VALID);

export utf8width(s:string):int := (
     n := length(s);
     i := 0;
     l := 0;
     while i < n do (
	  l = l + 1;
	  i = i + utf8charlength(s.i);
     );
     l
);

export utf8substr(s:string,start:int,wid:int):string := ( -- compared to substr, start and wid are in utf8 characters, not bytes
     i := 0;
     for j from 0 to start-1 do (
	  if i >= length(s) then break;
	  i = i + utf8charlength(s.i);
	  );
     start1 := i;
     for j from 0 to wid-1 do (
	  if i >= length(s) then break;
	  i = i + utf8charlength(s.i);
	  );
     substr(s,start1,i-start1)
);

export utf8characters(s:string):array(string) := (
     i := 0; j := 0; l := length(s);
     new array(string) len utf8width(s) do for k from 0 to utf8width(s)-1 do provide (
          i = i+j;
	  j = utf8charlength(s.i);
	  substr(s,i,j)
     ))

-- Local Variables:
-- compile-command: "echo \"make: Entering directory \\`$M2BUILDDIR/Macaulay2/d'\" && make -C $M2BUILDDIR/Macaulay2/d strings.o "
-- End:
