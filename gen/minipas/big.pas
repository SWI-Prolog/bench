program big;
var g0, g1, g2, g3, total : int;
var tab : array[64] of int;
function f1(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := (((76 - g3) - (27 * loc[6 mod 8])) + (loc[2 mod 8] - 34));
  g1 := -(20);
  x := (-((y + loc[1 mod 8])) + ((g3 + 59) * -(g1)));
  g1 := g3;
  tab[(x + 64) mod 64] := ((45 + g3) + (loc[6 mod 8] + 63));
  g1 := ((-(64) - (50 + loc[7 mod 8])) - ((loc[3 mod 8]  div 1 + g1) + (x  div 1 + 63)));
  g1 := (-((y * 84)) - g3);
  tab[(x + 64) mod 64] := ((36 + 46) - (g3  div 1 + 94));
  return x + y
end;
function f2(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f1(((y * g1) + (40 * g3)), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := (-(g3)  div 1 + (x - 19)); tab[(x + 64) mod 64] := -((86 + 85)) end;
  for k := 0 to 3 do begin loc[k] := -(g1); g1 := (((95 + g1) * (loc[7 mod 8] - 61)) + ((6 + 18)  div 1 + (67 + 18))) end;
  x := x + f1(((x  div 1 + loc[9 mod 8]) - (y * g3)), 1) mod 7;
  return x + y
end;
function f3(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := (((g3 + x)  div 1 + g3)  div 1 + -((loc[7 mod 8] + 41)));
  y := y - (-((84 + 51))) mod 5;
  if (-(g3) - (g1 + g3)) < ((21 * x) * -(loc[1 mod 8])) then x := x + f2(-((x  div 1 + 3)), 1) mod 7 else x := x + f2(((93 + y) * (92 + 20)), 1) mod 7;
  x := x + f2(98, 1) mod 7;
  if ((x + x) * (y  div 1 + y)) >= ((22  div 1 + 41) + (g3  div 1 + 36)) and not (-(g3) = 0) then x := x + f2(((g3  div 1 + g3)  div 1 + (78  div 1 + 3)), 1) mod 7 else x := (-(-(39)) * -((loc[3 mod 8] - x)));
  x := x + f2(y, 1) mod 7;
  return x + y
end;
function f4(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f2(27, 1) mod 7;
  x := x + f2(((39 + g1) - x), 1) mod 7;
  g1 := (((80  div 1 + g1) - 68) * -((y + x)));
  for k := 0 to 3 do begin loc[k] := (loc[3 mod 8]  div 1 + (g1 - g1)); x := x + f2(((x + 37) * -(y)), 1) mod 7 end;
  y := y - ((-(85) * (loc[5 mod 8]  div 1 + 76))) mod 5;
  g1 := -((-(y) + y));
  for k := 0 to 3 do begin loc[k] := -(73); g1 := (((49 + g3) + g3) * ((loc[8 mod 8] * g1) + (g3 + loc[6 mod 8]))) end;
  x := x + f2((loc[0 mod 8]  div 1 + -(g3)), 1) mod 7;
  return x + y
end;
function f5(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (g1) mod 5;
  x := -(g3);
  for k := 0 to 3 do begin loc[k] := loc[4 mod 8]; for k := 0 to 3 do begin loc[k] := ((loc[8 mod 8] - loc[8 mod 8]) + (29 - loc[1 mod 8])); y := y - (((37 - g3) * (loc[9 mod 8] - loc[8 mod 8]))) mod 5 end end;
  y := y - (-((2 * g3))) mod 5;
  y := y - ((loc[5 mod 8] * (55  div 1 + g3))) mod 5;
  if (-(g1)  div 1 + (g3 + g1)) < (loc[3 mod 8] + (41 + y)) then x := x + f2(-((x  div 1 + 40)), 1) mod 7 else y := (42 + -((g3  div 1 + 30)));
  return x + y
end;
function f6(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (g1) mod 5;
  for k := 0 to 3 do begin loc[k] := ((x + g1) + g3); x := x + f5(-((loc[3 mod 8]  div 1 + 66)), 1) mod 7 end;
  tab[(x + 64) mod 64] := ((loc[0 mod 8] + 92) * y);
  for k := 0 to 3 do begin loc[k] := y; x := x + f5(((loc[6 mod 8]  div 1 + 2) - -(g3)), 1) mod 7 end;
  if -((g1 * g3)) = x and not ((65 + 80) = 0) then tab[(x + 64) mod 64] := (loc[2 mod 8] + -(93)) else for k := 0 to 3 do begin loc[k] := 13; y := y - (96) mod 5 end;
  x := x + f5(-((18 * x)), 1) mod 7;
  y := -((-(43)  div 1 + (g1 + g3)));
  return x + y
end;
function f7(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f5(loc[2 mod 8], 1) mod 7;
  tab[(x + 64) mod 64] := (-(g3) - (g3  div 1 + loc[0 mod 8]));
  x := -(-((g3 + loc[4 mod 8])));
  if ((57  div 1 + g1)  div 1 + (y  div 1 + 29)) >= (53  div 1 + (y - 11)) then y := y - (((g3 + loc[1 mod 8]) + (y * g3))) mod 5 else g1 := (((g3 * x) * (g1 + 20))  div 1 + (99  div 1 + 84));
  y := 87;
  x := x + f5(((g3  div 1 + g3) + -(g3)), 1) mod 7;
  return x + y
end;
function f8(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := (-(g3) + (42  div 1 + y)); if ((loc[8 mod 8] - x) - -(x)) > (40  div 1 + g1) then y := y - ((loc[3 mod 8] - (g1 + 66))) mod 5 else tab[(x + 64) mod 64] := x end;
  if 54 > (-(9) - (28 * g3)) then x := x + f5(-((66 * 81)), 1) mod 7 else y := y - (((y  div 1 + y) * y)) mod 5;
  for k := 0 to 3 do begin loc[k] := (-(loc[5 mod 8]) - loc[7 mod 8]); tab[(x + 64) mod 64] := (-(g3) * -(g3)) end;
  y := y - (((53 + g3) + (loc[9 mod 8]  div 1 + g1))) mod 5;
  g1 := -((67 + 59));
  return x + y
end;
function f9(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (loc[3 mod 8]) mod 5;
  for k := 0 to 3 do begin loc[k] := (-(19)  div 1 + (loc[3 mod 8] * 72)); if ((y  div 1 + 32) * (loc[0 mod 8] + g3)) >= x then y := y - (((g3  div 1 + 41) * -(x))) mod 5 else y := y - ((-(g1) - -(g3))) mod 5 end;
  for k := 0 to 3 do begin loc[k] := g1; x := x + f8(((61 + loc[0 mod 8])  div 1 + (g3  div 1 + 68)), 1) mod 7 end;
  tab[(x + 64) mod 64] := (-(g3) - (x + 5));
  x := (-((x + 36)) - ((loc[2 mod 8] + loc[4 mod 8]) + (47 - loc[1 mod 8])));
  return x + y
end;
function f10(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := loc[6 mod 8];
  tab[(x + 64) mod 64] := ((loc[6 mod 8]  div 1 + 26) * (loc[5 mod 8] + g3));
  tab[(x + 64) mod 64] := -((loc[9 mod 8] * 85));
  for k := 0 to 3 do begin loc[k] := -((44 - x)); x := -(((x  div 1 + g3)  div 1 + 1)) end;
  x := x + f8(((x - loc[9 mod 8]) + y), 1) mod 7;
  return x + y
end;
function f11(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (((x * 84) + (y * x))) mod 5;
  x := x + f8(-((g3 - 76)), 1) mod 7;
  x := g3;
  y := y - (((g3 + 92) + (y  div 1 + g3))) mod 5;
  y := (-((75 * g1)) + ((x - loc[3 mod 8]) + 96));
  return x + y
end;
function f12(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if 32 = (x  div 1 + (y + 2)) then if loc[7 mod 8] <> ((g1 - y) + (y + y)) then y := y - (((loc[7 mod 8]  div 1 + g3) - (56 - 34))) mod 5 else y := y - ((x - -(39))) mod 5 else tab[(x + 64) mod 64] := -((loc[5 mod 8]  div 1 + 76));
  y := (32 + -((58  div 1 + g1)));
  tab[(x + 64) mod 64] := y;
  y := y - ((g1 + -(y))) mod 5;
  return x + y
end;
function f13(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := (-(x) + ((g3 + g3) + (y * 76)));
  y := y - (x) mod 5;
  x := x + f11(((88  div 1 + g1) + (g1 + loc[5 mod 8])), 1) mod 7;
  g1 := (-((g1 + g3))  div 1 + (g3 + (28 - g1)));
  y := y - (loc[6 mod 8]) mod 5;
  return x + y
end;
function f14(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (((y * 44) * (g1 * loc[4 mod 8]))) mod 5;
  for k := 0 to 3 do begin loc[k] := (10 * (x  div 1 + 15)); for k := 0 to 3 do begin loc[k] := -(76); y := y - ((g3 + -(g3))) mod 5 end end;
  y := y - (-((x - 64))) mod 5;
  y := y - (((y + loc[9 mod 8])  div 1 + (x + 66))) mod 5;
  x := (((g3 + x) - (17 + 67)) * (-(62)  div 1 + -(x)));
  y := y - (-(g1)) mod 5;
  if -((g3 - g1)) = 99 then x := x + f11(((49 - g3) - (98  div 1 + x)), 1) mod 7 else y := -(23);
  y := -(((x * y) * (loc[7 mod 8] - loc[0 mod 8])));
  return x + y
end;
function f15(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f14(y, 1) mod 7;
  tab[(x + 64) mod 64] := g3;
  g1 := loc[9 mod 8];
  for k := 0 to 3 do begin loc[k] := ((78  div 1 + 25) + g3); x := -(26) end;
  y := y - (((loc[1 mod 8]  div 1 + y) - 4)) mod 5;
  return x + y
end;
function f16(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if -((g1  div 1 + loc[1 mod 8])) < ((y + x) + (y - x)) then tab[(x + 64) mod 64] := -((x  div 1 + loc[4 mod 8])) else g1 := (-(-(g3)) - -((x - loc[5 mod 8])));
  tab[(x + 64) mod 64] := ((50  div 1 + g3) - loc[8 mod 8]);
  if -((51  div 1 + 95)) <> ((loc[9 mod 8] * 39)  div 1 + (g3 + loc[9 mod 8])) then x := 7 else x := 66;
  if -(-(g1)) >= -(-(54)) then x := -(((g1 + 47) + 93)) else g1 := (-((y + loc[3 mod 8])) + (loc[2 mod 8]  div 1 + (x * x)));
  for k := 0 to 3 do begin loc[k] := -(-(g1)); tab[(x + 64) mod 64] := (loc[5 mod 8]  div 1 + (x - 6)) end;
  x := x + f14((4 + (y - y)), 1) mod 7;
  y := y - (-((g3 - loc[6 mod 8]))) mod 5;
  return x + y
end;
function f17(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := ((4 * (y * 73))  div 1 + ((g1 + 53) + (g3 * 95)));
  tab[(x + 64) mod 64] := ((75 + g3)  div 1 + 11);
  tab[(x + 64) mod 64] := 12;
  x := x + f14(((30 + loc[7 mod 8]) - -(g3)), 1) mod 7;
  tab[(x + 64) mod 64] := ((41 * 34) * -(x));
  g1 := g3;
  tab[(x + 64) mod 64] := (-(loc[3 mod 8]) - 34);
  return x + y
end;
function f18(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := -(g3); y := (((81 - loc[7 mod 8]) - x)  div 1 + (-(g3) + (37  div 1 + loc[4 mod 8]))) end;
  if -((x + x)) < x then y := y - (-(19)) mod 5 else tab[(x + 64) mod 64] := ((g3 * x) + 31);
  tab[(x + 64) mod 64] := ((42  div 1 + 85) + loc[9 mod 8]);
  if ((27 - 65)  div 1 + (g3 * 24)) > -((loc[6 mod 8]  div 1 + 60)) and not (g3 = 0) then y := y - (((x + 22) + (76 * loc[9 mod 8]))) mod 5 else x := x + f17((81 * g3), 1) mod 7;
  g1 := -((-(51) - (17  div 1 + g3)));
  tab[(x + 64) mod 64] := (loc[8 mod 8] + (33 * g1));
  x := (-((9 * 59)) - ((x * 71) - -(y)));
  x := x + f17(loc[8 mod 8], 1) mod 7;
  return x + y
end;
function f19(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := g3;
  for k := 0 to 3 do begin loc[k] := (-(y) - -(g1)); tab[(x + 64) mod 64] := (-(86) * (x  div 1 + 63)) end;
  x := ((93 * (g3 + g3)) - -((loc[3 mod 8] * x)));
  x := ((-(g3) + -(49))  div 1 + ((84 + g1) + (g1 + g1)));
  g1 := (((loc[0 mod 8]  div 1 + x) + -(79)) + -((y + 55)));
  return x + y
end;
function f20(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y;
  y := (((y  div 1 + g1) + (g1 + x)) + 12);
  for k := 0 to 3 do begin loc[k] := ((loc[8 mod 8] + 6) + (18 + g3)); y := y - (((g1 + x)  div 1 + (52 + 6))) mod 5 end;
  y := y - (((x * g3) + (g3  div 1 + g1))) mod 5;
  y := y - ((g1  div 1 + (47 - g3))) mod 5;
  x := x + f17(((31 + 2) + (loc[4 mod 8]  div 1 + g3)), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := ((g3 + g1) + (loc[6 mod 8] - loc[1 mod 8])); for k := 0 to 3 do begin loc[k] := ((g1 * g1) * g3); x := (28 + -(-(x))) end end;
  return x + y
end;
function f21(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((70 - loc[8 mod 8]) - -(g3)) >= ((g1 * y) * y) and not ((76 + g3) = 0) then y := (((16 + y)  div 1 + (14 * y)) + ((g1 + x) + (y + 48))) else for k := 0 to 3 do begin loc[k] := -((loc[5 mod 8] + y)); y := y - (((x + 19) - (g3  div 1 + g3))) mod 5 end;
  for k := 0 to 3 do begin loc[k] := (-(g3) + y); y := (((g3 + g3) + -(g1)) - 59) end;
  y := -(-(y));
  if ((loc[9 mod 8]  div 1 + g3) - loc[8 mod 8]) <= -(-(g3)) then y := loc[2 mod 8] else x := (19 - (-(15) * (g1 + g3)));
  y := y - (((55 + g1) + (16 + x))) mod 5;
  tab[(x + 64) mod 64] := (-(95)  div 1 + (81  div 1 + y));
  x := ((-(g1) + -(loc[1 mod 8])) + (-(97) * (loc[9 mod 8] + y)));
  y := y - (((g1 * 59)  div 1 + (g3 + 72))) mod 5;
  return x + y
end;
function f22(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (((g1 + g3) + (22 - 87))) mod 5;
  if -((y + g3)) < -(g3) then x := x + f20(-((71 + 69)), 1) mod 7 else x := x + f20(loc[0 mod 8], 1) mod 7;
  y := y - (-(-(g3))) mod 5;
  if ((g3 + y) + (2 - g3)) >= (g3 + (24 + g3)) then tab[(x + 64) mod 64] := ((86 + 43) - (x + x)) else if -(57) > -((g3 + x)) then y := y - (((g1  div 1 + 79)  div 1 + (y * 65))) mod 5 else y := x;
  for k := 0 to 3 do begin loc[k] := ((g3  div 1 + 1)  div 1 + (85 + g3)); g1 := -(((g3 + g1) + (g3 + 33))) end;
  y := (((x - x)  div 1 + (loc[4 mod 8] + x))  div 1 + -(17));
  return x + y
end;
function f23(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((62  div 1 + 49) + -(g1)); tab[(x + 64) mod 64] := (loc[6 mod 8] + -(93)) end;
  y := y - ((-(22) + (98 + y))) mod 5;
  for k := 0 to 3 do begin loc[k] := ((x + g3) + (g1 + y)); x := x + f20(y, 1) mod 7 end;
  y := -(((35  div 1 + 19) * -(loc[6 mod 8])));
  y := -(82);
  y := y - ((y  div 1 + (g1 * g3))) mod 5;
  return x + y
end;
function f24(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := ((51 + 12)  div 1 + (99 + 35));
  x := x + f23(((10 + 6)  div 1 + -(g3)), 1) mod 7;
  tab[(x + 64) mod 64] := -((7  div 1 + loc[1 mod 8]));
  if -(-(g3)) <= (g1 + (29 - 71)) then g1 := (y  div 1 + 1) else if loc[5 mod 8] >= ((39  div 1 + loc[7 mod 8]) * (66 * g3)) then y := y - (-(-(x))) mod 5 else tab[(x + 64) mod 64] := ((92 + g3) + y);
  tab[(x + 64) mod 64] := g1;
  return x + y
end;
function f25(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((g1  div 1 + g1) + (g3 - g1)); tab[(x + 64) mod 64] := -((g1  div 1 + 58)) end;
  tab[(x + 64) mod 64] := ((g1 + 96)  div 1 + (g1 - 84));
  for k := 0 to 3 do begin loc[k] := -((loc[4 mod 8] + g3)); tab[(x + 64) mod 64] := (-(loc[4 mod 8])  div 1 + 12) end;
  y := -(((x  div 1 + g3) + (g1 + 49)));
  x := ((-(g1) - 93) + (75  div 1 + (g3 - g3)));
  x := 67;
  for k := 0 to 3 do begin loc[k] := ((g3 + y)  div 1 + -(g1)); y := ((65 * (98 + x))  div 1 + -((75 * 60))) end;
  return x + y
end;
function f26(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := (-((g3 - g3)) - -((y * y)));
  tab[(x + 64) mod 64] := -((64 * 84));
  for k := 0 to 3 do begin loc[k] := ((loc[6 mod 8]  div 1 + 5) + 57); g1 := (((5 + g1) * (x + g1)) * -(-(g3))) end;
  y := ((-(8) + 91) + y);
  for k := 0 to 3 do begin loc[k] := (85 + (54 + g1)); tab[(x + 64) mod 64] := ((17 + 91) - (x + 72)) end;
  x := x + f23(((loc[9 mod 8] - 64) - (61 - g3)), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := g3; y := y - (((loc[0 mod 8]  div 1 + g3) + (g3 * x))) mod 5 end;
  g1 := -(x);
  return x + y
end;
function f27(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := (-(g3) - (46 * 38)); y := y - (71) mod 5 end;
  tab[(x + 64) mod 64] := ((g3  div 1 + 3) + 13);
  for k := 0 to 3 do begin loc[k] := (-(g3) * (21 * loc[2 mod 8])); for k := 0 to 3 do begin loc[k] := x; y := y - (-((75 + 5))) mod 5 end end;
  x := x + f26(((39 - g3) + x), 1) mod 7;
  return x + y
end;
function f28(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := loc[9 mod 8];
  if (-(loc[9 mod 8]) - (g3 + 58)) = ((97 + loc[6 mod 8]) + loc[4 mod 8]) then y := y - (((loc[8 mod 8] * 73)  div 1 + -(21))) mod 5 else x := -((-(y) - (y - loc[2 mod 8])));
  x := (((g1 + loc[3 mod 8])  div 1 + (55 + 86)) - ((40 + x) - loc[3 mod 8]));
  for k := 0 to 3 do begin loc[k] := 96; for k := 0 to 3 do begin loc[k] := -((g3 - y)); g1 := (((74  div 1 + y) + -(y)) * ((g1 + g1) * (67 + loc[3 mod 8]))) end end;
  return x + y
end;
function f29(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - ((-(y)  div 1 + -(g3))) mod 5;
  x := x + f26(-((g1 - loc[6 mod 8])), 1) mod 7;
  y := -(((34 - y)  div 1 + (x  div 1 + 53)));
  g1 := (((y + g1) * (y * 51)) + ((46  div 1 + 54) - (g3 + 36)));
  x := -(loc[9 mod 8]);
  return x + y
end;
function f30(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := (-(y) + (g3  div 1 + g3)); x := x + f29(-(-(x)), 1) mod 7 end;
  x := x + f29(x, 1) mod 7;
  y := y - (g1) mod 5;
  tab[(x + 64) mod 64] := (-(g3) + (g3 * g1));
  g1 := -((g3  div 1 + -(25)));
  y := (((g3 - loc[3 mod 8]) - (loc[1 mod 8] * 35)) + 77);
  x := x + f29(((g3  div 1 + x) - g1), 1) mod 7;
  tab[(x + 64) mod 64] := ((loc[6 mod 8]  div 1 + y) + -(5));
  return x + y
end;
function f31(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if x >= ((g3  div 1 + 8) * (92 + g3)) then y := y - (((g3 * loc[5 mod 8]) - (37 + 97))) mod 5 else x := g3;
  tab[(x + 64) mod 64] := ((70  div 1 + loc[9 mod 8]) * 4);
  if g1 < -((x  div 1 + x)) then y := g3 else y := loc[9 mod 8];
  if -((x - loc[5 mod 8])) <= 76 then tab[(x + 64) mod 64] := ((75 + loc[3 mod 8]) + g3) else if ((g1 + y) + -(loc[6 mod 8])) <= ((g3 + 49) - (x * loc[3 mod 8])) then y := (g3 + -((41  div 1 + g3))) else y := y - (y) mod 5;
  return x + y
end;
function f32(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := 95;
  tab[(x + 64) mod 64] := -((y - g1));
  if ((g3 * 82) + -(81)) = g3 then y := y - (((7 + x) + (76 + loc[8 mod 8]))) mod 5 else for k := 0 to 3 do begin loc[k] := ((49 * loc[0 mod 8]) + (y * 1)); y := y - (-((x + 17))) mod 5 end;
  tab[(x + 64) mod 64] := (y - (g1 * y));
  return x + y
end;
function f33(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := x;
  g1 := (loc[4 mod 8]  div 1 + ((x * 82) + -(64)));
  y := (-((x * g3)) - -((x  div 1 + loc[6 mod 8])));
  y := y - ((-(28) + (loc[7 mod 8] - g1))) mod 5;
  x := -((-(g3) + (6 + g1)));
  return x + y
end;
function f34(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((40 + 19) - (39  div 1 + loc[4 mod 8])) > y and not (g1 = 0) then x := x + f32((-(g1) * (y + loc[9 mod 8])), 1) mod 7 else y := y - (((92 + g1)  div 1 + 96)) mod 5;
  for k := 0 to 3 do begin loc[k] := 73; x := x + f32(-(74), 1) mod 7 end;
  y := (-(-(63)) + (-(loc[6 mod 8])  div 1 + (g3 * 34)));
  for k := 0 to 3 do begin loc[k] := g1; for k := 0 to 3 do begin loc[k] := (39 * 24); y := y - (-((x * g1))) mod 5 end end;
  if -(g1) > (-(g1) * (x + g3)) then x := x + f32(-((y + g3)), 1) mod 7 else x := x + f32((-(g3)  div 1 + (36  div 1 + y)), 1) mod 7;
  return x + y
end;
function f35(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := loc[6 mod 8];
  tab[(x + 64) mod 64] := -(94);
  x := x + f32(-(-(x)), 1) mod 7;
  tab[(x + 64) mod 64] := ((83 + g3) + (g3  div 1 + 35));
  return x + y
end;
function f36(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := ((-(g1) + (23 - g1)) * ((y  div 1 + x) + (x  div 1 + y)));
  x := x + f35(y, 1) mod 7;
  x := x + f35((loc[9 mod 8]  div 1 + (g3 * 52)), 1) mod 7;
  y := (((g3 * g3)  div 1 + (46  div 1 + y))  div 1 + ((y * 35) * (33 + x)));
  y := y - (((loc[4 mod 8] + g1) + (g3 + loc[1 mod 8]))) mod 5;
  return x + y
end;
function f37(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if (-(71) + (63  div 1 + 74)) <= (-(y) + 21) then y := y - (-(-(x))) mod 5 else y := y - (g1) mod 5;
  y := y - (-(g1)) mod 5;
  tab[(x + 64) mod 64] := -((loc[4 mod 8]  div 1 + g3));
  tab[(x + 64) mod 64] := g1;
  for k := 0 to 3 do begin loc[k] := ((85 + g1)  div 1 + (g3 + y)); for k := 0 to 3 do begin loc[k] := (-(89) + (x - x)); y := x end end;
  tab[(x + 64) mod 64] := ((g3 + 76) + -(loc[8 mod 8]));
  return x + y
end;
function f38(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := 96; for k := 0 to 3 do begin loc[k] := 81; tab[(x + 64) mod 64] := -((x - x)) end end;
  g1 := -(g3);
  tab[(x + 64) mod 64] := ((18  div 1 + g3)  div 1 + (y - 41));
  for k := 0 to 3 do begin loc[k] := ((x * 90)  div 1 + (62  div 1 + 89)); x := loc[8 mod 8] end;
  x := ((x  div 1 + (g3 + g3)) + (-(15)  div 1 + -(loc[2 mod 8])));
  return x + y
end;
function f39(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := y;
  y := y - ((loc[2 mod 8] + (27 + x))) mod 5;
  g1 := (((y + y) * (x + 38)) - y);
  y := (y + -(g1));
  for k := 0 to 3 do begin loc[k] := ((x - 88) + g3); g1 := g3 end;
  tab[(x + 64) mod 64] := ((loc[2 mod 8] + y) - -(loc[4 mod 8]));
  tab[(x + 64) mod 64] := ((54  div 1 + g3) + (6 * loc[9 mod 8]));
  return x + y
end;
function f40(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((y * y) + -(37)) >= 56 then tab[(x + 64) mod 64] := (-(g1) * 36) else for k := 0 to 3 do begin loc[k] := ((g3 * x) - (loc[5 mod 8] + x)); g1 := (((g1 + g3) * -(67)) * (-(g1) + (41  div 1 + g3))) end;
  tab[(x + 64) mod 64] := g1;
  if (-(g1) - 96) = ((y + 33) * (y * x)) then x := (((54 + loc[5 mod 8]) * (85 * loc[3 mod 8]))  div 1 + ((g3 + g3) + (x + y))) else x := -((-(x) + (g1 + 57)));
  x := x + f38(((loc[2 mod 8] * 23) + (44 + 76)), 1) mod 7;
  g1 := -(-(x));
  for k := 0 to 3 do begin loc[k] := -((69  div 1 + y)); x := x + f38(((g3 * y) - -(loc[6 mod 8])), 1) mod 7 end;
  return x + y
end;
function f41(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := ((g3 * 36) + y);
  y := y - (((g1 + x)  div 1 + y)) mod 5;
  y := y - (y) mod 5;
  x := -((-(12) + -(25)));
  tab[(x + 64) mod 64] := 92;
  return x + y
end;
function f42(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f41(-(y), 1) mod 7;
  x := x + f41(-((61 + g1)), 1) mod 7;
  y := 93;
  x := x + f41(((loc[0 mod 8] - 16) - g1), 1) mod 7;
  return x + y
end;
function f43(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := (((1  div 1 + 85) + -(g3))  div 1 + ((g3 - loc[1 mod 8]) + (86 + y)));
  y := x;
  y := (((54 + g3) * (g3 + g3))  div 1 + ((loc[8 mod 8] * 87) + x));
  y := (22  div 1 + ((27 + 95)  div 1 + loc[1 mod 8]));
  y := y - (-((1 - g3))) mod 5;
  return x + y
end;
function f44(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f41(((6 + 63) * (x * g1)), 1) mod 7;
  g1 := -(((loc[7 mod 8] - x) + -(57)));
  tab[(x + 64) mod 64] := ((loc[7 mod 8] + 98) - (y * g3));
  x := x + f41(((loc[6 mod 8] + g1) + (g1 + 69)), 1) mod 7;
  return x + y
end;
function f45(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := ((30 * g3)  div 1 + loc[9 mod 8]);
  tab[(x + 64) mod 64] := ((x - 72) + (loc[0 mod 8] + 88));
  for k := 0 to 3 do begin loc[k] := ((x + g3) + 7); for k := 0 to 3 do begin loc[k] := ((y + 77)  div 1 + -(39)); x := (-(-(g1)) - -((g3  div 1 + y))) end end;
  x := x + f44((-(y) - -(g1)), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := loc[8 mod 8]; if ((y + g3) * (loc[7 mod 8] * loc[6 mod 8])) = -(-(35)) then y := y - (((loc[8 mod 8] + loc[4 mod 8]) + -(y))) mod 5 else y := -(((loc[8 mod 8]  div 1 + g3) + (loc[2 mod 8] - g3))) end;
  g1 := (((67 + loc[3 mod 8])  div 1 + (61 * 68)) + (g3 + (5 + g3)));
  return x + y
end;
function f46(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f44(-((y + x)), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := -(-(loc[7 mod 8])); x := 78 end;
  if loc[8 mod 8] <> -(57) and not (-(36) = 0) then if ((46 + x) + loc[6 mod 8]) <= (-(loc[9 mod 8]) + (g3 + g3)) and not ((y + 86) = 0) then y := y - (-((60 + g1))) mod 5 else y := y - ((-(47) + (97 + loc[3 mod 8]))) mod 5 else y := (-((90  div 1 + y)) * ((93 - g3) + -(x)));
  tab[(x + 64) mod 64] := y;
  for k := 0 to 3 do begin loc[k] := (loc[6 mod 8]  div 1 + (loc[7 mod 8] * g3)); y := (((y + g1)  div 1 + -(y)) + (x  div 1 + (y  div 1 + y))) end;
  x := x + f44(y, 1) mod 7;
  return x + y
end;
function f47(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := (-(49)  div 1 + 30); y := y - (-((x - y))) mod 5 end;
  for k := 0 to 3 do begin loc[k] := ((g3 - loc[8 mod 8]) + (14 + g3)); y := y - (((57  div 1 + g3) * (39 * 45))) mod 5 end;
  tab[(x + 64) mod 64] := g3;
  g1 := (((57  div 1 + 73)  div 1 + (61 - 30))  div 1 + g1);
  return x + y
end;
function f48(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := -((-(58) + (47 * 83)));
  for k := 0 to 3 do begin loc[k] := (59 + 70); tab[(x + 64) mod 64] := y end;
  x := x + f47(((g1 * g3) - (x - g3)), 1) mod 7;
  y := y - (-(-(y))) mod 5;
  return x + y
end;
function f49(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (-(78)) mod 5;
  for k := 0 to 3 do begin loc[k] := 41; y := y - ((89  div 1 + loc[2 mod 8])) mod 5 end;
  x := x + f47(((12 + g3) + (loc[7 mod 8] + g1)), 1) mod 7;
  if g3 > ((g1 - g3) + -(loc[0 mod 8])) and not (g1 = 0) then for k := 0 to 3 do begin loc[k] := ((loc[5 mod 8] * g3) + (41 * 70)); y := ((64 * (g3 + loc[1 mod 8])) + (g1 + (13 + 86))) end else for k := 0 to 3 do begin loc[k] := -(-(81)); tab[(x + 64) mod 64] := ((44 + x) * -(g3)) end;
  x := x + f47((g1 * (y * g3)), 1) mod 7;
  return x + y
end;
function f50(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if (x + (x  div 1 + g3)) = -(g1) and not ((loc[5 mod 8] + g3) = 0) then tab[(x + 64) mod 64] := loc[5 mod 8] else y := 31;
  tab[(x + 64) mod 64] := -((92 - loc[5 mod 8]));
  for k := 0 to 3 do begin loc[k] := -((88 - y)); x := x + f47(((g1 + y) + (8  div 1 + loc[8 mod 8])), 1) mod 7 end;
  if ((8 + g3) - -(loc[8 mod 8])) = -((loc[2 mod 8] - x)) then g1 := (g1 + -((27 * x))) else x := x + f47(((g3 + loc[2 mod 8]) * (loc[1 mod 8] + 62)), 1) mod 7;
  if (-(92)  div 1 + (75 + 94)) <> ((64 + x) * 67) and not (-(56) = 0) then x := x + f47(-((loc[6 mod 8] + 25)), 1) mod 7 else g1 := ((47 * y) - ((x - x)  div 1 + 94));
  x := (64  div 1 + ((56 + 85) + (32  div 1 + loc[6 mod 8])));
  return x + y
end;
function f51(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := 32;
  if ((56 * g3)  div 1 + (loc[3 mod 8] * 42)) >= ((19 + g3) * (g3  div 1 + x)) and not (-(g3) = 0) then tab[(x + 64) mod 64] := (-(42)  div 1 + (g3 - 50)) else tab[(x + 64) mod 64] := ((x + 56) - (36 - x));
  tab[(x + 64) mod 64] := ((g3 + g1)  div 1 + (77 - loc[8 mod 8]));
  tab[(x + 64) mod 64] := -((g1 - 17));
  x := (((loc[5 mod 8] + loc[6 mod 8])  div 1 + (g1 * g1)) + (loc[7 mod 8] - (g1 - g1)));
  return x + y
end;
function f52(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f50(g3, 1) mod 7;
  if ((loc[3 mod 8] - x)  div 1 + -(loc[8 mod 8])) = ((g3 + x) + -(g3)) and not ((g3 + x) = 0) then g1 := ((-(loc[0 mod 8]) + 88)  div 1 + 77) else if ((99 * 97)  div 1 + (97 - loc[5 mod 8])) <= ((g1 + x) + (y  div 1 + x)) and not ((loc[8 mod 8] * loc[6 mod 8]) = 0) then y := y - ((-(14)  div 1 + (y * 23))) mod 5 else y := y - (-((84 * x))) mod 5;
  y := y - ((g3 * (g3  div 1 + loc[8 mod 8]))) mod 5;
  y := y - (g3) mod 5;
  y := 7;
  return x + y
end;
function f53(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f50(((y - g1) * (0  div 1 + 12)), 1) mod 7;
  y := -(((loc[5 mod 8] + y) + x));
  g1 := (-(20)  div 1 + (71 + (3 + y)));
  y := y - (-((70 + g3))) mod 5;
  tab[(x + 64) mod 64] := (3  div 1 + g1);
  y := y - (y) mod 5;
  return x + y
end;
function f54(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (g1) mod 5;
  y := y - (((loc[5 mod 8] + 5)  div 1 + -(g3))) mod 5;
  g1 := (-((55 - 43)) * ((x - g3) + (y - g3)));
  x := ((-(g3) + (g1 * g1)) + ((93  div 1 + loc[7 mod 8]) - (x + 12)));
  y := y - ((g1 + (y + loc[4 mod 8]))) mod 5;
  return x + y
end;
function f55(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := -((loc[4 mod 8] + x));
  x := x + f53(-((loc[2 mod 8] + 56)), 1) mod 7;
  g1 := (loc[6 mod 8] * g3);
  y := y - (((loc[3 mod 8]  div 1 + 44) + (58 * 63))) mod 5;
  x := x + f53((4 - g1), 1) mod 7;
  y := loc[0 mod 8];
  x := (y + 7);
  return x + y
end;
function f56(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((x + g1) - (y + 11)); if ((g3 * g3) * (g3  div 1 + 18)) <> ((47 + g3)  div 1 + -(20)) then g1 := 78 else y := ((loc[8 mod 8] + g3) + loc[2 mod 8]) end;
  if ((y + 86) * (g3  div 1 + y)) = 29 and not (g3 = 0) then g1 := (((58 + g3) * -(g3))  div 1 + -((g3  div 1 + loc[1 mod 8]))) else if (loc[4 mod 8] + loc[7 mod 8]) <> (-(g3)  div 1 + (loc[2 mod 8] + loc[5 mod 8])) and not (-(loc[4 mod 8]) = 0) then g1 := ((-(g3) + (loc[5 mod 8] * g3)) + 98) else y := y - (((42 - y) * 80)) mod 5;
  y := y - ((g3  div 1 + (loc[3 mod 8] * g3))) mod 5;
  y := (((g3  div 1 + x)  div 1 + (32 - 49)) + loc[2 mod 8]);
  y := 47;
  tab[(x + 64) mod 64] := g3;
  g1 := loc[5 mod 8];
  if (loc[2 mod 8] - -(y)) > (-(55) + (g3 - g3)) and not (-(loc[0 mod 8]) = 0) then y := -(-(-(47))) else if (-(g3)  div 1 + -(83)) <= ((46 - 43) - -(g1)) then y := y - (-(-(95))) mod 5 else y := y - (((54 - g1)  div 1 + (loc[9 mod 8]  div 1 + loc[2 mod 8]))) mod 5;
  return x + y
end;
function f57(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := -((65 * 7)); if -(-(y)) < ((78 * g3)  div 1 + -(g3)) and not ((81  div 1 + g3) = 0) then y := y - ((y  div 1 + g3)) mod 5 else y := y - (-(x)) mod 5 end;
  y := y - (((10 - 21) + g3)) mod 5;
  if -((51 + g1)) < ((81  div 1 + x) * -(g1)) then if ((loc[0 mod 8] + y)  div 1 + g3) <> (-(g1) - -(loc[6 mod 8])) then g1 := (((59 - x) + (93  div 1 + 9)) + ((y * 14) * (2 + g1))) else y := y - (75) mod 5 else g1 := ((x + (55 + g3)) + (x  div 1 + g1));
  g1 := (62  div 1 + (y * x));
  tab[(x + 64) mod 64] := ((loc[2 mod 8] + 9) - (x + 51));
  return x + y
end;
function f58(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := -((3 - y)); y := ((-(y) + (loc[0 mod 8] - loc[4 mod 8])) + y) end;
  x := x + f56(-((59 + g3)), 1) mod 7;
  x := x + f56(((loc[8 mod 8] * x) * (70  div 1 + g3)), 1) mod 7;
  tab[(x + 64) mod 64] := ((loc[2 mod 8] + 79)  div 1 + (69 - loc[3 mod 8]));
  return x + y
end;
function f59(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := (g3 - g1);
  tab[(x + 64) mod 64] := -((92 * x));
  y := (-(-(y)) + -((68 * loc[8 mod 8])));
  tab[(x + 64) mod 64] := -((22  div 1 + x));
  y := -(((g3 * loc[6 mod 8]) - (g1 + x)));
  return x + y
end;
function f60(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := ((g1 - loc[9 mod 8]) + (y * loc[3 mod 8]));
  tab[(x + 64) mod 64] := (-(loc[9 mod 8]) + (98 + x));
  for k := 0 to 3 do begin loc[k] := (g3 + y); x := (-((y - 1)) + (g1 - (x - loc[4 mod 8]))) end;
  x := ((-(g1) + (x + 80))  div 1 + -(-(g1)));
  g1 := (-((x - g1)) + ((g1 + g3) + loc[6 mod 8]));
  return x + y
end;
function f61(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (((58 + g3) + x)) mod 5;
  for k := 0 to 3 do begin loc[k] := -(y); tab[(x + 64) mod 64] := -(-(g3)) end;
  for k := 0 to 3 do begin loc[k] := g3; x := (((63 + loc[7 mod 8]) + (g3 * loc[6 mod 8]))  div 1 + -((g3 - 6))) end;
  x := x + f59(-(g3), 1) mod 7;
  tab[(x + 64) mod 64] := (-(y) + -(g1));
  y := -(loc[1 mod 8]);
  for k := 0 to 3 do begin loc[k] := -(-(93)); for k := 0 to 3 do begin loc[k] := ((g1 * y) + (g1 * 24)); x := -(-((x - g3))) end end;
  return x + y
end;
function f62(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (-((g1 * loc[6 mod 8]))) mod 5;
  y := y - (loc[0 mod 8]) mod 5;
  if ((71 - g1) + g3) < loc[5 mod 8] then x := x + f59(78, 1) mod 7 else x := x + f59(((g1 * 74) - (g3  div 1 + g3)), 1) mod 7;
  tab[(x + 64) mod 64] := -((g3 + 6));
  y := y - (-((91 * 26))) mod 5;
  for k := 0 to 3 do begin loc[k] := ((g3  div 1 + g3) - (g3  div 1 + x)); tab[(x + 64) mod 64] := g3 end;
  for k := 0 to 3 do begin loc[k] := -((loc[5 mod 8]  div 1 + 38)); tab[(x + 64) mod 64] := ((g1 * y) + -(17)) end;
  y := ((-(86) - (x + loc[0 mod 8])) + -((loc[6 mod 8] + g3)));
  return x + y
end;
function f63(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((50  div 1 + 2) - (g3 + 77)) <> (loc[2 mod 8] + -(x)) then for k := 0 to 3 do begin loc[k] := g3; y := y - ((-(21) * (g1 - loc[6 mod 8]))) mod 5 end else x := x + f62(((loc[1 mod 8] + 92) + -(64)), 1) mod 7;
  y := y - (((loc[3 mod 8] + g1) * (y - 20))) mod 5;
  y := y - ((-(g1)  div 1 + (24 * x))) mod 5;
  y := (-(x) - x);
  return x + y
end;
function f64(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := g1;
  for k := 0 to 3 do begin loc[k] := 65; x := x + f62(((loc[8 mod 8] + loc[1 mod 8]) + (loc[5 mod 8] + y)), 1) mod 7 end;
  x := x + f62(((g3 + g1) * (loc[5 mod 8] + 72)), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := -(-(g3)); x := loc[8 mod 8] end;
  for k := 0 to 3 do begin loc[k] := ((x  div 1 + g3)  div 1 + (15  div 1 + x)); y := y - ((-(43)  div 1 + (g3  div 1 + 41))) mod 5 end;
  x := g1;
  y := (((y + 31) - x)  div 1 + ((84 + g3) - (loc[3 mod 8] + 98)));
  tab[(x + 64) mod 64] := -((g3 - 79));
  return x + y
end;
function f65(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f62(((52 + x)  div 1 + (x + x)), 1) mod 7;
  tab[(x + 64) mod 64] := ((64 - g3) * (78 * 23));
  y := (((x + 25)  div 1 + 37) + (-(82) - x));
  tab[(x + 64) mod 64] := -((y + g3));
  y := y - (-((16  div 1 + 30))) mod 5;
  return x + y
end;
function f66(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := -(-(loc[2 mod 8])); g1 := (y + ((y  div 1 + g1) * (54 + x))) end;
  g1 := (73 - ((x * 17) - -(loc[5 mod 8])));
  x := (g1 + -(-(g1)));
  y := y - (-((x * 17))) mod 5;
  x := (-((5 + x)) + ((loc[5 mod 8] - g3) + (71 * g3)));
  y := y - (((59 - 66) * -(y))) mod 5;
  tab[(x + 64) mod 64] := ((58 - g3) + -(67));
  return x + y
end;
function f67(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if 57 <= -((21 * g3)) and not ((g3  div 1 + y) = 0) then if ((loc[2 mod 8] + 13) + -(g1)) <> (-(g3)  div 1 + (x + 10)) and not ((g3 * loc[8 mod 8]) = 0) then y := y - (((78 - g1)  div 1 + (g3  div 1 + x))) mod 5 else x := g3 else y := y - (-(87)) mod 5;
  x := (-((34 + 1)) * ((7  div 1 + loc[7 mod 8])  div 1 + (73 - 59)));
  x := g3;
  tab[(x + 64) mod 64] := (77 * (y - loc[2 mod 8]));
  return x + y
end;
function f68(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if -((g1 - g1)) > loc[5 mod 8] then y := y - (((33 + x) + 96)) mod 5 else for k := 0 to 3 do begin loc[k] := ((g3  div 1 + loc[3 mod 8]) + (43 * loc[2 mod 8])); y := y - (x) mod 5 end;
  for k := 0 to 3 do begin loc[k] := -(-(10)); tab[(x + 64) mod 64] := -((g3  div 1 + 7)) end;
  g1 := (-((g3  div 1 + 92)) + ((95 + g3) * g1));
  y := y - (((14 - 37) * -(loc[2 mod 8]))) mod 5;
  for k := 0 to 3 do begin loc[k] := -(-(x)); g1 := -(((80 * 24) - 89)) end;
  x := (((loc[4 mod 8] + loc[6 mod 8]) + (g1  div 1 + 92))  div 1 + ((29 - g1)  div 1 + -(loc[5 mod 8])));
  y := y - (((2 + 86) + (loc[6 mod 8] + 81))) mod 5;
  return x + y
end;
function f69(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := (g3 * ((y + 17) + -(g3)));
  y := y - ((-(87) + (g3 + g1))) mod 5;
  if -((g3 * g3)) = g3 and not ((g1  div 1 + loc[6 mod 8]) = 0) then x := x + f68(((g3  div 1 + 83) - (21 + g1)), 1) mod 7 else x := -((22 + -(91)));
  for k := 0 to 3 do begin loc[k] := (76 * 92); x := (loc[2 mod 8] + g1) end;
  y := y - (((g3  div 1 + x) + (g3  div 1 + g1))) mod 5;
  g1 := (g3 + (28 * (g1 * g3)));
  y := y - (((43  div 1 + loc[4 mod 8]) + -(58))) mod 5;
  for k := 0 to 3 do begin loc[k] := y; x := x + f68((loc[7 mod 8] * -(loc[6 mod 8])), 1) mod 7 end;
  return x + y
end;
function f70(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := 63;
  x := x + f68(-((y + x)), 1) mod 7;
  x := x + f68(((y - 90) + (loc[6 mod 8] * loc[6 mod 8])), 1) mod 7;
  tab[(x + 64) mod 64] := ((14 + g3) * g1);
  if y <> -((x - g3)) then g1 := (((loc[9 mod 8] + x) - (0 * 1)) - g1) else y := y - (-(y)) mod 5;
  for k := 0 to 3 do begin loc[k] := g3; x := x + f68(y, 1) mod 7 end;
  x := x + f68((-(30) + (64 - g3)), 1) mod 7;
  return x + y
end;
function f71(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((g3 + 68) * (25 + g1)) > -(64) and not (-(g1) = 0) then x := x + f68((-(g3) * (92 + loc[3 mod 8])), 1) mod 7 else y := (-(67) * (9  div 1 + (g3 + 85)));
  if (g3 - (34 + g3)) >= -((70 * 30)) and not ((y  div 1 + g3) = 0) then g1 := (g1 * -(g3)) else for k := 0 to 3 do begin loc[k] := 69; y := y - (23) mod 5 end;
  for k := 0 to 3 do begin loc[k] := x; g1 := 1 end;
  x := x + f68(-(y), 1) mod 7;
  return x + y
end;
function f72(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := (-(g3) + (g3 - 6)); g1 := ((-(10) + -(x)) * (-(x)  div 1 + (79 * 35))) end;
  if -((x - 86)) <> g1 and not ((g1 + 64) = 0) then y := y - (((y  div 1 + 68) + (77 - 41))) mod 5 else if ((y - 17)  div 1 + (2 * g3)) <= (x + g1) and not ((g3 + x) = 0) then y := y - (loc[2 mod 8]) mod 5 else y := y - (((y - loc[2 mod 8]) - 92)) mod 5;
  x := (((g1 + loc[1 mod 8]) * (32 + y)) * 72);
  g1 := 23;
  tab[(x + 64) mod 64] := ((51 + 57) - (g1  div 1 + 42));
  x := (((x  div 1 + loc[7 mod 8]) + g3) - -((loc[1 mod 8] * x)));
  g1 := (-(-(g3)) * ((g3 + y) - -(69)));
  y := loc[4 mod 8];
  return x + y
end;
function f73(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f71(-((x - 37)), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := g3; g1 := (-((g3  div 1 + x)) + 86) end;
  tab[(x + 64) mod 64] := ((y * 58)  div 1 + (y  div 1 + g3));
  for k := 0 to 3 do begin loc[k] := 80; tab[(x + 64) mod 64] := y end;
  if -(y) <= ((loc[2 mod 8] + 22)  div 1 + (8 - y)) and not ((loc[9 mod 8]  div 1 + g3) = 0) then if ((loc[7 mod 8] + 73) + -(g1)) <> ((y * g3)  div 1 + (43 + y)) then y := y - (-(10)) mod 5 else g1 := 10 else y := y - (-((59 + 27))) mod 5;
  if 96 = ((22 + x)  div 1 + (loc[7 mod 8]  div 1 + 76)) then x := (-(-(27))  div 1 + -(-(x))) else y := (((18 * g1) + (loc[0 mod 8] * g1)) * -((g3 + 1)));
  return x + y
end;
function f74(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := (-((84 * loc[5 mod 8]))  div 1 + g3);
  for k := 0 to 3 do begin loc[k] := -((loc[3 mod 8]  div 1 + loc[6 mod 8])); y := y - ((-(g3) - -(49))) mod 5 end;
  tab[(x + 64) mod 64] := (12 - 93);
  y := y - ((g3 + (y * 82))) mod 5;
  x := g1;
  return x + y
end;
function f75(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := (-(30)  div 1 + ((loc[8 mod 8] + 44) * (44 - g3)));
  x := (-((loc[2 mod 8] - loc[7 mod 8])) - (32 - (y - y)));
  y := y - ((-(37) + (g3 + x))) mod 5;
  x := x;
  if ((x  div 1 + loc[0 mod 8]) * (g3 + g3)) > (-(y) + (x + g1)) then if ((g1  div 1 + 96) + -(loc[5 mod 8])) >= -(-(g1)) then y := y - (((43  div 1 + loc[4 mod 8]) + (67 * x))) mod 5 else g1 := 59 else x := (-((g1 * 11)) * 97);
  y := y - (-((loc[6 mod 8] + 81))) mod 5;
  return x + y
end;
function f76(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := 17; tab[(x + 64) mod 64] := g3 end;
  tab[(x + 64) mod 64] := (g1 + (83 + g1));
  for k := 0 to 3 do begin loc[k] := g3; for k := 0 to 3 do begin loc[k] := ((g1 + 20)  div 1 + (g1 - 36)); tab[(x + 64) mod 64] := ((loc[2 mod 8] * g3)  div 1 + -(35)) end end;
  tab[(x + 64) mod 64] := ((5 + g3) + (g1 - loc[8 mod 8]));
  tab[(x + 64) mod 64] := (-(g3)  div 1 + (y  div 1 + loc[6 mod 8]));
  return x + y
end;
function f77(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (((g3 + g3) * (y + loc[3 mod 8]))) mod 5;
  x := x + f74(((x + x)  div 1 + loc[8 mod 8]), 1) mod 7;
  tab[(x + 64) mod 64] := ((x + 16) + -(loc[9 mod 8]));
  y := y - (((y + 73)  div 1 + (79 + 96))) mod 5;
  x := ((-(y) + (y - g3)) + (-(40) * (g1 + loc[4 mod 8])));
  y := y - (23) mod 5;
  tab[(x + 64) mod 64] := -((x + g3));
  return x + y
end;
function f78(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := -(((y + y) + -(g3)));
  if (-(22) + (21 + loc[3 mod 8])) > -(-(y)) then y := -(-((loc[0 mod 8]  div 1 + x))) else if 35 = ((g3  div 1 + loc[8 mod 8]) * (36 * 29)) and not (-(93) = 0) then y := -(((x  div 1 + g1) - (x + x))) else y := y - (((y - 42) - 80)) mod 5;
  tab[(x + 64) mod 64] := (18 + x);
  tab[(x + 64) mod 64] := (g1 + (2 - g1));
  return x + y
end;
function f79(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := 60; x := x + f77(((24 + x) - -(x)), 1) mod 7 end;
  x := x + f77(((g3 * g1) + (87  div 1 + 9)), 1) mod 7;
  tab[(x + 64) mod 64] := (40 + x);
  for k := 0 to 3 do begin loc[k] := -((x * 36)); x := x + f77((-(y) + (y + 63)), 1) mod 7 end;
  if (-(g3) + (g3 * g3)) >= (-(92) + (g1 * 97)) then g1 := 68 else x := x + f77(((y + y) + 24), 1) mod 7;
  y := y - (((x + loc[8 mod 8])  div 1 + (loc[0 mod 8] + x))) mod 5;
  return x + y
end;
function f80(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := (g3 * 59);
  for k := 0 to 3 do begin loc[k] := -(-(35)); tab[(x + 64) mod 64] := -(71) end;
  tab[(x + 64) mod 64] := -((44 + 6));
  if (-(55) - -(g1)) <> -((y * loc[8 mod 8])) then y := y - (-(-(g1))) mod 5 else for k := 0 to 3 do begin loc[k] := ((y + loc[3 mod 8])  div 1 + (g3 + g1)); tab[(x + 64) mod 64] := -((loc[9 mod 8] - g1)) end;
  y := (55 * -((loc[5 mod 8]  div 1 + x)));
  tab[(x + 64) mod 64] := ((g3 * loc[4 mod 8]) + x);
  return x + y
end;
function f81(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f80((x * -(g1)), 1) mod 7;
  tab[(x + 64) mod 64] := (-(g3) + (g1 + x));
  x := g3;
  x := x + f80(-(-(g1)), 1) mod 7;
  if (loc[1 mod 8] * (g3  div 1 + g1)) > g3 then g1 := -(-(-(y))) else tab[(x + 64) mod 64] := ((loc[3 mod 8] + loc[0 mod 8]) - (40  div 1 + loc[6 mod 8]));
  x := x + f80(-(-(loc[5 mod 8])), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := -((loc[9 mod 8] + 4)); g1 := (((15 * loc[7 mod 8]) + (61 - g1)) + ((loc[4 mod 8] + 20) + (26 * loc[9 mod 8]))) end;
  return x + y
end;
function f82(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((72  div 1 + y) * (x  div 1 + g1)) = g1 then y := -(((g3 + loc[1 mod 8]) - g3)) else x := x + f80(loc[1 mod 8], 1) mod 7;
  tab[(x + 64) mod 64] := x;
  x := -(((loc[6 mod 8] + 95) - (g3 + y)));
  tab[(x + 64) mod 64] := 58;
  tab[(x + 64) mod 64] := ((66 - g3)  div 1 + loc[5 mod 8]);
  if ((9 + x)  div 1 + loc[6 mod 8]) < -((g1 * 26)) and not (-(loc[7 mod 8]) = 0) then tab[(x + 64) mod 64] := loc[3 mod 8] else x := x + f80((-(loc[9 mod 8]) - (x  div 1 + x)), 1) mod 7;
  if -((47  div 1 + loc[1 mod 8])) >= (-(22)  div 1 + (78 - 34)) then x := (((x + loc[9 mod 8]) - (x + 73)) + ((g1 + g1) - 75)) else y := (((loc[4 mod 8] * 92) + g1)  div 1 + 60);
  y := y - (((46 - 12) + (80 - loc[5 mod 8]))) mod 5;
  return x + y
end;
function f83(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := -(((g1  div 1 + loc[2 mod 8]) * -(81)));
  x := g1;
  x := -(-((g1 * loc[0 mod 8])));
  if ((92 * 5) + (39 - g3)) >= g1 then tab[(x + 64) mod 64] := (loc[1 mod 8] + (loc[1 mod 8] * 23)) else x := x + f80(-((98 + 31)), 1) mod 7;
  x := x + f80(-(-(g3)), 1) mod 7;
  return x + y
end;
function f84(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := (-(g1) - -(g3));
  tab[(x + 64) mod 64] := -(11);
  for k := 0 to 3 do begin loc[k] := (y * -(96)); g1 := ((-(loc[6 mod 8])  div 1 + (g1 + g1)) * (g3  div 1 + (g3 - 99))) end;
  y := y - (-((40  div 1 + loc[1 mod 8]))) mod 5;
  for k := 0 to 3 do begin loc[k] := (g3  div 1 + (loc[2 mod 8] + g1)); x := x + f83(y, 1) mod 7 end;
  g1 := -((-(loc[6 mod 8]) - -(y)));
  return x + y
end;
function f85(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((x  div 1 + loc[4 mod 8]) + -(g3)); g1 := (((48 + y) + (loc[9 mod 8] + loc[1 mod 8])) * ((g1 * x) + (70 + 69))) end;
  x := x + f83((g1 + (71 - g3)), 1) mod 7;
  g1 := (((95 - 68)  div 1 + loc[6 mod 8]) + ((g1 + 93) - 23));
  if ((loc[3 mod 8]  div 1 + 43) + (81 + 87)) = -((g1 + 77)) then tab[(x + 64) mod 64] := 40 else x := y;
  tab[(x + 64) mod 64] := g3;
  g1 := (g1 + ((x + y) - (41 + loc[2 mod 8])));
  x := (((y * 86) * (72 * y)) * 29);
  if (g3  div 1 + (48 - x)) <> ((loc[1 mod 8] - 38) * (loc[9 mod 8] + loc[5 mod 8])) and not ((y * 48) = 0) then if -((y  div 1 + g1)) >= 56 and not ((17 * loc[6 mod 8]) = 0) then y := y - ((loc[5 mod 8]  div 1 + 23)) mod 5 else y := loc[8 mod 8] else y := y - (((loc[7 mod 8] * loc[0 mod 8]) + (63 - loc[6 mod 8]))) mod 5;
  return x + y
end;
function f86(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((y - x)  div 1 + (99 - y)) >= ((g3 + y) * (95 - 44)) then tab[(x + 64) mod 64] := ((x + g3) + (g3 - x)) else tab[(x + 64) mod 64] := 84;
  y := y - (((10 - y) * (g1 * loc[1 mod 8]))) mod 5;
  for k := 0 to 3 do begin loc[k] := ((x * 84) + (loc[2 mod 8]  div 1 + g1)); x := x + f83(82, 1) mod 7 end;
  g1 := ((-(g3) + (g3  div 1 + g1)) + (-(56) * y));
  for k := 0 to 3 do begin loc[k] := -(-(8)); if x <> ((5 + 54) + -(x)) then y := y - (((73 * y) - (x + loc[8 mod 8]))) mod 5 else tab[(x + 64) mod 64] := 97 end;
  tab[(x + 64) mod 64] := (-(g3) - (g1 + x));
  return x + y
end;
function f87(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f86(-((g3 + y)), 1) mod 7;
  y := y - (g3) mod 5;
  x := x + f86(-(y), 1) mod 7;
  y := (loc[7 mod 8] * (y * -(72)));
  for k := 0 to 3 do begin loc[k] := (g3 + (loc[0 mod 8] - 71)); x := (-((y  div 1 + g3)) * (g3  div 1 + (loc[6 mod 8] * loc[7 mod 8]))) end;
  y := y - (((g1 * 48)  div 1 + (y * g1))) mod 5;
  if ((x * 7) + (82  div 1 + loc[3 mod 8])) <= (x * -(23)) and not ((g3 + g3) = 0) then for k := 0 to 3 do begin loc[k] := (28  div 1 + (y + loc[9 mod 8])); tab[(x + 64) mod 64] := (-(loc[2 mod 8]) + (g3 - g1)) end else g1 := (((loc[5 mod 8]  div 1 + g3) - 16) * -((g3 + 90)));
  for k := 0 to 3 do begin loc[k] := (-(y) + (g1 + y)); x := x + f86(-(x), 1) mod 7 end;
  return x + y
end;
function f88(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := (((g3  div 1 + 11) + (61 + 90)) + (y - (y * 83)));
  x := x + f86(((73 + 32) + (g3 * x)), 1) mod 7;
  y := y - (-((loc[6 mod 8] * g3))) mod 5;
  x := (((loc[1 mod 8] + 91) * (g3 * g1)) - -((g3  div 1 + loc[2 mod 8])));
  tab[(x + 64) mod 64] := ((46 + 77) * (g1 - 46));
  for k := 0 to 3 do begin loc[k] := ((19 + 34)  div 1 + -(y)); if ((x + 56) - (66 * 34)) <> -((7 * g3)) then x := (((loc[7 mod 8] + g1) - (59 + loc[4 mod 8])) - y) else y := y - (-((g3 - g3))) mod 5 end;
  x := -((y + (g3  div 1 + y)));
  return x + y
end;
function f89(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - ((10 * -(y))) mod 5;
  x := x + f86(((29 + 26) * (loc[8 mod 8] + g3)), 1) mod 7;
  if 73 >= ((loc[2 mod 8] - g1) + -(55)) and not (-(y) = 0) then x := x + f86((-(loc[7 mod 8]) + (g3 + 33)), 1) mod 7 else for k := 0 to 3 do begin loc[k] := ((83 - 37) + (x + 56)); g1 := ((g3 + (loc[1 mod 8] * 65)) + g1) end;
  for k := 0 to 3 do begin loc[k] := (x - -(loc[0 mod 8])); for k := 0 to 3 do begin loc[k] := -((x * g3)); g1 := g3 end end;
  return x + y
end;
function f90(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f89(((24 * 25) - -(78)), 1) mod 7;
  x := x + f89(-((42 - g1)), 1) mod 7;
  y := y - (-((loc[2 mod 8] + loc[8 mod 8]))) mod 5;
  tab[(x + 64) mod 64] := -(-(g1));
  return x + y
end;
function f91(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((loc[2 mod 8]  div 1 + g3) + (x + loc[3 mod 8])); if ((g3 - g3) + g3) = ((g1 + 75) - (loc[4 mod 8] - y)) and not ((g3 - g3) = 0) then y := y - (-((14 * g3))) mod 5 else x := ((loc[7 mod 8] + (11 * 43))  div 1 + -(-(x))) end;
  g1 := ((-(x) + (x + x)) + -(g3));
  x := 78;
  for k := 0 to 3 do begin loc[k] := (-(11) * (y  div 1 + 97)); y := y - (((8 - 84) + (4 + y))) mod 5 end;
  return x + y
end;
function f92(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := (y * -((y * 28)));
  g1 := loc[5 mod 8];
  y := y - (loc[8 mod 8]) mod 5;
  tab[(x + 64) mod 64] := ((g3 + x) - -(66));
  return x + y
end;
function f93(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := ((loc[9 mod 8]  div 1 + (g1 + g3)) + ((84 + g3) * (x + g3)));
  if ((x * 64) + (x + loc[3 mod 8])) >= y then if (g3  div 1 + -(91)) < ((84 + y) + (31 + y)) then x := (((x - 89) + -(g3)) + g1) else g1 := ((71 - x) + (-(g3)  div 1 + (loc[6 mod 8] * g1))) else if (-(y) + -(y)) < x then tab[(x + 64) mod 64] := ((92 * x) - (y + loc[1 mod 8])) else y := y - (((x + g3) + (loc[0 mod 8] + y))) mod 5;
  x := ((g3 * -(g3)) + (-(loc[0 mod 8]) + (y - loc[2 mod 8])));
  g1 := ((-(g1) * (loc[5 mod 8] + 1)) - ((y + 17) + y));
  tab[(x + 64) mod 64] := g1;
  for k := 0 to 3 do begin loc[k] := ((y - loc[6 mod 8]) * (g3 * 56)); x := x + f92((-(g3) + (g1 * 50)), 1) mod 7 end;
  return x + y
end;
function f94(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((44 + 98) + 76); g1 := ((-(1) * (48 - 78))  div 1 + (x - -(67))) end;
  if -(g3) = (g3 + (y + 54)) and not ((x  div 1 + 87) = 0) then tab[(x + 64) mod 64] := (-(loc[2 mod 8]) * g1) else x := x + f92(((x  div 1 + x) - 54), 1) mod 7;
  tab[(x + 64) mod 64] := (loc[6 mod 8]  div 1 + x);
  x := loc[6 mod 8];
  x := x + f92((-(g3) + g3), 1) mod 7;
  return x + y
end;
function f95(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f92(((g1 + y) * (96 + loc[6 mod 8])), 1) mod 7;
  x := x + f92((y + loc[5 mod 8]), 1) mod 7;
  y := y - ((-(18) - (88  div 1 + g1))) mod 5;
  x := x + f92(((46 + g1) * g3), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := (-(g3)  div 1 + (g1 + g3)); x := x + f92(((g3 + 53)  div 1 + (g1 * g1)), 1) mod 7 end;
  return x + y
end;
function f96(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f95(-((57 * g3)), 1) mod 7;
  g1 := loc[2 mod 8];
  y := 59;
  tab[(x + 64) mod 64] := ((14 * g3) + -(53));
  x := x + f95(((65 + y) + -(y)), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := ((x + y)  div 1 + (y * g3)); y := y - (((loc[9 mod 8]  div 1 + g3)  div 1 + (y  div 1 + g3))) mod 5 end;
  for k := 0 to 3 do begin loc[k] := ((46  div 1 + g1) + -(56)); x := -(y) end;
  return x + y
end;
function f97(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := -((-(loc[9 mod 8]) + -(x)));
  x := y;
  tab[(x + 64) mod 64] := x;
  for k := 0 to 3 do begin loc[k] := -((92 + g3)); tab[(x + 64) mod 64] := -((75 + 17)) end;
  y := y - ((6 * (57 * 33))) mod 5;
  return x + y
end;
function f98(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (-((loc[1 mod 8] * 22))) mod 5;
  g1 := g3;
  if y > (loc[2 mod 8] + (x + g3)) then for k := 0 to 3 do begin loc[k] := -((70  div 1 + 76)); g1 := g3 end else for k := 0 to 3 do begin loc[k] := ((15 + g3) * (33  div 1 + x)); x := (loc[8 mod 8] + g1) end;
  for k := 0 to 3 do begin loc[k] := g3; y := -(((g3 + 6) - (58 + g3))) end;
  g1 := (((70 * y) + (26 + g1)) + (-(g1) - (loc[0 mod 8] - y)));
  tab[(x + 64) mod 64] := -(-(g1));
  return x + y
end;
function f99(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((loc[2 mod 8] - 42) * (y  div 1 + g1)); y := x end;
  if ((loc[2 mod 8] + g3) * (loc[4 mod 8] + 92)) >= ((g1 - loc[5 mod 8]) + (x - 34)) then x := -((6 * (g1  div 1 + 50))) else tab[(x + 64) mod 64] := ((22 + y) + loc[1 mod 8]);
  g1 := (-(-(g3)) * (-(loc[2 mod 8]) * (loc[7 mod 8] + g1)));
  if g3 > ((66 * y)  div 1 + (y  div 1 + 62)) then for k := 0 to 3 do begin loc[k] := (g1 + (loc[3 mod 8] + g1)); y := y - ((-(g1)  div 1 + (7 + g1))) mod 5 end else x := x + f98((-(x) - (y - x)), 1) mod 7;
  return x + y
end;
function f100(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f98((g1 * -(45)), 1) mod 7;
  tab[(x + 64) mod 64] := ((19 + 84) + -(loc[0 mod 8]));
  for k := 0 to 3 do begin loc[k] := 42; x := x + f98(-((g3 - x)), 1) mod 7 end;
  y := y - (g3) mod 5;
  g1 := -(x);
  return x + y
end;
function f101(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := (y + 77); if loc[0 mod 8] < -((6 + loc[5 mod 8])) and not ((60 * loc[4 mod 8]) = 0) then y := y - (g3) mod 5 else tab[(x + 64) mod 64] := ((g3 - y) + (g3 + loc[9 mod 8])) end;
  for k := 0 to 3 do begin loc[k] := g3; y := y - (-(98)) mod 5 end;
  x := x + f98(loc[4 mod 8], 1) mod 7;
  g1 := (-((0 + 14)) * -((75  div 1 + 91)));
  x := x + f98(((g3 + 34) + (g1 - 89)), 1) mod 7;
  return x + y
end;
function f102(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((g1 - x) + (31 + x)) <> ((g1  div 1 + 13) - (62 + g3)) then for k := 0 to 3 do begin loc[k] := ((y + x) + (x * 47)); g1 := loc[8 mod 8] end else for k := 0 to 3 do begin loc[k] := ((97 + g1) + loc[0 mod 8]); g1 := 69 end;
  for k := 0 to 3 do begin loc[k] := (g3 * g1); y := y - (g1) mod 5 end;
  for k := 0 to 3 do begin loc[k] := 4; for k := 0 to 3 do begin loc[k] := ((g1 + g3) * y); x := (-(loc[4 mod 8]) - -(-(x))) end end;
  x := x + f101((loc[3 mod 8]  div 1 + (87 + 5)), 1) mod 7;
  x := (-(loc[9 mod 8]) * ((g1 - g3) - (80 * 37)));
  tab[(x + 64) mod 64] := (y + (17  div 1 + loc[0 mod 8]));
  x := x + f101(-(-(99)), 1) mod 7;
  if -(g1) > (g1 + -(y)) then x := x + f101(((97 + 12)  div 1 + loc[7 mod 8]), 1) mod 7 else x := x + f101((-(59) - (loc[0 mod 8] + 43)), 1) mod 7;
  return x + y
end;
function f103(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((g3 + y) + -(g3)); x := x + f101(((93  div 1 + loc[8 mod 8]) * -(90)), 1) mod 7 end;
  x := (((x * 13) + (g3 + x)) + y);
  tab[(x + 64) mod 64] := ((96 - loc[4 mod 8]) * (g1 + g1));
  x := x + f101(((y * 88) - -(14)), 1) mod 7;
  x := (((g1  div 1 + 29) + 66) - -((g1 * g3)));
  return x + y
end;
function f104(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := ((-(59)  div 1 + (44 - g3)) - ((94 - 21) + (g1 + 64)));
  x := x + f101(((loc[5 mod 8] - g1) - (18 + 5)), 1) mod 7;
  tab[(x + 64) mod 64] := (-(99) + (g1 + loc[4 mod 8]));
  x := x + f101(((y - y) + -(x)), 1) mod 7;
  x := x + f101(-((19 + g1)), 1) mod 7;
  return x + y
end;
function f105(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := 44; y := y - (((g1  div 1 + 31) + (80 * g3))) mod 5 end;
  y := y - ((x + (x  div 1 + 14))) mod 5;
  x := x + f104((-(g1) + -(44)), 1) mod 7;
  tab[(x + 64) mod 64] := 80;
  return x + y
end;
function f106(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := (loc[0 mod 8] * loc[1 mod 8]);
  x := g3;
  x := x + f104(((loc[0 mod 8] + loc[8 mod 8]) + (g1  div 1 + g1)), 1) mod 7;
  y := y - (-((y  div 1 + 43))) mod 5;
  tab[(x + 64) mod 64] := ((x * g1)  div 1 + g3);
  g1 := ((loc[8 mod 8] * g3) + 38);
  tab[(x + 64) mod 64] := -((loc[7 mod 8] * g3));
  return x + y
end;
function f107(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := -(-(41));
  tab[(x + 64) mod 64] := -(-(loc[8 mod 8]));
  g1 := (37  div 1 + ((57 + 63) * 76));
  x := x + f104(((g3 - loc[9 mod 8])  div 1 + (97 + g3)), 1) mod 7;
  y := y - (-((g3 * 60))) mod 5;
  for k := 0 to 3 do begin loc[k] := (46 + (loc[9 mod 8] * 30)); g1 := (g1 + ((g1 * 77) + (g3 * y))) end;
  return x + y
end;
function f108(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (-((x - 83))) mod 5;
  x := x + f107(((loc[0 mod 8]  div 1 + g3) * x), 1) mod 7;
  g1 := 77;
  y := y - ((-(19) + 98)) mod 5;
  g1 := y;
  tab[(x + 64) mod 64] := -((y * 51));
  for k := 0 to 3 do begin loc[k] := (-(g1) * (y + loc[9 mod 8])); tab[(x + 64) mod 64] := (loc[9 mod 8] - (g3  div 1 + 27)) end;
  tab[(x + 64) mod 64] := -((70 - loc[1 mod 8]));
  return x + y
end;
function f109(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (((g1 + x) + (x + 21))) mod 5;
  tab[(x + 64) mod 64] := (loc[7 mod 8] + (27 * loc[8 mod 8]));
  x := x + f107(((g3  div 1 + 19)  div 1 + (16  div 1 + loc[5 mod 8])), 1) mod 7;
  tab[(x + 64) mod 64] := (-(g3) * (x - 41));
  for k := 0 to 3 do begin loc[k] := (8  div 1 + (10 + loc[4 mod 8])); tab[(x + 64) mod 64] := ((97 - g3) * (g3 + loc[5 mod 8])) end;
  return x + y
end;
function f110(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := (((50 * x) - -(0)) + x);
  g1 := -(((y - g1) + (50 + g1)));
  x := x + f107(-(-(loc[0 mod 8])), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := (68  div 1 + (g1 + y)); x := x + f107((99 + (87 - 86)), 1) mod 7 end;
  return x + y
end;
function f111(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((y  div 1 + 11) + -(80)) = (-(loc[2 mod 8]) * loc[9 mod 8]) then for k := 0 to 3 do begin loc[k] := ((loc[0 mod 8] * g3)  div 1 + (loc[3 mod 8] - loc[0 mod 8])); x := ((54 * (x * 55)) * (31 * (g3 * loc[6 mod 8]))) end else if ((loc[8 mod 8]  div 1 + x) + -(20)) < ((g3 + 3) + loc[0 mod 8]) then y := y - (g3) mod 5 else y := y - (97) mod 5;
  tab[(x + 64) mod 64] := ((g1  div 1 + y)  div 1 + (g1  div 1 + g3));
  tab[(x + 64) mod 64] := ((g3 * g1) * -(y));
  if (g3  div 1 + (x + loc[0 mod 8])) > y and not ((x + g3) = 0) then tab[(x + 64) mod 64] := (g3 + loc[8 mod 8]) else y := -(80);
  return x + y
end;
function f112(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f110(91, 1) mod 7;
  tab[(x + 64) mod 64] := ((y  div 1 + 54) - -(79));
  if ((x - loc[9 mod 8])  div 1 + (g3 + g3)) < (loc[7 mod 8]  div 1 + 56) then if ((59  div 1 + g3)  div 1 + -(loc[7 mod 8])) <= g3 and not (57 = 0) then y := (((17  div 1 + 20) - -(x)) + ((y + 43) + (89  div 1 + 86))) else g1 := x else for k := 0 to 3 do begin loc[k] := -((g1 - x)); x := (((loc[9 mod 8]  div 1 + 51) + x) + (-(42) * -(61))) end;
  x := (56 * ((loc[4 mod 8] - x) + (g3 - g1)));
  tab[(x + 64) mod 64] := -(-(y));
  return x + y
end;
function f113(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := -(((13 + loc[0 mod 8]) + (loc[1 mod 8] + 41)));
  y := (y  div 1 + 19);
  x := x + f110(-(loc[6 mod 8]), 1) mod 7;
  x := x + f110(g3, 1) mod 7;
  y := y - (((x  div 1 + g1) - (loc[5 mod 8]  div 1 + 3))) mod 5;
  x := -(-((75 + 12)));
  g1 := (loc[1 mod 8]  div 1 + -((g3 - 50)));
  tab[(x + 64) mod 64] := (-(56) + -(39));
  return x + y
end;
function f114(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := ((23 * g3) + -(y));
  g1 := g3;
  x := (10 * ((90 + 78) + g3));
  x := (-(80) * ((g1  div 1 + g3) + (y  div 1 + g3)));
  return x + y
end;
function f115(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((loc[2 mod 8]  div 1 + loc[9 mod 8]) + -(x)); if 72 <= ((58 + g3) - g3) then y := y - (g1) mod 5 else y := y - (y) mod 5 end;
  g1 := (g1 + -((loc[0 mod 8] + loc[6 mod 8])));
  g1 := x;
  if ((y * 4) + loc[5 mod 8]) < (-(g1) - (42 + 6)) and not ((loc[3 mod 8]  div 1 + 45) = 0) then g1 := ((13  div 1 + (g3 + y)) - -(-(51))) else g1 := (loc[4 mod 8] + ((34 + 9) + (46 + loc[5 mod 8])));
  tab[(x + 64) mod 64] := ((11 + 16)  div 1 + (loc[2 mod 8] + g3));
  y := (92 + -((loc[4 mod 8] + y)));
  if -(-(loc[6 mod 8])) > ((loc[3 mod 8] - y) + (loc[9 mod 8] * loc[6 mod 8])) then y := y - (((loc[8 mod 8] - x) - (x * 64))) mod 5 else g1 := -(((loc[6 mod 8] + g3) + (loc[6 mod 8] + g1)));
  return x + y
end;
function f116(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (loc[2 mod 8]) mod 5;
  if -((x + y)) <= 58 then for k := 0 to 3 do begin loc[k] := (g1 * (46 + x)); x := 13 end else if ((g3 - loc[7 mod 8]) + (54  div 1 + 95)) > (y - -(g3)) then y := y - (((11 + g3) - (g1 - g3))) mod 5 else y := y - (-((g3 + g3))) mod 5;
  if x > -(loc[6 mod 8]) then for k := 0 to 3 do begin loc[k] := (-(x)  div 1 + (g1 + g1)); x := (g3 * (-(g3) - (y + 17))) end else x := x + f113(((g3 + 43)  div 1 + -(g3)), 1) mod 7;
  g1 := (-((loc[4 mod 8] + g3))  div 1 + ((x + 50) + (x + g3)));
  y := ((loc[6 mod 8] + -(g3)) - g3);
  y := ((-(16) - (loc[1 mod 8] - y)) * 15);
  y := y - (-(g3)) mod 5;
  tab[(x + 64) mod 64] := ((g3 + x)  div 1 + (89 + loc[8 mod 8]));
  return x + y
end;
function f117(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := (x * (loc[0 mod 8] - y));
  if 87 <= ((loc[7 mod 8] - y) + y) then tab[(x + 64) mod 64] := -((loc[3 mod 8] - 88)) else x := x + f116((-(y) - -(g3)), 1) mod 7;
  tab[(x + 64) mod 64] := ((g3 * loc[6 mod 8]) - (g3 + 27));
  for k := 0 to 3 do begin loc[k] := -((g1 + 64)); g1 := -((-(10)  div 1 + (g1 - 88))) end;
  if (-(x) - g3) <> (g3  div 1 + g3) then y := -(g3) else g1 := (((x  div 1 + loc[9 mod 8]) * (23 + loc[6 mod 8])) + g1);
  y := 86;
  return x + y
end;
function f118(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := (-(84) + (12 - loc[8 mod 8]));
  if ((loc[1 mod 8] + loc[2 mod 8]) + (g3 + 88)) > ((loc[8 mod 8]  div 1 + x)  div 1 + (loc[4 mod 8] + 7)) then y := y - (92) mod 5 else for k := 0 to 3 do begin loc[k] := (78 + (y  div 1 + 80)); y := y - (((x * x) - 11)) mod 5 end;
  if ((18  div 1 + g3) + (45 + 13)) <> -(-(57)) and not (78 = 0) then y := g1 else x := x + f116(((loc[9 mod 8] + 69) + (loc[6 mod 8] + g1)), 1) mod 7;
  g1 := ((-(97) - (24  div 1 + g3)) + ((y + x) - g3));
  return x + y
end;
function f119(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if (-(y) + (g3 + loc[1 mod 8])) >= ((x * 68) * (g3 + loc[6 mod 8])) and not (g3 = 0) then if -(6) < g3 then y := (((y + loc[8 mod 8]) + (loc[6 mod 8]  div 1 + g3))  div 1 + ((17 + x) + (8 + x))) else x := 1 else x := x + f116(50, 1) mod 7;
  y := y - ((-(y) - -(g1))) mod 5;
  x := x + f116(-((g1 * loc[8 mod 8])), 1) mod 7;
  y := y - (((g3 + g1) * (g3 - loc[5 mod 8]))) mod 5;
  return x + y
end;
function f120(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := (((y  div 1 + g3)  div 1 + (64 + x)) - (-(g3) + (g3 * x)));
  tab[(x + 64) mod 64] := (-(loc[8 mod 8]) + (g3 + g1));
  for k := 0 to 3 do begin loc[k] := 71; y := y - (((g3  div 1 + 19) - (42 * loc[5 mod 8]))) mod 5 end;
  g1 := -(-((22  div 1 + 23)));
  g1 := -((-(loc[4 mod 8]) + (loc[9 mod 8]  div 1 + x)));
  for k := 0 to 3 do begin loc[k] := -((g1 + g1)); for k := 0 to 3 do begin loc[k] := x; y := g3 end end;
  x := (((10 - g3) - -(loc[0 mod 8])) - (-(g3) + (loc[4 mod 8]  div 1 + y)));
  return x + y
end;
function f121(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (12) mod 5;
  x := x + f119(y, 1) mod 7;
  tab[(x + 64) mod 64] := -((g3 - 80));
  if (-(g3) + g3) <= x then for k := 0 to 3 do begin loc[k] := (loc[7 mod 8] * (g3 - 24)); g1 := ((g1 + -(loc[9 mod 8])) * g1) end else if ((97  div 1 + 76)  div 1 + (5  div 1 + g1)) <> (-(45) - (x + loc[3 mod 8])) then y := y - ((-(loc[9 mod 8]) + g1)) mod 5 else y := -((-(g1)  div 1 + (6 + g1)));
  return x + y
end;
function f122(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((15 * 43)  div 1 + -(loc[5 mod 8])); y := y - ((81 - -(g3))) mod 5 end;
  tab[(x + 64) mod 64] := ((x - x)  div 1 + (91 + g1));
  g1 := (x - (-(loc[8 mod 8]) + (77 * loc[4 mod 8])));
  x := x + f119((loc[7 mod 8] * (y - 49)), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := g1; for k := 0 to 3 do begin loc[k] := (g3 + (loc[7 mod 8] - g3)); y := y - (((loc[8 mod 8] + g1) + (y + x))) mod 5 end end;
  for k := 0 to 3 do begin loc[k] := x; x := y end;
  return x + y
end;
function f123(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := -((g1 + g3));
  tab[(x + 64) mod 64] := ((g3 * y) * (55  div 1 + g1));
  for k := 0 to 3 do begin loc[k] := ((loc[0 mod 8] * y)  div 1 + (x - loc[0 mod 8])); x := x + f122(-(-(x)), 1) mod 7 end;
  y := y - (x) mod 5;
  tab[(x + 64) mod 64] := -((g3  div 1 + x));
  x := x + f122(-((loc[5 mod 8]  div 1 + 48)), 1) mod 7;
  return x + y
end;
function f124(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := (((loc[6 mod 8] * g3) + x) + ((loc[6 mod 8]  div 1 + 9)  div 1 + (loc[1 mod 8] - g1)));
  x := x + f122(((30 - g3) + (g1 * g3)), 1) mod 7;
  y := (((y - g3) + g1) + 54);
  x := x + f122(((g3 * loc[0 mod 8]) * (y * x)), 1) mod 7;
  g1 := (-((loc[0 mod 8] + g3)) + ((98 * x) + (g3 + loc[6 mod 8])));
  for k := 0 to 3 do begin loc[k] := (-(g3)  div 1 + 29); if (-(g3) - (y + 18)) < x then y := y - (-(-(g3))) mod 5 else y := (((5 * 71) + -(g1))  div 1 + 18) end;
  if 82 = ((x + g1) + -(loc[9 mod 8])) then x := -((g3 + x)) else y := 64;
  return x + y
end;
function f125(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := -(((loc[1 mod 8]  div 1 + g3) * (61 + 53)));
  y := y - (-((55 - y))) mod 5;
  y := y - ((y + -(92))) mod 5;
  x := -(-((38 - x)));
  x := x + f122(((47 + g3) * (89  div 1 + 24)), 1) mod 7;
  if (42 + (51 + g3)) <> -((g3 + 43)) then y := (78 * (x + (g1 * loc[8 mod 8]))) else for k := 0 to 3 do begin loc[k] := (g1 * (x - g3)); x := -(((loc[9 mod 8] * g1) + (loc[3 mod 8] - y))) end;
  x := -(loc[4 mod 8]);
  return x + y
end;
function f126(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (((g1 + 36) - -(g3))) mod 5;
  x := x + f125(loc[8 mod 8], 1) mod 7;
  x := g3;
  for k := 0 to 3 do begin loc[k] := (-(g3) + g1); y := (((g1 + loc[1 mod 8])  div 1 + x) * ((loc[9 mod 8] * y) + 23)) end;
  g1 := -(1);
  for k := 0 to 3 do begin loc[k] := (-(g3) - (y  div 1 + loc[6 mod 8])); y := y - (-(x)) mod 5 end;
  for k := 0 to 3 do begin loc[k] := (-(y)  div 1 + (loc[8 mod 8]  div 1 + x)); y := y - ((-(47) + (g1  div 1 + 37))) mod 5 end;
  return x + y
end;
function f127(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (-(-(1))) mod 5;
  for k := 0 to 3 do begin loc[k] := -(48); x := x + f125(((x - x)  div 1 + (loc[6 mod 8]  div 1 + loc[8 mod 8])), 1) mod 7 end;
  tab[(x + 64) mod 64] := -(g1);
  tab[(x + 64) mod 64] := ((g1 * y) + -(loc[0 mod 8]));
  x := x + f125(-(-(x)), 1) mod 7;
  return x + y
end;
function f128(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (((y * y) - -(39))) mod 5;
  y := (g1 + ((x  div 1 + 94) - (loc[0 mod 8] + g3)));
  x := x + f125((-(g1) - (loc[9 mod 8] * g3)), 1) mod 7;
  for k := 0 to 3 do begin loc[k] := 75; g1 := (-((73 + loc[8 mod 8])) * ((y  div 1 + loc[2 mod 8]) + (62  div 1 + 48))) end;
  tab[(x + 64) mod 64] := ((56 + 0)  div 1 + (g3 - loc[5 mod 8]));
  g1 := -(((loc[1 mod 8] * 39) * (g3  div 1 + loc[5 mod 8])));
  for k := 0 to 3 do begin loc[k] := ((y + 9) + -(loc[8 mod 8])); tab[(x + 64) mod 64] := (g3 + -(y)) end;
  for k := 0 to 3 do begin loc[k] := 13; tab[(x + 64) mod 64] := ((loc[0 mod 8] + loc[4 mod 8]) + (g1 + y)) end;
  return x + y
end;
function f129(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := ((-(43)  div 1 + x) + g1);
  y := 23;
  if ((loc[4 mod 8] * 58) * -(loc[9 mod 8])) > (x * (y + 84)) then g1 := 85 else y := y - ((-(x) - -(g3))) mod 5;
  if 73 < loc[0 mod 8] then y := y - (((x - y) - (x - x))) mod 5 else y := y - (((61  div 1 + loc[2 mod 8])  div 1 + (x + x))) mod 5;
  y := y - (((85 + 31) + (g3 + 58))) mod 5;
  return x + y
end;
function f130(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((g3 * 12) + (y * 7)); g1 := (-((96 + y)) + ((g1 + x)  div 1 + g1)) end;
  g1 := (x + 25);
  for k := 0 to 3 do begin loc[k] := ((x - loc[5 mod 8]) * (g3  div 1 + 40)); y := y - (-(y)) mod 5 end;
  x := (g3 - -(-(g1)));
  y := y - ((-(g3) - -(g3))) mod 5;
  return x + y
end;
function f131(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((x * 49) + (g1 * loc[7 mod 8])) = ((g3 + y) + -(loc[9 mod 8])) then for k := 0 to 3 do begin loc[k] := 8; g1 := x end else y := -(((loc[3 mod 8] + y) * g3));
  if 80 < ((g3 - g1) + -(g3)) and not ((loc[2 mod 8] - 29) = 0) then y := y - (-((y * g3))) mod 5 else if -((loc[3 mod 8] + g1)) <= ((g3 * y) - (y - y)) then g1 := g1 else y := y - ((-(2) + (x  div 1 + y))) mod 5;
  g1 := (((x + y) - (x  div 1 + g1)) + ((y - 20)  div 1 + (g1 + loc[0 mod 8])));
  for k := 0 to 3 do begin loc[k] := ((g1 + g3)  div 1 + (loc[9 mod 8] - y)); x := x + f128(-(32), 1) mod 7 end;
  if -((loc[5 mod 8] + g3)) = y and not ((g3  div 1 + y) = 0) then x := x + f128(((g3  div 1 + y) + g3), 1) mod 7 else g1 := -(((68 * 29) + -(loc[5 mod 8])));
  if 90 >= ((g3 + x)  div 1 + -(y)) then if (g1 + (y + y)) > (-(x)  div 1 + (51 * g3)) then y := y - ((-(58) - (loc[5 mod 8] + x))) mod 5 else x := -(x) else y := -(((0  div 1 + g1) + -(76)));
  return x + y
end;
function f132(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((loc[3 mod 8] + 10) + x) < (g3 + (56 * g1)) then for k := 0 to 3 do begin loc[k] := ((g3 - y)  div 1 + (loc[2 mod 8] * 62)); g1 := (-((loc[6 mod 8] + loc[7 mod 8])) * 9) end else tab[(x + 64) mod 64] := ((loc[7 mod 8] + loc[0 mod 8]) - -(31));
  for k := 0 to 3 do begin loc[k] := y; y := y - (-(loc[7 mod 8])) mod 5 end;
  x := x + f131((g3 + 77), 1) mod 7;
  y := -(((14  div 1 + g3) + g3));
  x := x + f131(-(-(y)), 1) mod 7;
  if ((g1 * g3)  div 1 + loc[0 mod 8]) <> x then for k := 0 to 3 do begin loc[k] := ((loc[3 mod 8] + g3) + y); x := -(((g3 * y) - (y  div 1 + 79))) end else if (-(y) - -(11)) > 51 and not (17 = 0) then g1 := (((g3 + g1) * (78 + 94)) + (y - (29 + loc[2 mod 8]))) else y := y - (((loc[6 mod 8] - g3) * x)) mod 5;
  for k := 0 to 3 do begin loc[k] := (g1 + 57); if (g1  div 1 + -(g3)) = -(y) then tab[(x + 64) mod 64] := y else y := y - ((loc[6 mod 8] + -(g1))) mod 5 end;
  y := (-((46  div 1 + y))  div 1 + ((g3 * loc[5 mod 8]) + g3));
  return x + y
end;
function f133(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((g3 - loc[5 mod 8]) - (g1 + 30)) < ((loc[0 mod 8] * g1) - -(61)) then x := -(-(x)) else x := -((x + y));
  x := (((21 + x) - (x + loc[7 mod 8])) + ((g1 - g1) + (g3  div 1 + 6)));
  if (g3 * (y + 66)) > ((78  div 1 + 84) - (6  div 1 + y)) then x := ((31 + (loc[1 mod 8] * loc[4 mod 8])) + -((2 + x))) else y := (((loc[3 mod 8] + 96)  div 1 + (loc[8 mod 8] + loc[5 mod 8])) + (-(71)  div 1 + (loc[7 mod 8] + 86)));
  x := ((g1 + loc[9 mod 8]) * ((y  div 1 + 38) + (x - y)));
  return x + y
end;
function f134(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := ((g3 + g1) + (y + g3));
  y := y - (y) mod 5;
  x := ((y + (loc[9 mod 8]  div 1 + loc[0 mod 8])) + 74);
  for k := 0 to 3 do begin loc[k] := x; tab[(x + 64) mod 64] := ((19  div 1 + 29) + 88) end;
  return x + y
end;
function f135(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if (g3 * (y  div 1 + loc[3 mod 8])) < (y  div 1 + -(loc[7 mod 8])) and not ((loc[5 mod 8] + g1) = 0) then tab[(x + 64) mod 64] := (-(y)  div 1 + (9 + 26)) else tab[(x + 64) mod 64] := -(loc[7 mod 8]);
  if ((g1 + x) + (14 + loc[0 mod 8])) > -(g3) then x := x + f134(-(-(y)), 1) mod 7 else y := y - (((g1 + loc[6 mod 8])  div 1 + (g3 * g3))) mod 5;
  tab[(x + 64) mod 64] := -(-(loc[4 mod 8]));
  for k := 0 to 3 do begin loc[k] := g3; x := 52 end;
  tab[(x + 64) mod 64] := 49;
  g1 := (((72  div 1 + loc[7 mod 8]) * (g3 + loc[6 mod 8])) * (y + (85 * y)));
  tab[(x + 64) mod 64] := -((68 + 97));
  for k := 0 to 3 do begin loc[k] := -((44 - 75)); g1 := (((x + y) + 62)  div 1 + 18) end;
  return x + y
end;
function f136(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (g3) mod 5;
  tab[(x + 64) mod 64] := ((loc[9 mod 8] - x)  div 1 + (73 + y));
  y := ((42 * -(94)) * (-(g3) - (g1 + y)));
  for k := 0 to 3 do begin loc[k] := -((g1 - loc[0 mod 8])); y := y - (((g1 + y) - (g3  div 1 + loc[6 mod 8]))) mod 5 end;
  g1 := ((-(68) + (y - 72))  div 1 + -((g3 + g3)));
  return x + y
end;
function f137(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := (53 + (23 + y));
  x := -(((loc[9 mod 8] - x) * 63));
  x := x + f134(((x * 72) - (loc[5 mod 8] + g3)), 1) mod 7;
  if 86 > 67 then x := x + f134((g1 + (21 * 45)), 1) mod 7 else for k := 0 to 3 do begin loc[k] := (-(10) + -(y)); y := y - (((x * 37)  div 1 + -(58))) mod 5 end;
  if -((x - 39)) > -((75 + 91)) and not ((g3 - 52) = 0) then y := y - (37) mod 5 else y := y - ((-(g3) + (24 + x))) mod 5;
  if -(-(g3)) = g1 then if (-(x) - (y + g3)) < -((g3 - 93)) then x := (((loc[6 mod 8] + 58)  div 1 + (g3 - 79)) - ((g3 + 74) + (loc[4 mod 8] + 45))) else tab[(x + 64) mod 64] := ((loc[0 mod 8] * g3)  div 1 + (0 * g3)) else y := (-((x + x)) + y);
  y := y - ((g3 + (g3 - 80))) mod 5;
  tab[(x + 64) mod 64] := (-(57) * (53 + y));
  return x + y
end;
function f138(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := (-(x) + (80 + 63)); y := (7 - (g1 + (78 * g3))) end;
  g1 := -(y);
  x := -(g3);
  if ((62 + loc[3 mod 8]) * (y + 81)) = -(77) and not ((g1 - 52) = 0) then if -((42 + x)) <= loc[4 mod 8] then tab[(x + 64) mod 64] := (g3 + (82 * g1)) else y := y - ((6 - loc[1 mod 8])) mod 5 else tab[(x + 64) mod 64] := ((33 * 1)  div 1 + (60  div 1 + x));
  x := (-((99 + g1)) + ((g3 + 44) + (loc[6 mod 8] + g3)));
  g1 := g1;
  return x + y
end;
function f139(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := ((-(y)  div 1 + (g1 + g1))  div 1 + ((x + 58) + 64));
  y := y - ((-(g1)  div 1 + (g1 + g3))) mod 5;
  tab[(x + 64) mod 64] := (g1 + (68 - loc[9 mod 8]));
  y := ((-(45) - (g3 + y))  div 1 + (-(73) + -(g1)));
  tab[(x + 64) mod 64] := -(86);
  for k := 0 to 3 do begin loc[k] := ((g3 * 89) * (x - 68)); if y >= (loc[5 mod 8] + -(10)) and not (y = 0) then g1 := (loc[5 mod 8] - ((loc[0 mod 8] + y)  div 1 + (50 + loc[2 mod 8]))) else tab[(x + 64) mod 64] := ((91 - y) - (x * loc[3 mod 8])) end;
  tab[(x + 64) mod 64] := x;
  if ((g1 - x) + 75) <= -(-(g3)) then if 14 <> 84 and not (-(g3) = 0) then y := y - ((g3 * -(78))) mod 5 else tab[(x + 64) mod 64] := ((loc[7 mod 8] + x)  div 1 + (g1  div 1 + y)) else tab[(x + 64) mod 64] := -((loc[7 mod 8] + y));
  return x + y
end;
function f140(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := y - (((99 * 40) * (loc[0 mod 8]  div 1 + loc[7 mod 8]))) mod 5;
  g1 := -((43  div 1 + (loc[2 mod 8] * 38)));
  y := loc[9 mod 8];
  x := (y + 50);
  if ((g1 * 5) * (74  div 1 + 85)) > (75 + g1) and not (-(y) = 0) then y := y - (((x * 2) * 20)) mod 5 else for k := 0 to 3 do begin loc[k] := -(g1); y := ((-(30) + (g3 * 32)) + y) end;
  return x + y
end;
function f141(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((47 + 6) - -(62)); g1 := y end;
  if ((y + g3) + (x + g3)) > -((g1 - g3)) and not ((75 + loc[8 mod 8]) = 0) then x := ((6 + (33 + loc[2 mod 8])) - -((g1  div 1 + 74))) else for k := 0 to 3 do begin loc[k] := x; g1 := (((g3 * g3) - (y - loc[0 mod 8])) + ((26 * 54)  div 1 + (19 + loc[3 mod 8]))) end;
  x := x + f140(((75  div 1 + x) * (98 + 35)), 1) mod 7;
  x := 2;
  x := x + f140(((94  div 1 + y) + (loc[8 mod 8]  div 1 + loc[4 mod 8])), 1) mod 7;
  y := y - ((y - loc[9 mod 8])) mod 5;
  return x + y
end;
function f142(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if g3 < ((y + g3) - -(g3)) then x := ((-(y) - x) + -((91 + g1))) else x := ((-(y)  div 1 + (60 - g1)) + ((y + loc[1 mod 8]) - (loc[9 mod 8] - g3)));
  x := (((y * 47) + 58) + loc[1 mod 8]);
  for k := 0 to 3 do begin loc[k] := ((y + 97)  div 1 + (71 + g1)); tab[(x + 64) mod 64] := 11 end;
  x := -(((loc[3 mod 8] - g3) * g3));
  if -(-(35)) > ((loc[5 mod 8] - x) + 29) then x := x + f140(x, 1) mod 7 else y := -((38 + loc[6 mod 8]));
  y := y - (((y + loc[1 mod 8]) + -(g3))) mod 5;
  return x + y
end;
function f143(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if -((g3 + x)) >= -(-(g1)) and not ((loc[2 mod 8] + 93) = 0) then y := 75 else x := -(-((loc[9 mod 8] - 91)));
  y := y - (-(-(loc[0 mod 8]))) mod 5;
  y := g3;
  x := x + f140(((74  div 1 + g1)  div 1 + (24  div 1 + g1)), 1) mod 7;
  y := y - (x) mod 5;
  if (85 * (29 - 52)) <> (-(50) * (x - x)) and not (-(g1) = 0) then y := 95 else if ((4 + g3) + (73 + 47)) >= (loc[0 mod 8]  div 1 + (88  div 1 + loc[7 mod 8])) then g1 := 73 else tab[(x + 64) mod 64] := ((20 + 55) * (g1 - g3));
  return x + y
end;
function f144(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := (-(g1) - (x * g1)); if 45 < ((15 - g1) + x) then x := (((16 + 74) - (29 + x)) * x) else y := y - (-((g1 + 2))) mod 5 end;
  if (7 - (y * 14)) < ((22 - loc[0 mod 8]) + (y - g3)) then tab[(x + 64) mod 64] := -(g1) else if g3 <> ((40 + y) + loc[5 mod 8]) and not ((g3 + loc[2 mod 8]) = 0) then g1 := x else g1 := (-((y + g3)) + (37 - (g3 + loc[9 mod 8])));
  if ((80 + 43) * loc[0 mod 8]) < (g1  div 1 + (x  div 1 + g1)) then y := y - (((95  div 1 + y) + -(g3))) mod 5 else tab[(x + 64) mod 64] := g3;
  if 54 > ((g3 - g3) + g3) then for k := 0 to 3 do begin loc[k] := (-(loc[0 mod 8])  div 1 + 70); tab[(x + 64) mod 64] := (-(y) + -(43)) end else x := x + f143(-(y), 1) mod 7;
  y := y - ((y * (34 - y))) mod 5;
  y := y - (26) mod 5;
  return x + y
end;
function f145(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((g3 - 24) * x) <= ((g3 * x) + loc[4 mod 8]) then y := -(((x - g3) - (g3  div 1 + g3))) else for k := 0 to 3 do begin loc[k] := (-(loc[7 mod 8]) * (g1 + y)); tab[(x + 64) mod 64] := ((y  div 1 + 99) + -(63)) end;
  tab[(x + 64) mod 64] := (g3  div 1 + (12 + g1));
  for k := 0 to 3 do begin loc[k] := ((g3 - x) + g1); y := y - (-(47)) mod 5 end;
  y := (((25  div 1 + g3) + (y * 41)) * ((y + 28) * (29 + g1)));
  y := y - (((loc[9 mod 8] - loc[8 mod 8]) + (g3 * loc[8 mod 8]))) mod 5;
  for k := 0 to 3 do begin loc[k] := ((28 + g1)  div 1 + -(38)); y := 95 end;
  y := -(80);
  return x + y
end;
function f146(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := -((5  div 1 + x));
  x := x + f143((-(82) - (g3 + g3)), 1) mod 7;
  g1 := -(((loc[0 mod 8] + g3) - (g3 + g3)));
  x := 39;
  y := ((-(13) + (88  div 1 + g1)) * (-(g1) + (x + g1)));
  if (-(x) * (g3 + g1)) <> -((y + 35)) then x := 24 else if -(g3) <> ((x * loc[5 mod 8]) + (y  div 1 + loc[3 mod 8])) then tab[(x + 64) mod 64] := -((g3  div 1 + 60)) else y := y - (((g3 - 47) - (g3 + loc[6 mod 8]))) mod 5;
  return x + y
end;
function f147(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f146((-(58) + (g1 - loc[4 mod 8])), 1) mod 7;
  y := y - (82) mod 5;
  y := y - ((-(24) - -(x))) mod 5;
  for k := 0 to 3 do begin loc[k] := (88 + (loc[8 mod 8]  div 1 + 92)); tab[(x + 64) mod 64] := (-(7) + (46  div 1 + 37)) end;
  x := (25 - ((18 * 28) + -(g3)));
  return x + y
end;
function f148(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := (((19 + loc[6 mod 8]) + (11 - 39))  div 1 + ((12 * loc[7 mod 8]) + (g3 * loc[7 mod 8])));
  x := 74;
  y := y - (((39 + 64)  div 1 + g3)) mod 5;
  if ((93 + g1)  div 1 + loc[2 mod 8]) > ((33 * loc[2 mod 8]) + (loc[9 mod 8] - x)) then tab[(x + 64) mod 64] := -((g1 - g1)) else g1 := 74;
  for k := 0 to 3 do begin loc[k] := -(loc[3 mod 8]); x := x + f146((-(g1) + (y * g1)), 1) mod 7 end;
  return x + y
end;
function f149(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := (-((g3 - 14))  div 1 + loc[7 mod 8]);
  for k := 0 to 3 do begin loc[k] := (g1 + (22  div 1 + y)); for k := 0 to 3 do begin loc[k] := -((12 + g1)); y := y - (((68  div 1 + g3) + (30 + loc[8 mod 8]))) mod 5 end end;
  x := x + f146((-(g3) * (g3  div 1 + g3)), 1) mod 7;
  y := y - (g1) mod 5;
  if loc[0 mod 8] >= ((y + loc[7 mod 8]) + x) then y := (((x + 13) - (loc[9 mod 8] - loc[9 mod 8])) + ((93  div 1 + y) + (51 - g3))) else y := y - ((-(46) + -(50))) mod 5;
  g1 := -(((g3  div 1 + y) - (x + g1)));
  x := x + f146(((loc[2 mod 8]  div 1 + x) + (79 * x)), 1) mod 7;
  return x + y
end;
function f150(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := ((g3 - 7) + (g3 - 14));
  if x < ((g1 + g3)  div 1 + -(g3)) and not (-(g1) = 0) then g1 := -(((g1 * loc[7 mod 8]) + (g3 * x))) else x := ((-(x) + (77 + 73))  div 1 + ((x + x) + (loc[7 mod 8] + 3)));
  x := x + f149(g3, 1) mod 7;
  x := x + f149((-(y) * loc[9 mod 8]), 1) mod 7;
  y := y - ((-(g3) * (x + g3))) mod 5;
  return x + y
end;
function f151(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  g1 := (-(g1) + loc[7 mod 8]);
  if -((loc[5 mod 8] - y)) > 9 and not ((y + x) = 0) then x := (x - (y * (y + g3))) else y := y - (((x * 53) - (58 * g1))) mod 5;
  tab[(x + 64) mod 64] := (g1 + 11);
  g1 := (loc[9 mod 8] * ((x + y) - (94 + y)));
  x := x + f149((-(3) * (g3 + 2)), 1) mod 7;
  y := y;
  g1 := ((-(66) * (g1 - y)) + (-(52)  div 1 + x));
  if 84 <> ((20  div 1 + loc[2 mod 8])  div 1 + (25 - g3)) then if -((g3 + y)) <> -((g1 * loc[2 mod 8])) then tab[(x + 64) mod 64] := -((g1 + loc[9 mod 8])) else y := y - ((g1 * g3)) mod 5 else for k := 0 to 3 do begin loc[k] := y; y := (g3 + ((x  div 1 + x) + (loc[4 mod 8] + x))) end;
  return x + y
end;
function f152(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  tab[(x + 64) mod 64] := ((g1 * 0) + -(x));
  for k := 0 to 3 do begin loc[k] := (-(96) * -(g3)); g1 := 65 end;
  for k := 0 to 3 do begin loc[k] := (-(42) - (61 + loc[0 mod 8])); g1 := (((g3 + 57)  div 1 + -(56)) * ((1 * loc[7 mod 8]) + -(15))) end;
  y := y - ((-(g3) - (45 - g3))) mod 5;
  for k := 0 to 3 do begin loc[k] := ((x * 48) + g1); y := y - (((loc[1 mod 8] + x) + (g1 - g3))) mod 5 end;
  if -(loc[8 mod 8]) <= -((g3 + g3)) then y := y - (((g3 + y) - (18 + 32))) mod 5 else for k := 0 to 3 do begin loc[k] := ((55  div 1 + y) + (loc[8 mod 8] - g1)); y := y - (10) mod 5 end;
  g1 := -(-((x + 44)));
  tab[(x + 64) mod 64] := ((86 - g3) - -(4));
  return x + y
end;
function f153(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  y := (((y * loc[7 mod 8]) + -(loc[0 mod 8])) + 21);
  x := (((21 - 23) * (x + loc[4 mod 8]))  div 1 + (-(74) + (g3 + 36)));
  g1 := -(-(y));
  tab[(x + 64) mod 64] := (-(loc[3 mod 8])  div 1 + y);
  return x + y
end;
function f154(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := x + f152((8 + (loc[8 mod 8] + 30)), 1) mod 7;
  if -((y * y)) < -(g1) and not ((77  div 1 + g3) = 0) then x := (((g3 - loc[4 mod 8]) * -(87)) + -(g3)) else tab[(x + 64) mod 64] := ((loc[8 mod 8] * 95) - (15 + 92));
  if -((x - 77)) = ((y * g3) * -(g1)) then if x <> (g1 - (x + y)) and not ((54 + 37) = 0) then y := y - (((g3 + y) * (g3 + x))) mod 5 else y := (34 * x) else y := y - ((-(g3) - -(76))) mod 5;
  x := g3;
  x := x + f152(((g3 - y)  div 1 + (y + y)), 1) mod 7;
  y := y - (-((y - 17))) mod 5;
  x := x + f152((y - (g1 + 82)), 1) mod 7;
  return x + y
end;
function f155(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := -(((y + 49) * (loc[6 mod 8] - x)));
  y := y - (((g3 + g3) + (g3 + x))) mod 5;
  y := y - (((g1 - loc[4 mod 8]) + (x + 96))) mod 5;
  if 88 <> ((89 - 36) + -(loc[2 mod 8])) and not ((loc[2 mod 8]  div 1 + g1) = 0) then for k := 0 to 3 do begin loc[k] := (-(y) + -(g1)); y := -(((x + 1) * (loc[6 mod 8] + g3))) end else for k := 0 to 3 do begin loc[k] := ((y + x)  div 1 + (loc[0 mod 8] + loc[3 mod 8])); g1 := (-((79 + x)) + (g1 + (loc[0 mod 8] + g3))) end;
  if ((73 - loc[0 mod 8]) * (g1 * g3)) < x then tab[(x + 64) mod 64] := (-(22) + (61 * x)) else y := y - (((loc[5 mod 8] * y) * (54  div 1 + 15))) mod 5;
  if ((g3 * y) + g1) = ((32 - loc[8 mod 8]) + (y - loc[3 mod 8])) then for k := 0 to 3 do begin loc[k] := -((loc[5 mod 8]  div 1 + g3)); y := y - (-((y - loc[2 mod 8]))) mod 5 end else x := x + f152(((g3 + y) + 84), 1) mod 7;
  y := y - (((5  div 1 + 4) - -(96))) mod 5;
  x := x + f152(-(x), 1) mod 7;
  return x + y
end;
function f156(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if x > (-(g1) + (46  div 1 + 47)) then x := (g3  div 1 + ((y - 29) + -(y))) else y := y;
  x := (-((7  div 1 + g3)) + ((g3 * x) + (loc[2 mod 8] + loc[7 mod 8])));
  if -((y  div 1 + 25)) > ((g3 + g3)  div 1 + (91 * g3)) then y := y - (g3) mod 5 else if ((g1 + g1) * (73 - x)) <= -((loc[0 mod 8]  div 1 + g3)) then x := (((46  div 1 + loc[1 mod 8]) + g1) * 9) else y := y - (((g1 + y) + x)) mod 5;
  for k := 0 to 3 do begin loc[k] := ((7 + g1) - -(y)); y := -(((63 - 9) - (loc[6 mod 8] * 56))) end;
  x := x + f155((-(g1) * (87 * loc[3 mod 8])), 1) mod 7;
  if (x  div 1 + x) <= (y - (g3 + g3)) then for k := 0 to 3 do begin loc[k] := loc[5 mod 8]; y := -((-(g3) + (29 * x))) end else for k := 0 to 3 do begin loc[k] := ((42 * g1)  div 1 + -(y)); y := (65  div 1 + -(-(x))) end;
  return x + y
end;
function f157(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  if ((92 - y) * (g3 + x)) <> ((x - 73) * -(27)) then if g1 >= ((y * 52) * (loc[7 mod 8] - x)) then y := y - (((g1 - 91)  div 1 + -(loc[2 mod 8]))) mod 5 else g1 := ((-(y) * y) * (g1 * g3)) else tab[(x + 64) mod 64] := (-(2) + -(13));
  tab[(x + 64) mod 64] := ((loc[3 mod 8] * 14) - (x + 69));
  x := x + f155(66, 1) mod 7;
  tab[(x + 64) mod 64] := (g1 * g3);
  return x + y
end;
function f158(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := ((g1 + 42) + (y + g1)); if 51 <> ((52 + 93)  div 1 + x) then y := y - (loc[5 mod 8]) mod 5 else y := (-((x * g1)) + x) end;
  y := y - (g3) mod 5;
  x := x + f155(((20 + 2) + x), 1) mod 7;
  y := y - (((48 + g3) - (loc[3 mod 8] - 29))) mod 5;
  g1 := (((y * y) - -(89)) + ((9 - g3) + -(loc[0 mod 8])));
  if (22 + -(x)) <> ((96  div 1 + g3) + (64  div 1 + 24)) and not ((g3 + x) = 0) then for k := 0 to 3 do begin loc[k] := ((86 - x)  div 1 + -(x)); y := y - (loc[0 mod 8]) mod 5 end else y := y - (18) mod 5;
  x := x + f155(46, 1) mod 7;
  return x + y
end;
function f159(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  x := y;
  g1 := 95;
  if ((x + y) * -(x)) <= (x  div 1 + x) then tab[(x + 64) mod 64] := g3 else if (-(loc[3 mod 8]) + (loc[3 mod 8] + g3)) <> -(-(75)) then tab[(x + 64) mod 64] := ((g1 + loc[0 mod 8]) * (37 + loc[2 mod 8])) else y := y - (((x  div 1 + 1) - (g3 + y))) mod 5;
  x := x + f158(97, 1) mod 7;
  x := 97;
  x := x + f158(28, 1) mod 7;
  return x + y
end;
function f160(a, b : int) : int;
var x, y, k : int;
var loc : array[8] of int;
begin
  x := a; y := b;
  for k := 0 to 3 do begin loc[k] := (-(loc[0 mod 8]) - 75); for k := 0 to 3 do begin loc[k] := loc[5 mod 8]; x := (loc[2 mod 8]  div 1 + (loc[3 mod 8] + (g1  div 1 + x))) end end;
  tab[(x + 64) mod 64] := -((74 + x));
  y := y - (-(-(y))) mod 5;
  g1 := (((x  div 1 + 71) + -(x)) * -((61 * 37)));
  x := x + f158(loc[9 mod 8], 1) mod 7;
  for k := 0 to 3 do begin loc[k] := (g1 + (x * g3)); if g1 < ((loc[5 mod 8] + x) - (g3  div 1 + y)) then x := (((y  div 1 + g1) + (loc[3 mod 8] * x))  div 1 + ((24 * x) + (78  div 1 + x))) else g1 := (g3 - 64) end;
  y := -(-(-(x)));
  return x + y
end;
begin
  total := 0;
  total := f1(1, 2) + f2(3, 4);
  print total
end.
