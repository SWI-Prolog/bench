program matrix;
var n, i, j, k, s, trace : int;
var a : array[400] of int;
var b : array[400] of int;
var c : array[400] of int;
procedure mult(n : int);
var i, j, k, s : int;
begin
  for i := 0 to n - 1 do
    for j := 0 to n - 1 do
    begin
      s := 0;
      for k := 0 to n - 1 do
        s := s + a[i * n + k] * b[k * n + j];
      c[i * n + j] := s mod 10007
    end
end;
begin
  n := 6;
  for i := 0 to n - 1 do
    for j := 0 to n - 1 do
    begin
      a[i * n + j] := (i + 2 * j + 1) mod 17;
      b[i * n + j] := (3 * i - j + 20) mod 13
    end;
  mult(n);
  trace := 0;
  for i := 0 to n - 1 do trace := trace + c[i * n + i];
  print trace;
  for i := 0 to n * n - 1 do a[i] := c[i];
  mult(n);
  s := 0;
  for i := 0 to n * n - 1 do s := (s * 7 + c[i]) mod 1000003;
  print s
end.
