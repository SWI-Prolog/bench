program sorting;
var n, seed, i, sum : int;
var data : array[120] of int;
function random(max : int) : int;
begin
  seed := ((seed * 16838 mod 32768) * 65536 + seed * 20077 + 12345) mod 2147483648;
  return (seed div 256) mod max
end;
procedure swap(i, j : int);
var t : int;
begin
  t := data[i]; data[i] := data[j]; data[j] := t
end;
procedure bubble(n : int);
var i, j, done : int;
begin
  done := 0;
  i := n - 1;
  while i > 0 and not done do
  begin
    done := 1;
    for j := 0 to i - 1 do
      if data[j] > data[j + 1] then
      begin
        swap(j, j + 1);
        done := 0
      end;
    i := i - 1
  end
end;
procedure quick(lo, hi : int);
var p, i, j : int;
begin
  if lo < hi then
  begin
    p := data[(lo + hi) div 2];
    i := lo; j := hi;
    while i <= j do
    begin
      while data[i] < p do i := i + 1;
      while data[j] > p do j := j - 1;
      if i <= j then
      begin
        swap(i, j); i := i + 1; j := j - 1
      end
    end;
    quick(lo, j);
    quick(i, hi)
  end
end;
begin
  n := 60; seed := 42;
  for i := 0 to n - 1 do data[i] := random(10000);
  bubble(30);
  quick(0, n - 1);
  sum := 0;
  for i := 0 to n - 1 do
  begin
    if i > 0 and data[i - 1] > data[i] then print 0 - 1;
    sum := (sum * 31 + data[i]) mod 1000003
  end;
  print sum; print data[0]; print data[n - 1]
end.
