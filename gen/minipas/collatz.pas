program collatz;
var i, best, bestlen, len, total : int;
function steps(x : int) : int;
var s : int;
begin
  s := 0;
  while x <> 1 do
  begin
    if x mod 2 = 0 then x := x div 2 else x := 3 * x + 1;
    s := s + 1
  end;
  return s
end;
begin
  best := 0; bestlen := 0; total := 0;
  for i := 1 to 80 do
  begin
    len := steps(i);
    total := total + len;
    if len > bestlen then begin best := i; bestlen := len end
  end;
  print best; print bestlen; print total
end.
