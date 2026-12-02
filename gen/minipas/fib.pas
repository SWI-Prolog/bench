program fib;
var i : int;
function fib(n : int) : int;
begin
  if n < 2 then return n;
  return fib(n - 1) + fib(n - 2)
end;
function fibiter(n : int) : int;
var a, b, t, k : int;
begin
  a := 0; b := 1;
  for k := 1 to n do
  begin
    t := a + b; a := b; b := t mod 1000000007
  end;
  return a
end;
begin
  for i := 6 to 11 do print fib(i);
  for i := 1 to 15 do print fibiter(i * 5)
end.
