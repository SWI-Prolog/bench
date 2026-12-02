program sieve;
var n, i, j, count : int;
var flags : array[300] of int;
{ count the primes below n }
begin
  n := 300;
  count := 0;
  for i := 2 to n - 1 do flags[i] := 1;
  for i := 2 to n - 1 do
    if flags[i] = 1 then
    begin
      count := count + 1;
      j := i + i;
      while j < n do
      begin
        flags[j] := 0;
        j := j + i
      end
    end;
  print count
end.
