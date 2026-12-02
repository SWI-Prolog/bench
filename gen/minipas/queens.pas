program queens;
var n, solutions : int;
var col : array[12] of int;
function safe(row, c : int) : int;
var r, d : int;
begin
  for r := 0 to row - 1 do
  begin
    d := col[r] - c;
    if d = 0 or d = row - r or d = r - row then return 0
  end;
  return 1
end;
procedure place(row : int);
var c : int;
begin
  if row = n then solutions := solutions + 1
  else
    for c := 0 to n - 1 do
      if safe(row, c) then
      begin
        col[row] := c;
        place(row + 1)
      end
end;
begin
  for n := 4 to 5 do
  begin
    solutions := 0;
    place(0);
    print solutions
  end
end.
