enable_tabling.                         % so we can expand

:- table d/1.
:- table e/1.

top :- abolish_all_tables, d(_), fail.
top.

%   verify/0 checks the answer of the benchmark.

verify :-
    abolish_all_tables,
    findall(X, d(X), Xs),
    verify_count(Xs, 0, Count, 0, Sum),
    Count == 20001,
    Sum == 200010000.

verify_count([], N, N, S, S).
verify_count([H|T], N0, N, S0, S) :-
    N1 is N0+1,
    S1 is S0+H,
    verify_count(T, N1, N, S1, S).

% Two mutually recursive predicates:
d(X) :- e(Y), Y < 20000, X is Y + 1.
d(0).

e(X) :- d(Y), Y < 20000, X is Y + 1.
e(0).
