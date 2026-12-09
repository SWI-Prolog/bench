% Copied from https://swish.swi-prolog.org/example/clpfd_queens.pl
% Author: Markus Triska
% Copyright: this code is in the public domain

:- use_module(library(clpfd)).
:- op(700, xfx, my_ins).

top :- n_queens(16,_), !.

%   verify/0 checks the answer of the benchmark.  The first solution
%   depends on how the system breaks ties when labeling, so we only
%   check that it is a valid solution.

verify :-
    n_queens(16, Qs), !,
    sort(Qs, Rows),
    Rows == [1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16],
    no_attacks(Qs).

no_attacks([]).
no_attacks([Q|Qs]) :-
    no_attack(Qs, Q, 1),
    no_attacks(Qs).

no_attack([], _, _).
no_attack([Q|Qs], Q0, D) :-
    Q0 - Q =\= D,
    Q - Q0 =\= D,
    D1 is D+1,
    no_attack(Qs, Q0, D1).

n_queens(N, Qs) :-
	gen_list(N, Qs),
	Qs my_ins 1..N,
	safe_queens(Qs),
	labeling([ff], Qs).

safe_queens([]).
safe_queens([Q|Qs]) :-
	safe_queens(Qs, Q, 1),
	safe_queens(Qs).

safe_queens([], _, _).
safe_queens([Q|Qs], Q0, D0) :-
	Q0 #\= Q,
	abs(Q0 - Q) #\= D0,
	D1 #= D0 + 1,
	safe_queens(Qs, Q0, D1).

% do not use SWI-Prolog ins/2 as SICStus   does not have it. The library
% is this simple loop with some additional type checks.

my_ins([], _).
my_ins([H|T], D) :-
	H in D,
	my_ins(T, D).

gen_list(0, []) :-
	!.
gen_list(N, [_|T]) :-
	N1 is N-1,
	gen_list(N1, T).
