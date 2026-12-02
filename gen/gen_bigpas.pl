% swipl gen_bigpas.pl -- Out [NFuncs]: generate a large program that is only compiled
:- initialization(main, main).
main :-
    current_prolog_flag(argv, [Out|More]),
    ( More = [NA] -> atom_number(NA, N) ; N = 160 ),
    nb_setval(seed, 99),
    setup_call_cleanup(open(Out, write, S), prog(S, N), close(S)).
prog(S, N) :-
    format(S, "program big;~nvar g0, g1, g2, g3, total : int;~nvar tab : array[64] of int;~n", []),
    forall(between(1, N, I), func(S, I)),
    format(S, "begin~n  total := 0;~n", []),
    format(S, "  total := f1(1, 2) + f2(3, 4);~n", []),
    format(S, "  print total~nend.~n", []).
func(S, I) :-
    format(S, "function f~d(a, b : int) : int;~nvar x, y, k : int;~nvar loc : array[8] of int;~nbegin~n  x := a; y := b;~n", [I]),
    rnd(5, NS0), NS is NS0+4,
    forall(between(1, NS, _), (stmt(2, I, St), format(S, "  ~w;~n", [St]))),
    format(S, "  return x + y~nend;~n", []).
stmt(D, I, St) :-
    rnd(7, K),
    (   K =:= 0, D > 0, I > 1 -> J is max(1, I-1-(I mod 3)), expr(2, E), format(atom(St), "x := x + f~d(~w, 1) mod 7", [J, E])
    ;   K =< 2 -> pvar(V), expr(3, E), format(atom(St), "~w := ~w", [V, E])
    ;   K =:= 3, D > 0 -> cond(C), D1 is D-1, stmt(D1, I, S1), stmt(D1, I, S2), format(atom(St), "if ~w then ~w else ~w", [C, S1, S2])
    ;   K =:= 4, D > 0 -> D1 is D-1, stmt(D1, I, S1), expr(2, E), format(atom(St), "for k := 0 to 3 do begin loc[k] := ~w; ~w end", [E, S1])
    ;   K =:= 5 -> expr(2, E), format(atom(St), "tab[(x + 64) mod 64] := ~w", [E])
    ;   expr(2, E), format(atom(St), "y := y - (~w) mod 5", [E])
    ).
cond(C) :- expr(2, A), expr(2, B), rnd(6, R), nth0(R, ['<','>','=','<>','<=','>='], Op),
    ( rnd(3, 0) -> expr(1, E2), format(atom(C), "~w ~w ~w and not (~w = 0)", [A, Op, B, E2]) ; format(atom(C), "~w ~w ~w", [A, Op, B]) ).
expr(0, E) :- !, rnd(6, K), ( K < 2 -> pvar(E) ; K =:= 2 -> rnd(10, X), format(atom(E), "loc[~d mod 8]", [X]) ; K =:= 3 -> format(atom(E), "g~d", [K]) ; rnd(100, E) ).
expr(D, E) :- rnd(5, K), D1 is D-1,
    ( K =:= 0 -> expr(0, E)
    ; K =:= 4 -> expr(D1, A), format(atom(E), "-(~w)", [A])
    ; expr(D1, A), expr(D1, B), rnd(5, R), nth0(R, ['+','-','*','+',' div 1 +'], Op), format(atom(E), "(~w ~w ~w)", [A, Op, B]) ).
pvar(V) :- rnd(3, K), nth0(K, [x, y, g1], V).
rnd(Max, R) :- nb_getval(seed, S0), S is (S0*1103515245+12345) mod 2147483648, nb_setval(seed, S), R is (S >> 8) mod Max.
