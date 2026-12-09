/*  meta: a meta-interpreter with loop checking and proof trees.

    Benchmark for the SWI-Prolog benchmark suite.  Copyright (c) 2026,
    SWI-Prolog Solutions b.v.  BSD-2-Clause license.

    A meta-interpreter in the style of s(CASP) and other systems that
    interpret their object programs: it solves goals against object
    clauses stored as cl(Head, Body) facts, keeps the stack of ancestor
    goals, fails on goals that are variants of an ancestor (loop
    checking by deep structural matching), supports negation as failure,
    if-then-else, disjunction and a set of built-ins, and builds a proof
    tree for every solution.  The proofs are measured after finding all
    solutions.  The object programs are a graph with cycles, naive
    reverse, n-queens, a small type checker and a planning problem.

    Only ISO builtins are used.
*/

top :-
    findall(Q, query(Q), Qs),
    run_queries(Qs, 0, Sum),
    expected(Sum0),
    (   Sum =:= Sum0
    ->  true
    ;   throw(error(checksum(meta, Sum), _))
    ).

%   top/0 checks the answer of the benchmark.

verify :- top.

run_queries([], Sum, Sum).
run_queries([Q|Qs], Sum0, Sum) :-
    run_query(Q, N, Size),
    Sum1 is (Sum0*31 + N*1009 + Size) mod 1000000007,
    run_queries(Qs, Sum1, Sum).

run_query(Goal, N, Size) :-
    findall(Goal-Proof, prove(Goal, 300, Proof), Solutions),
    solutions_size(Solutions, 0, N, 0, Size).

solutions_size([], N, N, S, S).
solutions_size([Goal-Proof|T], N0, N, S0, S) :-
    proof_size(Proof, 0, PS),
    term_size(Goal, 0, GS),
    N1 is N0+1,
    S1 is (S0 + PS*3 + GS) mod 1000000007,
    solutions_size(T, N1, N, S1, S).

		 /*******************************
		 *            SOLVER		*
		 *******************************/

%   prove(+Goal, +MaxDepth, -Proof)

prove(Goal, MaxDepth, Proof) :-
    solve(Goal, MaxDepth, [], Proof).

%   solve(+Goal, +Depth, +Ancestors, -Proof)

solve(true, _, _, true) :- !.
solve((A,B), D, Anc, (PA,PB)) :-
    !,
    solve(A, D, Anc, PA),
    solve(B, D, Anc, PB).
solve((C->T;E), D, Anc, Proof) :-
    !,
    (   solve(C, D, Anc, PC)
    ->  solve(T, D, Anc, PT),
        Proof = if(PC, PT)
    ;   solve(E, D, Anc, PE),
        Proof = else(PE)
    ).
solve((A;B), D, Anc, Proof) :-
    !,
    (   solve(A, D, Anc, P),
        Proof = left(P)
    ;   solve(B, D, Anc, P),
        Proof = right(P)
    ).
solve(\+ G, D, Anc, naf(G)) :-
    !,
    \+ solve(G, D, Anc, _).
solve(G, _, _, builtin(G)) :-
    builtin(G),
    !,
    call_builtin(G).
solve(G, D, Anc, node(G, Proof)) :-
    D > 0,
    no_loop(G, Anc),
    D1 is D-1,
    cl(G, Body),
    solve(Body, D1, [G|Anc], Proof).

%   no_loop(+Goal, +Ancestors)
%
%   Goals of predicates that are declared using loop_check/2 may not
%   be a variant of an ancestor.

no_loop(G, Anc) :-
    functor(G, Name, Arity),
    (   loop_check(Name, Arity)
    ->  \+ loop(Anc, G)
    ;   true
    ).

loop_check(path, 2).
loop_check(edge, 2).
loop_check(type, 3).
loop_check(plan, 4).

%   loop(+Ancestors, +Goal)
%
%   True if Goal is a variant of one of the ancestors.

loop([A|As], G) :-
    (   variant(A, G)
    ->  true
    ;   loop(As, G)
    ).

%   variant(+T1, +T2)
%
%   Structural variant check.  Variables match variables, but the
%   mapping is not checked to be a bijection.

variant(X, Y) :-
    var(X),
    !,
    var(Y).
variant(_, Y) :-
    var(Y),
    !,
    fail.
variant(X, Y) :-
    atomic(X),
    !,
    X == Y.
variant([X|Xs], L) :-
    !,
    L = [Y|Ys],
    variant(X, Y),
    variant(Xs, Ys).
variant(X, Y) :-
    compound(Y),
    functor(X, N, A),
    functor(Y, N, A),
    variant_args(1, A, X, Y).

variant_args(I, A, X, Y) :-
    (   I > A
    ->  true
    ;   arg(I, X, AX),
        arg(I, Y, AY),
        variant(AX, AY),
        I1 is I+1,
        variant_args(I1, A, X, Y)
    ).

%   builtin(+Goal)

builtin(_ is _).
builtin(_ < _).
builtin(_ > _).
builtin(_ =< _).
builtin(_ >= _).
builtin(_ =:= _).
builtin(_ =\= _).
builtin(_ = _).
builtin(_ \= _).
builtin(_ == _).
builtin(_ \== _).
builtin(fail).
builtin(atom(_)).
builtin(integer(_)).
builtin(var(_)).
builtin(nonvar(_)).

call_builtin(X is E) :- X is E.
call_builtin(X < Y) :- X < Y.
call_builtin(X > Y) :- X > Y.
call_builtin(X =< Y) :- X =< Y.
call_builtin(X >= Y) :- X >= Y.
call_builtin(X =:= Y) :- X =:= Y.
call_builtin(X =\= Y) :- X =\= Y.
call_builtin(X = Y) :- X = Y.
call_builtin(X \= Y) :- X \= Y.
call_builtin(X == Y) :- X == Y.
call_builtin(X \== Y) :- X \== Y.
call_builtin(fail) :- fail.
call_builtin(atom(X)) :- atom(X).
call_builtin(integer(X)) :- integer(X).
call_builtin(var(X)) :- var(X).
call_builtin(nonvar(X)) :- nonvar(X).

		 /*******************************
		 *            PROOFS		*
		 *******************************/

%   proof_size(+Proof, +S0, -S)

proof_size(true, S0, S) :-
    !,
    S is S0+1.
proof_size((A,B), S0, S) :-
    !,
    proof_size(A, S0, S1),
    proof_size(B, S1, S).
proof_size(node(_, P), S0, S) :-
    !,
    proof_size(P, S0, S1),
    S is S1+1.
proof_size(builtin(_), S0, S) :-
    !,
    S is S0+1.
proof_size(naf(G), S0, S) :-
    !,
    term_size(G, S0, S1),
    S is S1+2.
proof_size(if(C, T), S0, S) :-
    !,
    proof_size(C, S0, S1),
    proof_size(T, S1, S).
proof_size(else(E), S0, S) :-
    !,
    proof_size(E, S0, S).
proof_size(left(P), S0, S) :-
    !,
    proof_size(P, S0, S).
proof_size(right(P), S0, S) :-
    proof_size(P, S0, S1),
    S is S1+1.

%   term_size(+Term, +S0, -S)

term_size(T, S0, S) :-
    var(T),
    !,
    S is S0+1.
term_size(T, S0, S) :-
    atomic(T),
    !,
    S is S0+1.
term_size([H|T], S0, S) :-
    !,
    term_size(H, S0, S1),
    term_size(T, S1, S2),
    S is S2+1.
term_size(T, S0, S) :-
    functor(T, _, A),
    S1 is S0+1,
    args_size(1, A, T, S1, S).

args_size(I, A, T, S0, S) :-
    (   I > A
    ->  S = S0
    ;   arg(I, T, X),
        term_size(X, S0, S1),
        I1 is I+1,
        args_size(I1, A, T, S1, S)
    ).

		 /*******************************
		 *        OBJECT PROGRAMS	*
		 *******************************/

%   cl(?Head, ?Body)

% graph reachability with cycles

cl(path(X, Y), edge(X, Y)).
cl(path(X, Y), (edge(X, Z), path(Z, Y))).
cl(edge(X, Y), arc(X, Y)).
cl(edge(X, Y), (arc(Y, X), undirected(X))).
cl(undirected(N), (integer(N), 0 =:= N mod 5)).
cl(arc(N, M), (node(N), succ_node(N, M))).
cl(succ_node(N, M), (N < 24, M is N+1)).
cl(succ_node(N, M), (0 =:= N mod 3, M is (N*7+3) mod 25)).
cl(node(N), nodes(N, 0)).
cl(nodes(N, N), true).
cl(nodes(N, I), (I < 24, I1 is I+1, nodes(N, I1))).

% naive reverse

cl(app([], L, L), true).
cl(app([H|T], L, [H|R]), app(T, L, R)).
cl(nrev([], []), true).
cl(nrev([H|T], R), (nrev(T, RT), app(RT, [H], R))).
cl(range(N, N, [N]), true).
cl(range(I, N, [I|T]), (I < N, I1 is I+1, range(I1, N, T))).

% n-queens

cl(queens(N, Qs), (range(1, N, Ns), permutation(Ns, Qs), safe(Qs))).
cl(permutation([], []), true).
cl(permutation(L, [H|T]), (select(H, L, R), permutation(R, T))).
cl(select(X, [X|T], T), true).
cl(select(X, [H|T], [H|R]), select(X, T, R)).
cl(safe([]), true).
cl(safe([Q|Qs]), (no_attack(Q, Qs, 1), safe(Qs))).
cl(no_attack(_, [], _), true).
cl(no_attack(Q, [Q1|Qs], D), (Q =\= Q1 + D, Q =\= Q1 - D, D1 is D+1, no_attack(Q, Qs, D1))).

% type checking simply typed lambda terms

cl(type(Env, var(X), T), lookup(X, Env, T)).
cl(type(Env, lam(X, B), arrow(T1, T2)), type([X-T1|Env], B, T2)).
cl(type(Env, app(F, A), T), (type(Env, F, arrow(T1, T)), type(Env, A, T1))).
cl(type(_, int(N), int), integer(N)).
cl(type(Env, plus(A, B), int), (type(Env, A, int), type(Env, B, int))).
cl(type(Env, if(C, T, E), Ty), (type(Env, C, bool), type(Env, T, Ty), type(Env, E, Ty))).
cl(type(_, bool(B), bool), (B == true ; B == false)).
cl(type(Env, pair(A, B), prod(TA, TB)), (type(Env, A, TA), type(Env, B, TB))).
cl(type(Env, fst(P), TA), type(Env, P, prod(TA, _))).
cl(type(Env, snd(P), TB), type(Env, P, prod(_, TB))).
cl(lookup(X, [Y-T0|Env], T), (X == Y -> T = T0 ; lookup(X, Env, T))).
cl(church(0, lam(f, lam(x, var(x)))), true).
cl(church(N, lam(f, lam(x, app(var(f), B)))),
   (N > 0, N1 is N-1, church(N1, lam(f, lam(x, B))))).

% blocks world planning with iterative deepening

cl(plan(S0, Goal, Plan), (between(0, 6, D), plan(S0, Goal, D, Plan))).
cl(between(L, H, L), L =< H).
cl(between(L, H, X), (L < H, L1 is L+1, between(L1, H, X))).
cl(plan(S, Goal, _, []), holds_all(Goal, S)).
cl(plan(S0, Goal, D, [A|As]),
   (D > 0, \+ holds_all(Goal, S0), D1 is D-1, action(A, S0, S1), plan(S1, Goal, D1, As))).
cl(holds_all([], _), true).
cl(holds_all([F|Fs], S), (member(F, S), holds_all(Fs, S))).
cl(member(X, [X|_]), true).
cl(member(X, [_|T]), member(X, T)).
cl(action(move(B, From, To), S0, S),
   (member(clear(B), S0), member(on(B, From), S0), block(B),
    place(To), To \== B, To \== From, member(clear(To), S0),
    delete(clear(To), S0, S1), delete(on(B, From), S1, S2),
    add_clear(From, S2, S3), S = [on(B, To)|S3])).
cl(add_clear(table, S, S), true).
cl(add_clear(B, S, [clear(B)|S]), block(B)).
cl(delete(X, [X|T], T), true).
cl(delete(X, [H|T], [H|R]), (X \== H, delete(X, T, R))).
cl(block(a), true).
cl(block(b), true).
cl(block(c), true).
cl(block(d), true).
cl(place(table), true).
cl(place(B), block(B)).

% negation

cl(unreachable(X, Y), (node(X), node(Y), X \== Y, \+ path(X, Y))).
cl(even(0), true).
cl(even(N), (N > 0, N1 is N-1, \+ even(N1))).

		 /*******************************
		 *            QUERIES		*
		 *******************************/

query(path(0, 19)).
query(path(3, _)).
query(unreachable(21, _)).
query((range(1, 30, L), nrev(L, _))).
query((range(1, 60, L), nrev(L, R), nrev(R, _))).
query(queens(6, _)).
query(queens(5, _)).
query(even(14)).
query(type([], lam(x, lam(y, pair(var(y), var(x)))), _)).
query(type([], lam(f, lam(x, app(var(f), app(var(f), var(x))))), _)).
query((church(8, C), type([], C, _))).
query(type([], lam(p, if(fst(var(p)), plus(snd(var(p)), int(1)), int(0))), _)).
query(plan([on(a, table), on(b, a), on(c, b), on(d, table),
            clear(c), clear(d)],
           [on(a, b), on(b, c)], _)).

expected(998236907).
