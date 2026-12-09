/*  symbolic: computer algebra on expressions and polynomials.

    Benchmark for the SWI-Prolog benchmark suite.  Copyright (c) 2026,
    SWI-Prolog Solutions b.v.  BSD-2-Clause license.

    Symbolic manipulation in the style of small computer algebra code
    in Prolog (PRESS, the derivative and simplification programs found
    in many teaching and theorem proving systems):

      - differentiation of expressions with +, -, *, /, ^, exp, log,
        sin and cos;
      - simplification by rewriting to a fixpoint;
      - conversion of polynomial expressions to a sparse normal form
        (sorted lists of monomials with integer coefficients), and
        polynomial arithmetic on that form: addition, multiplication,
        exponentiation, substitution and expansion;
      - evaluation of the results in rational arithmetic using integer
        fractions.

    The expressions are generated from a fixed seed.  The result is
    checked using a checksum over the normal forms and values.

    Only ISO builtins are used.
*/

top :-
    seed(S0),
    exprs(150, S0, S1, Exprs),
    poly_exprs(120, S1, _, PExprs),
    process(Exprs, 0, Sum1),
    process(PExprs, Sum1, Sum0),
    poly_tests(Sum0, Sum),
    expected(Expected),
    (   Sum =:= Expected
    ->  true
    ;   throw(error(checksum(symbolic, Sum), _))
    ).

%   top/0 checks the answer of the benchmark.

verify :- top.

seed(4711).

random(Max, S0, S, R) :-
    % (S0*1103515245 + 12345) /\ 2147483647, keeping intermediate
    % results below 2^47 for systems with 60-bit integers
    S is ((((S0*16838) /\ 32767) << 16) + S0*20077 + 12345) /\ 2147483647,
    R is (S >> 8) mod Max.

		 /*******************************
		 *          GENERATOR		*
		 *******************************/

exprs(0, S, S, []) :- !.
exprs(N, S0, S, [E|Es]) :-
    gen_expr(5, S0, S1, E),
    N1 is N-1,
    exprs(N1, S1, S, Es).

gen_expr(0, S0, S, E) :-
    !,
    random(5, S0, S1, K),
    leaf(K, S1, S, E).
gen_expr(D, S0, S, E) :-
    random(9, S0, S1, K),
    D1 is D-1,
    node(K, D1, S1, S, E).

poly_exprs(0, S, S, []) :- !.
poly_exprs(N, S0, S, [E|Es]) :-
    gen_poly(4, S0, S1, E),
    N1 is N-1,
    poly_exprs(N1, S1, S, Es).

gen_poly(0, S0, S, E) :-
    !,
    random(5, S0, S1, K),
    leaf(K, S1, S, E).
gen_poly(D, S0, S, E) :-
    random(6, S0, S1, K),
    D1 is D-1,
    poly_node(K, D1, S1, S, E).

poly_node(0, D, S0, S, A+B) :- !, gen_poly(D, S0, S1, A), gen_poly(D, S1, S, B).
poly_node(1, D, S0, S, A-B) :- !, gen_poly(D, S0, S1, A), gen_poly(D, S1, S, B).
poly_node(2, D, S0, S, A*B) :- !, gen_poly(D, S0, S1, A), gen_poly(D, S1, S, B).
poly_node(3, D, S0, S, A^N) :- !, gen_poly(D, S0, S1, A), random(3, S1, S, N0), N is N0+2.
poly_node(_, D, S0, S, A+B) :- gen_poly(D, S0, S1, A), gen_poly(0, S1, S, B).

leaf(0, S0, S, N) :- !, random(9, S0, S, N0), N is N0+1.
leaf(1, S, S, y) :- !.
leaf(_, S, S, x).

node(0, D, S0, S, A+B) :- !, gen_expr(D, S0, S1, A), gen_expr(D, S1, S, B).
node(1, D, S0, S, A-B) :- !, gen_expr(D, S0, S1, A), gen_expr(D, S1, S, B).
node(2, D, S0, S, A*B) :- !, gen_expr(D, S0, S1, A), gen_expr(D, S1, S, B).
node(3, D, S0, S, A*B) :- !, gen_expr(D, S0, S1, A), gen_expr(D, S1, S, B).
node(4, D, S0, S, A^N) :- !, gen_expr(D, S0, S1, A), random(3, S1, S, N0), N is N0+2.
node(5, D, S0, S, A/B) :- !, gen_expr(D, S0, S1, A), gen_expr(0, S1, S, B).
node(6, D, S0, S, sin(A)) :- !, gen_expr(D, S0, S, A).
node(7, D, S0, S, exp(A)) :- !, gen_expr(D, S0, S, A).
node(_, D, S0, S, A+B) :- gen_expr(D, S0, S1, A), gen_expr(0, S1, S, B).

		 /*******************************
		 *           PROCESS		*
		 *******************************/

process([], S, S).
process([E|Es], S0, S) :-
    d(E, x, D0),
    simplify(D0, D),
    d(D, x, DD0),
    simplify(DD0, DD),
    term_size(D, 0, SD),
    term_size(DD, 0, SDD),
    (   polynomial(E)
    ->  poly(E, P),
        poly_size(P, PS),
        poly(D, PD),
        poly_d(P, x, PD2),
        (   PD == PD2
        ->  Ok = 1
        ;   Ok = 2
        ),
        eval_poly(P, [x=q(3, 2), y= -2], V)
    ;   PS = 0,
        Ok = 0,
        V = 0
    ),
    hash_value(V, HV),
    S1 is (S0*31 + SD*7 + SDD*3 + PS*11 + Ok + HV) mod 1000000007,
    process(Es, S1, S).

hash_value(V, H) :-
    H is V*7 + 1.

term_size(T, S0, S) :-
    var(T),
    !,
    S is S0+1.
term_size(T, S0, S) :-
    atomic(T),
    !,
    S is S0+1.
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
		 *         DIFFERENTIATE	*
		 *******************************/

%   d(+Expr, +Var, -Derivative)

d(X, V, D) :-
    atom(X),
    !,
    (   X == V
    ->  D = 1
    ;   D = 0
    ).
d(N, _, 0) :-
    number(N),
    !.
d(A+B, V, DA+DB) :-
    !,
    d(A, V, DA),
    d(B, V, DB).
d(A-B, V, DA-DB) :-
    !,
    d(A, V, DA),
    d(B, V, DB).
d(-A, V, -DA) :-
    !,
    d(A, V, DA).
d(A*B, V, DA*B+A*DB) :-
    !,
    d(A, V, DA),
    d(B, V, DB).
d(A/B, V, (DA*B-A*DB)/B^2) :-
    !,
    d(A, V, DA),
    d(B, V, DB).
d(A^N, V, N*A^N1*DA) :-
    integer(N),
    !,
    N1 is N-1,
    d(A, V, DA).
d(exp(A), V, exp(A)*DA) :-
    !,
    d(A, V, DA).
d(log(A), V, DA/A) :-
    !,
    d(A, V, DA).
d(sin(A), V, cos(A)*DA) :-
    !,
    d(A, V, DA).
d(cos(A), V, -(sin(A)*DA)) :-
    d(A, V, DA).

		 /*******************************
		 *           SIMPLIFY		*
		 *******************************/

%   simplify(+Expr, -Simple)
%
%   Bottom-up simplification, repeated until a fixpoint is reached.

simplify(E0, E) :-
    simp(E0, E1),
    (   E1 == E0
    ->  E = E1
    ;   simplify(E1, E)
    ).

simp(E, E) :-
    atomic(E),
    !.
simp(A0+B0, E) :-
    !,
    simp(A0, A),
    simp(B0, B),
    simp_add(A, B, E).
simp(A0-B0, E) :-
    !,
    simp(A0, A),
    simp(B0, B),
    simp_sub(A, B, E).
simp(A0*B0, E) :-
    !,
    simp(A0, A),
    simp(B0, B),
    simp_mul(A, B, E).
simp(A0/B0, E) :-
    !,
    simp(A0, A),
    simp(B0, B),
    simp_div(A, B, E).
simp(A0^N, E) :-
    !,
    simp(A0, A),
    simp_pow(A, N, E).
simp(-A0, E) :-
    !,
    simp(A0, A),
    simp_neg(A, E).
simp(T0, T) :-
    T0 =.. [F|Args0],
    simp_list(Args0, Args),
    T =.. [F|Args].

simp_list([], []).
simp_list([A0|As0], [A|As]) :-
    simp(A0, A),
    simp_list(As0, As).

simp_add(0, B, B) :- !.
simp_add(A, 0, A) :- !.
simp_add(A, B, C) :-
    number(A),
    number(B),
    !,
    C is A+B.
simp_add(A, A, 2*A) :- !.
simp_add(N*A, A, M*A) :-
    integer(N),
    !,
    M is N+1.
simp_add(A, -B, E) :-
    !,
    simp_sub(A, B, E).
simp_add(A, B, B+A) :-
    number(A),
    !.
simp_add(A, B, A+B).

simp_sub(A, 0, A) :- !.
simp_sub(0, B, E) :-
    !,
    simp_neg(B, E).
simp_sub(A, B, C) :-
    number(A),
    number(B),
    !,
    C is A-B.
simp_sub(A, A, 0) :- !.
simp_sub(A, B, A-B).

simp_mul(0, _, 0) :- !.
simp_mul(_, 0, 0) :- !.
simp_mul(1, B, B) :- !.
simp_mul(A, 1, A) :- !.
simp_mul(A, B, C) :-
    number(A),
    number(B),
    !,
    C is A*B.
simp_mul(A, B, B*A) :-
    number(B),
    !.
simp_mul(N, M*B, C*B) :-
    number(N),
    number(M),
    !,
    C is N*M.
simp_mul(A, A, A^2) :- !.
simp_mul(A^N, A, A^M) :-
    !,
    M is N+1.
simp_mul(A, B, A*B).

simp_div(A, 1, A) :- !.
simp_div(0, _, 0) :- !.
simp_div(A, A, 1) :- !.
simp_div(A, B, A/B).

simp_pow(_, 0, 1) :- !.
simp_pow(A, 1, A) :- !.
simp_pow(0, _, 0) :- !.
simp_pow(1, _, 1) :- !.
simp_pow(A, N, C) :-
    integer(A),
    !,
    int_pow(N, A, 1, C).
simp_pow(A^M, N, A^K) :-
    !,
    K is M*N.
simp_pow(A, N, A^N).

int_pow(0, _, P, P) :- !.
int_pow(N, A, P0, P) :-
    P1 is P0*A,
    N1 is N-1,
    int_pow(N1, A, P1, P).

simp_neg(N, M) :-
    number(N),
    !,
    M is -N.
simp_neg(-A, A) :- !.
simp_neg(A, -A).

		 /*******************************
		 *          POLYNOMIALS		*
		 *******************************/

%   A polynomial is a list of m(Coeff, Powers), where Powers is a list
%   of Var-Exp pairs ordered by variable, without zero exponents.  The
%   list is ordered by Powers (in standard order) and has no zero
%   coefficients or duplicate Powers.

polynomial(X) :-
    atom(X),
    !.
polynomial(N) :-
    integer(N),
    !.
polynomial(A+B) :-
    !,
    polynomial(A),
    polynomial(B).
polynomial(A-B) :-
    !,
    polynomial(A),
    polynomial(B).
polynomial(A*B) :-
    !,
    polynomial(A),
    polynomial(B).
polynomial(-A) :-
    !,
    polynomial(A).
polynomial(A^N) :-
    integer(N),
    N >= 0,
    polynomial(A).

%   poly(+Expr, -Poly)

poly(X, [m(1, [X-1])]) :-
    atom(X),
    !.
poly(0, []) :- !.
poly(N, [m(N, [])]) :-
    integer(N),
    !.
poly(A+B, P) :-
    !,
    poly(A, PA),
    poly(B, PB),
    poly_add(PA, PB, P).
poly(A-B, P) :-
    !,
    poly(A, PA),
    poly(B, PB),
    poly_neg(PB, NB),
    poly_add(PA, NB, P).
poly(-A, P) :-
    !,
    poly(A, PA),
    poly_neg(PA, P).
poly(A*B, P) :-
    !,
    poly(A, PA),
    poly(B, PB),
    poly_mul(PA, PB, P).
poly(A^N, P) :-
    poly(A, PA),
    poly_pow(N, PA, P).

poly_add([], P, P) :- !.
poly_add(P, [], P) :- !.
poly_add([m(C1, P1)|T1], [m(C2, P2)|T2], P) :-
    compare(Order, P1, P2),
    poly_add(Order, C1, P1, T1, C2, P2, T2, P).

poly_add(<, C1, P1, T1, C2, P2, T2, [m(C1, P1)|P]) :-
    poly_add(T1, [m(C2, P2)|T2], P).
poly_add(>, C1, P1, T1, C2, P2, T2, [m(C2, P2)|P]) :-
    poly_add([m(C1, P1)|T1], T2, P).
poly_add(=, C1, P1, T1, C2, _, T2, P) :-
    C is C1+C2,
    (   C =:= 0
    ->  poly_add(T1, T2, P)
    ;   P = [m(C, P1)|P0],
        poly_add(T1, T2, P0)
    ).

poly_neg([], []).
poly_neg([m(C, P)|T], [m(N, P)|NT]) :-
    N is -C,
    poly_neg(T, NT).

poly_mul([], _, []).
poly_mul([M|Ms], P, R) :-
    mono_mul(P, M, P1),
    poly_mul(Ms, P, R0),
    poly_add(P1, R0, R).

mono_mul([], _, []).
mono_mul([m(C1, P1)|T], m(C2, P2), Result) :-
    C is C1*C2,
    powers_mul(P1, P2, P),
    mono_mul(T, m(C2, P2), R0),
    poly_add([m(C, P)], R0, Result).

powers_mul([], P, P) :- !.
powers_mul(P, [], P) :- !.
powers_mul([V1-E1|T1], [V2-E2|T2], P) :-
    compare(Order, V1, V2),
    powers_mul(Order, V1, E1, T1, V2, E2, T2, P).

powers_mul(<, V1, E1, T1, V2, E2, T2, [V1-E1|P]) :-
    powers_mul(T1, [V2-E2|T2], P).
powers_mul(>, V1, E1, T1, V2, E2, T2, [V2-E2|P]) :-
    powers_mul([V1-E1|T1], T2, P).
powers_mul(=, V, E1, T1, _, E2, T2, [V-E|P]) :-
    E is E1+E2,
    powers_mul(T1, T2, P).

poly_pow(0, _, [m(1, [])]) :- !.
poly_pow(1, P, P) :- !.
poly_pow(N, P, R) :-
    N mod 2 =:= 0,
    !,
    N2 is N // 2,
    poly_pow(N2, P, P2),
    poly_mul(P2, P2, R).
poly_pow(N, P, R) :-
    N1 is N-1,
    poly_pow(N1, P, P1),
    poly_mul(P, P1, R).

poly_size([], 0).
poly_size([m(_, P)|T], S) :-
    poly_size(T, S0),
    length_(P, 0, L),
    S is S0+L+1.

length_([], N, N).
length_([_|T], N0, N) :-
    N1 is N0+1,
    length_(T, N1, N).

%   poly_d(+Poly, +Var, -Derivative)

poly_d([], _, []).
poly_d([m(C, P)|T], V, D) :-
    mono_d(P, V, C, M),
    poly_d(T, V, D0),
    poly_add(M, D0, D).

mono_d([], _, _, []).
mono_d([V1-E|T], V, C, M) :-
    (   V1 == V
    ->  C1 is C*E,
        E1 is E-1,
        (   E1 =:= 0
        ->  P = T
        ;   P = [V-E1|T]
        ),
        M = [m(C1, P)]
    ;   mono_d(T, V, C, M0),
        prefix_power(M0, V1-E, M)
    ).

prefix_power([], _, []).
prefix_power([m(C, P)|T], VE, [m(C, [VE|P])|T1]) :-
    prefix_power(T, VE, T1).

		 /*******************************
		 *          EVALUATION		*
		 *******************************/

%   eval_poly(+Poly, +Bindings, -Value)
%
%   Evaluate modulo the prime 1000003.  Bindings map variables to
%   integers or fractions q(N, D), which are mapped to N/D modulo the
%   prime.

eval_poly([], _, 0).
eval_poly([m(C, P)|T], Bs, V) :-
    C1 is C mod 1000003,
    eval_powers(P, Bs, C1, MV),
    eval_poly(T, Bs, V0),
    V is (MV + V0) mod 1000003.

eval_powers([], _, V, V).
eval_powers([X-E|T], Bs, V0, V) :-
    lookup_binding(Bs, X, XV),
    pow_mod(E, XV, 1, P),
    V1 is V0*P mod 1000003,
    eval_powers(T, Bs, V1, V).

lookup_binding([X0=V0|T], X, V) :-
    (   X0 == X
    ->  modular(V0, V)
    ;   lookup_binding(T, X, V)
    ).

modular(q(N, D), V) :-
    !,
    inverse(D, I),
    V is N*I mod 1000003.
modular(N, V) :-
    V is N mod 1000003.

pow_mod(0, _, P, P) :- !.
pow_mod(E, B, P0, P) :-
    (   E mod 2 =:= 1
    ->  P1 is P0*B mod 1000003
    ;   P1 = P0
    ),
    E1 is E // 2,
    B1 is B*B mod 1000003,
    pow_mod(E1, B1, P1, P).

%   inverse(+D, -I): modular inverse using Fermat's little theorem.

inverse(D, I) :-
    D1 is D mod 1000003,
    pow_mod(1000001, D1, 1, I).

		 /*******************************
		 *          POLY TESTS		*
		 *******************************/

%   poly_tests(+Sum0, -Sum)
%
%   Expand some larger polynomials and check identities.

poly_tests(Sum0, Sum) :-
    poly((x+y+1)^8, P1),
    poly((x-y)^5*(x+2*y)^3, P2),
    poly_mul(P1, P2, P3),
    poly_size(P3, S3),
    poly((x+y+z+1)^7, P4),
    poly_size(P4, S4),
    poly_d(P4, z, P4z),
    poly_size(P4z, S4z),
    poly(x^2-y^2, Q1),
    poly((x-y)*(x+y), Q2),
    (   Q1 == Q2
    ->  Id = 1
    ;   Id = 0
    ),
    eval_poly(P3, [x=q(1, 3), y=2], V3),
    hash_value(V3, H3),
    eval_poly(P4, [x= -1, y=q(1, 2), z=q(3, 4)], V4),
    hash_value(V4, H4),
    Sum is (Sum0*31 + S3*1009 + S4*101 + S4z*7 + Id + H3 + H4) mod 1000000007.

expected(921566631).
