/*  rules: forward chaining over triples.

    Benchmark for the SWI-Prolog benchmark suite.  Copyright (c) 2026,
    SWI-Prolog Solutions b.v.  BSD-2-Clause license.

    A small N3/RDF reasoner in the style of EYE.  It computes the
    closure of a set of triples under RDFS-like and domain rules using
    semi-naive forward chaining.  Triples are kept in persistent indexes
    (AVL trees keyed by predicate, then subject or object), rules may
    call built-ins (arithmetic, comparison, absence of a triple) and may
    introduce blank nodes for existential variables.  Finally the closure
    is serialised as N-Triples-like text, a list of character codes.  The
    result is checked using a checksum over the text.

    The program runs forward: the stores and the text are built without
    backtracking, so it exercises the garbage collector.  Only ISO
    builtins are used.
*/

top :-
    reason(Sum),
    expected(Sum0),
    (   Sum =:= Sum0
    ->  true
    ;   throw(error(checksum(rules, Sum), _))
    ).

%   top/0 checks the answer of the benchmark.

verify :- top.

reason(Sum) :-
    base_store(Base),
    saturate(Base, st(t,t), Base, 0, Rounds, 0, Full),
    serialise(Full, Codes, []),
    codes_sum(Codes, 0, 0, Len, CSum),
    store_size(Full, N),
    Sum is (CSum*31 + Len*7 + N*3 + Rounds) mod 1000000007.

base_store(St) :-
    findall(t(S,P,O), fact(S,P,O), Triples),
    add_triples(Triples, st(t,t), St).

		 /*******************************
		 *          SATURATION		*
		 *******************************/

%   saturate(+Delta, +Old, +Full, +R0, -R, +BN0, -Store)
%
%   Semi-naive evaluation.  Delta holds the triples derived in the last
%   round, Old the triples derived before and Full = Old + Delta.  A
%   rule fires if at least one body triple comes from Delta: triples
%   before that one come from Full and triples after it from Old.

saturate(Delta, Old, Full, R0, R, BN0, Store) :-
    findall(Id-Head, fire(Delta, Old, Full, Id, Head), Heads1),
    label_heads(Heads1, BN0, BN1, Heads0),
    new_triples(Heads0, Full, [], New0),
    sort(New0, New),
    (   New == []
    ->  R = R0,
        Store = Full
    ;   add_triples(New, st(t,t), Delta1),
        add_triples(New, Full, Full1),
        R1 is R0+1,
        saturate(Delta1, Full, Full1, R1, R, BN1, Store)
    ).

fire(Delta, Old, Full, Id, Head) :-
    rule(Id, Body, Head),
    body(Body, before, Delta, Old, Full).

%   body(+Literals, +Mode, +Delta, +Old, +Full)

body([], done, _, _, _).
body([L|Ls], Mode, Delta, Old, Full) :-
    literal(L, Ls, Mode, Delta, Old, Full).

literal(t(S,P,O), Ls, before, Delta, Old, Full) :-
    !,
    (   match(Delta, S, P, O),
        body(Ls, done, Delta, Old, Full)
    ;   match(Full, S, P, O),
        body(Ls, before, Delta, Old, Full)
    ).
literal(t(S,P,O), Ls, done, Delta, Old, Full) :-
    !,
    match(Old, S, P, O),
    body(Ls, done, Delta, Old, Full).
literal(absent(t(S,P,O)), Ls, Mode, Delta, Old, Full) :-
    !,
    \+ match(Full, S, P, O),
    body(Ls, Mode, Delta, Old, Full).
literal(Builtin, Ls, Mode, Delta, Old, Full) :-
    builtin(Builtin),
    body(Ls, Mode, Delta, Old, Full).

%   builtin(+Goal)
%
%   Built-in predicates.  Arguments must be instantiated.

builtin(neq(A, B)) :-
    A \== B.
builtin(ge(A, B)) :-
    number(A),
    number(B),
    A >= B.
builtin(lt(A, B)) :-
    number(A),
    number(B),
    A < B.
builtin(diff(A, B, D)) :-
    number(A),
    number(B),
    D is A-B.
builtin(sum(A, B, S)) :-
    number(A),
    number(B),
    S is A+B.
builtin(older(A, B)) :-
    number(A),
    number(B),
    A > B.
builtin(concat(lit(A), lit(B), lit(C))) :-
    append_codes(A, [0' |B], C).

append_codes([], L, L).
append_codes([H|T], L, [H|R]) :-
    append_codes(T, L, R).

%   label_heads(+IdHeads, +N0, -N, -Heads)
%
%   Label the heads of rules that have existential variables.

label_heads([], N, N, []).
label_heads([Id-Head|T], N0, N, [Head|Heads]) :-
    (   existential(Id)
    ->  label_vars(Head, N0, N1)
    ;   N1 = N0
    ),
    label_heads(T, N1, N, Heads).

existential(birth_record).

%   label_vars(+Term, +N0, -N)
%
%   Bind the variables of the rule heads (existential variables) to
%   blank nodes bn(N).

label_vars(T, N0, N) :-
    var(T),
    !,
    T = bn(N0),
    N is N0+1.
label_vars(T, N0, N) :-
    atomic(T),
    !,
    N = N0.
label_vars([H|T], N0, N) :-
    !,
    label_vars(H, N0, N1),
    label_vars(T, N1, N).
label_vars(t(S,P,O), N0, N) :-
    !,
    label_vars(S, N0, N1),
    label_vars(P, N1, N2),
    label_vars(O, N2, N).
label_vars(T, N0, N) :-
    compound(T),
    functor(T, _, Arity),
    label_args(1, Arity, T, N0, N).

label_args(I, Arity, T, N0, N) :-
    (   I > Arity
    ->  N = N0
    ;   arg(I, T, A),
        label_vars(A, N0, N1),
        I1 is I+1,
        label_args(I1, Arity, T, N1, N)
    ).

%   new_triples(+Heads, +Store, +New0, -New)

new_triples([], _, New, New).
new_triples([Head|Heads], Store, New0, New) :-
    new_head(Head, Store, New0, New1),
    new_triples(Heads, Store, New1, New).

new_head([], _, New, New).
new_head([t(S,P,O)|Ts], Store, New0, New) :-
    (   match(Store, S, P, O)
    ->  New1 = New0
    ;   New1 = [t(S,P,O)|New0]
    ),
    new_head(Ts, Store, New1, New).

		 /*******************************
		 *            STORE		*
		 *******************************/

%   A store is st(PS, PO), where PS maps P to an AVL tree mapping S to
%   a list of O and PO maps P to an AVL tree mapping O to a list of S.

add_triples([], St, St).
add_triples([t(S,P,O)|Ts], St0, St) :-
    add_triple(S, P, O, St0, St1),
    add_triples(Ts, St1, St).

add_triple(S, P, O, st(PS0, PO0), st(PS, PO)) :-
    add_index(PS0, P, S, O, PS),
    add_index(PO0, P, O, S, PO).

add_index(I0, P, K, V, I) :-
    (   avl_get(I0, P, KI0)
    ->  true
    ;   KI0 = t
    ),
    (   avl_get(KI0, K, Vs)
    ->  avl_put(KI0, K, [V|Vs], KI)
    ;   avl_put(KI0, K, [V], KI)
    ),
    avl_put(I0, P, KI, I).

%   match(+Store, ?S, ?P, ?O)

match(st(PS, PO), S, P, O) :-
    (   var(P)
    ->  avl_member(PS, P, SI),
        match_p(SI, PS, PO, S, P, O)
    ;   avl_get(PS, P, SI),
        match_p(SI, PS, PO, S, P, O)
    ).

match_p(SI, _, _, S, _, O) :-
    nonvar(S),
    !,
    avl_get(SI, S, Os),
    member_(O, Os).
match_p(_, _, PO, S, P, O) :-
    nonvar(O),
    !,
    avl_get(PO, P, OI),
    avl_get(OI, O, Ss),
    member_(S, Ss).
match_p(SI, _, _, S, _, O) :-
    avl_member(SI, S, Os),
    member_(O, Os).

member_(X, [X|_]).
member_(X, [_|T]) :-
    member_(X, T).

store_size(st(PS, _), N) :-
    avl_values(PS, SIs),
    count_index(SIs, 0, N).

count_index([], N, N).
count_index([SI|SIs], N0, N) :-
    avl_values(SI, OLists),
    count_lists(OLists, N0, N1),
    count_index(SIs, N1, N).

count_lists([], N, N).
count_lists([L|Ls], N0, N) :-
    length_of(L, N0, N1),
    count_lists(Ls, N1, N).

length_of([], N, N).
length_of([_|T], N0, N) :-
    N1 is N0+1,
    length_of(T, N1, N).

		 /*******************************
		 *           SERIALISE		*
		 *******************************/

%   serialise(+Store, -Codes, ?Tail)
%
%   Write all triples in order of predicate, subject and object.

serialise(st(PS, _), Codes, Tail) :-
    avl_to_list(PS, Pairs),
    wt_preds(Pairs, Codes, Tail).

wt_preds([], C, C).
wt_preds([P-SI|T], C0, C) :-
    avl_to_list(SI, Pairs),
    wt_subjects(Pairs, P, C0, C1),
    wt_preds(T, C1, C).

wt_subjects([], _, C, C).
wt_subjects([S-Os0|T], P, C0, C) :-
    sort(Os0, Os),
    wt_objects(Os, S, P, C0, C1),
    wt_subjects(T, P, C1, C).

wt_objects([], _, _, C, C).
wt_objects([O|Os], S, P, C0, C) :-
    wt(S, C0, C1),
    C1 = [0' |C2],
    wt(P, C2, C3),
    C3 = [0' |C4],
    wt(O, C4, C5),
    C5 = [0' , 0'., 0'\n|C6],
    wt_objects(Os, S, P, C6, C).

%   wt(+Term, -Codes, ?Tail)
%
%   Write a single node: prefixed names, IRIs, blank nodes, numbers and
%   literals.

wt(X, C0, C) :-
    var(X),
    !,
    C0 = [0'?, 0'x|C].
wt(bn(N), C0, C) :-
    !,
    C0 = [0'_, 0':, 0'b|C1],
    number_codes(N, Ds),
    append_codes(Ds, C, C1).
wt(X, C0, C) :-
    integer(X),
    !,
    number_codes(X, Ds),
    append_codes(Ds, C, C0).
wt(X, C0, C) :-
    atom(X),
    !,
    atom_codes(X, Cs),
    (   prefixed(Cs)
    ->  append_codes(Cs, C, C0)
    ;   C0 = [0'<|C1],
        append_codes(Cs, [0'>|C], C1)
    ).
wt(lit(Cs), C0, C) :-
    !,
    C0 = [0'"|C1],
    wt_string(Cs, C1, [0'"|C]).
wt(X, C0, C) :-
    compound(X),
    X =.. [F|Args],
    wt(F, C0, [0'(|C1]),
    wt_args(Args, C1, [0')|C]).

wt_args([], C, C).
wt_args([A|As], C0, C) :-
    wt(A, C0, C1),
    (   As == []
    ->  C2 = C1
    ;   C1 = [0', |C2]
    ),
    wt_args(As, C2, C).

prefixed([C|Cs]) :-
    C >= 0'a, C =< 0'z,
    prefix_chars(Cs).

prefix_chars([0':|_]) :- !.
prefix_chars([C|Cs]) :-
    C >= 0'a, C =< 0'z,
    prefix_chars(Cs).

wt_string([], C, C).
wt_string([H|T], C0, C) :-
    wt_char(H, C0, C1),
    wt_string(T, C1, C).

wt_char(0'", [0'\\, 0'"|C], C) :- !.
wt_char(0'\\, [0'\\, 0'\\|C], C) :- !.
wt_char(0'\n, [0'\\, 0'n|C], C) :- !.
wt_char(X, [X|C], C) :-
    X >= 32,
    X < 127,
    !.
wt_char(X, [0'\\, 0'u|C0], C) :-
    hex4(X, C0, C).

hex4(X, C0, C) :-
    D1 is (X >> 12) /\ 15,
    D2 is (X >> 8) /\ 15,
    D3 is (X >> 4) /\ 15,
    D4 is X /\ 15,
    hex_digit(D1, H1),
    hex_digit(D2, H2),
    hex_digit(D3, H3),
    hex_digit(D4, H4),
    C0 = [H1,H2,H3,H4|C].

hex_digit(D, H) :-
    D < 10,
    !,
    H is 0'0+D.
hex_digit(D, H) :-
    H is 0'a+D-10.

codes_sum([], _, L, L, S, S) :- !.
codes_sum([C|Cs], I, L0, L, S0, S) :-
    L1 is L0+1,
    S1 is (S0*31 + C) mod 1000000007,
    codes_sum(Cs, I, L1, L, S1, S).

codes_sum(Codes, L0, S0, L, S) :-
    codes_sum(Codes, 0, L0, L, S0, S).

		 /*******************************
		 *           AVL TREES		*
		 *******************************/

avl_get(t(K, V, _, L, R), Key, Val) :-
    compare(Order, Key, K),
    avl_get(Order, Key, Val, V, L, R).

avl_get(=, _, Val, Val, _, _).
avl_get(<, Key, Val, _, Tree, _) :-
    avl_get(Tree, Key, Val).
avl_get(>, Key, Val, _, _, Tree) :-
    avl_get(Tree, Key, Val).

avl_member(t(K, V, _, L, R), Key, Val) :-
    (   avl_member(L, Key, Val)
    ;   Key = K,
        Val = V
    ;   avl_member(R, Key, Val)
    ).

avl_put(T0, Key, Val, T) :-
    avl_insert(T0, Key, Val, T, _).

avl_insert(t, K, V, t(K,V,=,t,t), yes).
avl_insert(t(K0,V0,B,L,R), K, V, T, Grew) :-
    compare(Order, K, K0),
    avl_insert(Order, K0, V0, B, L, R, K, V, T, Grew).

avl_insert(=, K0, _, B, L, R, _, V, t(K0,V,B,L,R), no).
avl_insert(<, K0, V0, B, L, R, K, V, T, Grew) :-
    avl_insert(L, K, V, L1, LGrew),
    left_grown(LGrew, B, K0, V0, L1, R, T, Grew).
avl_insert(>, K0, V0, B, L, R, K, V, T, Grew) :-
    avl_insert(R, K, V, R1, RGrew),
    right_grown(RGrew, B, K0, V0, L, R1, T, Grew).

left_grown(no, B, K, V, L, R, t(K,V,B,L,R), no).
left_grown(yes, B, K, V, L, R, T, Grew) :-
    left_grown(B, K, V, L, R, T, Grew).

left_grown(<, K, V, L, R, t(K,V,=,L,R), no).
left_grown(=, K, V, L, R, t(K,V,>,L,R), yes).
left_grown(>, K, V, L, R, T, no) :-
    rotate_right(L, K, V, R, T).

right_grown(no, B, K, V, L, R, t(K,V,B,L,R), no).
right_grown(yes, B, K, V, L, R, T, Grew) :-
    right_grown(B, K, V, L, R, T, Grew).

right_grown(>, K, V, L, R, t(K,V,=,L,R), no).
right_grown(=, K, V, L, R, t(K,V,<,L,R), yes).
right_grown(<, K, V, L, R, T, no) :-
    rotate_left(K, V, L, R, T).

rotate_right(t(LK,LV,>,LL,LR), K, V, R,
             t(LK,LV,=,LL,t(K,V,=,LR,R))).
rotate_right(t(LK,LV,<,LL,t(XK,XV,XB,XL,XR)), K, V, R,
             t(XK,XV,=,t(LK,LV,B1,LL,XL),t(K,V,B2,XR,R))) :-
    double_balance(XB, B1, B2).

rotate_left(K, V, L, t(RK,RV,<,RL,RR),
            t(RK,RV,=,t(K,V,=,L,RL),RR)).
rotate_left(K, V, L, t(RK,RV,>,t(XK,XV,XB,XL,XR),RR),
            t(XK,XV,=,t(K,V,B1,L,XL),t(RK,RV,B2,XR,RR))) :-
    double_balance(XB, B1, B2).

double_balance(>, =, <).
double_balance(=, =, =).
double_balance(<, >, =).

avl_to_list(T, List) :-
    avl_to_list(T, List, []).

avl_to_list(t, L, L).
avl_to_list(t(K,V,_,L,R), List, Tail) :-
    avl_to_list(L, List, [K-V|M]),
    avl_to_list(R, M, Tail).

avl_values(T, Values) :-
    avl_values(T, Values, []).

avl_values(t, L, L).
avl_values(t(_,V,_,L,R), List, Tail) :-
    avl_values(L, List, [V|M]),
    avl_values(R, M, Tail).

		 /*******************************
		 *             RULES		*
		 *******************************/

%   rule(?Id, ?Body, ?Head)

rule(subprop, [t(P, 'rdfs:subPropertyOf', Q), t(X, P, Y)],
     [t(X, Q, Y)]).
rule(subclass, [t(C, 'rdfs:subClassOf', D), t(X, 'rdf:type', C)],
     [t(X, 'rdf:type', D)]).
rule(subclass_trans, [t(C, 'rdfs:subClassOf', D), t(D, 'rdfs:subClassOf', E)],
     [t(C, 'rdfs:subClassOf', E)]).
rule(domain, [t(P, 'rdfs:domain', C), t(X, P, _)],
     [t(X, 'rdf:type', C)]).
rule(range, [t(P, 'rdfs:range', C), t(_, P, Y)],
     [t(Y, 'rdf:type', C)]).
rule(inverse, [t(P, 'owl:inverseOf', Q), t(X, P, Y)],
     [t(Y, Q, X)]).
rule(transitive, [t(P, 'rdf:type', 'owl:TransitiveProperty'), t(X, P, Y), t(Y, P, Z)],
     [t(X, P, Z)]).
rule(symmetric, [t(P, 'rdf:type', 'owl:SymmetricProperty'), t(X, P, Y)],
     [t(Y, P, X)]).
rule(sibling, [t(X, 'ex:hasParent', P), t(Y, 'ex:hasParent', P), neq(X, Y)],
     [t(X, 'ex:hasSibling', Y)]).
rule(uncle, [t(X, 'ex:hasParent', P), t(P, 'ex:hasSibling', U), t(U, 'rdf:type', 'ex:Man')],
     [t(X, 'ex:hasUncle', U)]).
rule(adult, [t(X, 'ex:age', A), ge(A, 18)],
     [t(X, 'rdf:type', 'ex:Adult')]).
rule(senior, [t(X, 'ex:age', A), ge(A, 65)],
     [t(X, 'rdf:type', 'ex:Senior')]).
rule(age_diff, [t(X, 'ex:hasParent', P), t(P, 'ex:age', A), t(X, 'ex:age', B), diff(A, B, D)],
     [t(X, 'ex:parentAgeDiff', D)]).
rule(older_sibling, [t(X, 'ex:hasSibling', Y), t(X, 'ex:age', A), t(Y, 'ex:age', B), older(A, B)],
     [t(X, 'ex:olderThan', Y)]).
rule(full_name, [t(X, 'ex:givenName', _), t(X, 'ex:hasParent', P), t(P, 'ex:familyName', F)],
     [t(X, 'ex:familyName', F)]).
rule(display_name, [t(X, 'ex:givenName', G), t(X, 'ex:familyName', F), concat(G, F, N)],
     [t(X, 'ex:displayName', N)]).
rule(birth_record, [t(X, 'rdf:type', 'ex:Person'), absent(t(X, 'ex:hasBirthRecord', _))],
     [ t(X, 'ex:hasBirthRecord', B),
       t(B, 'rdf:type', 'ex:BirthRecord'),
       t(B, 'ex:recordOf', X)
     ]).
rule(works_in, [t(X, 'ex:worksFor', O), t(O, 'ex:locatedIn', L)],
     [t(X, 'ex:worksIn', L)]).
rule(colleague, [t(X, 'ex:worksFor', O), t(Y, 'ex:worksFor', O), neq(X, Y)],
     [t(X, 'ex:colleagueOf', Y)]).

expected(764882496).

% Base triples

fact('ex:Man', 'rdfs:subClassOf', 'ex:Person').
fact('ex:Woman', 'rdfs:subClassOf', 'ex:Person').
fact('ex:Person', 'rdfs:subClassOf', 'ex:Agent').
fact('ex:Agent', 'rdfs:subClassOf', 'owl:Thing').
fact('ex:Adult', 'rdfs:subClassOf', 'ex:Person').
fact('ex:Senior', 'rdfs:subClassOf', 'ex:Adult').
fact('ex:Organisation', 'rdfs:subClassOf', 'ex:Agent').
fact('ex:City', 'rdfs:subClassOf', 'ex:Place').
fact('ex:Country', 'rdfs:subClassOf', 'ex:Place').
fact('ex:hasFather', 'rdfs:subPropertyOf', 'ex:hasParent').
fact('ex:hasMother', 'rdfs:subPropertyOf', 'ex:hasParent').
fact('ex:hasParent', 'rdfs:subPropertyOf', 'ex:hasAncestor').
fact('ex:hasAncestor', 'rdf:type', 'owl:TransitiveProperty').
fact('ex:locatedIn', 'rdf:type', 'owl:TransitiveProperty').
fact('ex:hasSibling', 'rdf:type', 'owl:SymmetricProperty').
fact('ex:hasParent', 'owl:inverseOf', 'ex:hasChild').
fact('ex:hasParent', 'rdfs:domain', 'ex:Person').
fact('ex:hasParent', 'rdfs:range', 'ex:Person').
fact('ex:worksFor', 'rdfs:domain', 'ex:Person').
fact('ex:worksFor', 'rdfs:range', 'ex:Organisation').
fact('ex:locatedIn', 'rdfs:range', 'ex:Place').
fact('ex:age', 'rdfs:domain', 'ex:Person').
fact('ex:p0', 'rdf:type', 'ex:Man').
fact('ex:p0', 'ex:age', 95).
fact('ex:p0', 'ex:givenName', lit([84,101,116,101,114,105])).
fact('ex:p0', 'ex:familyName', lit([78,97,116,111,109,111,109,111])).
fact('ex:p1', 'rdf:type', 'ex:Woman').
fact('ex:p1', 'ex:age', 85).
fact('ex:p1', 'ex:givenName', lit([69,108,97,110,116,101,98,97])).
fact('ex:p1', 'ex:hasFather', 'ex:p0').
fact('ex:p1', 'ex:familyName', lit([68,101,114,111,34,120])).
fact('ex:p2', 'rdf:type', 'ex:Man').
fact('ex:p2', 'ex:age', 85).
fact('ex:p2', 'ex:givenName', lit([77,111,114,105,118,105])).
fact('ex:p2', 'ex:hasFather', 'ex:p0').
fact('ex:p2', 'ex:familyName', lit([76,121,107,97,107,97])).
fact('ex:p3', 'rdf:type', 'ex:Woman').
fact('ex:p3', 'ex:age', 89).
fact('ex:p3', 'ex:givenName', lit([76,121,109,111])).
fact('ex:p3', 'ex:hasFather', 'ex:p0').
fact('ex:p3', 'ex:familyName', lit([68,101,108,121,114,111,109,111])).
fact('ex:p4', 'rdf:type', 'ex:Man').
fact('ex:p4', 'ex:age', 61).
fact('ex:p4', 'ex:givenName', lit([76,111,116,101,101,108,108,121])).
fact('ex:p4', 'ex:hasMother', 'ex:p1').
fact('ex:p5', 'rdf:type', 'ex:Woman').
fact('ex:p5', 'ex:age', 66).
fact('ex:p5', 'ex:givenName', lit([86,105,116,101,110,97])).
fact('ex:p5', 'ex:hasMother', 'ex:p1').
fact('ex:p5', 'ex:worksFor', 'ex:org6').
fact('ex:p6', 'rdf:type', 'ex:Man').
fact('ex:p6', 'ex:age', 59).
fact('ex:p6', 'ex:givenName', lit([84,101,118,105,100,101,114,111])).
fact('ex:p6', 'ex:hasMother', 'ex:p1').
fact('ex:p6', 'ex:worksFor', 'ex:org1').
fact('ex:p7', 'rdf:type', 'ex:Woman').
fact('ex:p7', 'ex:age', 68).
fact('ex:p7', 'ex:givenName', lit([84,101,106,105,118,105,100,101])).
fact('ex:p7', 'ex:hasFather', 'ex:p2').
fact('ex:p7', 'ex:worksFor', 'ex:org3').
fact('ex:p8', 'rdf:type', 'ex:Man').
fact('ex:p8', 'ex:age', 67).
fact('ex:p8', 'ex:givenName', lit([74,105,110,97,116,111])).
fact('ex:p8', 'ex:hasFather', 'ex:p2').
fact('ex:p8', 'ex:worksFor', 'ex:org7').
fact('ex:p9', 'rdf:type', 'ex:Woman').
fact('ex:p9', 'ex:age', 72).
fact('ex:p9', 'ex:givenName', lit([74,105,118,105,118,105])).
fact('ex:p9', 'ex:hasFather', 'ex:p2').
fact('ex:p10', 'rdf:type', 'ex:Man').
fact('ex:p10', 'ex:age', 68).
fact('ex:p10', 'ex:givenName', lit([74,105,114,105,98,97])).
fact('ex:p10', 'ex:hasMother', 'ex:p3').
fact('ex:p10', 'ex:worksFor', 'ex:org0').
fact('ex:p11', 'rdf:type', 'ex:Woman').
fact('ex:p11', 'ex:age', 70).
fact('ex:p11', 'ex:givenName', lit([69,108,109,111])).
fact('ex:p11', 'ex:hasMother', 'ex:p3').
fact('ex:p12', 'rdf:type', 'ex:Man').
fact('ex:p12', 'ex:age', 67).
fact('ex:p12', 'ex:givenName', lit([76,121,114,105,118,105,101,108])).
fact('ex:p12', 'ex:hasMother', 'ex:p3').
fact('ex:p12', 'ex:worksFor', 'ex:org6').
fact('ex:p13', 'rdf:type', 'ex:Woman').
fact('ex:p13', 'ex:age', 53).
fact('ex:p13', 'ex:givenName', lit([82,105,107,97,98,97,115,117])).
fact('ex:p13', 'ex:hasFather', 'ex:p4').
fact('ex:p13', 'ex:worksFor', 'ex:org8').
fact('ex:p14', 'rdf:type', 'ex:Man').
fact('ex:p14', 'ex:age', 43).
fact('ex:p14', 'ex:givenName', lit([66,97,108,111,108,111,34,120])).
fact('ex:p14', 'ex:hasFather', 'ex:p4').
fact('ex:p15', 'rdf:type', 'ex:Woman').
fact('ex:p15', 'ex:age', 53).
fact('ex:p15', 'ex:givenName', lit([76,121,108,111])).
fact('ex:p15', 'ex:hasFather', 'ex:p4').
fact('ex:p15', 'ex:worksFor', 'ex:org9').
fact('ex:p16', 'rdf:type', 'ex:Man').
fact('ex:p16', 'ex:age', 44).
fact('ex:p16', 'ex:givenName', lit([68,101,106,105])).
fact('ex:p16', 'ex:hasMother', 'ex:p5').
fact('ex:p16', 'ex:worksFor', 'ex:org7').
fact('ex:p17', 'rdf:type', 'ex:Woman').
fact('ex:p17', 'ex:age', 44).
fact('ex:p17', 'ex:givenName', lit([82,111,101,108])).
fact('ex:p17', 'ex:hasMother', 'ex:p5').
fact('ex:p18', 'rdf:type', 'ex:Man').
fact('ex:p18', 'ex:age', 48).
fact('ex:p18', 'ex:givenName', lit([83,117,108,121,110,97,108,111])).
fact('ex:p18', 'ex:hasMother', 'ex:p5').
fact('ex:p18', 'ex:worksFor', 'ex:org11').
fact('ex:p19', 'rdf:type', 'ex:Woman').
fact('ex:p19', 'ex:age', 45).
fact('ex:p19', 'ex:givenName', lit([66,97,108,111])).
fact('ex:p19', 'ex:hasFather', 'ex:p6').
fact('ex:p19', 'ex:worksFor', 'ex:org6').
fact('ex:p20', 'rdf:type', 'ex:Man').
fact('ex:p20', 'ex:age', 55).
fact('ex:p20', 'ex:givenName', lit([77,111,100,101,114,105,101,108])).
fact('ex:p20', 'ex:hasFather', 'ex:p6').
fact('ex:p20', 'ex:worksFor', 'ex:org8').
fact('ex:p21', 'rdf:type', 'ex:Woman').
fact('ex:p21', 'ex:age', 44).
fact('ex:p21', 'ex:givenName', lit([82,111,114,105])).
fact('ex:p21', 'ex:hasFather', 'ex:p6').
fact('ex:p21', 'ex:worksFor', 'ex:org3').
fact('ex:p22', 'rdf:type', 'ex:Man').
fact('ex:p22', 'ex:age', 52).
fact('ex:p22', 'ex:givenName', lit([66,97,109,111])).
fact('ex:p22', 'ex:hasMother', 'ex:p7').
fact('ex:p22', 'ex:worksFor', 'ex:org6').
fact('ex:p23', 'rdf:type', 'ex:Woman').
fact('ex:p23', 'ex:age', 43).
fact('ex:p23', 'ex:givenName', lit([68,101,114,111,100,101])).
fact('ex:p23', 'ex:hasMother', 'ex:p7').
fact('ex:p23', 'ex:worksFor', 'ex:org4').
fact('ex:p24', 'rdf:type', 'ex:Man').
fact('ex:p24', 'ex:age', 51).
fact('ex:p24', 'ex:givenName', lit([76,121,108,121])).
fact('ex:p24', 'ex:hasMother', 'ex:p7').
fact('ex:p24', 'ex:worksFor', 'ex:org6').
fact('ex:p25', 'rdf:type', 'ex:Woman').
fact('ex:p25', 'ex:age', 43).
fact('ex:p25', 'ex:givenName', lit([83,117,107,97,107,97])).
fact('ex:p25', 'ex:hasFather', 'ex:p8').
fact('ex:p25', 'ex:worksFor', 'ex:org4').
fact('ex:p26', 'rdf:type', 'ex:Man').
fact('ex:p26', 'ex:age', 48).
fact('ex:p26', 'ex:givenName', lit([82,105,106,105])).
fact('ex:p26', 'ex:hasFather', 'ex:p8').
fact('ex:p26', 'ex:worksFor', 'ex:org3').
fact('ex:p27', 'rdf:type', 'ex:Woman').
fact('ex:p27', 'ex:age', 50).
fact('ex:p27', 'ex:givenName', lit([78,97,97,110])).
fact('ex:p27', 'ex:hasFather', 'ex:p8').
fact('ex:p27', 'ex:worksFor', 'ex:org2').
fact('ex:p28', 'rdf:type', 'ex:Man').
fact('ex:p28', 'ex:age', 45).
fact('ex:p28', 'ex:givenName', lit([66,97,108,111,106,105])).
fact('ex:p28', 'ex:hasMother', 'ex:p9').
fact('ex:p29', 'rdf:type', 'ex:Woman').
fact('ex:p29', 'ex:age', 46).
fact('ex:p29', 'ex:givenName', lit([76,111,114,111])).
fact('ex:p29', 'ex:hasMother', 'ex:p9').
fact('ex:p30', 'rdf:type', 'ex:Man').
fact('ex:p30', 'ex:age', 52).
fact('ex:p30', 'ex:givenName', lit([74,105,108,111,110,97])).
fact('ex:p30', 'ex:hasMother', 'ex:p9').
fact('ex:p31', 'rdf:type', 'ex:Woman').
fact('ex:p31', 'ex:age', 42).
fact('ex:p31', 'ex:givenName', lit([84,111,108,111])).
fact('ex:p31', 'ex:hasFather', 'ex:p10').
fact('ex:p31', 'ex:worksFor', 'ex:org8').
fact('ex:p32', 'rdf:type', 'ex:Man').
fact('ex:p32', 'ex:age', 43).
fact('ex:p32', 'ex:givenName', lit([66,97,108,121,108,111,114,111])).
fact('ex:p32', 'ex:hasFather', 'ex:p10').
fact('ex:p32', 'ex:worksFor', 'ex:org2').
fact('ex:p33', 'rdf:type', 'ex:Woman').
fact('ex:p33', 'ex:age', 53).
fact('ex:p33', 'ex:givenName', lit([76,111,114,111,108,111])).
fact('ex:p33', 'ex:hasFather', 'ex:p10').
fact('ex:p33', 'ex:worksFor', 'ex:org3').
fact('ex:p34', 'rdf:type', 'ex:Man').
fact('ex:p34', 'ex:age', 48).
fact('ex:p34', 'ex:givenName', lit([77,111,97,110,106,105,114,111])).
fact('ex:p34', 'ex:hasMother', 'ex:p11').
fact('ex:p34', 'ex:worksFor', 'ex:org9').
fact('ex:p35', 'rdf:type', 'ex:Woman').
fact('ex:p35', 'ex:age', 48).
fact('ex:p35', 'ex:givenName', lit([74,105,110,97])).
fact('ex:p35', 'ex:hasMother', 'ex:p11').
fact('ex:p36', 'rdf:type', 'ex:Man').
fact('ex:p36', 'ex:age', 41).
fact('ex:p36', 'ex:givenName', lit([65,110,107,97])).
fact('ex:p36', 'ex:hasMother', 'ex:p11').
fact('ex:p36', 'ex:worksFor', 'ex:org2').
fact('ex:p37', 'rdf:type', 'ex:Woman').
fact('ex:p37', 'ex:age', 50).
fact('ex:p37', 'ex:givenName', lit([75,97,114,111,115,117])).
fact('ex:p37', 'ex:hasFather', 'ex:p12').
fact('ex:p37', 'ex:worksFor', 'ex:org1').
fact('ex:p38', 'rdf:type', 'ex:Man').
fact('ex:p38', 'ex:age', 48).
fact('ex:p38', 'ex:givenName', lit([86,105,114,105])).
fact('ex:p38', 'ex:hasFather', 'ex:p12').
fact('ex:p38', 'ex:worksFor', 'ex:org8').
fact('ex:p39', 'rdf:type', 'ex:Woman').
fact('ex:p39', 'ex:age', 45).
fact('ex:p39', 'ex:givenName', lit([82,105,110,97,114,105,116,101])).
fact('ex:p39', 'ex:hasFather', 'ex:p12').
fact('ex:p39', 'ex:worksFor', 'ex:org9').
fact('ex:p40', 'rdf:type', 'ex:Man').
fact('ex:p40', 'ex:age', 35).
fact('ex:p40', 'ex:givenName', lit([82,111,98,97])).
fact('ex:p40', 'ex:hasMother', 'ex:p13').
fact('ex:p40', 'ex:worksFor', 'ex:org8').
fact('ex:p41', 'rdf:type', 'ex:Woman').
fact('ex:p41', 'ex:age', 24).
fact('ex:p41', 'ex:givenName', lit([76,111,100,101])).
fact('ex:p41', 'ex:hasMother', 'ex:p13').
fact('ex:p41', 'ex:worksFor', 'ex:org11').
fact('ex:p42', 'rdf:type', 'ex:Man').
fact('ex:p42', 'ex:age', 28).
fact('ex:p42', 'ex:givenName', lit([82,111,109,111])).
fact('ex:p42', 'ex:hasMother', 'ex:p13').
fact('ex:p43', 'rdf:type', 'ex:Woman').
fact('ex:p43', 'ex:age', 29).
fact('ex:p43', 'ex:givenName', lit([69,108,100,101,114,105,116,101])).
fact('ex:p43', 'ex:hasFather', 'ex:p14').
fact('ex:p44', 'rdf:type', 'ex:Man').
fact('ex:p44', 'ex:age', 34).
fact('ex:p44', 'ex:givenName', lit([78,97,110,97,116,111,114,111])).
fact('ex:p44', 'ex:hasFather', 'ex:p14').
fact('ex:p44', 'ex:worksFor', 'ex:org2').
fact('ex:p45', 'rdf:type', 'ex:Woman').
fact('ex:p45', 'ex:age', 28).
fact('ex:p45', 'ex:givenName', lit([76,121,110,97,108,121])).
fact('ex:p45', 'ex:hasFather', 'ex:p14').
fact('ex:p46', 'rdf:type', 'ex:Man').
fact('ex:p46', 'ex:age', 33).
fact('ex:p46', 'ex:givenName', lit([82,105,109,111])).
fact('ex:p46', 'ex:hasMother', 'ex:p15').
fact('ex:p46', 'ex:worksFor', 'ex:org3').
fact('ex:p47', 'rdf:type', 'ex:Woman').
fact('ex:p47', 'ex:age', 27).
fact('ex:p47', 'ex:givenName', lit([76,111,118,105,107,97])).
fact('ex:p47', 'ex:hasMother', 'ex:p15').
fact('ex:p47', 'ex:worksFor', 'ex:org2').
fact('ex:p48', 'rdf:type', 'ex:Man').
fact('ex:p48', 'ex:age', 35).
fact('ex:p48', 'ex:givenName', lit([83,117,110,97,108,111])).
fact('ex:p48', 'ex:hasMother', 'ex:p15').
fact('ex:p48', 'ex:worksFor', 'ex:org8').
fact('ex:p49', 'rdf:type', 'ex:Woman').
fact('ex:p49', 'ex:age', 34).
fact('ex:p49', 'ex:givenName', lit([78,97,106,105,34,120])).
fact('ex:p49', 'ex:hasFather', 'ex:p16').
fact('ex:p50', 'rdf:type', 'ex:Man').
fact('ex:p50', 'ex:age', 31).
fact('ex:p50', 'ex:givenName', lit([68,101,106,105])).
fact('ex:p50', 'ex:hasFather', 'ex:p16').
fact('ex:p50', 'ex:worksFor', 'ex:org9').
fact('ex:p51', 'rdf:type', 'ex:Woman').
fact('ex:p51', 'ex:age', 24).
fact('ex:p51', 'ex:givenName', lit([76,111,109,111])).
fact('ex:p51', 'ex:hasFather', 'ex:p16').
fact('ex:p51', 'ex:worksFor', 'ex:org4').
fact('ex:p52', 'rdf:type', 'ex:Man').
fact('ex:p52', 'ex:age', 37).
fact('ex:p52', 'ex:givenName', lit([76,111,106,105,115,117,114,111])).
fact('ex:p52', 'ex:hasMother', 'ex:p17').
fact('ex:p52', 'ex:worksFor', 'ex:org8').
fact('ex:p53', 'rdf:type', 'ex:Woman').
fact('ex:p53', 'ex:age', 31).
fact('ex:p53', 'ex:givenName', lit([83,117,101,108,101,108,115,117])).
fact('ex:p53', 'ex:hasMother', 'ex:p17').
fact('ex:p53', 'ex:worksFor', 'ex:org9').
fact('ex:p54', 'rdf:type', 'ex:Man').
fact('ex:p54', 'ex:age', 23).
fact('ex:p54', 'ex:givenName', lit([84,101,108,111,116,111,107,97])).
fact('ex:p54', 'ex:hasMother', 'ex:p17').
fact('ex:p54', 'ex:worksFor', 'ex:org6').
fact('ex:p55', 'rdf:type', 'ex:Woman').
fact('ex:p55', 'ex:age', 32).
fact('ex:p55', 'ex:givenName', lit([84,101,118,105,107,97,114,111])).
fact('ex:p55', 'ex:hasFather', 'ex:p18').
fact('ex:p55', 'ex:worksFor', 'ex:org10').
fact('ex:p56', 'rdf:type', 'ex:Man').
fact('ex:p56', 'ex:age', 24).
fact('ex:p56', 'ex:givenName', lit([82,111,115,117,116,101])).
fact('ex:p56', 'ex:hasFather', 'ex:p18').
fact('ex:p56', 'ex:worksFor', 'ex:org4').
fact('ex:p57', 'rdf:type', 'ex:Woman').
fact('ex:p57', 'ex:age', 33).
fact('ex:p57', 'ex:givenName', lit([84,111,101,108,100,101])).
fact('ex:p57', 'ex:hasFather', 'ex:p18').
fact('ex:p58', 'rdf:type', 'ex:Man').
fact('ex:p58', 'ex:age', 36).
fact('ex:p58', 'ex:givenName', lit([83,117,114,105,118,105])).
fact('ex:p58', 'ex:hasMother', 'ex:p19').
fact('ex:p58', 'ex:worksFor', 'ex:org4').
fact('ex:p59', 'rdf:type', 'ex:Woman').
fact('ex:p59', 'ex:age', 32).
fact('ex:p59', 'ex:givenName', lit([78,97,108,121])).
fact('ex:p59', 'ex:hasMother', 'ex:p19').
fact('ex:p59', 'ex:worksFor', 'ex:org9').
fact('ex:p60', 'rdf:type', 'ex:Man').
fact('ex:p60', 'ex:age', 26).
fact('ex:p60', 'ex:givenName', lit([76,121,110,97,107,97])).
fact('ex:p60', 'ex:hasMother', 'ex:p19').
fact('ex:p60', 'ex:worksFor', 'ex:org4').
fact('ex:p61', 'rdf:type', 'ex:Woman').
fact('ex:p61', 'ex:age', 36).
fact('ex:p61', 'ex:givenName', lit([84,111,116,111,116,111,34,120])).
fact('ex:p61', 'ex:hasFather', 'ex:p20').
fact('ex:p61', 'ex:worksFor', 'ex:org2').
fact('ex:p62', 'rdf:type', 'ex:Man').
fact('ex:p62', 'ex:age', 30).
fact('ex:p62', 'ex:givenName', lit([78,97,97,110,106,105])).
fact('ex:p62', 'ex:hasFather', 'ex:p20').
fact('ex:p63', 'rdf:type', 'ex:Woman').
fact('ex:p63', 'ex:age', 27).
fact('ex:p63', 'ex:givenName', lit([66,97,97,110,107,97])).
fact('ex:p63', 'ex:hasFather', 'ex:p20').
fact('ex:p63', 'ex:worksFor', 'ex:org6').
fact('ex:p64', 'rdf:type', 'ex:Man').
fact('ex:p64', 'ex:age', 30).
fact('ex:p64', 'ex:givenName', lit([77,111,98,97])).
fact('ex:p64', 'ex:hasMother', 'ex:p21').
fact('ex:p64', 'ex:worksFor', 'ex:org6').
fact('ex:p65', 'rdf:type', 'ex:Woman').
fact('ex:p65', 'ex:age', 31).
fact('ex:p65', 'ex:givenName', lit([74,105,107,97,116,101,115,117])).
fact('ex:p65', 'ex:hasMother', 'ex:p21').
fact('ex:p65', 'ex:worksFor', 'ex:org11').
fact('ex:p66', 'rdf:type', 'ex:Man').
fact('ex:p66', 'ex:age', 36).
fact('ex:p66', 'ex:givenName', lit([84,111,98,97,107,97,118,105,34,120])).
fact('ex:p66', 'ex:hasMother', 'ex:p21').
fact('ex:p67', 'rdf:type', 'ex:Woman').
fact('ex:p67', 'ex:age', 36).
fact('ex:p67', 'ex:givenName', lit([82,105,101,108])).
fact('ex:p67', 'ex:hasFather', 'ex:p22').
fact('ex:p67', 'ex:worksFor', 'ex:org3').
fact('ex:p68', 'rdf:type', 'ex:Man').
fact('ex:p68', 'ex:age', 23).
fact('ex:p68', 'ex:givenName', lit([84,101,101,108,110,97])).
fact('ex:p68', 'ex:hasFather', 'ex:p22').
fact('ex:p69', 'rdf:type', 'ex:Woman').
fact('ex:p69', 'ex:age', 25).
fact('ex:p69', 'ex:givenName', lit([83,117,116,111,116,101])).
fact('ex:p69', 'ex:hasFather', 'ex:p22').
fact('ex:p70', 'rdf:type', 'ex:Man').
fact('ex:p70', 'ex:age', 25).
fact('ex:p70', 'ex:givenName', lit([84,111,107,97,108,121])).
fact('ex:p70', 'ex:hasMother', 'ex:p23').
fact('ex:p70', 'ex:worksFor', 'ex:org9').
fact('ex:p71', 'rdf:type', 'ex:Woman').
fact('ex:p71', 'ex:age', 23).
fact('ex:p71', 'ex:givenName', lit([75,97,108,111,106,105])).
fact('ex:p71', 'ex:hasMother', 'ex:p23').
fact('ex:p71', 'ex:worksFor', 'ex:org10').
fact('ex:p72', 'rdf:type', 'ex:Man').
fact('ex:p72', 'ex:age', 29).
fact('ex:p72', 'ex:givenName', lit([78,97,109,111,106,105,34,120])).
fact('ex:p72', 'ex:hasMother', 'ex:p23').
fact('ex:p72', 'ex:worksFor', 'ex:org9').
fact('ex:p73', 'rdf:type', 'ex:Woman').
fact('ex:p73', 'ex:age', 36).
fact('ex:p73', 'ex:givenName', lit([86,105,108,111,116,101])).
fact('ex:p73', 'ex:hasFather', 'ex:p24').
fact('ex:p74', 'rdf:type', 'ex:Man').
fact('ex:p74', 'ex:age', 26).
fact('ex:p74', 'ex:givenName', lit([65,110,101,108])).
fact('ex:p74', 'ex:hasFather', 'ex:p24').
fact('ex:p75', 'rdf:type', 'ex:Woman').
fact('ex:p75', 'ex:age', 32).
fact('ex:p75', 'ex:givenName', lit([68,101,116,101,118,105,98,97,34,120])).
fact('ex:p75', 'ex:hasFather', 'ex:p24').
fact('ex:p75', 'ex:worksFor', 'ex:org1').
fact('ex:p76', 'rdf:type', 'ex:Man').
fact('ex:p76', 'ex:age', 32).
fact('ex:p76', 'ex:givenName', lit([82,111,97,110,114,111])).
fact('ex:p76', 'ex:hasMother', 'ex:p25').
fact('ex:p76', 'ex:worksFor', 'ex:org4').
fact('ex:p77', 'rdf:type', 'ex:Woman').
fact('ex:p77', 'ex:age', 31).
fact('ex:p77', 'ex:givenName', lit([84,101,115,117,100,101,106,105])).
fact('ex:p77', 'ex:hasMother', 'ex:p25').
fact('ex:p78', 'rdf:type', 'ex:Man').
fact('ex:p78', 'ex:age', 33).
fact('ex:p78', 'ex:givenName', lit([77,111,108,121,109,111,34,120])).
fact('ex:p78', 'ex:hasMother', 'ex:p25').
fact('ex:p78', 'ex:worksFor', 'ex:org6').
fact('ex:p79', 'rdf:type', 'ex:Woman').
fact('ex:p79', 'ex:age', 23).
fact('ex:p79', 'ex:givenName', lit([68,101,107,97,116,111,108,121])).
fact('ex:p79', 'ex:hasFather', 'ex:p26').
fact('ex:p79', 'ex:worksFor', 'ex:org5').
fact('ex:p80', 'rdf:type', 'ex:Man').
fact('ex:p80', 'ex:age', 35).
fact('ex:p80', 'ex:givenName', lit([78,97,97,110,108,121,115,117])).
fact('ex:p80', 'ex:hasFather', 'ex:p26').
fact('ex:p80', 'ex:worksFor', 'ex:org11').
fact('ex:p81', 'rdf:type', 'ex:Woman').
fact('ex:p81', 'ex:age', 37).
fact('ex:p81', 'ex:givenName', lit([74,105,108,121,114,105])).
fact('ex:p81', 'ex:hasFather', 'ex:p26').
fact('ex:p81', 'ex:worksFor', 'ex:org10').
fact('ex:p82', 'rdf:type', 'ex:Man').
fact('ex:p82', 'ex:age', 30).
fact('ex:p82', 'ex:givenName', lit([82,105,114,111,108,121])).
fact('ex:p82', 'ex:hasMother', 'ex:p27').
fact('ex:p83', 'rdf:type', 'ex:Woman').
fact('ex:p83', 'ex:age', 37).
fact('ex:p83', 'ex:givenName', lit([78,97,107,97,100,101,107,97,34,120])).
fact('ex:p83', 'ex:hasMother', 'ex:p27').
fact('ex:p83', 'ex:worksFor', 'ex:org8').
fact('ex:p84', 'rdf:type', 'ex:Man').
fact('ex:p84', 'ex:age', 26).
fact('ex:p84', 'ex:givenName', lit([68,101,115,117,101,108])).
fact('ex:p84', 'ex:hasMother', 'ex:p27').
fact('ex:p84', 'ex:worksFor', 'ex:org4').
fact('ex:p85', 'rdf:type', 'ex:Woman').
fact('ex:p85', 'ex:age', 24).
fact('ex:p85', 'ex:givenName', lit([76,121,114,105,98,97])).
fact('ex:p85', 'ex:hasFather', 'ex:p28').
fact('ex:p85', 'ex:worksFor', 'ex:org3').
fact('ex:p86', 'rdf:type', 'ex:Man').
fact('ex:p86', 'ex:age', 30).
fact('ex:p86', 'ex:givenName', lit([76,121,106,105])).
fact('ex:p86', 'ex:hasFather', 'ex:p28').
fact('ex:p87', 'rdf:type', 'ex:Woman').
fact('ex:p87', 'ex:age', 32).
fact('ex:p87', 'ex:givenName', lit([75,97,108,121,100,101])).
fact('ex:p87', 'ex:hasFather', 'ex:p28').
fact('ex:p88', 'rdf:type', 'ex:Man').
fact('ex:p88', 'ex:age', 25).
fact('ex:p88', 'ex:givenName', lit([84,111,97,110,108,121])).
fact('ex:p88', 'ex:hasMother', 'ex:p29').
fact('ex:p88', 'ex:worksFor', 'ex:org9').
fact('ex:p89', 'rdf:type', 'ex:Woman').
fact('ex:p89', 'ex:age', 24).
fact('ex:p89', 'ex:givenName', lit([76,111,118,105])).
fact('ex:p89', 'ex:hasMother', 'ex:p29').
fact('ex:p89', 'ex:worksFor', 'ex:org0').
fact('ex:p90', 'rdf:type', 'ex:Man').
fact('ex:p90', 'ex:age', 31).
fact('ex:p90', 'ex:givenName', lit([75,97,98,97])).
fact('ex:p90', 'ex:hasMother', 'ex:p29').
fact('ex:p90', 'ex:worksFor', 'ex:org5').
fact('ex:p91', 'rdf:type', 'ex:Woman').
fact('ex:p91', 'ex:age', 23).
fact('ex:p91', 'ex:givenName', lit([75,97,116,111,114,111])).
fact('ex:p91', 'ex:hasFather', 'ex:p30').
fact('ex:p92', 'rdf:type', 'ex:Man').
fact('ex:p92', 'ex:age', 25).
fact('ex:p92', 'ex:givenName', lit([65,110,101,108,34,120])).
fact('ex:p92', 'ex:hasFather', 'ex:p30').
fact('ex:p93', 'rdf:type', 'ex:Woman').
fact('ex:p93', 'ex:age', 34).
fact('ex:p93', 'ex:givenName', lit([83,117,101,108,116,101])).
fact('ex:p93', 'ex:hasFather', 'ex:p30').
fact('ex:p94', 'rdf:type', 'ex:Man').
fact('ex:p94', 'ex:age', 28).
fact('ex:p94', 'ex:givenName', lit([84,111,101,108])).
fact('ex:p94', 'ex:hasMother', 'ex:p31').
fact('ex:p95', 'rdf:type', 'ex:Woman').
fact('ex:p95', 'ex:age', 33).
fact('ex:p95', 'ex:givenName', lit([74,105,107,97])).
fact('ex:p95', 'ex:hasMother', 'ex:p31').
fact('ex:p95', 'ex:worksFor', 'ex:org5').
fact('ex:p96', 'rdf:type', 'ex:Man').
fact('ex:p96', 'ex:age', 37).
fact('ex:p96', 'ex:givenName', lit([68,101,100,101,110,97,108,121])).
fact('ex:p96', 'ex:hasMother', 'ex:p31').
fact('ex:p96', 'ex:worksFor', 'ex:org8').
fact('ex:p97', 'rdf:type', 'ex:Woman').
fact('ex:p97', 'ex:age', 30).
fact('ex:p97', 'ex:givenName', lit([78,97,109,111,110,97])).
fact('ex:p97', 'ex:hasFather', 'ex:p32').
fact('ex:p97', 'ex:worksFor', 'ex:org4').
fact('ex:p98', 'rdf:type', 'ex:Man').
fact('ex:p98', 'ex:age', 26).
fact('ex:p98', 'ex:givenName', lit([65,110,108,121,116,111])).
fact('ex:p98', 'ex:hasFather', 'ex:p32').
fact('ex:p98', 'ex:worksFor', 'ex:org3').
fact('ex:p99', 'rdf:type', 'ex:Woman').
fact('ex:p99', 'ex:age', 37).
fact('ex:p99', 'ex:givenName', lit([82,111,108,121])).
fact('ex:p99', 'ex:hasFather', 'ex:p32').
fact('ex:p99', 'ex:worksFor', 'ex:org0').
fact('ex:p100', 'rdf:type', 'ex:Man').
fact('ex:p100', 'ex:age', 25).
fact('ex:p100', 'ex:givenName', lit([84,101,110,97,97,110,110,97])).
fact('ex:p100', 'ex:hasMother', 'ex:p33').
fact('ex:p101', 'rdf:type', 'ex:Woman').
fact('ex:p101', 'ex:age', 30).
fact('ex:p101', 'ex:givenName', lit([78,97,107,97])).
fact('ex:p101', 'ex:hasMother', 'ex:p33').
fact('ex:p101', 'ex:worksFor', 'ex:org11').
fact('ex:p102', 'rdf:type', 'ex:Man').
fact('ex:p102', 'ex:age', 36).
fact('ex:p102', 'ex:givenName', lit([65,110,100,101])).
fact('ex:p102', 'ex:hasMother', 'ex:p33').
fact('ex:p103', 'rdf:type', 'ex:Woman').
fact('ex:p103', 'ex:age', 35).
fact('ex:p103', 'ex:givenName', lit([82,111,107,97,114,111,108,111])).
fact('ex:p103', 'ex:hasFather', 'ex:p34').
fact('ex:p104', 'rdf:type', 'ex:Man').
fact('ex:p104', 'ex:age', 23).
fact('ex:p104', 'ex:givenName', lit([78,97,100,101])).
fact('ex:p104', 'ex:hasFather', 'ex:p34').
fact('ex:p105', 'rdf:type', 'ex:Woman').
fact('ex:p105', 'ex:age', 33).
fact('ex:p105', 'ex:givenName', lit([76,121,97,110,107,97,110,97,34,120])).
fact('ex:p105', 'ex:hasFather', 'ex:p34').
fact('ex:p106', 'rdf:type', 'ex:Man').
fact('ex:p106', 'ex:age', 30).
fact('ex:p106', 'ex:givenName', lit([84,101,100,101,108,111])).
fact('ex:p106', 'ex:hasMother', 'ex:p35').
fact('ex:p106', 'ex:worksFor', 'ex:org7').
fact('ex:p107', 'rdf:type', 'ex:Woman').
fact('ex:p107', 'ex:age', 24).
fact('ex:p107', 'ex:givenName', lit([84,111,98,97,107,97])).
fact('ex:p107', 'ex:hasMother', 'ex:p35').
fact('ex:p107', 'ex:worksFor', 'ex:org1').
fact('ex:p108', 'rdf:type', 'ex:Man').
fact('ex:p108', 'ex:age', 24).
fact('ex:p108', 'ex:givenName', lit([77,111,110,97,115,117,108,121])).
fact('ex:p108', 'ex:hasMother', 'ex:p35').
fact('ex:p109', 'rdf:type', 'ex:Woman').
fact('ex:p109', 'ex:age', 36).
fact('ex:p109', 'ex:givenName', lit([78,97,116,101,98,97])).
fact('ex:p109', 'ex:hasFather', 'ex:p36').
fact('ex:p110', 'rdf:type', 'ex:Man').
fact('ex:p110', 'ex:age', 33).
fact('ex:p110', 'ex:givenName', lit([86,105,109,111,107,97,108,121])).
fact('ex:p110', 'ex:hasFather', 'ex:p36').
fact('ex:p110', 'ex:worksFor', 'ex:org11').
fact('ex:p111', 'rdf:type', 'ex:Woman').
fact('ex:p111', 'ex:age', 34).
fact('ex:p111', 'ex:givenName', lit([84,111,114,111,97,110,97,110])).
fact('ex:p111', 'ex:hasFather', 'ex:p36').
fact('ex:p111', 'ex:worksFor', 'ex:org0').
fact('ex:p112', 'rdf:type', 'ex:Man').
fact('ex:p112', 'ex:age', 36).
fact('ex:p112', 'ex:givenName', lit([84,111,116,111,116,111])).
fact('ex:p112', 'ex:hasMother', 'ex:p37').
fact('ex:p112', 'ex:worksFor', 'ex:org2').
fact('ex:p113', 'rdf:type', 'ex:Woman').
fact('ex:p113', 'ex:age', 24).
fact('ex:p113', 'ex:givenName', lit([86,105,115,117,108,111,114,105])).
fact('ex:p113', 'ex:hasMother', 'ex:p37').
fact('ex:p113', 'ex:worksFor', 'ex:org3').
fact('ex:p114', 'rdf:type', 'ex:Man').
fact('ex:p114', 'ex:age', 29).
fact('ex:p114', 'ex:givenName', lit([83,117,114,105,118,105])).
fact('ex:p114', 'ex:hasMother', 'ex:p37').
fact('ex:p114', 'ex:worksFor', 'ex:org8').
fact('ex:p115', 'rdf:type', 'ex:Woman').
fact('ex:p115', 'ex:age', 33).
fact('ex:p115', 'ex:givenName', lit([83,117,106,105])).
fact('ex:p115', 'ex:hasFather', 'ex:p38').
fact('ex:p115', 'ex:worksFor', 'ex:org9').
fact('ex:p116', 'rdf:type', 'ex:Man').
fact('ex:p116', 'ex:age', 36).
fact('ex:p116', 'ex:givenName', lit([69,108,101,108,100,101,98,97])).
fact('ex:p116', 'ex:hasFather', 'ex:p38').
fact('ex:p116', 'ex:worksFor', 'ex:org4').
fact('ex:p117', 'rdf:type', 'ex:Woman').
fact('ex:p117', 'ex:age', 27).
fact('ex:p117', 'ex:givenName', lit([82,105,98,97,110,97,118,105])).
fact('ex:p117', 'ex:hasFather', 'ex:p38').
fact('ex:p117', 'ex:worksFor', 'ex:org10').
fact('ex:p118', 'rdf:type', 'ex:Man').
fact('ex:p118', 'ex:age', 29).
fact('ex:p118', 'ex:givenName', lit([76,121,100,101,106,105])).
fact('ex:p118', 'ex:hasMother', 'ex:p39').
fact('ex:p118', 'ex:worksFor', 'ex:org8').
fact('ex:p119', 'rdf:type', 'ex:Woman').
fact('ex:p119', 'ex:age', 33).
fact('ex:p119', 'ex:givenName', lit([83,117,101,108])).
fact('ex:p119', 'ex:hasMother', 'ex:p39').
fact('ex:p120', 'rdf:type', 'ex:Man').
fact('ex:p120', 'ex:age', 25).
fact('ex:p120', 'ex:givenName', lit([77,111,97,110,108,121])).
fact('ex:p120', 'ex:hasMother', 'ex:p39').
fact('ex:p121', 'rdf:type', 'ex:Woman').
fact('ex:p121', 'ex:age', 9).
fact('ex:p121', 'ex:givenName', lit([84,101,114,111,34,120])).
fact('ex:p121', 'ex:hasFather', 'ex:p40').
fact('ex:p122', 'rdf:type', 'ex:Man').
fact('ex:p122', 'ex:age', 10).
fact('ex:p122', 'ex:givenName', lit([76,111,106,105,116,101])).
fact('ex:p122', 'ex:hasFather', 'ex:p40').
fact('ex:p123', 'rdf:type', 'ex:Woman').
fact('ex:p123', 'ex:age', 16).
fact('ex:p123', 'ex:givenName', lit([74,105,106,105])).
fact('ex:p123', 'ex:hasFather', 'ex:p40').
fact('ex:p124', 'rdf:type', 'ex:Man').
fact('ex:p124', 'ex:age', 8).
fact('ex:p124', 'ex:givenName', lit([69,108,101,108])).
fact('ex:p124', 'ex:hasMother', 'ex:p41').
fact('ex:p125', 'rdf:type', 'ex:Woman').
fact('ex:p125', 'ex:age', 17).
fact('ex:p125', 'ex:givenName', lit([65,110,109,111,98,97])).
fact('ex:p125', 'ex:hasMother', 'ex:p41').
fact('ex:p126', 'rdf:type', 'ex:Man').
fact('ex:p126', 'ex:age', 10).
fact('ex:p126', 'ex:givenName', lit([84,111,108,121])).
fact('ex:p126', 'ex:hasMother', 'ex:p41').
fact('ex:p127', 'rdf:type', 'ex:Woman').
fact('ex:p127', 'ex:age', 14).
fact('ex:p127', 'ex:givenName', lit([83,117,110,97,110,97,116,101])).
fact('ex:p127', 'ex:hasFather', 'ex:p42').
fact('ex:p128', 'rdf:type', 'ex:Man').
fact('ex:p128', 'ex:age', 8).
fact('ex:p128', 'ex:givenName', lit([84,111,109,111])).
fact('ex:p128', 'ex:hasFather', 'ex:p42').
fact('ex:p129', 'rdf:type', 'ex:Woman').
fact('ex:p129', 'ex:age', 11).
fact('ex:p129', 'ex:givenName', lit([84,101,116,111,116,111])).
fact('ex:p129', 'ex:hasFather', 'ex:p42').
fact('ex:p130', 'rdf:type', 'ex:Man').
fact('ex:p130', 'ex:age', 10).
fact('ex:p130', 'ex:givenName', lit([84,101,118,105,107,97,98,97])).
fact('ex:p130', 'ex:hasMother', 'ex:p43').
fact('ex:p131', 'rdf:type', 'ex:Woman').
fact('ex:p131', 'ex:age', 5).
fact('ex:p131', 'ex:givenName', lit([76,121,107,97,100,101,108,111])).
fact('ex:p131', 'ex:hasMother', 'ex:p43').
fact('ex:p132', 'rdf:type', 'ex:Man').
fact('ex:p132', 'ex:age', 11).
fact('ex:p132', 'ex:givenName', lit([84,101,109,111])).
fact('ex:p132', 'ex:hasMother', 'ex:p43').
fact('ex:p133', 'rdf:type', 'ex:Woman').
fact('ex:p133', 'ex:age', 5).
fact('ex:p133', 'ex:givenName', lit([76,111,116,101])).
fact('ex:p133', 'ex:hasFather', 'ex:p44').
fact('ex:p134', 'rdf:type', 'ex:Man').
fact('ex:p134', 'ex:age', 18).
fact('ex:p134', 'ex:givenName', lit([77,111,110,97])).
fact('ex:p134', 'ex:hasFather', 'ex:p44').
fact('ex:p135', 'rdf:type', 'ex:Woman').
fact('ex:p135', 'ex:age', 17).
fact('ex:p135', 'ex:givenName', lit([68,101,101,108,108,111,114,105])).
fact('ex:p135', 'ex:hasFather', 'ex:p44').
fact('ex:p136', 'rdf:type', 'ex:Man').
fact('ex:p136', 'ex:age', 6).
fact('ex:p136', 'ex:givenName', lit([69,108,100,101,100,101,114,111])).
fact('ex:p136', 'ex:hasMother', 'ex:p45').
fact('ex:p137', 'rdf:type', 'ex:Woman').
fact('ex:p137', 'ex:age', 10).
fact('ex:p137', 'ex:givenName', lit([82,105,116,101,116,101,115,117])).
fact('ex:p137', 'ex:hasMother', 'ex:p45').
fact('ex:p138', 'rdf:type', 'ex:Man').
fact('ex:p138', 'ex:age', 16).
fact('ex:p138', 'ex:givenName', lit([76,121,100,101,110,97,34,120])).
fact('ex:p138', 'ex:hasMother', 'ex:p45').
fact('ex:p139', 'rdf:type', 'ex:Woman').
fact('ex:p139', 'ex:age', 6).
fact('ex:p139', 'ex:givenName', lit([76,111,101,108])).
fact('ex:p139', 'ex:hasFather', 'ex:p46').
fact('ex:p140', 'rdf:type', 'ex:Man').
fact('ex:p140', 'ex:age', 12).
fact('ex:p140', 'ex:givenName', lit([82,111,101,108,98,97,101,108])).
fact('ex:p140', 'ex:hasFather', 'ex:p46').
fact('ex:p141', 'rdf:type', 'ex:Woman').
fact('ex:p141', 'ex:age', 7).
fact('ex:p141', 'ex:givenName', lit([84,111,100,101,116,111,98,97])).
fact('ex:p141', 'ex:hasFather', 'ex:p46').
fact('ex:p142', 'rdf:type', 'ex:Man').
fact('ex:p142', 'ex:age', 10).
fact('ex:p142', 'ex:givenName', lit([83,117,98,97])).
fact('ex:p142', 'ex:hasMother', 'ex:p47').
fact('ex:p143', 'rdf:type', 'ex:Woman').
fact('ex:p143', 'ex:age', 9).
fact('ex:p143', 'ex:givenName', lit([78,97,109,111,116,111])).
fact('ex:p143', 'ex:hasMother', 'ex:p47').
fact('ex:p144', 'rdf:type', 'ex:Man').
fact('ex:p144', 'ex:age', 6).
fact('ex:p144', 'ex:givenName', lit([82,111,114,111])).
fact('ex:p144', 'ex:hasMother', 'ex:p47').
fact('ex:p145', 'rdf:type', 'ex:Woman').
fact('ex:p145', 'ex:age', 12).
fact('ex:p145', 'ex:givenName', lit([68,101,97,110])).
fact('ex:p145', 'ex:hasFather', 'ex:p48').
fact('ex:p146', 'rdf:type', 'ex:Man').
fact('ex:p146', 'ex:age', 12).
fact('ex:p146', 'ex:givenName', lit([78,97,101,108,100,101,101,108])).
fact('ex:p146', 'ex:hasFather', 'ex:p48').
fact('ex:p147', 'rdf:type', 'ex:Woman').
fact('ex:p147', 'ex:age', 15).
fact('ex:p147', 'ex:givenName', lit([68,101,114,111,100,101,110,97])).
fact('ex:p147', 'ex:hasFather', 'ex:p48').
fact('ex:p148', 'rdf:type', 'ex:Man').
fact('ex:p148', 'ex:age', 12).
fact('ex:p148', 'ex:givenName', lit([83,117,114,105,109,111])).
fact('ex:p148', 'ex:hasMother', 'ex:p49').
fact('ex:p149', 'rdf:type', 'ex:Woman').
fact('ex:p149', 'ex:age', 10).
fact('ex:p149', 'ex:givenName', lit([86,105,97,110])).
fact('ex:p149', 'ex:hasMother', 'ex:p49').
fact('ex:p150', 'rdf:type', 'ex:Man').
fact('ex:p150', 'ex:age', 13).
fact('ex:p150', 'ex:givenName', lit([76,121,115,117,34,120])).
fact('ex:p150', 'ex:hasMother', 'ex:p49').
fact('ex:p151', 'rdf:type', 'ex:Woman').
fact('ex:p151', 'ex:age', 17).
fact('ex:p151', 'ex:givenName', lit([69,108,107,97,34,120])).
fact('ex:p151', 'ex:hasFather', 'ex:p50').
fact('ex:p152', 'rdf:type', 'ex:Man').
fact('ex:p152', 'ex:age', 10).
fact('ex:p152', 'ex:givenName', lit([82,111,110,97])).
fact('ex:p152', 'ex:hasFather', 'ex:p50').
fact('ex:p153', 'rdf:type', 'ex:Woman').
fact('ex:p153', 'ex:age', 13).
fact('ex:p153', 'ex:givenName', lit([74,105,107,97,107,97,116,101])).
fact('ex:p153', 'ex:hasFather', 'ex:p50').
fact('ex:p154', 'rdf:type', 'ex:Man').
fact('ex:p154', 'ex:age', 6).
fact('ex:p154', 'ex:givenName', lit([66,97,114,111])).
fact('ex:p154', 'ex:hasMother', 'ex:p51').
fact('ex:p155', 'rdf:type', 'ex:Woman').
fact('ex:p155', 'ex:age', 18).
fact('ex:p155', 'ex:givenName', lit([82,105,100,101])).
fact('ex:p155', 'ex:hasMother', 'ex:p51').
fact('ex:p156', 'rdf:type', 'ex:Man').
fact('ex:p156', 'ex:age', 7).
fact('ex:p156', 'ex:givenName', lit([74,105,110,97,109,111,114,111])).
fact('ex:p156', 'ex:hasMother', 'ex:p51').
fact('ex:p157', 'rdf:type', 'ex:Woman').
fact('ex:p157', 'ex:age', 15).
fact('ex:p157', 'ex:givenName', lit([82,111,110,97])).
fact('ex:p157', 'ex:hasFather', 'ex:p52').
fact('ex:p158', 'rdf:type', 'ex:Man').
fact('ex:p158', 'ex:age', 9).
fact('ex:p158', 'ex:givenName', lit([86,105,108,111])).
fact('ex:p158', 'ex:hasFather', 'ex:p52').
fact('ex:p159', 'rdf:type', 'ex:Woman').
fact('ex:p159', 'ex:age', 17).
fact('ex:p159', 'ex:givenName', lit([68,101,97,110,114,105])).
fact('ex:p159', 'ex:hasFather', 'ex:p52').
fact('ex:p160', 'rdf:type', 'ex:Man').
fact('ex:p160', 'ex:age', 11).
fact('ex:p160', 'ex:givenName', lit([86,105,115,117,115,117,98,97])).
fact('ex:p160', 'ex:hasMother', 'ex:p53').
fact('ex:p161', 'rdf:type', 'ex:Woman').
fact('ex:p161', 'ex:age', 14).
fact('ex:p161', 'ex:givenName', lit([75,97,101,108,100,101])).
fact('ex:p161', 'ex:hasMother', 'ex:p53').
fact('ex:p162', 'rdf:type', 'ex:Man').
fact('ex:p162', 'ex:age', 14).
fact('ex:p162', 'ex:givenName', lit([66,97,97,110,116,111])).
fact('ex:p162', 'ex:hasMother', 'ex:p53').
fact('ex:p163', 'rdf:type', 'ex:Woman').
fact('ex:p163', 'ex:age', 7).
fact('ex:p163', 'ex:givenName', lit([82,111,108,111,110,97])).
fact('ex:p163', 'ex:hasFather', 'ex:p54').
fact('ex:p164', 'rdf:type', 'ex:Man').
fact('ex:p164', 'ex:age', 10).
fact('ex:p164', 'ex:givenName', lit([68,101,101,108,110,97,116,101])).
fact('ex:p164', 'ex:hasFather', 'ex:p54').
fact('ex:p165', 'rdf:type', 'ex:Woman').
fact('ex:p165', 'ex:age', 15).
fact('ex:p165', 'ex:givenName', lit([65,110,110,97,106,105,106,105])).
fact('ex:p165', 'ex:hasFather', 'ex:p54').
fact('ex:p166', 'rdf:type', 'ex:Man').
fact('ex:p166', 'ex:age', 15).
fact('ex:p166', 'ex:givenName', lit([83,117,98,97,110,97,98,97])).
fact('ex:p166', 'ex:hasMother', 'ex:p55').
fact('ex:p167', 'rdf:type', 'ex:Woman').
fact('ex:p167', 'ex:age', 9).
fact('ex:p167', 'ex:givenName', lit([65,110,110,97,109,111,100,101])).
fact('ex:p167', 'ex:hasMother', 'ex:p55').
fact('ex:p168', 'rdf:type', 'ex:Man').
fact('ex:p168', 'ex:age', 18).
fact('ex:p168', 'ex:givenName', lit([83,117,114,105,97,110,118,105])).
fact('ex:p168', 'ex:hasMother', 'ex:p55').
fact('ex:p169', 'rdf:type', 'ex:Woman').
fact('ex:p169', 'ex:age', 17).
fact('ex:p169', 'ex:givenName', lit([66,97,109,111])).
fact('ex:p169', 'ex:hasFather', 'ex:p56').
fact('ex:p170', 'rdf:type', 'ex:Man').
fact('ex:p170', 'ex:age', 19).
fact('ex:p170', 'ex:givenName', lit([76,111,109,111,106,105])).
fact('ex:p170', 'ex:hasFather', 'ex:p56').
fact('ex:p171', 'rdf:type', 'ex:Woman').
fact('ex:p171', 'ex:age', 19).
fact('ex:p171', 'ex:givenName', lit([74,105,109,111,101,108])).
fact('ex:p171', 'ex:hasFather', 'ex:p56').
fact('ex:p172', 'rdf:type', 'ex:Man').
fact('ex:p172', 'ex:age', 5).
fact('ex:p172', 'ex:givenName', lit([82,105,97,110,34,120])).
fact('ex:p172', 'ex:hasMother', 'ex:p57').
fact('ex:p173', 'rdf:type', 'ex:Woman').
fact('ex:p173', 'ex:age', 9).
fact('ex:p173', 'ex:givenName', lit([76,121,116,101,100,101,115,117])).
fact('ex:p173', 'ex:hasMother', 'ex:p57').
fact('ex:p174', 'rdf:type', 'ex:Man').
fact('ex:p174', 'ex:age', 19).
fact('ex:p174', 'ex:givenName', lit([84,111,118,105,107,97,118,105])).
fact('ex:p174', 'ex:hasMother', 'ex:p57').
fact('ex:p175', 'rdf:type', 'ex:Woman').
fact('ex:p175', 'ex:age', 11).
fact('ex:p175', 'ex:givenName', lit([76,111,100,101])).
fact('ex:p175', 'ex:hasFather', 'ex:p58').
fact('ex:p176', 'rdf:type', 'ex:Man').
fact('ex:p176', 'ex:age', 7).
fact('ex:p176', 'ex:givenName', lit([86,105,116,111,97,110,108,111,34,120])).
fact('ex:p176', 'ex:hasFather', 'ex:p58').
fact('ex:p177', 'rdf:type', 'ex:Woman').
fact('ex:p177', 'ex:age', 6).
fact('ex:p177', 'ex:givenName', lit([82,105,116,111])).
fact('ex:p177', 'ex:hasFather', 'ex:p58').
fact('ex:p178', 'rdf:type', 'ex:Man').
fact('ex:p178', 'ex:age', 7).
fact('ex:p178', 'ex:givenName', lit([82,111,114,111,110,97,98,97])).
fact('ex:p178', 'ex:hasMother', 'ex:p59').
fact('ex:p179', 'rdf:type', 'ex:Woman').
fact('ex:p179', 'ex:age', 9).
fact('ex:p179', 'ex:givenName', lit([83,117,100,101])).
fact('ex:p179', 'ex:hasMother', 'ex:p59').
fact('ex:p180', 'rdf:type', 'ex:Man').
fact('ex:p180', 'ex:age', 14).
fact('ex:p180', 'ex:givenName', lit([76,111,116,111,108,121])).
fact('ex:p180', 'ex:hasMother', 'ex:p59').
fact('ex:p181', 'rdf:type', 'ex:Woman').
fact('ex:p181', 'ex:age', 7).
fact('ex:p181', 'ex:givenName', lit([82,111,116,101,108,121,118,105])).
fact('ex:p181', 'ex:hasFather', 'ex:p60').
fact('ex:p182', 'rdf:type', 'ex:Man').
fact('ex:p182', 'ex:age', 8).
fact('ex:p182', 'ex:givenName', lit([82,105,107,97,116,111,118,105])).
fact('ex:p182', 'ex:hasFather', 'ex:p60').
fact('ex:p183', 'rdf:type', 'ex:Woman').
fact('ex:p183', 'ex:age', 6).
fact('ex:p183', 'ex:givenName', lit([83,117,98,97])).
fact('ex:p183', 'ex:hasFather', 'ex:p60').
fact('ex:p184', 'rdf:type', 'ex:Man').
fact('ex:p184', 'ex:age', 5).
fact('ex:p184', 'ex:givenName', lit([69,108,116,101,116,111])).
fact('ex:p184', 'ex:hasMother', 'ex:p61').
fact('ex:p185', 'rdf:type', 'ex:Woman').
fact('ex:p185', 'ex:age', 11).
fact('ex:p185', 'ex:givenName', lit([77,111,101,108,114,111])).
fact('ex:p185', 'ex:hasMother', 'ex:p61').
fact('ex:p186', 'rdf:type', 'ex:Man').
fact('ex:p186', 'ex:age', 19).
fact('ex:p186', 'ex:givenName', lit([69,108,114,111,110,97,115,117])).
fact('ex:p186', 'ex:hasMother', 'ex:p61').
fact('ex:p187', 'rdf:type', 'ex:Woman').
fact('ex:p187', 'ex:age', 12).
fact('ex:p187', 'ex:givenName', lit([82,111,97,110,114,111,100,101])).
fact('ex:p187', 'ex:hasFather', 'ex:p62').
fact('ex:p188', 'rdf:type', 'ex:Man').
fact('ex:p188', 'ex:age', 5).
fact('ex:p188', 'ex:givenName', lit([84,101,108,121,108,111])).
fact('ex:p188', 'ex:hasFather', 'ex:p62').
fact('ex:p189', 'rdf:type', 'ex:Woman').
fact('ex:p189', 'ex:age', 5).
fact('ex:p189', 'ex:givenName', lit([75,97,114,111,101,108,116,111])).
fact('ex:p189', 'ex:hasFather', 'ex:p62').
fact('ex:p190', 'rdf:type', 'ex:Man').
fact('ex:p190', 'ex:age', 10).
fact('ex:p190', 'ex:givenName', lit([76,121,116,111])).
fact('ex:p190', 'ex:hasMother', 'ex:p63').
fact('ex:p191', 'rdf:type', 'ex:Woman').
fact('ex:p191', 'ex:age', 10).
fact('ex:p191', 'ex:givenName', lit([68,101,116,101,108,121,116,101])).
fact('ex:p191', 'ex:hasMother', 'ex:p63').
fact('ex:p192', 'rdf:type', 'ex:Man').
fact('ex:p192', 'ex:age', 17).
fact('ex:p192', 'ex:givenName', lit([68,101,116,111,108,111])).
fact('ex:p192', 'ex:hasMother', 'ex:p63').
fact('ex:p193', 'rdf:type', 'ex:Woman').
fact('ex:p193', 'ex:age', 17).
fact('ex:p193', 'ex:givenName', lit([65,110,114,105,108,111])).
fact('ex:p193', 'ex:hasFather', 'ex:p64').
fact('ex:p194', 'rdf:type', 'ex:Man').
fact('ex:p194', 'ex:age', 7).
fact('ex:p194', 'ex:givenName', lit([65,110,106,105,98,97])).
fact('ex:p194', 'ex:hasFather', 'ex:p64').
fact('ex:p195', 'rdf:type', 'ex:Woman').
fact('ex:p195', 'ex:age', 6).
fact('ex:p195', 'ex:givenName', lit([82,105,106,105,98,97])).
fact('ex:p195', 'ex:hasFather', 'ex:p64').
fact('ex:p196', 'rdf:type', 'ex:Man').
fact('ex:p196', 'ex:age', 5).
fact('ex:p196', 'ex:givenName', lit([76,121,108,121,116,101,118,105])).
fact('ex:p196', 'ex:hasMother', 'ex:p65').
fact('ex:p197', 'rdf:type', 'ex:Woman').
fact('ex:p197', 'ex:age', 18).
fact('ex:p197', 'ex:givenName', lit([69,108,110,97,115,117])).
fact('ex:p197', 'ex:hasMother', 'ex:p65').
fact('ex:p198', 'rdf:type', 'ex:Man').
fact('ex:p198', 'ex:age', 9).
fact('ex:p198', 'ex:givenName', lit([65,110,116,111,101,108,109,111])).
fact('ex:p198', 'ex:hasMother', 'ex:p65').
fact('ex:p199', 'rdf:type', 'ex:Woman').
fact('ex:p199', 'ex:age', 12).
fact('ex:p199', 'ex:givenName', lit([65,110,118,105,100,101,109,111])).
fact('ex:p199', 'ex:hasFather', 'ex:p66').
fact('ex:p200', 'rdf:type', 'ex:Man').
fact('ex:p200', 'ex:age', 7).
fact('ex:p200', 'ex:givenName', lit([86,105,115,117,101,108])).
fact('ex:p200', 'ex:hasFather', 'ex:p66').
fact('ex:org0', 'rdf:type', 'ex:Organisation').
fact('ex:org0', 'ex:locatedIn', 'ex:city0').
fact('ex:city0', 'ex:locatedIn', 'ex:region0').
fact('ex:region0', 'ex:locatedIn', 'ex:country').
fact('ex:org1', 'rdf:type', 'ex:Organisation').
fact('ex:org1', 'ex:locatedIn', 'ex:city1').
fact('ex:city1', 'ex:locatedIn', 'ex:region1').
fact('ex:region1', 'ex:locatedIn', 'ex:country').
fact('ex:org2', 'rdf:type', 'ex:Organisation').
fact('ex:org2', 'ex:locatedIn', 'ex:city2').
fact('ex:city2', 'ex:locatedIn', 'ex:region0').
fact('ex:region0', 'ex:locatedIn', 'ex:country').
fact('ex:org3', 'rdf:type', 'ex:Organisation').
fact('ex:org3', 'ex:locatedIn', 'ex:city3').
fact('ex:city3', 'ex:locatedIn', 'ex:region1').
fact('ex:region1', 'ex:locatedIn', 'ex:country').
fact('ex:org4', 'rdf:type', 'ex:Organisation').
fact('ex:org4', 'ex:locatedIn', 'ex:city0').
fact('ex:city0', 'ex:locatedIn', 'ex:region0').
fact('ex:region0', 'ex:locatedIn', 'ex:country').
fact('ex:org5', 'rdf:type', 'ex:Organisation').
fact('ex:org5', 'ex:locatedIn', 'ex:city1').
fact('ex:city1', 'ex:locatedIn', 'ex:region1').
fact('ex:region1', 'ex:locatedIn', 'ex:country').
fact('ex:org6', 'rdf:type', 'ex:Organisation').
fact('ex:org6', 'ex:locatedIn', 'ex:city2').
fact('ex:city2', 'ex:locatedIn', 'ex:region0').
fact('ex:region0', 'ex:locatedIn', 'ex:country').
fact('ex:org7', 'rdf:type', 'ex:Organisation').
fact('ex:org7', 'ex:locatedIn', 'ex:city3').
fact('ex:city3', 'ex:locatedIn', 'ex:region1').
fact('ex:region1', 'ex:locatedIn', 'ex:country').
fact('ex:org8', 'rdf:type', 'ex:Organisation').
fact('ex:org8', 'ex:locatedIn', 'ex:city0').
fact('ex:city0', 'ex:locatedIn', 'ex:region0').
fact('ex:region0', 'ex:locatedIn', 'ex:country').
fact('ex:org9', 'rdf:type', 'ex:Organisation').
fact('ex:org9', 'ex:locatedIn', 'ex:city1').
fact('ex:city1', 'ex:locatedIn', 'ex:region1').
fact('ex:region1', 'ex:locatedIn', 'ex:country').
fact('ex:org10', 'rdf:type', 'ex:Organisation').
fact('ex:org10', 'ex:locatedIn', 'ex:city2').
fact('ex:city2', 'ex:locatedIn', 'ex:region0').
fact('ex:region0', 'ex:locatedIn', 'ex:country').
fact('ex:org11', 'rdf:type', 'ex:Organisation').
fact('ex:org11', 'ex:locatedIn', 'ex:city3').
fact('ex:city3', 'ex:locatedIn', 'ex:region1').
fact('ex:region1', 'ex:locatedIn', 'ex:country').
