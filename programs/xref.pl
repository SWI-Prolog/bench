/*  xref: cross-reference a set of Prolog source files.

    Benchmark for the SWI-Prolog benchmark suite.  Copyright (c) 2026,
    SWI-Prolog Solutions b.v.  BSD-2-Clause license.

    The program cross-references the clauses of about 30 SWI-Prolog
    library files, embedded below as src(File, Term) facts.  It processes
    directives (module/2, use_module/1,2, dynamic/1, meta_predicate/1,
    ...), translates DCG rules, walks clause bodies through control
    structures and meta-predicates, and collects the defined and called
    predicates per file in AVL trees.  Next, it resolves the calls of
    each file against its local definitions, the exports of the other
    files and a table of built-in predicates, and finds the local
    predicates that cannot be reached from the exports.  The result is
    checked using a checksum over the counts.

    The code is written in the style of SWI-Prolog's library(prolog_xref):
    many small predicates that dispatch on the type and functor of their
    arguments using type tests and cuts.  Only ISO builtins are used.
*/

top :-
    xref_all(Sum),
    expected(Sum0),
    (   Sum =:= Sum0
    ->  true
    ;   throw(error(checksum(xref, Sum), _))
    ).

%   top/0 checks the answer of the benchmark.

verify :- top.

xref_all(Sum) :-
    source_files(Files),
    xref_files(Files, Results),
    export_table(Results, t, Exports),
    resolve_all(Results, Exports, 0, Sum).

source_files(Files) :-
    findall(F, src(F, _), Fs0),
    sort(Fs0, Files).

xref_files([], []).
xref_files([F|Fs], [R|Rs]) :-
    xref_file(F, R),
    xref_files(Fs, Rs).

		 /*******************************
		 *            STATE		*
		 *******************************/

%   The per-file state is a term
%
%     xs(File, Module, Context, Defined, Called, Decls, Meta,
%        Exports, Imports, Counts)
%
%   Defined, Called, Decls and Meta are AVL trees keyed by Name/Arity.
%   Called maps a callee to the list of its callers, Decls maps a
%   predicate to its declarations.  Counts is a term counts(...)

empty_state(File, xs(File, user, '<directive>', t, t, t, t, [], [],
                     counts(0,0,0,0,0,0))).

state_module(xs(_,M,_,_,_,_,_,_,_,_), M).
set_module(M, xs(F,_,C,D,Cl,De,Me,E,I,N), xs(F,M,C,D,Cl,De,Me,E,I,N)).
set_context(C, xs(F,M,_,D,Cl,De,Me,E,I,N), xs(F,M,C,D,Cl,De,Me,E,I,N)).

add_defined(PI, xs(F,M,C,D0,Cl,De,Me,E,I,N), xs(F,M,C,D,Cl,De,Me,E,I,N)) :-
    (   avl_get(D0, PI, Count0)
    ->  Count is Count0+1,
        avl_put(D0, PI, Count, D)
    ;   avl_put(D0, PI, 1, D)
    ).

add_called(PI, xs(F,M,C,D,Cl0,De,Me,E,I,N), xs(F,M,C,D,Cl,De,Me,E,I,N)) :-
    (   avl_get(Cl0, PI, Callers0)
    ->  (   memberchk_eq(C, Callers0)
        ->  Cl = Cl0
        ;   avl_put(Cl0, PI, [C|Callers0], Cl)
        )
    ;   avl_put(Cl0, PI, [C], Cl)
    ).

add_decl(PI, Decl, xs(F,M,C,D,Cl,De0,Me,E,I,N), xs(F,M,C,D,Cl,De,Me,E,I,N)) :-
    (   avl_get(De0, PI, Decls0)
    ->  avl_put(De0, PI, [Decl|Decls0], De)
    ;   avl_put(De0, PI, [Decl], De)
    ).

add_meta(PI, Head, xs(F,M,C,D,Cl,De,Me0,E,I,N), xs(F,M,C,D,Cl,De,Me,E,I,N)) :-
    avl_put(Me0, PI, Head, Me).

local_meta(PI, xs(_,_,_,_,_,_,Me,_,_,_), Head) :-
    avl_get(Me, PI, Head).

set_exports(E, xs(F,M,C,D,Cl,De,Me,_,I,N), xs(F,M,C,D,Cl,De,Me,E,I,N)).
add_import(Imp, xs(F,M,C,D,Cl,De,Me,E,I,N), xs(F,M,C,D,Cl,De,Me,E,[Imp|I],N)).

count(Which, xs(F,M,C,D,Cl,De,Me,E,I,N0), xs(F,M,C,D,Cl,De,Me,E,I,N)) :-
    count_index(Which, Arg),
    N0 =.. [counts|Args0],
    inc_nth(Arg, Args0, Args),
    N =.. [counts|Args].

count_index(clause,    1).
count_index(directive, 2).
count_index(dcg,       3).
count_index(var_call,  4).
count_index(meta_call, 5).
count_index(error,     6).

inc_nth(1, [X0|T], [X|T]) :-
    !,
    X is X0+1.
inc_nth(N, [H|T0], [H|T]) :-
    N1 is N-1,
    inc_nth(N1, T0, T).

memberchk_eq(X, [Y|Ys]) :-
    (   X == Y
    ->  true
    ;   memberchk_eq(X, Ys)
    ).

		 /*******************************
		 *            FILES		*
		 *******************************/

xref_file(File, Result) :-
    findall(T, src(File, T), Terms),
    empty_state(File, S0),
    process_terms(Terms, S0, S),
    Result = S.

process_terms([], S, S).
process_terms([T|Ts], S0, S) :-
    process_term(T, S0, S1),
    process_terms(Ts, S1, S).

process_term(Var, S0, S) :-
    var(Var),
    !,
    count(error, S0, S).
process_term((:- Directive), S0, S) :-
    !,
    count(directive, S0, S1),
    set_context('<directive>', S1, S2),
    process_directive(Directive, S2, S).
process_term((?- Directive), S0, S) :-
    !,
    process_term((:- Directive), S0, S).
process_term((Head --> Body), S0, S) :-
    !,
    count(dcg, S0, S1),
    dcg_translate_rule((Head --> Body), Clause),
    process_term(Clause, S1, S).
process_term((Head :- Body), S0, S) :-
    !,
    process_clause(Head, Body, S0, S).
process_term(Term, S0, S) :-
    ssu_rule(Term, Head, Body),
    !,
    (   nonvar(Head),
        Head = (Head1, Guard)
    ->  process_clause(Head1, (Guard, Body), S0, S)
    ;   process_clause(Head, Body, S0, S)
    ).
process_term(Head, S0, S) :-
    process_clause(Head, true, S0, S).

process_clause(Head, _, S0, S) :-
    var(Head),
    !,
    count(error, S0, S).
process_clause(_:Head, Body, S0, S) :-
    !,
    process_clause(Head, Body, S0, S).
process_clause(Head, Body, S0, S) :-
    callable_term(Head),
    !,
    head_pi(PI, Head),
    count(clause, S0, S1),
    add_defined(PI, S1, S2),
    set_context(PI, S2, S3),
    walk_body(Body, S3, S).
process_clause(_, _, S0, S) :-
    count(error, S0, S).

%   Terms whose functor is not an ISO operator.  These are not
%   written using operator syntax, such that the program can be read
%   by Prolog systems that do not define these operators.

ssu_rule(Term, Head, Body) :-
    functor(Term, =>, 2),
    arg(1, Term, Head),
    arg(2, Term, Body).

soft_cut(Term, If, Then) :-
    functor(Term, *->, 2),
    arg(1, Term, If),
    arg(2, Term, Then).

bar(Term, A, B) :-
    functor(Term, '|', 2),
    arg(1, Term, A),
    arg(2, Term, B).

as_options(Term, PIs) :-
    functor(Term, as, 2),
    arg(1, Term, PIs).

callable_term(X) :-
    atom(X),
    !.
callable_term(X) :-
    compound(X).

		 /*******************************
		 *          DIRECTIVES		*
		 *******************************/

process_directive(Var, S0, S) :-
    var(Var),
    !,
    count(error, S0, S).
process_directive((A,B), S0, S) :-
    !,
    process_directive(A, S0, S1),
    process_directive(B, S1, S).
process_directive(module(M, Exports), S0, S) :-
    !,
    set_module(M, S0, S1),
    export_pis(Exports, PIs),
    set_exports(PIs, S1, S).
process_directive(use_module(Spec), S0, S) :-
    !,
    add_import(use(Spec, all), S0, S).
process_directive(use_module(Spec, Imports), S0, S) :-
    !,
    add_import(use(Spec, Imports), S0, S).
process_directive(autoload(Spec), S0, S) :-
    !,
    add_import(use(Spec, all), S0, S).
process_directive(autoload(Spec, Imports), S0, S) :-
    !,
    add_import(use(Spec, Imports), S0, S).
process_directive(reexport(Spec), S0, S) :-
    !,
    add_import(use(Spec, all), S0, S).
process_directive(reexport(Spec, Imports), S0, S) :-
    !,
    add_import(use(Spec, Imports), S0, S).
process_directive(ensure_loaded(Spec), S0, S) :-
    !,
    add_import(use(Spec, all), S0, S).
process_directive(Decl, S0, S) :-
    Decl =.. [Name, Arg],
    directive_kind(Name, Kind),
    !,
    process_directive_kind(Kind, Arg, S0, S).
process_directive(op(_,_,_), S, S) :- !.
process_directive(set_prolog_flag(_,_), S, S) :- !.
process_directive(license(_), S, S) :- !.
process_directive(Init, S0, S) :-
    functor(Init, initialization, 2),
    !,
    arg(1, Init, Goal),
    walk_body(Goal, S0, S).
process_directive(if(Cond), S0, S) :-
    !,
    walk_body(Cond, S0, S).
process_directive(elif(Cond), S0, S) :-
    !,
    walk_body(Cond, S0, S).
process_directive(else, S, S) :- !.
process_directive(endif, S, S) :- !.
process_directive(Goal, S0, S) :-
    walk_body(Goal, S0, S).

%   directive_kind(?Name, ?Kind)
%
%   Directives Name(Arg).  These are matched using =../2 because many
%   of them are prefix operators in some Prolog systems.

directive_kind(dynamic,            decl(dynamic)).
directive_kind(multifile,          decl(multifile)).
directive_kind(discontiguous,      decl(discontiguous)).
directive_kind(public,             decl(public)).
directive_kind(thread_local,       decl(thread_local)).
directive_kind(module_transparent, decl(transparent)).
directive_kind(table,              decl(table)).
directive_kind(meta_predicate,     meta).
directive_kind(initialization,     goal).

process_directive_kind(decl(Name), PIs, S0, S) :-
    process_decls(PIs, Name, S0, S).
process_directive_kind(meta, Heads, S0, S) :-
    process_meta_heads(Heads, S0, S).
process_directive_kind(goal, Goal, S0, S) :-
    walk_body(Goal, S0, S).

process_decls(Var, _, S0, S) :-
    var(Var),
    !,
    count(error, S0, S).
process_decls([], _, S, S) :- !.
process_decls([H|T], Name, S0, S) :-
    !,
    process_decls(H, Name, S0, S1),
    process_decls(T, Name, S1, S).
process_decls((A,B), Name, S0, S) :-
    !,
    process_decls(A, Name, S0, S1),
    process_decls(B, Name, S1, S).
process_decls(As, Name, S0, S) :-
    as_options(As, PIs),
    !,
    process_decls(PIs, Name, S0, S).
process_decls(_:PI, Name, S0, S) :-
    !,
    process_decls(PI, Name, S0, S).
process_decls(Spec, Name, S0, S) :-
    decl_pi(Spec, PI),
    !,
    add_decl(PI, Name, S0, S).
process_decls(_, _, S0, S) :-
    count(error, S0, S).

decl_pi(Name/Arity, Name/Arity) :-
    atom(Name),
    integer(Arity),
    !.
decl_pi(Name//DCGArity, Name/Arity) :-
    atom(Name),
    integer(DCGArity),
    !,
    Arity is DCGArity+2.
decl_pi(Head, PI) :-			% tabling mode heads
    callable_term(Head),
    head_pi(PI, Head).

process_meta_heads(Var, S0, S) :-
    var(Var),
    !,
    count(error, S0, S).
process_meta_heads((A,B), S0, S) :-
    !,
    process_meta_heads(A, S0, S1),
    process_meta_heads(B, S1, S).
process_meta_heads([H|T], S0, S) :-
    !,
    process_meta_heads(H, S0, S1),
    process_meta_heads(T, S1, S).
process_meta_heads([], S, S) :- !.
process_meta_heads(_:Head, S0, S) :-
    !,
    process_meta_heads(Head, S0, S).
process_meta_heads(Head, S0, S) :-
    callable_term(Head),
    !,
    head_pi(PI, Head),
    add_meta(PI, Head, S0, S).
process_meta_heads(_, S0, S) :-
    count(error, S0, S).

export_pis([], []).
export_pis([H|T0], PIs) :-
    (   decl_pi(H, PI),
        H \= op(_,_,_)
    ->  PIs = [PI|PIs1]
    ;   PIs = PIs1
    ),
    export_pis(T0, PIs1).

		 /*******************************
		 *            BODIES		*
		 *******************************/

%   walk_body(+Goal, +S0, -S)
%
%   Walk a clause body.

walk_body(Goal, S0, S) :-
    var(Goal),
    !,
    count(var_call, S0, S).
walk_body(Goal, S0, S) :-
    control(Goal, Subs),
    !,
    process_goals(Subs, S0, S).
walk_body(_:Goal, S0, S) :-
    !,
    walk_body(Goal, S0, S).
walk_body(Goal, S0, S) :-
    callable_term(Goal),
    !,
    head_pi(PI, Goal),
    add_called(PI, S0, S1),
    (   meta_goal(Goal, PI, S1, Head)
    ->  count(meta_call, S1, S2),
        functor(Goal, _, Arity),
        process_meta_args(1, Arity, Goal, Head, S2, S)
    ;   S = S1
    ).
walk_body(_, S0, S) :-
    count(error, S0, S).

process_goals([], S, S).
process_goals([G|Gs], S0, S) :-
    walk_body(G, S0, S1),
    process_goals(Gs, S1, S).

control((A,B), [A,B]).
control((A;B), [A,B]).
control((A->B), [A,B]).
control(\+(A), [A]).
control(G, [A,B]) :-
    soft_cut(G, A, B).
control(true, []).
control(fail, []).
control(false, []).
control(!, []).

meta_goal(_Goal, PI, S, Head) :-
    local_meta(PI, S, Head),
    !.
meta_goal(Goal, _, _, Head) :-
    functor(Goal, Name, Arity),
    functor(Head, Name, Arity),
    meta_decl(Head),
    !.

process_meta_args(I, N, Goal, Head, S0, S) :-
    (   I > N
    ->  S = S0
    ;   arg(I, Goal, A),
        arg(I, Head, Spec),
        process_meta_arg(Spec, A, S0, S1),
        I1 is I+1,
        process_meta_args(I1, N, Goal, Head, S1, S)
    ).

%   process_meta_arg(+Spec, +Arg, +S0, -S)

process_meta_arg(Spec, A, S0, S) :-
    integer(Spec),
    !,
    (   var(A)
    ->  count(var_call, S0, S)
    ;   add_args(A, Spec, Goal)
    ->  walk_body(Goal, S0, S)
    ;   count(error, S0, S)
    ).
process_meta_arg(^, A, S0, S) :-
    !,
    strip_existential(A, Goal),
    walk_body(Goal, S0, S).
process_meta_arg(//, A, S0, S) :-
    !,
    (   var(A)
    ->  count(var_call, S0, S)
    ;   dcg_body(A, S0x, Sx, Goal),
        S0x = s0, Sx = s,
        walk_body(Goal, S0, S)
    ).
process_meta_arg(:, A, S0, S) :-			% assert & friends
    nonvar(A),
    !,
    clause_body(A, Body),
    walk_body(Body, S0, S).
process_meta_arg(_, _, S, S).

clause_body((_ :- Body), Body) :- !.
clause_body(_, true).

strip_existential(G, G) :-
    var(G),
    !.
strip_existential(_^G0, G) :-
    !,
    strip_existential(G0, G).
strip_existential(G, G).

%   add_args(+Closure, +N, -Goal)
%
%   Add N fresh arguments to Closure.

add_args(M:G0, N, M:G) :-
    !,
    nonvar(G0),
    add_args(G0, N, G).
add_args(G0, N, G) :-
    callable_term(G0),
    G0 =.. [Name|Args0],
    fresh_args(N, Extra),
    append_args(Args0, Extra, Args),
    G =.. [Name|Args].

fresh_args(0, []) :- !.
fresh_args(N, [_|T]) :-
    N1 is N-1,
    fresh_args(N1, T).

append_args([], L, L).
append_args([H|T], L, [H|R]) :-
    append_args(T, L, R).

%   head_pi(?PI, ?Head)

head_pi(PI, Head) :-
    var(PI),
    var(Head),
    !,
    throw(error(instantiation_error, _)).
head_pi(Name/Arity, Head) :-
    nonvar(Head),
    !,
    functor(Head, Name, Arity).
head_pi(Name/Arity, Head) :-
    functor(Head, Name, Arity).

		 /*******************************
		 *              DCG		*
		 *******************************/

dcg_translate_rule((LP --> List0), (H :- B)) :-
    nonvar(LP),
    LP = (NT, PB),
    !,
    dcg_extend(NT, S0, S, H),
    dcg_body(List0, S0, S1, B0),
    dcg_terminals(PB, S, S1, B1),
    B = (B0, B1).
dcg_translate_rule((NT --> Body), (H :- B)) :-
    dcg_extend(NT, S0, S, H),
    dcg_body(Body, S0, S, B).

dcg_body(Var, S0, S, phrase(Var, S0, S)) :-
    var(Var),
    !.
dcg_body((A,B), S0, S, (GA,GB)) :-
    !,
    dcg_body(A, S0, S1, GA),
    dcg_body(B, S1, S, GB).
dcg_body((A;B), S0, S, (GA;GB)) :-
    !,
    dcg_body(A, S0, S, GA),
    dcg_body(B, S0, S, GB).
dcg_body(Bar, S0, S, (GA;GB)) :-
    bar(Bar, A, B),
    !,
    dcg_body(A, S0, S, GA),
    dcg_body(B, S0, S, GB).
dcg_body((A->B), S0, S, (GA->GB)) :-
    !,
    dcg_body(A, S0, S1, GA),
    dcg_body(B, S1, S, GB).
dcg_body(\+(A), S0, S, (\+ GA, S0 = S)) :-
    !,
    dcg_body(A, S0, _, GA).
dcg_body({}(G), S0, S, (G, S0 = S)) :- !.
dcg_body(!, S0, S, (!, S0 = S)) :- !.
dcg_body([], S0, S, S0 = S) :- !.
dcg_body(List, S0, S, G) :-
    is_list_term(List),
    !,
    dcg_terminals(List, S0, S, G).
dcg_body(call(G0), S0, S, call(G0, S0, S)) :- !.
dcg_body(M:NT, S0, S, M:G) :-
    !,
    dcg_body(NT, S0, S, G).
dcg_body(NT, S0, S, G) :-
    callable_term(NT),
    !,
    dcg_extend(NT, S0, S, G).
dcg_body(_, S0, S, S0 = S).

dcg_terminals(List, S0, S, S0 = L) :-
    terminals_tail(List, L, S).

terminals_tail([], S, S).
terminals_tail([H|T], [H|L], S) :-
    terminals_tail(T, L, S).

dcg_extend(M:NT, S0, S, M:G) :-
    !,
    dcg_extend(NT, S0, S, G).
dcg_extend(NT, S0, S, G) :-
    NT =.. [Name|Args0],
    append_args(Args0, [S0, S], Args),
    G =.. [Name|Args].

is_list_term(L) :-
    nonvar(L),
    L = [_|T],
    is_list_tail(T).

is_list_tail(T) :-
    T == [],
    !.
is_list_tail(T) :-
    nonvar(T),
    T = [_|T1],
    is_list_tail(T1).

		 /*******************************
		 *           RESOLVING		*
		 *******************************/

%   export_table(+Results, +T0, -T)
%
%   Map Module:Name/Arity to File for all exported predicates.  Also
%   maps the file name to the module.

export_table([], T, T).
export_table([xs(File,M,_,_,_,_,_,Exports,_,_)|Rs], T0, T) :-
    avl_put(T0, file(File), M, T1),
    add_exports(Exports, M, File, T1, T2),
    export_table(Rs, T2, T).

add_exports([], _, _, T, T).
add_exports([PI|PIs], M, File, T0, T) :-
    avl_put(T0, export(PI), M, T1),
    add_exports(PIs, M, File, T1, T).

%   resolve_all(+Results, +Exports, +Sum0, -Sum)

resolve_all([], _, Sum, Sum).
resolve_all([R|Rs], Exports, Sum0, Sum) :-
    resolve_file(R, Exports, Stats),
    stats_sum(Stats, Sum0, Sum1),
    resolve_all(Rs, Exports, Sum1, Sum).

stats_sum(Stats, Sum0, Sum) :-
    Stats =.. [_|Values],
    values_sum(Values, Sum0, Sum).

values_sum([], Sum, Sum).
values_sum([V|Vs], Sum0, Sum) :-
    Sum1 is (Sum0*31 + V) mod 1000000007,
    values_sum(Vs, Sum1, Sum).

resolve_file(xs(_File,_M,_,Defined,Called,Decls,Meta,Exports,Imports,Counts),
             ExportTable, Stats) :-
    avl_to_list(Called, CalledList),
    classify_calls(CalledList, Defined, Decls, Imports, ExportTable,
                   c(0,0,0,0,0), Classes),
    unused(Defined, Called, Decls, Exports, Unused),
    length_of(Unused, NUnused),
    avl_size(Defined, NDefined),
    avl_size(Meta, NMeta),
    length_of(Exports, NExports),
    Counts = counts(NC, ND, NDCG, NV, NM, NE),
    Classes = c(Local, Imported, Builtin, Declared, Undefined),
    Stats = s(NC, ND, NDCG, NV, NM, NE, Local, Imported, Builtin, Declared,
              Undefined, NUnused, NDefined, NMeta, NExports).

classify_calls([], _, _, _, _, C, C).
classify_calls([PI-_Callers|T], Defined, Decls, Imports, ExportTable, C0, C) :-
    classify_call(PI, Defined, Decls, Imports, ExportTable, Class),
    inc_class(Class, C0, C1),
    classify_calls(T, Defined, Decls, Imports, ExportTable, C1, C).

classify_call(PI, Defined, _, _, _, local) :-
    avl_get(Defined, PI, _),
    !.
classify_call(PI, _, Decls, _, _, declared) :-
    avl_get(Decls, PI, _),
    !.
classify_call(PI, _, _, Imports, ExportTable, imported) :-
    is_imported(Imports, PI, ExportTable),
    !.
classify_call(Name/Arity, _, _, _, _, builtin) :-
    builtin(Name, Arity),
    !.
classify_call(PI, _, _, _, ExportTable, imported) :-	% autoloaded
    avl_get(ExportTable, export(PI), _),
    !.
classify_call(_, _, _, _, _, undefined).

is_imported([use(Spec, Imports)|T], PI, ExportTable) :-
    (   import_matches(Imports, Spec, PI, ExportTable)
    ->  true
    ;   is_imported(T, PI, ExportTable)
    ).

import_matches(all, Spec, PI, ExportTable) :-
    !,
    spec_file(Spec, File),
    avl_get(ExportTable, file(File), M),
    avl_get(ExportTable, export(PI), M).
import_matches(List, _, PI, _) :-
    import_list_member(List, PI).

import_list_member([H|T], PI) :-
    (   decl_pi(H, PI0),
        PI0 == PI
    ->  true
    ;   as_options(H, PI0), PI0 == PI
    ->  true
    ;   import_list_member(T, PI)
    ).

spec_file(Spec, _) :-
    var(Spec),
    !,
    fail.
spec_file(library(Path), File) :-
    !,
    path_base(Path, File).
spec_file(Path, File) :-
    path_base(Path, File).

path_base(_/Base, Base) :-
    atom(Base),
    !.
path_base(Base, Base) :-
    atom(Base).

inc_class(local,     c(A0,B,C,D,E), c(A,B,C,D,E)) :- A is A0+1.
inc_class(imported,  c(A,B0,C,D,E), c(A,B,C,D,E)) :- B is B0+1.
inc_class(builtin,   c(A,B,C0,D,E), c(A,B,C,D,E)) :- C is C0+1.
inc_class(declared,  c(A,B,C,D0,E), c(A,B,C,D,E)) :- D is D0+1.
inc_class(undefined, c(A,B,C,D,E0), c(A,B,C,D,E)) :- E is E0+1.

%   unused(+Defined, +Called, +Decls, +Exports, -Unused)
%
%   Find the local predicates that cannot be reached from the exports,
%   the declared predicates and the directives.

unused(Defined, Called, Decls, Exports, Unused) :-
    callers_graph(Called, t, Graph),
    avl_keys(Decls, DeclPIs),
    roots(Graph, Roots0),
    append_args(Exports, DeclPIs, Roots1),
    append_args(Roots0, Roots1, Roots),
    reach(Roots, Graph, t, Reached),
    avl_keys(Defined, DefPIs),
    not_reached(DefPIs, Reached, Unused).

%   callers_graph(+Called, +G0, -G)
%
%   Invert Called (callee -> callers) into caller -> callees.

callers_graph(Called, G0, G) :-
    avl_to_list(Called, Pairs),
    invert_pairs(Pairs, G0, G).

invert_pairs([], G, G).
invert_pairs([Callee-Callers|T], G0, G) :-
    add_edges(Callers, Callee, G0, G1),
    invert_pairs(T, G1, G).

add_edges([], _, G, G).
add_edges([Caller|T], Callee, G0, G) :-
    (   avl_get(G0, Caller, Callees)
    ->  avl_put(G0, Caller, [Callee|Callees], G1)
    ;   avl_put(G0, Caller, [Callee], G1)
    ),
    add_edges(T, Callee, G1, G).

roots(Graph, Roots) :-
    (   avl_get(Graph, '<directive>', Roots)
    ->  true
    ;   Roots = []
    ).

reach([], _, R, R).
reach([PI|PIs], Graph, R0, R) :-
    (   avl_get(R0, PI, _)
    ->  reach(PIs, Graph, R0, R)
    ;   avl_put(R0, PI, true, R1),
        (   avl_get(Graph, PI, Callees)
        ->  append_args(Callees, PIs, Agenda)
        ;   Agenda = PIs
        ),
        reach(Agenda, Graph, R1, R)
    ).

not_reached([], _, []).
not_reached([PI|PIs], Reached, Unused) :-
    (   avl_get(Reached, PI, _)
    ->  Unused = Unused1
    ;   Unused = [PI|Unused1]
    ),
    not_reached(PIs, Reached, Unused1).

length_of(List, Len) :-
    length_of(List, 0, Len).

length_of([], N, N).
length_of([_|T], N0, N) :-
    N1 is N0+1,
    length_of(T, N1, N).

		 /*******************************
		 *           AVL TREES		*
		 *******************************/

%   AVL trees: t or t(Key, Value, Balance, Left, Right), where
%   Balance is one of <, = or >, indicating the deeper subtree.

avl_get(t(K, V, _, L, R), Key, Val) :-
    compare(Order, Key, K),
    avl_get(Order, Key, Val, V, L, R).

avl_get(=, _, Val, Val, _, _).
avl_get(<, Key, Val, _, Tree, _) :-
    avl_get(Tree, Key, Val).
avl_get(>, Key, Val, _, _, Tree) :-
    avl_get(Tree, Key, Val).

avl_put(T0, Key, Val, T) :-
    avl_insert(T0, Key, Val, T, _).

%   avl_insert(+T0, +Key, +Val, -T, -Grew)
%
%   Balance is one of <, = or >: the right subtree is deeper, both
%   are equally deep or the left subtree is deeper.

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

avl_keys(T, Keys) :-
    avl_keys(T, Keys, []).

avl_keys(t, L, L).
avl_keys(t(K,_,_,L,R), List, Tail) :-
    avl_keys(L, List, [K|M]),
    avl_keys(R, M, Tail).

avl_size(t, 0).
avl_size(t(_,_,_,L,R), N) :-
    avl_size(L, NL),
    avl_size(R, NR),
    N is NL+NR+1.

		 /*******************************
		 *        META PREDICATES	*
		 *******************************/

meta_decl(call(0)).
meta_decl(call(1,?)).
meta_decl(call(2,?,?)).
meta_decl(call(3,?,?,?)).
meta_decl(call(4,?,?,?,?)).
meta_decl(call(5,?,?,?,?,?)).
meta_decl(call(6,?,?,?,?,?,?)).
meta_decl(once(0)).
meta_decl(ignore(0)).
meta_decl(not(0)).
meta_decl(forall(0,0)).
meta_decl(findall(?,0,-)).
meta_decl(findall(?,0,-,?)).
meta_decl(bagof(?,^,-)).
meta_decl(setof(?,^,-)).
meta_decl(aggregate_all(?,0,-)).
meta_decl(aggregate_all(?,?,0,-)).
meta_decl(aggregate(?,^,-)).
meta_decl(catch(0,?,0)).
meta_decl(catch_with_backtrace(0,?,0)).
meta_decl(setup_call_cleanup(0,0,0)).
meta_decl(call_cleanup(0,0)).
meta_decl(with_output_to(?,0)).
meta_decl(time(0)).
meta_decl(maplist(1,?)).
meta_decl(maplist(2,?,?)).
meta_decl(maplist(3,?,?,?)).
meta_decl(maplist(4,?,?,?,?)).
meta_decl(maplist(5,?,?,?,?,?)).
meta_decl(foldl(3,?,+,-)).
meta_decl(foldl(4,?,?,+,-)).
meta_decl(foldl(5,?,?,?,+,-)).
meta_decl(include(1,+,-)).
meta_decl(exclude(1,+,-)).
meta_decl(partition(1,+,-,-)).
meta_decl(partition(2,+,-,-,-)).
meta_decl(convlist(2,+,-)).
meta_decl(max_member(2,-,+)).
meta_decl(min_member(2,-,+)).
meta_decl(predsort(3,+,-)).
meta_decl(phrase(//,?)).
meta_decl(phrase(//,?,?)).
meta_decl(call_dcg(//,?,?)).
meta_decl(assert(:)).
meta_decl(asserta(:)).
meta_decl(assertz(:)).
meta_decl(retract(:)).
meta_decl(retractall(:)).
meta_decl(thread_create(0,?,?)).
meta_decl(call_with_depth_limit(0,+,-)).
meta_decl(call_with_inference_limit(0,+,-)).
meta_decl(call_residue_vars(0,-)).
meta_decl(freeze(?,0)).
meta_decl(when(+,0)).
meta_decl(tabled_call(0)).
meta_decl(with_mutex(+,0)).
meta_decl(prolog_listen(+,1)).

expected(328445150).

% Source clauses of SWI-Prolog libraries: [lists,apply,aggregate,assoc,ordsets,pairs,option,error,debug,occurs,dcg/basics,readutil,prolog_xref,prolog_codewalk,listing,prolog_source,sort,ugraphs,rbtrees,yall,apply_macros,csv,url,date,main,optparse,prolog_stack,edinburgh,dialect/sicstus4,settings]

src(lists, :-(module(lists, [((member) / 2), ((memberchk) / 2), ((append) / 2), ((append) / 3), ((prefix) / 2), ((select) / 3), ((selectchk) / 3), ((select) / 4), ((selectchk) / 4), ((nextto) / 3), ((delete) / 3), ((nth0) / 3), ((nth1) / 3), ((nth0) / 4), ((nth1) / 4), ((last) / 2), ((proper_length) / 2), ((same_length) / 2), ((reverse) / 2), ((permutation) / 2), ((flatten) / 2), ((clumped) / 2), ((subseq) / 3), ((max_member) / 2), ((min_member) / 2), ((max_member) / 3), ((min_member) / 3), ((sum_list) / 2), ((max_list) / 2), ((min_list) / 2), ((numlist) / 3), ((is_set) / 1), ((list_to_set) / 2), ((intersection) / 3), ((union) / 3), ((subset) / 2), ((subtract) / 3)]))).
src(lists, :-(autoload(library(error), [((must_be) / 2), ((instantiation_error) / 1)]))).
src(lists, :-(autoload(library(pairs), [((pairs_keys) / 2)]))).
src(lists, :-(meta_predicate((max_member(2, (-), (+)), min_member(2, (-), (+)))))).
src(lists, :-(set_prolog_flag(generate_debug_info, false))).
src(lists, (member(A, B) :- ((var(A) -> member_var(B, A)) ; ('$member'(A, B, C, D), member_(D, A, C))))).
src(lists, member_(_, A, A)).
src(lists, (member_(A, B, _) :- ((A = [_|_]), member(B, A)))).
src(lists, =>((member_var(A, B), (A = [C|D])), member_var_(D, B, C))).
src(lists, =>(member_var([], _), fail)).
src(lists, =>((member_var(A, B), var(A)), ((A = [C|D]), member_var_(D, B, C)))).
src(lists, =>(member_var(A, B), '$member'(B, A, _, _))).
src(lists, =>((member_var_(A, B, C), (A = [D|E])), ((B = C) ; member_var_(E, B, D)))).
src(lists, =>(member_var_([], A, B), (A = B))).
src(lists, =>((member_var_(A, B, C), var(A)), ((B = C) ; ((A = [D|E]), member_var_(E, B, D))))).
src(lists, =>(member_var_(A, B, C), ((B = C) ; '$member'(B, A, _, _)))).
src(lists, append([], A, A)).
src(lists, (append([A|B], C, [A|D]) :- append(B, C, D))).
src(lists, (append(A, B) :- (must_be(list, A), append_(A, B)))).
src(lists, append_([], [])).
src(lists, (append_([A|B], C) :- (append(A, D, C), append_(B, D)))).
src(lists, prefix([], _)).
src(lists, (prefix([A|B], [A|C]) :- prefix(B, C))).
src(lists, (select(A, [B|C], D) :- select3_(C, B, A, D))).
src(lists, select3_(A, B, B, A)).
src(lists, (select3_([A|B], C, D, [C|E]) :- select3_(B, A, D, E))).
src(lists, (selectchk(A, B, C) :- (select(A, B, D), ((!), (C = D))))).
src(lists, (select(A, B, C, D) :- select4_(B, A, C, D))).
src(lists, select4_([A|B], A, C, [C|B])).
src(lists, (select4_([A|B], C, D, [A|E]) :- select4_(B, C, D, E))).
src(lists, (selectchk(A, B, C, D) :- (select(A, B, C, D), (!)))).
src(lists, nextto(A, B, [A, B|_])).
src(lists, (nextto(A, B, [_|C]) :- nextto(A, B, C))).
src(lists, delete([], _, [])).
src(lists, (delete([A|B], C, D) :- ((\+((A \= C)) -> delete(B, C, D)) ; ((D = [A|E]), delete(B, C, E))))).
src(lists, (nth0(A, B, C) :- ((integer(A) -> ('$seek_list'(A, B, D, E), nth0_det(D, E, C))) ; ((var(A) -> ((B = [F|G]), nth_gen(G, C, F, 0, A))) ; must_be(integer, A))))).
src(lists, (nth0_det(0, [A|_], A) :- (!))).
src(lists, (nth0_det(A, [_|B], C) :- ((D is (A - 1)), ((D >= 0), nth0_det(D, B, C))))).
src(lists, nth_gen(_, A, A, B, B)).
src(lists, (nth_gen([A|B], C, _, D, E) :- ((F is (D + 1)), nth_gen(B, C, A, F, E)))).
src(lists, (nth1(A, B, C) :- ((integer(A) -> ((D is (A - 1)), ('$seek_list'(D, B, E, F), nth0_det(E, F, C)))) ; ((var(A) -> ((B = [G|H]), nth_gen(H, C, G, 1, A))) ; must_be(integer, A))))).
src(lists, (nth0(A, B, C, D) :- (var(A), ((!), generate_nth(0, A, B, C, D))))).
src(lists, (nth0(A, B, C, D) :- (must_be(nonneg, A), find_nth0(A, B, C, D)))).
src(lists, (nth1(A, B, C, D) :- (var(A), ((!), generate_nth(1, A, B, C, D))))).
src(lists, (nth1(A, B, C, D) :- (must_be(positive_integer, A), (succ(E, A), find_nth0(E, B, C, D))))).
src(lists, generate_nth(A, A, [B|C], B, C)).
src(lists, (generate_nth(A, B, [C|D], E, [C|F]) :- ((G is (A + 1)), generate_nth(G, B, D, E, F)))).
src(lists, (find_nth0(0, [A|B], A, B) :- (!))).
src(lists, (find_nth0(A, [B|C], D, [B|E]) :- ((F is (A - 1)), find_nth0(F, C, D, E)))).
src(lists, (last([A|B], C) :- last_(B, A, C))).
src(lists, last_([], A, A)).
src(lists, (last_([A|B], _, C) :- last_(B, A, C))).
src(lists, (proper_length(A, B) :- ('$skip_list'(C, A, D), ((D == []), (B = C))))).
src(lists, same_length([], [])).
src(lists, (same_length([_|A], [_|B]) :- same_length(A, B))).
src(lists, (reverse(A, B) :- reverse(A, B, [], B))).
src(lists, reverse([], [], A, A)).
src(lists, (reverse([A|B], [_|C], D, E) :- reverse(B, C, [A|D], E))).
src(lists, (permutation(A, B) :- ('$skip_list'(C, A, D), ('$skip_list'(E, B, F), (((((D == []), (F == [])) -> (C == E)) ; (((var(D), (F == [])) -> length(A, E)) ; ((((D == []), var(F)) -> length(B, C)) ; (((var(D), var(F)) -> (length(A, G), length(B, G))) ; (must_be(list, A), must_be(list, B)))))), perm(A, B)))))).
src(lists, perm([], [])).
src(lists, (perm(A, [B|C]) :- (select(B, A, D), perm(D, C)))).
src(lists, (flatten(A, B) :- (flatten(A, [], C), ((!), (B = C))))).
src(lists, (flatten(A, B, [A|B]) :- (var(A), (!)))).
src(lists, (flatten([], A, A) :- (!))).
src(lists, (flatten([A|B], C, D) :- ((!), (flatten(A, E, D), flatten(B, C, E))))).
src(lists, flatten(A, B, [A|B])).
src(lists, (clumped(A, B) :- clump(A, B))).
src(lists, clump([], [])).
src(lists, (clump([A|B], [(A - C)|D]) :- (ccount(B, A, E, 1, C), clump(E, D)))).
src(lists, (ccount([A|B], C, D, E, F) :- ((C == A), ((!), ((G is (E + 1)), ccount(B, C, D, G, F)))))).
src(lists, ccount(A, _, A, B, B)).
src(lists, =>((subseq(A, B, C), is_list(A)), subseq_(A, B, C))).
src(lists, =>((subseq(A, B, C), (is_list(B), is_list(C))), subseq_(A, B, C))).
src(lists, =>(subseq(A, B, C), (must_be(list_or_partial_list, A), (must_be(list_or_partial_list, B), (must_be(list_or_partial_list, C), instantiation_error(A)))))).
src(lists, subseq_([], [], [])).
src(lists, (subseq_([A|B], C, [A|D]) :- subseq_(B, C, D))).
src(lists, (subseq_([A|B], [A|C], D) :- subseq_(B, C, D))).
src(lists, =>(max_member(A, [B|C]), max_member_(C, B, A))).
src(lists, =>(max_member(_, []), fail)).
src(lists, =>(max_member_([], A, B), (B = A))).
src(lists, =>(max_member_([A|B], C, D), (((A @=< C) -> max_member_(B, C, D)) ; max_member_(B, A, D)))).
src(lists, =>(min_member(A, [B|C]), min_member_(C, B, A))).
src(lists, =>(min_member(_, []), fail)).
src(lists, =>(min_member_([], A, B), (B = A))).
src(lists, =>(min_member_([A|B], C, D), (((A @>= C) -> min_member_(B, C, D)) ; min_member_(B, A, D)))).
src(lists, =>(max_member(A, B, [C|D]), max_member_(D, A, C, B))).
src(lists, =>(max_member(_, _, []), fail)).
src(lists, =>(max_member_([], _, A, B), (B = A))).
src(lists, =>(max_member_([A|B], C, D, E), ((call(C, A, D) -> max_member_(B, C, D, E)) ; max_member_(B, C, A, E)))).
src(lists, =>(min_member(A, B, [C|D]), min_member_(D, A, C, B))).
src(lists, =>(min_member(_, _, []), fail)).
src(lists, =>(min_member_([], _, A, B), (B = A))).
src(lists, =>(min_member_([A|B], C, D, E), ((call(C, D, A) -> min_member_(B, C, D, E)) ; min_member_(B, C, A, E)))).
src(lists, (sum_list(A, B) :- sum_list(A, 0, B))).
src(lists, =>(sum_list([], A, B), (B = A))).
src(lists, =>(sum_list([A|B], C, D), ((E is (C + A)), sum_list(B, E, D)))).
src(lists, =>(max_list([A|B], C), max_list(B, A, C))).
src(lists, =>(max_list([], _), fail)).
src(lists, =>(max_list([], A, B), (B = A))).
src(lists, =>(max_list([A|B], C, D), ((E is max(A, C)), max_list(B, E, D)))).
src(lists, =>(min_list([A|B], C), min_list(B, A, C))).
src(lists, =>(min_list([], _), fail)).
src(lists, =>(min_list([], A, B), (B = A))).
src(lists, =>(min_list([A|B], C, D), ((E is min(A, C)), min_list(B, E, D)))).
src(lists, (numlist(A, B, C) :- (must_be(integer, A), (must_be(integer, B), ((A =< B), numlist_(A, B, C)))))).
src(lists, (numlist_(A, A, B) :- ((!), (B = [A])))).
src(lists, (numlist_(A, B, [A|C]) :- ((D is (A + 1)), numlist_(D, B, C)))).
src(lists, (is_set(A) :- ('$skip_list'(B, A, C), ((C == []), (sort(A, D), length(D, B)))))).
src(lists, (list_to_set(A, B) :- (must_be(list, A), (number_list(A, 1, C), (sort(1, (@=<), C, D), (remove_dup_keys(D, E), (sort(2, (@=<), E, F), pairs_keys(F, B)))))))).
src(lists, number_list([], _, [])).
src(lists, (number_list([A|B], C, [(A - C)|D]) :- ((E is (C + 1)), number_list(B, E, D)))).
src(lists, remove_dup_keys([], [])).
src(lists, (remove_dup_keys([A|B], [A|C]) :- ((A = (D - _)), (remove_same_key(B, D, E), remove_dup_keys(E, C))))).
src(lists, (remove_same_key([(A - _)|B], C, D) :- ((A == C), ((!), remove_same_key(B, C, D))))).
src(lists, remove_same_key(A, _, A)).
src(lists, =>(intersection([], _, A), (A = []))).
src(lists, =>(intersection([A|B], C, D), ((memberchk(A, C) -> ((D = [A|E]), intersection(B, C, E))) ; intersection(B, C, D)))).
src(lists, =>(union([], A, B), (B = A))).
src(lists, =>(union([A|B], C, D), ((memberchk(A, C) -> union(B, C, D)) ; ((D = [A|E]), union(B, C, E))))).
src(lists, =>(subset([], _), true)).
src(lists, =>(subset([A|B], C), (memberchk(A, C), subset(B, C)))).
src(lists, =>(subtract([], _, A), (A = []))).
src(lists, =>(subtract([A|B], C, D), ((memberchk(A, C) -> subtract(B, C, D)) ; ((D = [A|E]), subtract(B, C, E))))).
src(apply, :-(module(apply, [((include) / 3), ((exclude) / 3), ((partition) / 4), ((partition) / 5), ((maplist) / 2), ((maplist) / 3), ((maplist) / 4), ((maplist) / 5), ((convlist) / 3), ((foldl) / 4), ((foldl) / 5), ((foldl) / 6), ((foldl) / 7), ((scanl) / 4), ((scanl) / 5), ((scanl) / 6), ((scanl) / 7)]))).
src(apply, :-(autoload(library(error), [((must_be) / 2)]))).
src(apply, :-(set_prolog_flag(generate_debug_info, false))).
src(apply, :-(meta_predicate((include(1, (+), (-)), (exclude(1, (+), (-)), (partition(1, (+), (-), (-)), (partition(2, (+), (-), (-), (-)), (maplist(1, (?)), (maplist(2, (?), (?)), (maplist(3, (?), (?), (?)), (maplist(4, (?), (?), (?), (?)), (convlist(2, (+), (-)), (foldl(3, (+), (+), (-)), (foldl(4, (+), (+), (+), (-)), (foldl(5, (+), (+), (+), (+), (-)), (foldl(6, (+), (+), (+), (+), (+), (-)), (scanl(3, (+), (+), (-)), (scanl(4, (+), (+), (+), (-)), (scanl(5, (+), (+), (+), (+), (-)), scanl(6, (+), (+), (+), (+), (+), (-))))))))))))))))))))).
src(apply, include(_, [], [])).
src(apply, (include(A, [B|C], D) :- (((call(A, B) -> (D = [B|E])) ; (D = E)), include(A, C, E)))).
src(apply, exclude(_, [], [])).
src(apply, (exclude(A, [B|C], D) :- (((call(A, B) -> (D = E)) ; (D = [B|E])), exclude(A, C, E)))).
src(apply, partition(_, [], [], [])).
src(apply, (partition(A, [B|C], D, E) :- ((call(A, B) -> ((D = [B|F]), partition(A, C, F, E))) ; ((E = [B|G]), partition(A, C, D, G))))).
src(apply, partition(_, [], [], [], [])).
src(apply, (partition(A, [B|C], D, E, F) :- (call(A, B, G), partition_(G, B, A, C, D, E, F)))).
src(apply, (partition_((<), A, B, C, D, E, F) :- ((!), ((D = [A|G]), partition(B, C, G, E, F))))).
src(apply, (partition_((=), A, B, C, D, E, F) :- ((!), ((E = [A|G]), partition(B, C, D, G, F))))).
src(apply, (partition_((>), A, B, C, D, E, F) :- ((!), ((F = [A|G]), partition(B, C, D, E, G))))).
src(apply, (partition_(A, _, _, _, _, _, _) :- must_be(oneof([(<), (=), (>)]), A))).
src(apply, maplist(_, [])).
src(apply, (maplist(A, [B|C]) :- (call(A, B), maplist(A, C)))).
src(apply, maplist(_, [], [])).
src(apply, (maplist(A, [B|C], [D|E]) :- (call(A, B, D), maplist(A, C, E)))).
src(apply, maplist(_, [], [], [])).
src(apply, (maplist(A, [B|C], [D|E], [F|G]) :- (call(A, B, D, F), maplist(A, C, E, G)))).
src(apply, maplist(_, [], [], [], [])).
src(apply, (maplist(A, [B|C], [D|E], [F|G], [H|I]) :- (call(A, B, D, F, H), maplist(A, C, E, G, I)))).
src(apply, convlist(_, [], [])).
src(apply, (convlist(A, [B|C], D) :- ((call(A, B, E) -> ((D = [E|F]), convlist(A, C, F))) ; convlist(A, C, D)))).
src(apply, foldl(_, [], A, A)).
src(apply, (foldl(A, [B|C], D, E) :- (call(A, B, D, F), foldl(A, C, F, E)))).
src(apply, foldl(_, [], [], A, A)).
src(apply, (foldl(A, [B|C], [D|E], F, G) :- (call(A, B, D, F, H), foldl(A, C, E, H, G)))).
src(apply, foldl(_, [], [], [], A, A)).
src(apply, (foldl(A, [B|C], [D|E], [F|G], H, I) :- (call(A, B, D, F, H, J), foldl(A, C, E, G, J, I)))).
src(apply, foldl(_, [], [], [], [], A, A)).
src(apply, (foldl(A, [B|C], [D|E], [F|G], [H|I], J, K) :- (call(A, B, D, F, H, J, L), foldl(A, C, E, G, I, L, K)))).
src(apply, scanl(_, [], A, [A])).
src(apply, (scanl(A, [B|C], D, [D|E]) :- (call(A, B, D, F), scanl(A, C, F, E)))).
src(apply, scanl(_, [], [], A, [A])).
src(apply, (scanl(A, [B|C], [D|E], F, [F|G]) :- (call(A, B, D, F, H), scanl(A, C, E, H, G)))).
src(apply, scanl(_, [], [], [], A, [A])).
src(apply, (scanl(A, [B|C], [D|E], [F|G], H, [H|I]) :- (call(A, B, D, F, H, J), scanl(A, C, E, G, J, I)))).
src(apply, scanl(_, [], [], [], [], A, [A])).
src(apply, (scanl(A, [B|C], [D|E], [F|G], [H|I], J, [J|K]) :- (call(A, B, D, F, H, J, L), scanl(A, C, E, G, I, L, K)))).
src(apply, :-(multifile(:(sandbox, ((safe_meta_predicate) / 1))))).
src(apply, safe_api((A / B), :(sandbox, safe_meta_predicate(:(apply, (A / B)))))).
src(apply, (term_expansion(safe_api, A) :- (module_property(apply, exports(B)), maplist(safe_api, B, A)))).
src(apply, safe_api).
src(aggregate, :-(module(aggregate, [((aggregate) / 3), ((aggregate) / 4), ((aggregate_all) / 3), ((aggregate_all) / 4), ((foldall) / 4), ((foreach) / 2), ((free_variables) / 4)]))).
src(aggregate, :-(autoload(library(apply), [((maplist) / 4), ((maplist) / 5)]))).
src(aggregate, :-(autoload(library(error), [((instantiation_error) / 1), ((type_error) / 2), ((domain_error) / 2)]))).
src(aggregate, :-(autoload(library(lists), [((append) / 3), ((member) / 2), ((sum_list) / 2), ((max_list) / 2), ((min_list) / 2)]))).
src(aggregate, :-(autoload(library(ordsets), [((ord_intersection) / 3)]))).
src(aggregate, :-(autoload(library(pairs), [((pairs_values) / 2)]))).
src(aggregate, :-(autoload(library(prolog_code), [((mkconj) / 3)]))).
src(aggregate, :-(set_prolog_flag(generate_debug_info, false))).
src(aggregate, :-(meta_predicate((aggregate((?), (^), (-)), (aggregate((?), (?), (^), (-)), (aggregate_all((?), 0, (-)), (aggregate_all((?), (?), 0, (-)), (foldall(2, 0, (+), (-)), foreach(0, 0))))))))).
src(aggregate, (aggregate(A, B, C) :- (template_to_pattern(bag, A, D, B, E, F), (bagof(D, E, G), aggregate_list(F, G, C))))).
src(aggregate, (aggregate(A, B, C, D) :- (template_to_pattern(bag, A, E, C, F, G), (setof((B - E), F, H), (pairs_values(H, I), aggregate_list(G, I, D)))))).
src(aggregate, :-('$set_predicate_attribute'(aggregate_all(_, _, _), shift_barrier, true))).
src(aggregate, :-('$set_predicate_attribute'(aggregate_all(_, _, _, _), shift_barrier, true))).
src(aggregate, :-('$set_predicate_attribute'(aggregate(_, _, _), shift_barrier, true))).
src(aggregate, :-('$set_predicate_attribute'(aggregate(_, _, _, _), shift_barrier, true))).
src(aggregate, :-('$set_predicate_attribute'(foldall(_, _, _, _), shift_barrier, true))).
src(aggregate, (aggregate_all(A, _, _) :- (var(A), ((!), instantiation_error(A))))).
src(aggregate, (aggregate_all(count, A, B) :- ((!), aggregate_all(sum(1), A, B)))).
src(aggregate, (aggregate_all(sum(A), B, C) :- ((!), ((D = state(0)), ((call(B), (arg(1, D, E), ((F is (E + A)), (nb_setarg(1, D, F), (fail))))) ; arg(1, D, C)))))).
src(aggregate, (aggregate_all(max(A), B, C) :- ((!), ((D = state(A)), ((call(B), (arg(1, D, E), ((F is max(E, A)), (nb_setarg(1, D, F), (fail))))) ; (arg(1, D, C), nonvar(C))))))).
src(aggregate, (aggregate_all(min(A), B, C) :- ((!), ((D = state(A)), ((call(B), (arg(1, D, E), ((F is min(E, A)), (nb_setarg(1, D, F), (fail))))) ; (arg(1, D, C), nonvar(C))))))).
src(aggregate, (aggregate_all(max(A, B), C, max(D, E)) :- ((!), ((F = state(false, _, _)), ((call(C), ((((F = state(true, G, _)) -> ((A > G), (nb_setarg(2, F, A), nb_setarg(3, F, B)))) ; ((number(A) -> (nb_setarg(1, F, true), (nb_setarg(2, F, A), nb_setarg(3, F, B)))) ; type_error(number, A))), (fail))) ; (F = state(true, D, E))))))).
src(aggregate, (aggregate_all(min(A, B), C, min(D, E)) :- ((!), ((F = state(false, _, _)), ((call(C), ((((F = state(true, G, _)) -> ((A < G), (nb_setarg(2, F, A), nb_setarg(3, F, B)))) ; ((number(A) -> (nb_setarg(1, F, true), (nb_setarg(2, F, A), nb_setarg(3, F, B)))) ; type_error(number, A))), (fail))) ; (F = state(true, D, E))))))).
src(aggregate, (aggregate_all(A, B, C) :- (template_to_pattern(all, A, D, B, E, F), (findall(D, E, G), aggregate_list(F, G, C))))).
src(aggregate, (aggregate_all(A, B, C, D) :- (template_to_pattern(all, A, E, C, F, G), (findall((B - E), F, H), (sort(H, I), (pairs_values(I, J), aggregate_list(G, J, D))))))).
src(aggregate, (template_to_pattern(A, B, C, D, E, F) :- (template_to_pattern(B, C, G, H, F), (existential_vars(D, I, J, H), (clean_body((I, G), K), (((A == (bag)) -> add_existential_vars(J, K, E)) ; (E = K))))))).
src(aggregate, (existential_vars(A, A) --> ({var(A)}, (!)))).
src(aggregate, (existential_vars((A ^ B), C) --> ((!), ([A], existential_vars(B, C))))).
src(aggregate, (existential_vars(:(A, B), :(A, C)) --> ((!), existential_vars(B, C)))).
src(aggregate, (existential_vars(A, A) --> [])).
src(aggregate, add_existential_vars([], A, A)).
src(aggregate, (add_existential_vars([A|B], C, (A ^ D)) :- add_existential_vars(B, C, D))).
src(aggregate, =>(clean_body((A, B), C), (clean_body(A, D), (clean_body(B, E), mkconj(D, E, C))))).
src(aggregate, =>(clean_body(A, B), (B = A))).
src(aggregate, (template_to_pattern(A, B, C, D, E) :- (templ_to_pattern(A, B, C, D, E), (!)))).
src(aggregate, (template_to_pattern(A, B, C, D, term(E, F, G)) :- (compound(A), ((!), ((A =.. [F|H]), (templates_to_patterns(H, I, C, D, G), (needs_one(G, E), (B =.. [F|I])))))))).
src(aggregate, (template_to_pattern(A, _, _, _, _) :- invalid_template(A))).
src(aggregate, (templ_to_pattern(sum(A), A, true, [], sum) :- (var(A), (!)))).
src(aggregate, (templ_to_pattern(sum(A), B, (B is A), [A], sum) :- (!))).
src(aggregate, (templ_to_pattern(count, 1, true, [], count) :- (!))).
src(aggregate, (templ_to_pattern(min(A), A, true, [], min) :- (var(A), (!)))).
src(aggregate, (templ_to_pattern(min(A), B, (B is A), [A], min) :- (!))).
src(aggregate, (templ_to_pattern(min(A, B), (C - B), (C is A), [A], min_witness) :- (!))).
src(aggregate, (templ_to_pattern(max(A), B, (B is A), [A], max) :- (!))).
src(aggregate, (templ_to_pattern(max(A, B), (C - B), (C is A), [A], max_witness) :- (!))).
src(aggregate, (templ_to_pattern(set(A), A, true, [], set) :- (!))).
src(aggregate, (templ_to_pattern(bag(A), A, true, [], bag) :- (!))).
src(aggregate, templates_to_patterns([], [], true, [], [])).
src(aggregate, (templates_to_patterns([A], [B], C, D, [E]) :- ((!), sub_template_to_pattern(A, B, C, D, E)))).
src(aggregate, (templates_to_patterns([A|B], [C|D], (E, F), G, [H|I]) :- (sub_template_to_pattern(A, C, E, J, H), (append(J, K, G), templates_to_patterns(B, D, F, K, I))))).
src(aggregate, (sub_template_to_pattern(A, B, C, D, E) :- (templ_to_pattern(A, B, C, D, E), (!)))).
src(aggregate, (sub_template_to_pattern(A, _, _, _, _) :- invalid_template(A))).
src(aggregate, (invalid_template(A) :- (callable(A), ((!), domain_error(aggregate_template, A))))).
src(aggregate, (invalid_template(A) :- type_error(aggregate_template, A))).
src(aggregate, (needs_one(A, 1) :- (member(B, A), (needs_one(B), (!))))).
src(aggregate, needs_one(_, 0)).
src(aggregate, needs_one(min)).
src(aggregate, needs_one(min_witness)).
src(aggregate, needs_one(max)).
src(aggregate, needs_one(max_witness)).
src(aggregate, (aggregate_list(bag, A, B) :- ((!), (B = A)))).
src(aggregate, (aggregate_list(set, A, B) :- ((!), sort(A, B)))).
src(aggregate, (aggregate_list(sum, A, B) :- sum_list(A, B))).
src(aggregate, (aggregate_list(count, A, B) :- length(A, B))).
src(aggregate, (aggregate_list(max, A, B) :- max_list(A, B))).
src(aggregate, (aggregate_list(max_witness, A, max(B, C)) :- max_pair(A, B, C))).
src(aggregate, (aggregate_list(min, A, B) :- min_list(A, B))).
src(aggregate, (aggregate_list(min_witness, A, min(B, C)) :- min_pair(A, B, C))).
src(aggregate, (aggregate_list(term(0, A, B), C, D) :- ((!), (maplist(state0, B, E, F), ((G =.. [A|E]), (aggregate_term_list(C, B, G, H), finish_result(B, F, H, D))))))).
src(aggregate, (aggregate_list(term(1, A, B), [C|D], E) :- ((C =.. [A|F]), (maplist(state1, B, F, G, H), ((I =.. [A|G]), (aggregate_term_list(D, B, I, J), finish_result(B, H, J, E))))))).
src(aggregate, aggregate_term_list([], _, A, A)).
src(aggregate, (aggregate_term_list([A|B], C, D, E) :- (step_term(C, A, D, F), aggregate_term_list(B, C, F, E)))).
src(aggregate, (min_pair([(A - B)|C], D, E) :- min_pair(C, A, B, D, E))).
src(aggregate, min_pair([], A, B, A, B)).
src(aggregate, (min_pair([(A - B)|C], D, E, F, G) :- (((A < D) -> min_pair(C, A, B, F, G)) ; min_pair(C, D, E, F, G)))).
src(aggregate, (max_pair([(A - B)|C], D, E) :- max_pair(C, A, B, D, E))).
src(aggregate, max_pair([], A, B, A, B)).
src(aggregate, (max_pair([(A - B)|C], D, E, F, G) :- (((A > D) -> max_pair(C, A, B, F, G)) ; max_pair(C, D, E, F, G)))).
src(aggregate, step(bag, A, [A|B], B)).
src(aggregate, step(set, A, [A|B], B)).
src(aggregate, (step(count, _, A, B) :- succ(A, B))).
src(aggregate, (step(sum, A, B, C) :- (C is (B + A)))).
src(aggregate, (step(max, A, B, C) :- (C is max(B, A)))).
src(aggregate, (step(min, A, B, C) :- (C is min(B, A)))).
src(aggregate, (step(max_witness, (A - B), (C - D), (E - F)) :- (((A > C) -> ((E = A), (F = B))) ; ((E = C), (F = D))))).
src(aggregate, (step(min_witness, (A - B), (C - D), (E - F)) :- (((A < C) -> ((E = A), (F = B))) ; ((E = C), (F = D))))).
src(aggregate, (step(term(A), B, C, D) :- step_term(A, B, C, D))).
src(aggregate, (step_term(A, B, C, D) :- (functor(B, E, F), (functor(D, E, F), step_list(A, 1, B, C, D))))).
src(aggregate, step_list([], _, _, _, _)).
src(aggregate, (step_list([A|B], C, D, E, F) :- (arg(C, D, G), (arg(C, E, H), (arg(C, F, I), (step(A, G, H, I), (succ(C, J), step_list(B, J, D, E, F)))))))).
src(aggregate, (finish_result(A, B, C, D) :- (functor(C, E, F), (functor(D, E, F), finish_result(A, B, 1, C, D))))).
src(aggregate, finish_result([], _, _, _, _)).
src(aggregate, (finish_result([A|B], [C|D], E, F, G) :- (arg(E, F, H), (arg(E, G, I), (finish_result1(A, C, H, I), (succ(E, J), finish_result(B, D, J, F, G))))))).
src(aggregate, (finish_result1(bag, A, [], B) :- ((!), (B = A)))).
src(aggregate, (finish_result1(set, A, [], B) :- ((!), sort(A, B)))).
src(aggregate, (finish_result1(max_witness, _, (A - B), C) :- ((!), (C = max(A, B))))).
src(aggregate, (finish_result1(min_witness, _, (A - B), C) :- ((!), (C = min(A, B))))).
src(aggregate, finish_result1(_, _, A, A)).
src(aggregate, state0(bag, A, A)).
src(aggregate, state0(set, A, A)).
src(aggregate, state0(count, 0, _)).
src(aggregate, state0(sum, 0, _)).
src(aggregate, (state1(bag, A, B, [A|B]) :- (!))).
src(aggregate, (state1(set, A, B, [A|B]) :- (!))).
src(aggregate, state1(_, A, A, _)).
src(aggregate, (foldall(A, B, C, D) :- ((E = state(C)), ((call(B), (arg(1, E, F), (call(A, F, G), (nb_setarg(1, E, G), (fail))))) ; arg(1, E, D))))).
src(aggregate, (foreach(A, B) :- (term_variables(A, C), (sort(C, D), (term_variables(B, E), (sort(E, F), (ord_intersection(D, F, G), ((H =.. [v|G]), (findall(H, A, I), prove_list(I, H, B)))))))))).
src(aggregate, prove_list([], _, _)).
src(aggregate, (prove_list([A|B], C, D) :- ((C = A), (call(D), ('$unbind_template'(C), prove_list(B, C, D)))))).
src(aggregate, (free_variables(A, B, C, [A|C]) :- (var(A), (term_is_free_of(B, A), (list_is_free_of(C, A), (!)))))).
src(aggregate, (free_variables(A, _, B, B) :- (var(A), (!)))).
src(aggregate, (free_variables(A, B, C, D) :- (explicit_binding(A, B, E, F), ((!), free_variables(E, F, C, D))))).
src(aggregate, (free_variables(A, B, C, D) :- (functor(A, _, E), free_variables(E, A, B, C, D)))).
src(aggregate, (free_variables(0, _, _, A, A) :- (!))).
src(aggregate, (free_variables(A, B, C, D, E) :- (arg(A, B, F), (free_variables(F, C, D, G), ((H is (A - 1)), ((!), free_variables(H, B, C, G, E))))))).
src(aggregate, (explicit_binding(\+(_), A, fail, A) :- (!))).
src(aggregate, (explicit_binding(not(_), A, fail, A) :- (!))).
src(aggregate, (explicit_binding((A ^ B), C, B, (C + A)) :- (!))).
src(aggregate, (explicit_binding(setof(A, B, C), D, (B - C), (D + A)) :- (!))).
src(aggregate, (explicit_binding(bagof(A, B, C), D, (B - C), (D + A)) :- (!))).
src(aggregate, (term_is_free_of(A, B) :- \+(var_in_term(A, B)))).
src(aggregate, (var_in_term(A, B) :- ((B == A), (!)))).
src(aggregate, (var_in_term(A, B) :- (compound(A), (arg(_, A, C), (var_in_term(C, B), (!)))))).
src(aggregate, (list_is_free_of([A|B], C) :- ((A \== C), ((!), list_is_free_of(B, C))))).
src(aggregate, list_is_free_of([], _)).
src(aggregate, :-(multifile(:(sandbox, ((safe_meta_predicate) / 1))))).
src(aggregate, :(sandbox, safe_meta_predicate(:(aggregate, ((foreach) / 2))))).
src(aggregate, :(sandbox, safe_meta_predicate(:(aggregate, ((aggregate) / 3))))).
src(aggregate, :(sandbox, safe_meta_predicate(:(aggregate, ((aggregate) / 4))))).
src(aggregate, :(sandbox, safe_meta_predicate(:(aggregate, ((aggregate_all) / 3))))).
src(aggregate, :(sandbox, safe_meta_predicate(:(aggregate, ((aggregate_all) / 4))))).
src(assoc, :-(module(assoc, [((empty_assoc) / 1), ((is_assoc) / 1), ((assoc_to_list) / 2), ((assoc_to_keys) / 2), ((assoc_to_values) / 2), ((gen_assoc) / 3), ((get_assoc) / 3), ((get_assoc) / 5), ((list_to_assoc) / 2), ((map_assoc) / 2), ((map_assoc) / 3), ((max_assoc) / 3), ((min_assoc) / 3), ((ord_list_to_assoc) / 2), ((put_assoc) / 4), ((del_assoc) / 4), ((del_min_assoc) / 4), ((del_max_assoc) / 4)]))).
src(assoc, :-(autoload(library(error), [((domain_error) / 2)]))).
src(assoc, :-(meta_predicate((map_assoc(1, (?)), map_assoc(2, (?), (?)))))).
src(assoc, empty_assoc(t)).
src(assoc, (assoc_to_list(A, B) :- assoc_to_list(A, B, []))).
src(assoc, (assoc_to_list(t(A, B, _, C, D), E, F) :- (assoc_to_list(C, E, [(A - B)|G]), assoc_to_list(D, G, F)))).
src(assoc, assoc_to_list(t, A, A)).
src(assoc, (assoc_to_keys(A, B) :- assoc_to_keys(A, B, []))).
src(assoc, (assoc_to_keys(t(A, _, _, B, C), D, E) :- (assoc_to_keys(B, D, [A|F]), assoc_to_keys(C, F, E)))).
src(assoc, assoc_to_keys(t, A, A)).
src(assoc, (assoc_to_values(A, B) :- assoc_to_values(A, B, []))).
src(assoc, (assoc_to_values(t(_, A, _, B, C), D, E) :- (assoc_to_values(B, D, [A|F]), assoc_to_values(C, F, E)))).
src(assoc, assoc_to_values(t, A, A)).
src(assoc, (is_assoc(A) :- (nonvar(A), is_assoc(A, _, _, _)))).
src(assoc, (is_assoc(t, A, A, 0) :- (!))).
src(assoc, (is_assoc(t(A, _, (-), t, t), A, A, 1) :- (!))).
src(assoc, (is_assoc(t(A, _, (>), t, t(B, _, (-), t, t)), A, B, 2) :- ((!), (A @< B)))).
src(assoc, (is_assoc(t(A, _, (<), t(B, _, (-), t, t), t), B, A, 2) :- ((!), (B @< A)))).
src(assoc, (is_assoc(t(A, _, B, C, D), E, F, G) :- (is_assoc(C, E, H, I), (is_assoc(D, J, F, K), (compare(L, K, I), (balance(L, B), ((H @< A), ((A @< J), (G is (max(I, K) + 1)))))))))).
src(assoc, balance((=), (-))).
src(assoc, balance((<), (<))).
src(assoc, balance((>), (>))).
src(assoc, (gen_assoc(A, B, C) :- ((ground(A) -> get_assoc(A, B, C)) ; gen_assoc_(A, B, C)))).
src(assoc, =>(gen_assoc_(A, t(B, C, _, D, E), F), gen_assoc_(A, B, C, D, E, F))).
src(assoc, =>(gen_assoc_(_, t, _), fail)).
src(assoc, (gen_assoc_(A, _, _, B, _, C) :- gen_assoc_(A, B, C))).
src(assoc, (gen_assoc_(A, A, B, _, _, C) :- (C = B))).
src(assoc, (gen_assoc_(A, _, _, _, B, C) :- gen_assoc_(A, B, C))).
src(assoc, :-(if(current_predicate((('$btree_avl_get') / 3))))).
src(assoc, (get_assoc(A, B, C) :- '$btree_avl_get'(A, B, C))).
src(assoc, :-(else)).
src(assoc, =>(get_assoc(A, t(B, C, _, D, E), F), (compare(G, A, B), get_assoc(G, A, C, D, E, F)))).
src(assoc, =>(get_assoc(_, t, _), fail)).
src(assoc, get_assoc((=), _, A, _, _, A)).
src(assoc, (get_assoc((<), A, _, B, _, C) :- get_assoc(A, B, C))).
src(assoc, (get_assoc((>), A, _, _, B, C) :- get_assoc(A, B, C))).
src(assoc, :-(endif)).
src(assoc, =>(get_assoc(A, t(B, C, D, E, F), G, H, I), ((H = t(B, J, D, K, L)), (compare(M, A, B), get_assoc(M, A, C, E, F, G, J, K, L, I))))).
src(assoc, =>(get_assoc(_, t, _, _, _), fail)).
src(assoc, get_assoc((=), _, A, B, C, A, D, B, C, D)).
src(assoc, (get_assoc((<), A, B, C, D, E, B, F, D, G) :- get_assoc(A, C, E, F, G))).
src(assoc, (get_assoc((>), A, B, C, D, E, B, C, F, G) :- get_assoc(A, D, E, F, G))).
src(assoc, (list_to_assoc(A, B) :- (((A == []) -> (B = (t))) ; (keysort(A, C), ((ord_pairs(C) -> (length(C, D), list_to_assoc(D, C, [], _, B))) ; domain_error(unique_key_pairs, A)))))).
src(assoc, (list_to_assoc(1, [(A - B)|C], C, 1, t(A, B, (-), t, t)) :- (!))).
src(assoc, (list_to_assoc(2, [(A - B), (C - D)|E], E, 2, t(C, D, (<), t(A, B, (-), t, t), t)) :- (!))).
src(assoc, (list_to_assoc(A, B, C, D, t(E, F, G, H, I)) :- ((J is (A - 1)), ((K is div(J, 2)), ((L is (J mod 2)), ((M is (K + L)), (list_to_assoc(M, B, [(E - F)|N], O, H), (list_to_assoc(K, N, C, P, I), ((D is (O + 1)), (compare(Q, P, O), balance(Q, G))))))))))).
src(assoc, (ord_list_to_assoc(A, B) :- (((A == []) -> (B = (t))) ; ((ord_pairs(A) -> (length(A, C), list_to_assoc(C, A, [], _, B))) ; domain_error(key_ordered_pairs, A))))).
src(assoc, (ord_pairs([(A - _)|B]) :- ord_pairs(B, A))).
src(assoc, ord_pairs([], _)).
src(assoc, (ord_pairs([(A - _)|B], C) :- ((C @< A), ord_pairs(B, A)))).
src(assoc, (map_assoc(A, B) :- map_assoc_(B, A))).
src(assoc, =>(map_assoc_(t, _), true)).
src(assoc, =>(map_assoc_(t(_, A, _, B, C), D), (map_assoc_(B, D), (call(D, A), map_assoc_(C, D))))).
src(assoc, (map_assoc(A, B, C) :- map_assoc_(B, A, C))).
src(assoc, =>(map_assoc_(t, _, A), (A = (t)))).
src(assoc, =>(map_assoc_(t(A, B, C, D, E), F, G), ((G = t(A, H, C, I, J)), (map_assoc_(D, F, I), (call(F, B, H), map_assoc_(E, F, J)))))).
src(assoc, =>(max_assoc(t(A, B, _, _, C), D, E), max_assoc(C, A, B, D, E))).
src(assoc, =>(max_assoc(t, _, _), fail)).
src(assoc, max_assoc(t, A, B, A, B)).
src(assoc, (max_assoc(t(A, B, _, _, C), _, _, D, E) :- max_assoc(C, A, B, D, E))).
src(assoc, =>(min_assoc(t(A, B, _, C, _), D, E), min_assoc(C, A, B, D, E))).
src(assoc, =>(min_assoc(t, _, _), fail)).
src(assoc, min_assoc(t, A, B, A, B)).
src(assoc, (min_assoc(t(A, B, _, C, _), _, _, D, E) :- min_assoc(C, A, B, D, E))).
src(assoc, (put_assoc(A, B, C, D) :- (('$btree_avl_put'(A, B, C, D) -> (true)) ; insert(B, A, C, D, _)))).
src(assoc, =>(insert(t, A, B, C, D), ((C = t(A, B, (-), t, t)), (D = (yes))))).
src(assoc, =>(insert(t(A, B, C, D, E), F, G, H, I), (compare(J, F, A), insert(J, t(A, B, C, D, E), F, G, H, I)))).
src(assoc, insert((=), t(A, _, B, C, D), _, E, t(A, E, B, C, D), no)).
src(assoc, (insert((<), t(A, B, C, D, E), F, G, H, I) :- (insert(D, F, G, J, K), adjust(K, t(A, B, C, J, E), left, H, I)))).
src(assoc, (insert((>), t(A, B, C, D, E), F, G, H, I) :- (insert(E, F, G, J, K), adjust(K, t(A, B, C, D, J), right, H, I)))).
src(assoc, adjust(no, A, _, A, no)).
src(assoc, (adjust(yes, t(A, B, C, D, E), F, G, H) :- (table(C, F, I, H, J), rebalance(J, t(A, B, C, D, E), I, G, _, _)))).
src(assoc, (table((-), left, (<), yes, no) :- (!))).
src(assoc, (table((-), right, (>), yes, no) :- (!))).
src(assoc, (table((<), left, (-), no, yes) :- (!))).
src(assoc, (table((<), right, (-), no, no) :- (!))).
src(assoc, (table((>), left, (-), no, no) :- (!))).
src(assoc, (table((>), right, (-), no, yes) :- (!))).
src(assoc, (del_min_assoc(A, B, C, D) :- del_min_assoc(A, B, C, D, _))).
src(assoc, (del_min_assoc(t(A, B, _, t, C), A, B, C, yes) :- (!))).
src(assoc, (del_min_assoc(t(A, B, C, D, E), F, G, H, I) :- (del_min_assoc(D, F, G, J, K), deladjust(K, t(A, B, C, J, E), left, H, I)))).
src(assoc, (del_max_assoc(A, B, C, D) :- del_max_assoc(A, B, C, D, _))).
src(assoc, (del_max_assoc(t(A, B, _, C, t), A, B, C, yes) :- (!))).
src(assoc, (del_max_assoc(t(A, B, C, D, E), F, G, H, I) :- (del_max_assoc(E, F, G, J, K), deladjust(K, t(A, B, C, D, J), right, H, I)))).
src(assoc, (del_assoc(A, B, C, D) :- delete(B, A, C, D, _))).
src(assoc, =>(delete(t(A, B, C, D, E), F, G, H, I), (compare(J, F, A), delete(J, t(A, B, C, D, E), F, G, H, I)))).
src(assoc, =>(delete(t, _, _, _, _), fail)).
src(assoc, (delete((=), t(A, B, _, t, C), A, B, C, yes) :- (!))).
src(assoc, (delete((=), t(A, B, _, C, t), A, B, C, yes) :- (!))).
src(assoc, (delete((=), t(A, B, (>), C, D), A, B, E, F) :- (del_min_assoc(D, G, H, I, J), (deladjust(J, t(G, H, (>), C, I), right, E, F), (!))))).
src(assoc, (delete((=), t(A, B, C, D, E), A, B, F, G) :- (del_max_assoc(D, H, I, J, K), (deladjust(K, t(H, I, C, J, E), left, F, G), (!))))).
src(assoc, (delete((<), t(A, B, C, D, E), F, G, H, I) :- (delete(D, F, G, J, K), deladjust(K, t(A, B, C, J, E), left, H, I)))).
src(assoc, (delete((>), t(A, B, C, D, E), F, G, H, I) :- (delete(E, F, G, J, K), deladjust(K, t(A, B, C, D, J), right, H, I)))).
src(assoc, deladjust(no, A, _, A, no)).
src(assoc, (deladjust(yes, t(A, B, C, D, E), F, G, H) :- (deltable(C, F, I, J, K), rebalance(K, t(A, B, C, D, E), I, G, J, H)))).
src(assoc, (deltable((-), right, (<), no, no) :- (!))).
src(assoc, (deltable((-), left, (>), no, no) :- (!))).
src(assoc, (deltable((<), right, (-), yes, yes) :- (!))).
src(assoc, (deltable((<), left, (-), yes, no) :- (!))).
src(assoc, (deltable((>), right, (-), yes, no) :- (!))).
src(assoc, (deltable((>), left, (-), yes, yes) :- (!))).
src(assoc, rebalance(no, t(A, B, _, C, D), E, t(A, B, E, C, D), F, F)).
src(assoc, (rebalance(yes, A, _, B, _, C) :- avl_geq(A, B, C))).
src(assoc, (avl_geq(t(A, B, (>), C, t(D, E, (>), F, G)), t(D, E, (-), t(A, B, (-), C, F), G), yes) :- (!))).
src(assoc, (avl_geq(t(A, B, (>), C, t(D, E, (-), F, G)), t(D, E, (<), t(A, B, (>), C, F), G), no) :- (!))).
src(assoc, (avl_geq(t(A, B, (<), t(C, D, (<), E, F), G), t(C, D, (-), E, t(A, B, (-), F, G)), yes) :- (!))).
src(assoc, (avl_geq(t(A, B, (<), t(C, D, (-), E, F), G), t(C, D, (>), E, t(A, B, (<), F, G)), no) :- (!))).
src(assoc, (avl_geq(t(A, B, (>), C, t(D, E, (<), t(F, G, H, I, J), K)), t(F, G, (-), t(A, B, L, C, I), t(D, E, M, J, K)), yes) :- ((!), table2(H, L, M)))).
src(assoc, (avl_geq(t(A, B, (<), t(C, D, (>), E, t(F, G, H, I, J)), K), t(F, G, (-), t(C, D, L, E, I), t(A, B, M, J, K)), yes) :- ((!), table2(H, L, M)))).
src(assoc, table2((<), (-), (>))).
src(assoc, table2((>), (<), (-))).
src(assoc, table2((-), (-), (-))).
src(assoc, :-(multifile(:(error, ((has_type) / 2))))).
src(assoc, (:(error, has_type(assoc, A)) :- (((A == (t)) -> (true)) ; (compound(A), compound_name_arity(A, t, 5))))).
src(ordsets, :-(module(ordsets, [((is_ordset) / 1), ((list_to_ord_set) / 2), ((ord_add_element) / 3), ((ord_del_element) / 3), ((ord_selectchk) / 3), ((ord_intersect) / 2), ((ord_intersect) / 3), ((ord_intersection) / 3), ((ord_intersection) / 4), ((ord_disjoint) / 2), ((ord_subtract) / 3), ((ord_union) / 2), ((ord_union) / 3), ((ord_union) / 4), ((ord_subset) / 2), ((ord_empty) / 1), ((ord_memberchk) / 2), ((ord_range) / 4), ((ord_symdiff) / 3), ((ord_seteq) / 2), ((ord_intersection) / 2)]))).
src(ordsets, :-(use_module(library(error)))).
src(ordsets, :-(set_prolog_flag(generate_debug_info, false))).
src(ordsets, (is_ordset(A) :- (is_list(A), is_ordset2(A)))).
src(ordsets, is_ordset2([])).
src(ordsets, (is_ordset2([A|B]) :- is_ordset3(B, A))).
src(ordsets, is_ordset3([], _)).
src(ordsets, (is_ordset3([A|B], C) :- ((A @> C), is_ordset3(B, A)))).
src(ordsets, ord_empty([])).
src(ordsets, (ord_seteq(A, B) :- (A == B))).
src(ordsets, (list_to_ord_set(A, B) :- sort(A, B))).
src(ordsets, (ord_intersect([A|B], C) :- ord_intersect_(C, A, B))).
src(ordsets, (ord_intersect_([A|B], C, D) :- (compare(E, C, A), ord_intersect__(E, C, D, A, B)))).
src(ordsets, (ord_intersect__((<), _, A, B, C) :- ord_intersect_(A, B, C))).
src(ordsets, ord_intersect__((=), _, _, _, _)).
src(ordsets, (ord_intersect__((>), A, B, _, C) :- ord_intersect_(C, A, B))).
src(ordsets, (ord_disjoint(A, B) :- \+(ord_intersect(A, B)))).
src(ordsets, (ord_intersect(A, B, C) :- ord_intersection(A, B, C))).
src(ordsets, (ord_intersection(A, B) :- (must_be(list, A), (key_by_length(A, C), (keysort(C, [(_ - D)|E]), l_int(E, D, B)))))).
src(ordsets, key_by_length([], [])).
src(ordsets, (key_by_length([A|B], [(C - A)|D]) :- ('$skip_list'(C, A, E), (((E == []) -> key_by_length(B, D)) ; type_error(list, A))))).
src(ordsets, =>(l_int(_, [], A), (A = []))).
src(ordsets, =>(l_int([], A, B), (B = A))).
src(ordsets, =>(l_int([(_ - A)|B], C, D), (ord_intersection(C, A, E), l_int(B, E, D)))).
src(ordsets, (ord_intersection(A, B, C) :- (((C == []) -> ord_disjoint(A, B)) ; ord_intersection_(A, B, C)))).
src(ordsets, ord_intersection_([], _, [])).
src(ordsets, (ord_intersection_([A|B], C, D) :- isect2(C, A, B, D))).
src(ordsets, isect2([], _, _, [])).
src(ordsets, (isect2([A|B], C, D, E) :- (compare(F, C, A), isect3(F, C, D, A, B, E)))).
src(ordsets, (isect3((<), _, A, B, C, D) :- isect2(A, B, C, D))).
src(ordsets, (isect3((=), A, B, _, C, [A|D]) :- ord_intersection_(B, C, D))).
src(ordsets, (isect3((>), A, B, _, C, D) :- isect2(C, A, B, D))).
src(ordsets, (ord_intersection([], A, [], A) :- (!))).
src(ordsets, (ord_intersection([_|_], [], [], []) :- (!))).
src(ordsets, (ord_intersection([A|B], [C|D], E, F) :- (compare(G, A, C), ord_intersection2(G, A, B, C, D, E, F)))).
src(ordsets, (ord_intersection2((=), A, B, _, C, [A|D], E) :- ord_intersection(B, C, D, E))).
src(ordsets, (ord_intersection2((<), _, A, B, C, D, E) :- ord_intersection(A, [B|C], D, E))).
src(ordsets, (ord_intersection2((>), A, B, C, D, E, [C|F]) :- ord_intersection([A|B], D, E, F))).
src(ordsets, ord_add_element([], A, [A])).
src(ordsets, (ord_add_element([A|B], C, D) :- (compare(E, A, C), addel(E, A, B, C, D)))).
src(ordsets, (addel((<), A, B, C, [A|D]) :- ord_add_element(B, C, D))).
src(ordsets, addel((=), A, B, _, [A|B])).
src(ordsets, addel((>), A, B, C, [C, A|B])).
src(ordsets, ord_del_element([], _, [])).
src(ordsets, (ord_del_element([A|B], C, D) :- (compare(E, A, C), delel(E, A, B, C, D)))).
src(ordsets, (delel((<), A, B, C, [A|D]) :- ord_del_element(B, C, D))).
src(ordsets, delel((=), _, A, _, A)).
src(ordsets, delel((>), A, B, _, [A|B])).
src(ordsets, (ord_selectchk(A, [B|C], [B|D]) :- ((B @< A), ((!), ord_selectchk(A, C, D))))).
src(ordsets, (ord_selectchk(A, [A|B], B) :- (((B == []) -> (true)) ; ((B = [C|_]) -> (A @< C))))).
src(ordsets, (ord_memberchk(A, [B, C, D, E|F]) :- ((!), (compare(G, A, E), (((G = (>)) -> ord_memberchk(A, F)) ; (((G = (<)) -> (compare(H, A, C), (((H = (>)) -> (A == D)) ; (((H = (<)) -> (A == B)) ; (true))))) ; (true))))))).
src(ordsets, (ord_memberchk(A, [B, C|D]) :- ((!), (compare(E, A, C), (((E = (>)) -> ord_memberchk(A, D)) ; (((E = (<)) -> (A == B)) ; (true))))))).
src(ordsets, (ord_memberchk(A, [B]) :- (A == B))).
src(ordsets, =>(ord_range([A, B, C, D|E], F, G, H), (((D @< F) -> ord_range(E, F, G, H)) ; (((B @< F) -> (((C @< F) -> ord_take([D|E], G, H)) ; ord_take([C, D|E], G, H))) ; (((A @< F) -> ord_take([B, C, D|E], G, H)) ; ord_take([A, B, C, D|E], G, H)))))).
src(ordsets, =>(ord_range([A, B|C], D, E, F), (((B @< D) -> ord_range(C, D, E, F)) ; (((A @< D) -> ord_take([B|C], E, F)) ; ord_take([A, B|C], E, F))))).
src(ordsets, =>(ord_range([A], B, C, D), ((((A @>= B), (A @=< C)) -> (D = [A])) ; (D = [])))).
src(ordsets, =>(ord_range([], _, _, A), (A = []))).
src(ordsets, =>(ord_take([A, B, C, D|E], F, G), (((D @=< F) -> ((G = [A, B, C, D|H]), ord_take(E, F, H))) ; (((B @=< F) -> (((C @=< F) -> (G = [A, B, C])) ; (G = [A, B]))) ; (((A @=< F) -> (G = [A])) ; (G = [])))))).
src(ordsets, =>(ord_take([A, B|C], D, E), (((B @=< D) -> ((E = [A, B|F]), ord_take(C, D, F))) ; (((A @=< D) -> (E = [A])) ; (E = []))))).
src(ordsets, =>(ord_take([A], B, C), (((A @=< B) -> (C = [A])) ; (C = [])))).
src(ordsets, =>(ord_take([], _, A), (A = []))).
src(ordsets, ord_subset([], _)).
src(ordsets, (ord_subset([A|B], [C|D]) :- (compare(E, A, C), ord_subset_(E, A, B, D)))).
src(ordsets, (ord_subset_((>), A, B, [C|D]) :- (compare(E, A, C), ord_subset_(E, A, B, D)))).
src(ordsets, (ord_subset_((=), _, A, B) :- ord_subset(A, B))).
src(ordsets, =>(ord_subtract([], _, A), (A = []))).
src(ordsets, =>(ord_subtract(A, [], B), (B = A))).
src(ordsets, =>(ord_subtract([A|B], C, D), diff21(C, A, B, D))).
src(ordsets, diff21([], A, B, [A|B])).
src(ordsets, (diff21([A|B], C, D, E) :- (compare(F, C, A), diff3(F, C, D, A, B, E)))).
src(ordsets, diff12([], _, _, [])).
src(ordsets, (diff12([A|B], C, D, E) :- (compare(F, A, C), diff3(F, A, B, C, D, E)))).
src(ordsets, (diff3((<), A, B, C, D, [A|E]) :- diff12(B, C, D, E))).
src(ordsets, (diff3((=), _, A, _, B, C) :- ord_subtract(A, B, C))).
src(ordsets, (diff3((>), A, B, _, C, D) :- diff21(C, A, B, D))).
src(ordsets, =>(ord_union([], A), (A = []))).
src(ordsets, =>(ord_union([A|B], C), (length([A|B], D), ord_union_all(D, [A|B], C, [])))).
src(ordsets, =>(ord_union_all(A, B, C, D), (((A =:= 1) -> (B = [C|D])) ; (((A =:= 2) -> ((B = [E, F|D]), ord_union(E, F, C))) ; ((G is (A >> 1)), ((H is (A - G)), (ord_union_all(G, B, I, J), (ord_union_all(H, J, K, D), ord_union(I, K, C))))))))).
src(ordsets, =>(ord_union([], A, B), (B = A))).
src(ordsets, =>(ord_union([A|B], C, D), union2(C, A, B, D))).
src(ordsets, =>(union2([], A, B, C), (C = [A|B]))).
src(ordsets, =>(union2([A|B], C, D, E), (compare(F, C, A), union3(F, C, D, A, B, E)))).
src(ordsets, =>(union3((<), A, B, C, D, E), ((E = [A|F]), union2(B, C, D, F)))).
src(ordsets, =>(union3((=), A, B, _, C, D), ((D = [A|E]), ord_union(B, C, E)))).
src(ordsets, =>(union3((>), A, B, C, D, E), ((E = [C|F]), union2(D, A, B, F)))).
src(ordsets, ord_union([], A, A, A)).
src(ordsets, (ord_union([A|B], C, D, E) :- ord_union_1(C, A, B, D, E))).
src(ordsets, ord_union_1([], A, B, [A|B], [])).
src(ordsets, (ord_union_1([A|B], C, D, E, F) :- (compare(G, C, A), ord_union(G, C, D, A, B, E, F)))).
src(ordsets, (ord_union((<), A, B, C, D, [A|E], F) :- ord_union_2(B, C, D, E, F))).
src(ordsets, (ord_union((>), A, B, C, D, [C|E], [C|F]) :- ord_union_1(D, A, B, E, F))).
src(ordsets, (ord_union((=), A, B, _, C, [A|D], E) :- ord_union(B, C, D, E))).
src(ordsets, ord_union_2([], A, B, [A|B], [A|B])).
src(ordsets, (ord_union_2([A|B], C, D, E, F) :- (compare(G, A, C), ord_union(G, A, B, C, D, E, F)))).
src(ordsets, ord_symdiff([], A, A)).
src(ordsets, (ord_symdiff([A|B], C, D) :- ord_symdiff(C, A, B, D))).
src(ordsets, ord_symdiff([], A, B, [A|B])).
src(ordsets, (ord_symdiff([A|B], C, D, E) :- (compare(F, C, A), ord_symdiff(F, C, D, A, B, E)))).
src(ordsets, (ord_symdiff((<), A, B, C, D, [A|E]) :- ord_symdiff(B, C, D, E))).
src(ordsets, (ord_symdiff((=), _, A, _, B, C) :- ord_symdiff(A, B, C))).
src(ordsets, (ord_symdiff((>), A, B, C, D, [C|E]) :- ord_symdiff(D, A, B, E))).
src(pairs, :-(module(pairs, [((pairs_keys_values) / 3), ((pairs_values) / 2), ((pairs_keys) / 2), ((group_pairs_by_key) / 2), ((transpose_pairs) / 2), ((map_list_to_pairs) / 3)]))).
src(pairs, :-(meta_predicate(map_list_to_pairs(2, (+), (-))))).
src(pairs, (pairs_keys_values(A, B, C) :- ((nonvar(A) -> pairs_keys_values_(A, B, C)) ; ((nonvar(B) -> keys_values_pairs(B, C, A)) ; values_keys_pairs(C, B, A))))).
src(pairs, pairs_keys_values_([], [], [])).
src(pairs, (pairs_keys_values_([(A - B)|C], [A|D], [B|E]) :- pairs_keys_values_(C, D, E))).
src(pairs, keys_values_pairs([], [], [])).
src(pairs, (keys_values_pairs([A|B], [C|D], [(A - C)|E]) :- keys_values_pairs(B, D, E))).
src(pairs, values_keys_pairs([], [], [])).
src(pairs, (values_keys_pairs([A|B], [C|D], [(C - A)|E]) :- values_keys_pairs(B, D, E))).
src(pairs, pairs_values([], [])).
src(pairs, (pairs_values([(_ - A)|B], [A|C]) :- pairs_values(B, C))).
src(pairs, pairs_keys([], [])).
src(pairs, (pairs_keys([(A - _)|B], [A|C]) :- pairs_keys(B, C))).
src(pairs, group_pairs_by_key([], [])).
src(pairs, (group_pairs_by_key([(A - B)|C], [(A - [B|D])|E]) :- (same_key(A, C, D, F), group_pairs_by_key(F, E)))).
src(pairs, (same_key(A, [(B - C)|D], [C|E], F) :- ((A == B), ((!), same_key(B, D, E, F))))).
src(pairs, same_key(_, A, [], A)).
src(pairs, (transpose_pairs(A, B) :- (flip_pairs(A, C), keysort(C, B)))).
src(pairs, flip_pairs([], [])).
src(pairs, (flip_pairs([(A - B)|C], [(B - A)|D]) :- flip_pairs(C, D))).
src(pairs, (map_list_to_pairs(A, B, C) :- map_list_to_pairs2(B, A, C))).
src(pairs, map_list_to_pairs2([], _, [])).
src(pairs, (map_list_to_pairs2([A|B], C, [(D - A)|E]) :- (call(C, A, D), map_list_to_pairs2(B, C, E)))).
src(option, :-(module(swi_option, [((option) / 2), ((option) / 3), ((select_option) / 3), ((select_option) / 4), ((merge_options) / 3), ((meta_options) / 3), ((dict_options) / 2)]))).
src(option, :-(autoload(library(lists), [((selectchk) / 3)]))).
src(option, :-(autoload(library(error), [((must_be) / 2), ((domain_error) / 2)]))).
src(option, :-(autoload(library(pairs), [((map_list_to_pairs) / 3), ((pairs_values) / 2)]))).
src(option, :-(set_prolog_flag(generate_debug_info, false))).
src(option, :-(meta_predicate(meta_options(1, (:), (-))))).
src(option, =>((option(A, B), is_dict(B)), (functor(A, C, 1), (get_dict(C, B, D), arg(1, A, D))))).
src(option, =>((option(A, B), is_list(B)), (functor(A, C, D), (functor(E, C, D), (get_option(E, B), ((!), (A = E))))))).
src(option, (get_option(A, B) :- (memberchk(A, B), (!)))).
src(option, (get_option(A, B) :- (functor(A, C, 1), (arg(1, A, D), (memberchk((C = D), B), (!)))))).
src(option, =>((option(A, B, C), is_dict(B)), (functor(A, D, 1), (((get_dict(D, B, E) -> (true)) ; (E = C)), arg(1, A, E))))).
src(option, =>((option(A, B, C), is_list(B)), (functor(A, D, E), (functor(F, D, E), ((get_option(F, B) -> (A = F)) ; arg(1, A, C)))))).
src(option, =>((select_option(A, B, C), is_dict(B)), (functor(A, D, 1), (get_dict(D, B, E), (arg(1, A, E), del_dict(D, B, E, C)))))).
src(option, =>((select_option(A, B, C), is_list(B)), (functor(A, D, E), (functor(F, D, E), (get_option(F, B, C), (A = F)))))).
src(option, (get_option(A, B, C) :- (selectchk(A, B, C), (!)))).
src(option, (get_option(A, B, C) :- (functor(A, D, 1), (arg(1, A, E), selectchk((D = E), B, C))))).
src(option, =>((select_option(A, B, C, D), is_dict(B)), (functor(A, E, 1), (((del_dict(E, B, F, C) -> (true)) ; ((F = D), (C = B))), arg(1, A, F))))).
src(option, =>((select_option(A, B, C, D), is_list(B)), (functor(A, E, F), (functor(G, E, F), ((get_option(G, B, C) -> (A = G)) ; ((C = B), arg(1, A, D))))))).
src(option, =>((merge_options(A, B, C), (is_dict(A), is_dict(B))), put_dict(A, B, C))).
src(option, =>((merge_options(A, B, C), is_dict(B)), (dict_options(D, A), put_dict(D, B, C)))).
src(option, =>((merge_options(A, B, C), is_dict(A)), (dict_options(A, D), merge_option_lists(D, B, C)))).
src(option, =>((merge_options(A, B, C), (is_list(A), is_list(B))), merge_option_lists(A, B, C))).
src(option, (merge_option_lists([], A, B) :- ((!), canonicalise_options(A, B)))).
src(option, (merge_option_lists(A, [], B) :- ((!), canonicalise_options(A, B)))).
src(option, (merge_option_lists(A, B, C) :- (canonicalise_options(A, D), (canonicalise_options(B, E), (sort(D, F), (sort(E, G), ord_merge(F, G, C))))))).
src(option, (ord_merge([], A, A) :- (!))).
src(option, (ord_merge(A, [], A) :- (!))).
src(option, (ord_merge([A|B], [C|D], E) :- (sort_key(A, F), (sort_key(C, G), (compare(H, F, G), ord_merge(H, A, F, C, G, B, D, E)))))).
src(option, (ord_merge((=), A, _, _, _, B, C, [A|D]) :- ord_merge(B, C, D))).
src(option, (ord_merge((<), A, _, B, C, D, E, [A|F]) :- (((D = [G|H]) -> (sort_key(G, I), (compare(J, I, C), ord_merge(J, G, I, B, C, H, E, F)))) ; (F = [B|E])))).
src(option, (ord_merge((>), A, B, C, _, D, E, [C|F]) :- (((E = [G|H]) -> (sort_key(G, I), (compare(J, B, I), ord_merge(J, A, B, G, I, D, H, F)))) ; (F = [A|D])))).
src(option, (sort_key(A, (B - C)) :- functor(A, B, C))).
src(option, (canonicalise_options(A, B) :- (is_dict(A), ((!), (dict_pairs(A, _, C), canonicalise_options2(C, B)))))).
src(option, (canonicalise_options(A, B) :- (memberchk((_ = _), A), ((!), canonicalise_options2(A, B))))).
src(option, canonicalise_options(A, A)).
src(option, canonicalise_options2([], [])).
src(option, (canonicalise_options2([A|B], [C|D]) :- (canonicalise_option(A, C), canonicalise_options2(B, D)))).
src(option, (canonicalise_option((A = B), C) :- ((!), (C =.. [A, B])))).
src(option, (canonicalise_option((A - B), C) :- ((!), (C =.. [A, B])))).
src(option, canonicalise_option(A, A)).
src(option, =>((meta_options(A, :(B, C), D), is_dict(C)), (dict_pairs(C, E, F), (meta_options(F, A, B, G), dict_pairs(D, E, G))))).
src(option, =>((meta_options(A, :(B, C), D), is_list(C)), (must_be(list, C), meta_options(C, A, B, D)))).
src(option, meta_options([], _, _, [])).
src(option, (meta_options([A|B], C, D, [E|F]) :- (meta_option(A, C, D, E), meta_options(B, C, D, F)))).
src(option, (meta_option((A = B), C, D, (A = :(E, F))) :- (call(C, A), ((!), strip_module(:(D, B), E, F))))).
src(option, (meta_option((A - B), C, D, (A - :(E, F))) :- (call(C, A), ((!), strip_module(:(D, B), E, F))))).
src(option, (meta_option(A, B, C, D) :- (compound(A), ((A =.. [E, F]), (call(B, E), ((!), (strip_module(:(C, F), G, H), (D =.. [E, :(G, H)])))))))).
src(option, meta_option(A, _, _, A)).
src(option, (dict_options(A, B) :- (nonvar(A), ((!), (dict_pairs(A, _, C), canonicalise_options2(C, B)))))).
src(option, (dict_options(A, B) :- (canonicalise_options(B, C), (map_list_to_pairs(key_name, C, D), (sort(1, (@<), D, E), (pairs_values(E, F), dict_create(A, _, F))))))).
src(option, (key_name(A, B) :- (functor(A, B, 1), (!)))).
src(option, (key_name(A, _) :- domain_error(option, A))).
src(error, :-(module(error, [((instantiation_error) / 1), ((uninstantiation_error) / 1), ((type_error) / 2), ((domain_error) / 2), ((existence_error) / 2), ((existence_error) / 3), ((permission_error) / 3), ((representation_error) / 1), ((resource_error) / 1), ((syntax_error) / 1), ((must_be) / 2), ((is_of_type) / 2), ((current_type) / 3)]))).
src(error, :-(set_prolog_flag(generate_debug_info, false))).
src(error, :-(use_module(library(debug), [((assertion) / 1)]))).
src(error, :-(multifile(((has_type) / 2)))).
src(error, (type_error(A, B) :- throw(error(type_error(A, B), _)))).
src(error, (domain_error(A, B) :- throw(error(domain_error(A, B), _)))).
src(error, (existence_error(A, B) :- throw(error(existence_error(A, B), _)))).
src(error, (existence_error(A, B, C) :- throw(error(existence_error(A, B, C), _)))).
src(error, (permission_error(A, B, C) :- throw(error(permission_error(A, B, C), _)))).
src(error, (instantiation_error(_) :- throw(error(instantiation_error, _)))).
src(error, (uninstantiation_error(A) :- throw(error(uninstantiation_error(A), _)))).
src(error, (representation_error(A) :- throw(error(representation_error(A), _)))).
src(error, (syntax_error(A) :- throw(error(syntax_error(A), _)))).
src(error, (resource_error(A) :- throw(error(resource_error(A), _)))).
src(error, (must_be(A, B) :- (((nonvar(A), has_type(A, B)) -> (true)) ; ((nonvar(A) -> is_not(A, B)) ; instantiation_error(A))))).
src(error, (is_not(list, A) :- ((!), not_a_list(list, A)))).
src(error, (is_not(list(A), B) :- ((!), not_a_list(list(A), B)))).
src(error, (is_not(list_or_partial_list, A) :- ((!), type_error(list, A)))).
src(error, (is_not(chars, A) :- ((!), not_a_list(list(char), A)))).
src(error, (is_not(codes, A) :- ((!), not_a_list(list(code), A)))).
src(error, (is_not(var, A) :- ((!), uninstantiation_error(A)))).
src(error, (is_not(cyclic, A) :- domain_error(cyclic_term, A))).
src(error, (is_not(acyclic, A) :- domain_error(acyclic_term, A))).
src(error, (is_not(A, B) :- (current_type(A, _, _), ((!), ((var(B) -> instantiation_error(B)) ; (((ground_type(A), \+(ground(B))) -> instantiation_error(B)) ; type_error(A, B))))))).
src(error, (is_not(A, _) :- existence_error(type, A))).
src(error, ground_type(ground)).
src(error, ground_type(oneof(_))).
src(error, ground_type(stream)).
src(error, ground_type(text)).
src(error, ground_type(string)).
src(error, ground_type(rational)).
src(error, (not_a_list(A, B) :- ('$skip_list'(_, B, C), ((var(C) -> instantiation_error(B)) ; (((C == []) -> ((A = list(D)), ((nonvar(D) -> element_is_not(B, D)) ; instantiation_error(D)))) ; type_error(A, B)))))).
src(error, (element_is_not([A|B], C) :- (has_type(C, A), ((!), element_is_not(B, C))))).
src(error, (element_is_not([A|_], B) :- ((!), is_not(B, A)))).
src(error, (element_is_not(_, _) :- assertion(fail))).
src(error, (is_of_type(A, B) :- (nonvar(A), ((!), (has_type(A, B), (!)))))).
src(error, (is_of_type(A, _) :- instantiation_error(A))).
src(error, :-('$clausable'(((has_type) / 2)))).
src(error, :-(public((((is_list_or_partial_list) / 1), (((current_encoding) / 1), ((element_types) / 2)))))).
src(error, has_type(any, _)).
src(error, (has_type(address, A) :- is_address(A))).
src(error, (has_type(atom, A) :- atom(A))).
src(error, (has_type(atomic, A) :- atomic(A))).
src(error, (has_type(between(A, B), C) :- ((integer(A) -> (integer(C), between(A, B, C))) ; (number(C), ((C >= A), (C =< B)))))).
src(error, (has_type(boolean, A) :- (((A == (true)) ; (A == (false))), (!)))).
src(error, (has_type(callable, A) :- callable(A))).
src(error, (has_type(char, A) :- '$is_char'(A))).
src(error, (has_type(code, A) :- '$is_char_code'(A))).
src(error, (has_type(chars, A) :- '$is_char_list'(A, _))).
src(error, (has_type(codes, A) :- '$is_code_list'(A, _))).
src(error, (has_type(text, A) :- text(A))).
src(error, (has_type(compound, A) :- compound(A))).
src(error, (has_type(compound(A), B) :- (compound(B), is_term_of_type(A, B)))).
src(error, (has_type(constant, A) :- atomic(A))).
src(error, (has_type(float, A) :- float(A))).
src(error, (has_type(ground, A) :- ground(A))).
src(error, (has_type(cyclic, A) :- cyclic_term(A))).
src(error, (has_type(acyclic, A) :- acyclic_term(A))).
src(error, (has_type(integer, A) :- integer(A))).
src(error, (has_type(nonneg, A) :- (integer(A), (A >= 0)))).
src(error, (has_type(positive_integer, A) :- (integer(A), (A > 0)))).
src(error, (has_type(negative_integer, A) :- (integer(A), (A < 0)))).
src(error, (has_type(nonvar, A) :- nonvar(A))).
src(error, (has_type(number, A) :- number(A))).
src(error, (has_type(oneof(A), B) :- (ground(B), \+(\+(memberchk(B, A)))))).
src(error, (has_type(pair, A) :- (nonvar(A), (A = (_ - _))))).
src(error, (has_type(proper_list, A) :- is_list(A))).
src(error, (has_type(list, A) :- is_list(A))).
src(error, (has_type(list_or_partial_list, A) :- is_list_or_partial_list(A))).
src(error, (has_type(symbol, A) :- atom(A))).
src(error, (has_type(var, A) :- var(A))).
src(error, (has_type(rational, A) :- rational(A))).
src(error, (has_type(string, A) :- string(A))).
src(error, (has_type(stream, A) :- is_stream(A))).
src(error, (has_type(encoding, A) :- current_encoding(A))).
src(error, (has_type(dict, A) :- is_dict(A))).
src(error, (has_type(list(A), B) :- (is_list(B), element_types(B, A)))).
src(error, (has_type(list_or_partial_list(A), B) :- (is_list_or_partial_list(B), element_types(B, A)))).
src(error, (has_type(type, A) :- (ground(A), current_type(A, _, _)))).
src(error, (has_type((A, B), C) :- (is_of_type(A, C) -> is_of_type(B, C)))).
src(error, (has_type((A ; B), C) :- ((is_of_type(A, C) -> (true)) ; is_of_type(B, C)))).
src(error, (has_type(\(A), B) :- \+(is_of_type(A, B)))).
src(error, (text(A) :- ((atom(A) ; (string(A) ; ('$is_char_list'(A, _) ; '$is_code_list'(A, _)))), (!)))).
src(error, (element_types(A, B) :- (nonvar(B), ((!), element_types_(A, B))))).
src(error, (element_types(_, A) :- instantiation_error(A))).
src(error, (element_types_(A, _) :- (var(A), (!)))).
src(error, element_types_([], _)).
src(error, (element_types_([A|B], C) :- (has_type(C, A), ((!), element_types_(B, C))))).
src(error, (is_list_or_partial_list(A) :- ('$skip_list'(_, A, B), ((var(B) -> (true)) ; (B == []))))).
src(error, current_encoding(octet)).
src(error, current_encoding(ascii)).
src(error, current_encoding(iso_latin_1)).
src(error, current_encoding(text)).
src(error, current_encoding(utf8)).
src(error, current_encoding(unicode_be)).
src(error, current_encoding(unicode_le)).
src(error, current_encoding(wchar_t)).
src(error, (current_type(A, B, C) :- (clause(has_type(A, B), D), qualify(D, C)))).
src(error, (qualify(A, B) :- (var(A), ((!), (B = A))))).
src(error, (qualify((A, B), (C, D)) :- (qualify(A, C), qualify(B, D)))).
src(error, (qualify(A, B) :- (predicate_property(:(system, A), built_in), ((!), (B = A))))).
src(error, qualify(A, :(error, A))).
src(error, (is_term_of_type(A, B) :- (compound_name_arity(A, C, D), (compound_name_arity(B, C, D), term_arg_types(1, D, A, B))))).
src(error, (term_arg_types(A, B, C, D) :- ((A =< B), ((!), (arg(A, C, E), (arg(A, D, F), (has_type(E, F), ((G is (A + 1)), term_arg_types(G, B, C, D))))))))).
src(error, term_arg_types(_, _, _, _)).
src(error, :-(multifile(:(sandbox, ((safe_primitive) / 1))))).
src(error, :(sandbox, safe_primitive(:(error, current_type(_, _, _))))).
src(debug, :-(module(prolog_debug, [((debug) / 3), ((debug) / 1), ((nodebug) / 1), ((debugging) / 1), ((debugging) / 2), ((list_debug_topics) / 0), ((list_debug_topics) / 1), ((debug_message_context) / 1), ((assertion) / 1)]))).
src(debug, :-(autoload(library(lists), [((append) / 3), ((delete) / 3), ((selectchk) / 3), ((member) / 2)]))).
src(debug, :-(autoload(library(prolog_stack), [((backtrace) / 1)]))).
src(debug, :-(autoload(library(option), [((option) / 3), ((option) / 2)]))).
src(debug, :-(autoload(library(((dcg) / (high_order))), [((sequence) / 5)]))).
src(debug, :-(set_prolog_flag(generate_debug_info, false))).
src(debug, :-(create_prolog_flag(optimise_debug, default, [keep(true), type(oneof([default, false, true]))]))).
src(debug, :-(meta_predicate((assertion(0), debug((+), (+), (:)))))).
src(debug, :-(multifile(:(prolog, ((assertion_failed) / 2))))).
src(debug, :-(dynamic(:(prolog, ((assertion_failed) / 2))))).
src(debug, :-(dynamic(((debugging) / 3)))).
src(debug, (debugging(A) :- debugging(A, true, _))).
src(debug, (debugging(A, B) :- debugging(A, B, _))).
src(debug, (debug(A) :- with_mutex(prolog_debug, debug(A, true)))).
src(debug, (nodebug(A) :- with_mutex(prolog_debug, debug(A, false)))).
src(debug, (debug(A, B) :- (debug_target(A, C, D), (((*->(retract(debugging(C, E, F)), (update_debug(E, F, B, D, G, H), (assert(debugging(C, G, H)), (fail)))) ; (((prolog_load_context(file, _) -> (true)) ; print_message(warning, debug_no_topic(C))), (update_debug(false, [], B, D, G, H), assert(debugging(C, G, H))))) -> (true)) ; (true))))).
src(debug, (debug_target(A, B, C) :- (nonvar(A), ((A = (B > C)), (!))))).
src(debug, debug_target(A, A, (-))).
src(debug, (update_debug(_, A, true, (-), true, B) :- ((!), ensure_output(A, B)))).
src(debug, (update_debug(true, A, true, B, true, C) :- ((!), ((memberchk(B, A) -> (C = A)) ; append(A, [B], C))))).
src(debug, (update_debug(false, _, true, A, true, [A]) :- (!))).
src(debug, (update_debug(_, _, false, (-), false, []) :- (!))).
src(debug, (update_debug(true, [A], false, A, false, []) :- (!))).
src(debug, (update_debug(true, A, false, B, true, C) :- ((!), delete(A, B, C)))).
src(debug, (ensure_output([], [user_error]) :- (!))).
src(debug, ensure_output(A, A)).
src(debug, (debug_topic(A) :- (((debugging(B, _, _), =@=(B, A)) -> (true)) ; assert(debugging(A, false, []))))).
src(debug, ((list_debug_topics) :- list_debug_topics([]))).
src(debug, (list_debug_topics(A) :- ((atom(A) ; string(A)), ((!), list_debug_topics([search(A)]))))).
src(debug, (list_debug_topics(A) :- (option(active(B), A, _), (findall(debug_topic(C, D, B, E), matching_topic(C, D, B, E, A), F), print_message(information, debug_topics(F)))))).
src(debug, (matching_topic(A, B, C, D, E) :- (debugging(A, C, D), (((option(output(F), E) -> memberchk(F, D)) ; (true)), (topic_to_string(A, B), ((option(search(G), E) -> sub_atom_icasechk(B, _, G)) ; (true))))))).
src(debug, (topic_to_string(A, B) :- (numbervars(A, 0, _, [singletons(true)]), term_string(A, B, [quoted(true), numbervars(true)])))).
src(debug, :-(multifile(:(prolog_debug_tools, ((debugging_hook) / 1))))).
src(debug, (:(prolog_debug_tools, debugging_hook(_)) :- (debugging(_, true, _) -> list_debug_topics([active(true)])))).
src(debug, (debug_message_context(+(A)) :- (current_prolog_flag(message_context, B), ((memberchk(A, B) -> (true)) ; (append(B, [A], C), set_prolog_flag(message_context, C)))))).
src(debug, (debug_message_context(-(A)) :- (current_prolog_flag(message_context, B), ((selectchk(A, B, C) -> set_prolog_flag(message_context, C)) ; (true))))).
src(debug, (debug(A, B, C) :- (debugging(A, true, D), ((!), print_debug(A, D, B, C))))).
src(debug, debug(_, _, _)).
src(debug, :-(multifile(:(prolog, ((debug_print_hook) / 3))))).
src(debug, (print_debug(_, _, _, _) :- (nb_current(prolog_debug_printing, true), (!)))).
src(debug, (print_debug(A, B, C, D) :- setup_call_cleanup(nb_setval(prolog_debug_printing, true), print_debug_guarded(A, B, C, D), nb_delete(prolog_debug_printing)))).
src(debug, (print_debug_guarded(A, _, B, C) :- (:(prolog, debug_print_hook(A, B, C)), (!)))).
src(debug, (print_debug_guarded(_, [], _, _) :- (!))).
src(debug, (print_debug_guarded(A, B, C, D) :- (phrase(:('$messages', translate_message(debug(C, D))), E), ((member(F, B), (debug_output(F, G), (with_output_to(G, print_message_lines(current_output, kind(debug(A)), E)), (fail)))) ; (true))))).
src(debug, (debug_output(user, user_error) :- (!))).
src(debug, (debug_output(A, A) :- (is_stream(A), (!)))).
src(debug, (debug_output(A, B) :- open(A, append, B, [close_on_abort(false), alias(A), buffer(line)]))).
src(debug, (assertion(A) :- (\+(\+(catch(A, B, assertion_failed(B, A)))), (!)))).
src(debug, (assertion(A) :- (assertion_failed(fail, A), (assertion_failed)))).
src(debug, (assertion_failed(A, B) :- (:(prolog, assertion_failed(A, B)), (!)))).
src(debug, (assertion_failed(unwind(_), _) :- (!))).
src(debug, (assertion_failed(A, _) :- (assertion_rethrow(A), ((!), throw(A))))).
src(debug, (assertion_failed(A, B) :- (print_message(error, assertion_failed(A, B)), (backtrace(10), ((current_prolog_flag(break_level, _) -> (trace)) ; throw(error(assertion_error(A, B), _))))))).
src(debug, assertion_failed).
src(debug, assertion_rethrow(time_limit_exceeded)).
src(debug, ((optimise_debug) :- ((current_prolog_flag(optimise_debug, true) -> (true)) ; ((current_prolog_flag(optimise_debug, default), current_prolog_flag(optimise, true)) -> (true))))).
src(debug, :-(multifile(:(system, ((goal_expansion) / 2))))).
src(debug, (:(system, goal_expansion(debug(A, _, _), true)) :- (((optimise_debug) -> (true)) ; (debug_topic(A), (fail))))).
src(debug, (:(system, goal_expansion(debugging(A), fail)) :- (((optimise_debug) -> (true)) ; (debug_topic(A), (fail))))).
src(debug, (:(system, goal_expansion(assertion(_), true)) :- (optimise_debug))).
src(debug, (:(system, goal_expansion(assume(_), true)) :- (print_message(informational, compatibility(renamed(((assume) / 1), ((assertion) / 1)))), (optimise_debug)))).
src(debug, :-(multifile(:(prolog, ((message) / 3))))).
src(debug, (:(prolog, message(assertion_failed(_, A))) --> [(('Assertion failed: ~q') - [A])])).
src(debug, (:(prolog, message(debug(A, B))) --> [(A - B)])).
src(debug, (:(prolog, message(debug_no_topic(A))) --> [(('~q: no matching debug topic (yet)') - [A])])).
src(debug, (debug_topic(debug_topic(_, A, false, _)) --> [(('~s~t -~35|') - [A])])).
src(debug, :-(multifile(:(sandbox, ((safe_meta) / 2))))).
src(debug, :(sandbox, safe_meta(:(prolog_debug, assertion(A)), [A]))).
src(debug, '$nowarn_autoload'(((debug) / 1), _)).
src(debug, '$nowarn_autoload'(((nodebug) / 1), _)).
src(debug, '$nowarn_autoload'(((debug) / 3), '$tabling')).
src(debug, '$nowarn_autoload'(((debugging) / 1), '$tabling')).
src(occurs, :-(module(occurs, [((contains_term) / 2), ((contains_var) / 2), ((free_of_term) / 2), ((free_of_var) / 2), ((occurrences_of_term) / 3), ((occurrences_of_var) / 3), ((sub_term) / 2), ((sub_var) / 2), ((sub_term_shared_variables) / 3)]))).
src(occurs, (contains_term(A, A) :- (!))).
src(occurs, (contains_term(A, B) :- (compound(B), (arg(_, B, C), (contains_term(A, C), (!)))))).
src(occurs, (contains_var(A, B) :- ((A == B), (!)))).
src(occurs, (contains_var(A, B) :- (compound(B), (arg(_, B, C), (contains_var(A, C), (!)))))).
src(occurs, (free_of_term(A, B) :- \+(contains_term(A, B)))).
src(occurs, (free_of_var(A, B) :- \+(contains_var(A, B)))).
src(occurs, (occurrences_of_term(A, B, C) :- count(sub_term(A, B), C))).
src(occurs, (occurrences_of_var(A, B, C) :- count(sub_var(A, B), C))).
src(occurs, sub_term(A, A)).
src(occurs, (sub_term(A, B) :- (compound(B), (arg(_, B, C), sub_term(A, C))))).
src(occurs, (sub_var(A, B) :- (A == B))).
src(occurs, (sub_var(A, B) :- (compound(B), (arg(_, B, C), sub_var(A, C))))).
src(occurs, (sub_term_shared_variables(A, B, C) :- (term_replace_first(B, A, true, D), (term_variables(D, E), (term_variables(A, F), intersection_eq(F, E, C)))))).
src(occurs, (term_replace_first(A, B, C, D) :- term_replace_(A, B, C, D, done(_)))).
src(occurs, (term_replace_(A, _, _, B, done(C)) :- ((C == (true)), ((!), (B = A))))).
src(occurs, (term_replace_(A, B, C, D, E) :- ((B == A), ((!), ((D = C), (((E = done(F)) -> (F = (true))) ; (true))))))).
src(occurs, (term_replace_(A, B, C, D, E) :- (compound(A), (compound_name_arity(A, F, G), ((G > 0), ((!), (compound_name_arity(D, F, G), term_replace_compound(1, G, A, B, C, D, E)))))))).
src(occurs, term_replace_(A, _, _, A, _)).
src(occurs, (term_replace_compound(A, B, C, D, E, F, G) :- ((A =< B), ((!), (arg(A, C, H), (arg(A, F, I), (term_replace_(H, D, E, I, G), ((J is (A + 1)), term_replace_compound(J, B, C, D, E, F, G))))))))).
src(occurs, term_replace_compound(_, _, _, _, _, _, _)).
src(occurs, intersection_eq([], _, [])).
src(occurs, (intersection_eq([A|B], C, D) :- ((member_eq(A, C) -> ((D = [A|E]), intersection_eq(B, C, E))) ; intersection_eq(B, C, D)))).
src(occurs, (member_eq(A, [B|C]) :- (((A == B) -> (true)) ; member_eq(A, C)))).
src(occurs, :-(meta_predicate(count(0, (-))))).
src(occurs, (count(A, B) :- ((C = count(0)), ((A, (arg(1, C, D), ((E is (D + 1)), (nb_setarg(1, C, E), (fail))))) ; arg(1, C, B))))).
src(basics, :-(module(dcg_basics, [((white) // 0), ((whites) // 0), ((blank) // 0), ((blanks) // 0), ((nonblank) // 1), ((nonblanks) // 1), ((blanks_to_nl) // 0), ((string) // 1), ((string_without) // 2), ((alpha_to_lower) // 1), ((digits) // 1), ((digit) // 1), ((integer) // 1), ((float) // 1), ((number) // 1), ((xdigits) // 1), ((xdigit) // 1), ((xinteger) // 1), ((prolog_var_name) // 1), ((csym) // 1), ((eol) // 0), ((eos) // 0), ((remainder) // 1), ((atom) // 1)]))).
src(basics, :-(use_module(library(lists)))).
src(basics, :-(use_module(library(error)))).
src(basics, (string_without(A, B) --> ({(string(A), ((!), string_codes(A, C)))}, list_string_without(C, B)))).
src(basics, (string_without(A, B) --> list_string_without(A, B))).
src(basics, (list_string_without(A, [B|C]) --> ([B], ({\+(memberchk(B, A))}, ((!), list_string_without(A, C)))))).
src(basics, (list_string_without(_, []) --> [])).
src(basics, (string([]) --> [])).
src(basics, (string([A|B]) --> ([A], string(B)))).
src(basics, ((blanks) --> ((blank), ((!), (blanks))))).
src(basics, ((blanks) --> [])).
src(basics, ((blank) --> ([A], {(nonvar(A), code_type(A, space))}))).
src(basics, (nonblanks([A|B]) --> ([A], ({code_type(A, graph)}, ((!), nonblanks(B)))))).
src(basics, (nonblanks([]) --> [])).
src(basics, (nonblank(A) --> ([A], {code_type(A, graph)}))).
src(basics, ((blanks_to_nl) --> ([10], (!)))).
src(basics, ((blanks_to_nl) --> ((blank), ((!), (blanks_to_nl))))).
src(basics, ((blanks_to_nl) --> (eos))).
src(basics, ((whites) --> ((white), ((!), (whites))))).
src(basics, ((whites) --> [])).
src(basics, ((white) --> ([A], {(nonvar(A), code_type(A, white))}))).
src(basics, (alpha_to_lower(A) --> ([B], {((nonvar(B) -> (code_type(B, alpha), code_type(B, to_upper(A)))) ; (A = B))}))).
src(basics, (digits([A|B]) --> (digit(A), ((!), digits(B))))).
src(basics, (digits([]) --> [])).
src(basics, (digit(A) --> ([A], {code_type(A, digit)}))).
src(basics, (integer(A, B, C) :- (nonvar(A), ((!), format(codes(B, C), '~d', [A]))))).
src(basics, (integer(A) --> (int_codes(B), {number_codes(A, B)}))).
src(basics, (int_codes([A, B|C]) --> (sign(A), ((!), (digit(B), digits(C)))))).
src(basics, (int_codes([A|B]) --> (digit(A), digits(B)))).
src(basics, (float(A, B, C) :- (float(A), ((!), with_output_to(codes(B, C), write(A)))))).
src(basics, (float(A) --> (number(A), {float(A)}))).
src(basics, (number(A, B, C) :- (number(A), ((!), format(codes(B, C), '~w', A))))).
src(basics, (number(A) --> ({var(A)}, ((!), (int_codes(B), (((((dot), (digit(C), digits(D))) -> {(E = [46, C|D])}) ; {(E = [])}), ((((exp) -> (int_codes(F), {(G = [101|F])})) ; {(G = [])}), {(append([B, E, G], H), number_codes(A, H))}))))))).
src(basics, (number(A) --> {type_error(number, A)})).
src(basics, (sign(45) --> [45])).
src(basics, (sign(43) --> [43])).
src(basics, ((dot) --> [46])).
src(basics, ((exp) --> [101])).
src(basics, ((exp) --> [69])).
src(basics, (xinteger(A, B, C) :- (integer(A), ((!), format(codes(B, C), '~16r', [A]))))).
src(basics, (xinteger(A) --> (sign(B), ((!), (xdigit(C), (xdigits(D), {(mkval([C|D], 16, E), (((B == 45) -> (A is -(E))) ; (A = E)))})))))).
src(basics, (xinteger(A) --> (xdigit(B), (xdigits(C), {mkval([B|C], 16, A)})))).
src(basics, (xdigit(A) --> ([B], {code_type(B, xdigit(A))}))).
src(basics, (xdigits([A|B]) --> (xdigit(A), ((!), xdigits(B))))).
src(basics, (xdigits([]) --> [])).
src(basics, (mkval([A|B], C, D) :- mkval(B, C, A, D))).
src(basics, mkval([], _, A, A)).
src(basics, (mkval([A|B], C, D, E) :- ((F is ((D * C) + A)), mkval(B, C, F, E)))).
src(basics, ((eol) --> ([10], (!)))).
src(basics, ((eol) --> ([13, 10], (!)))).
src(basics, ((eol) --> (eos))).
src(basics, eos([], [])).
src(basics, remainder(A, A, [])).
src(basics, (prolog_var_name(A) --> ([B], ({code_type(B, prolog_var_start)}, ((!), (prolog_id_cont(C), {atom_codes(A, [B|C])})))))).
src(basics, (prolog_id_cont([A|B]) --> ([A], ({code_type(A, prolog_identifier_continue)}, ((!), prolog_id_cont(B)))))).
src(basics, (prolog_id_cont([]) --> [])).
src(basics, (csym(A, B, C) :- (nonvar(A), format(codes(B, C), '~w', [A])))).
src(basics, (csym(A) --> ([B], ({code_type(B, csymf)}, (csyms(C), {atom_codes(A, [B|C])}))))).
src(basics, (csyms([A|B]) --> ([A], ({code_type(A, csym)}, ((!), csyms(B)))))).
src(basics, (csyms([]) --> [])).
src(basics, (atom(A, B, C) :- (must_be(ground, A), format(codes(B, C), '~w', [A])))).
src(readutil, :-(module(read_util, [((read_line_to_codes) / 2), ((read_line_to_codes) / 3), ((read_stream_to_codes) / 2), ((read_stream_to_codes) / 3), ((read_file_to_codes) / 3), ((read_line_to_string) / 2), ((read_file_to_string) / 3), ((read_file_to_terms) / 3)]))).
src(readutil, :-(autoload(library(error), [((must_be) / 2)]))).
src(readutil, :-(autoload(library(option), [((option) / 3)]))).
src(readutil, :-(predicate_options(((read_file_to_codes) / 3), 3, [tail(list_or_partial_list), pass_to(:(system, ((open) / 4)), 4)]))).
src(readutil, :-(predicate_options(((read_file_to_string) / 3), 3, [pass_to(:(system, ((open) / 4)), 4)]))).
src(readutil, :-(predicate_options(((read_file_to_terms) / 3), 3, [tail(list_or_partial_list), pass_to(((read_stream_to_terms) / 4), 4), pass_to(:(system, ((absolute_file_name) / 3)), 3), pass_to(:(system, ((open) / 4)), 4)]))).
src(readutil, :-(predicate_options(((read_stream_to_terms) / 4), 4, [pass_to(((read_term) / 3), 3)]))).
src(readutil, :-(volatile((((read_line_to_codes) / 2), (((read_line_to_codes) / 3), (((read_stream_to_codes) / 2), ((read_stream_to_codes) / 3))))))).
src(readutil, ((link_foreign) :- (context_module(A), (catch(:('$syspreds', use_foreign_library_noi(:(A, foreign(readutil)))), error(_, _), fail), (!))))).
src(readutil, ((link_foreign) :- (assertz((read_line_to_codes(A, B) :- pl_read_line_to_codes(A, B))), (assertz((read_line_to_codes(A, B, C) :- pl_read_line_to_codes(A, B, C))), (assertz((read_stream_to_codes(A, D) :- pl_read_stream_to_codes(A, D))), (assertz((read_stream_to_codes(A, D, C) :- pl_read_stream_to_codes(A, D, C))), compile_predicates([((read_line_to_codes) / 2), ((read_line_to_codes) / 3), ((read_stream_to_codes) / 2), ((read_stream_to_codes) / 3)]))))))).
src(readutil, :-(initialization(link_foreign, now))).
src(readutil, (pl_read_line_to_codes(A, B) :- (get_code(A, C), ((((C == (-1)) -> (D = (end_of_file))) ; read_1line_to_codes(C, A, D)), (B = D))))).
src(readutil, (read_1line_to_codes((-1), _, []) :- (!))).
src(readutil, (read_1line_to_codes(10, _, []) :- (!))).
src(readutil, (read_1line_to_codes(13, A, B) :- ((!), (get_code(A, C), read_1line_to_codes(C, A, B))))).
src(readutil, (read_1line_to_codes(A, B, [A|C]) :- (get_code(B, D), read_1line_to_codes(D, B, C)))).
src(readutil, (pl_read_line_to_codes(A, B, C) :- (get_code(A, D), (read_line_to_codes(D, A, E, C), (B = E))))).
src(readutil, (read_line_to_codes((-1), _, A, A) :- ((!), (A = [])))).
src(readutil, (read_line_to_codes(10, _, [10|A], A) :- (!))).
src(readutil, (read_line_to_codes(A, B, [A|C], D) :- (get_code(B, E), read_line_to_codes(E, B, C, D)))).
src(readutil, (read_line_to_string(A, B) :- (read_string(A, '\n', '\r', C, D), (((C \== (-1)) -> (B = D)) ; (((D == []) -> (B = (end_of_file))) ; (B = D)))))).
src(readutil, (pl_read_stream_to_codes(A, B) :- pl_read_stream_to_codes(A, B, []))).
src(readutil, (pl_read_stream_to_codes(A, B, C) :- (get_code(A, D), (read_stream_to_codes(D, A, E, C), (B = E))))).
src(readutil, (read_stream_to_codes((-1), _, A, A) :- (!))).
src(readutil, (read_stream_to_codes(A, B, [A|C], D) :- (get_code(B, E), read_stream_to_codes(E, B, C, D)))).
src(readutil, (read_stream_to_terms(A, B, C, D) :- (read_term(A, E, D), (read_stream_to_terms(E, A, F, C, D), (B = F))))).
src(readutil, (read_stream_to_terms(end_of_file, _, A, A, _) :- (!))).
src(readutil, (read_stream_to_terms(A, B, [A|C], D, E) :- (read_term(B, F, E), read_stream_to_terms(F, B, C, D, E)))).
src(readutil, (read_file_to_codes(A, B, C) :- (must_be(list, C), (option(tail(D), C, []), (absolute_file_name(A, [access(read)|C], E), setup_call_cleanup(open(E, read, F, C), read_stream_to_codes(F, B, D), close(F))))))).
src(readutil, (read_file_to_string(A, B, C) :- (must_be(list, C), (absolute_file_name(A, [access(read)|C], D), setup_call_cleanup(open(D, read, E, C), read_string(E, _, B), close(E)))))).
src(readutil, (read_file_to_terms(A, B, C) :- (must_be(list, C), (option(tail(D), C, []), (absolute_file_name(A, [access(read)|C], E), setup_call_cleanup(open(E, read, F, C), read_stream_to_terms(F, B, D, C), close(F))))))).
src(prolog_xref, :-(module(prolog_xref, [((xref_source) / 1), ((xref_source) / 2), ((xref_called) / 3), ((xref_called) / 4), ((xref_called) / 5), ((xref_defined) / 3), ((xref_definition_line) / 2), ((xref_exported) / 2), ((xref_module) / 2), ((xref_uses_file) / 3), ((xref_op) / 2), ((xref_prolog_flag) / 4), ((xref_comment) / 3), ((xref_comment) / 4), ((xref_object_comment) / 4), ((xref_object_signature) / 3), ((xref_mode) / 3), ((xref_option) / 2), ((xref_clean) / 1), ((xref_current_source) / 1), ((xref_done) / 2), ((xref_built_in) / 1), ((xref_source_file) / 3), ((xref_source_file) / 4), ((xref_public_list) / 3), ((xref_public_list) / 4), ((xref_public_list) / 6), ((xref_public_list) / 7), ((xref_meta) / 3), ((xref_meta) / 2), ((xref_hook) / 1), ((xref_used_class) / 2), ((xref_defined_class) / 3)]))).
src(prolog_xref, :-(autoload(library(apply), [((maplist) / 2), ((partition) / 4), ((maplist) / 3)]))).
src(prolog_xref, :-(use_module(library(debug), [((debug) / 3)]))).
src(prolog_xref, :-(autoload(library(dialect), [((expects_dialect) / 1)]))).
src(prolog_xref, :-(autoload(library(error), [((must_be) / 2), ((instantiation_error) / 1)]))).
src(prolog_xref, :-(autoload(library(lists), [((member) / 2), ((append) / 2), ((append) / 3), ((select) / 3)]))).
src(prolog_xref, :-(autoload(library(operators), [((push_op) / 3)]))).
src(prolog_xref, :-(autoload(library(option), [((option) / 2), ((option) / 3)]))).
src(prolog_xref, :-(autoload(library(ordsets), [((ord_intersect) / 2), ((ord_intersection) / 3)]))).
src(prolog_xref, :-(autoload(library(prolog_code), [((pi_head) / 2)]))).
src(prolog_xref, :-(autoload(library(prolog_source), [((prolog_canonical_source) / 2), ((prolog_open_source) / 2), ((prolog_close_source) / 1), ((prolog_read_source_term) / 4), ((prolog_file_directives) / 3)]))).
src(prolog_xref, :-(if(exists_source(library(shlib))))).
src(prolog_xref, :-(autoload(library(shlib), [((current_foreign_library) / 2)]))).
src(prolog_xref, :-(endif)).
src(prolog_xref, :-(autoload(library(solution_sequences), [((distinct) / 2), ((limit) / 2)]))).
src(prolog_xref, :-(if(exists_source(library(pldoc))))).
src(prolog_xref, :-(use_module(library(pldoc), []))).
src(prolog_xref, :-(use_module(library(((pldoc) / (doc_process)))))).
src(prolog_xref, :-(endif)).
src(prolog_xref, :-(predicate_options(((xref_source) / 2), 2, [silent(boolean), module(atom), register_called(oneof([all, non_iso, non_built_in])), comments(oneof([store, collect, ignore])), process_include(boolean), stream(stream)]))).
src(prolog_xref, :-(dynamic((((called) / 5), (((dynamic) / 3), (((thread_local) / 3), (((multifile) / 3), (((public) / 3), (((declared) / 4), (((defined) / 3), (((meta_goal) / 3), (((foreign) / 3), (((constraint) / 3), (((imported) / 3), (((exported) / 2), (((xmodule) / 2), (((uses_file) / 3), (((xop) / 2), (((source) / 2), (((used_class) / 2), (((defined_class) / 5), (((mode) / 2), (((xoption) / 2), (((xflag) / 4), (((grammar_rule) / 2), (((module_comment) / 3), (((pred_comment) / 4), (((pred_comment_link) / 3), (((pred_mode) / 3), (((object_comment) / 4), ((object_signature) / 3))))))))))))))))))))))))))))))).
src(prolog_xref, :-(create_prolog_flag(xref, false, [type(boolean)]))).
src(prolog_xref, :-(predicate_options(((xref_source_file) / 4), 4, [file_type(oneof([txt, prolog, directory])), silent(boolean)]))).
src(prolog_xref, :-(predicate_options(((xref_public_list) / 3), 3, [path(-(atom)), module(-(atom)), exports(-(list(any))), public(-(list(any))), meta(-(list(any))), silent(boolean)]))).
src(prolog_xref, :-(multifile((:(prolog, ((called_by) / 4)), (:(prolog, ((called_by) / 2)), (:(prolog, ((meta_goal) / 2)), (:(prolog, ((hook) / 1)), (:(prolog, ((generated_predicate) / 1)), (:(prolog, ((no_autoload_module) / 1)), :(prolog, ((xref_source_time) / 2))))))))))).
src(prolog_xref, :-(meta_predicate(:(prolog, generated_predicate((:)))))).
src(prolog_xref, :-(meta_predicate(process_predicates(2, (+), (+))))).
src(prolog_xref, (hide_called(A, B) :- (xoption(B, register_called(C)), ((!), mode_hide_called(C, A))))).
src(prolog_xref, (hide_called(A, _) :- mode_hide_called(non_built_in, A))).
src(prolog_xref, (mode_hide_called(all, _) :- ((!), (fail)))).
src(prolog_xref, (mode_hide_called(non_iso, :(_, A)) :- (goal_name_arity(A, B, C), (current_predicate(:(system, (B / C))), predicate_property(:(system, A), iso))))).
src(prolog_xref, (mode_hide_called(non_built_in, :(_, A)) :- (goal_name_arity(A, B, C), (current_predicate(:(system, (B / C))), predicate_property(:(system, A), built_in))))).
src(prolog_xref, (mode_hide_called(non_built_in, :(A, B)) :- (goal_name_arity(B, C, D), (current_predicate(:(A, (C / D))), predicate_property(:(A, B), built_in))))).
src(prolog_xref, (system_predicate(A) :- (goal_name_arity(A, B, C), (current_predicate(:(system, (B / C))), (predicate_property(:(system, A), built_in), (!)))))).
src(prolog_xref, (verbose(A) :- \+(xoption(A, silent(true))))).
src(prolog_xref, :-(thread_local(((xref_input) / 2)))).
src(prolog_xref, (xref_source(A) :- xref_source(A, []))).
src(prolog_xref, (xref_source(A, B) :- (prolog_canonical_source(A, C), ((last_modified(A, D) -> ((source(C, D) -> (true)) ; (xref_clean(C), (assert(source(C, D)), do_xref(C, B))))) ; (xref_clean(C), (get_time(E), (assert(source(C, E)), do_xref(C, B)))))))).
src(prolog_xref, (do_xref(A, B) :- (must_be(list, B), setup_call_cleanup(xref_setup(A, C, B, D), collect(A, A, C, B), (xref_cleanup(D), (retractall(deferred_meta_call(_, _, A, _)), retractall(qp_foreign_head(_, A, _)))))))).
src(prolog_xref, (last_modified(A, B) :- (:(prolog, xref_source_time(A, B)), (!)))).
src(prolog_xref, (last_modified(A, B) :- (atom(A), (\+(is_global_url(A)), (exists_file(A), time_file(A, B)))))).
src(prolog_xref, (is_global_url(A) :- (sub_atom(A, B, _, _, ://), ((!), ((B > 1), (sub_atom(A, 0, B, _, C), (atom_codes(C, D), maplist(between(97, 122), D)))))))).
src(prolog_xref, (xref_setup(A, B, C, state(D, E, F, [G|H])) :- (maplist(assert_option(A), C), (assert_default_options(A), (current_prolog_flag(emulated_dialect, E), (((option(stream(I), C) -> ((B = I), (D = (true)))) ; (prolog_open_source(A, B), (D = prolog_close_source(B)))), (set_initial_mode(B, C), (asserta(xref_input(A, B), G), (set_xref(F), ((verbose(A) -> (H = [])) ; (asserta((:(user, thread_message_hook(_, J, _)) :- hide_message(J)), K), (H = [K])))))))))))).
src(prolog_xref, hide_message(warning)).
src(prolog_xref, hide_message(error)).
src(prolog_xref, hide_message(informational)).
src(prolog_xref, (assert_option(_, A) :- (var(A), ((!), instantiation_error(A))))).
src(prolog_xref, (assert_option(A, silent(B)) :- ((!), (must_be(boolean, B), assert(xoption(A, silent(B))))))).
src(prolog_xref, (assert_option(A, register_called(B)) :- ((!), (must_be(oneof([all, non_iso, non_built_in]), B), assert(xoption(A, register_called(B))))))).
src(prolog_xref, (assert_option(A, comments(B)) :- ((!), (must_be(oneof([store, collect, ignore]), B), assert(xoption(A, comments(B))))))).
src(prolog_xref, (assert_option(A, module(B)) :- ((!), (must_be(atom, B), assert(xoption(A, module(B))))))).
src(prolog_xref, (assert_option(A, process_include(B)) :- ((!), (must_be(boolean, B), assert(xoption(A, process_include(B))))))).
src(prolog_xref, assert_option(_, _)).
src(prolog_xref, (assert_default_options(A) :- ((xref_option_default(B), (generalise_term(B, C), (((xoption(A, C) -> (true)) ; assertz(xoption(A, B))), (fail)))) ; (true)))).
src(prolog_xref, xref_option_default(silent(false))).
src(prolog_xref, xref_option_default(register_called(non_built_in))).
src(prolog_xref, xref_option_default(comments(collect))).
src(prolog_xref, xref_option_default(process_include(true))).
src(prolog_xref, (xref_cleanup(state(A, B, C, D)) :- (call(A), (set_prolog_flag(emulated_dialect, B), (set_prolog_flag(xref, C), maplist(erase, D)))))).
src(prolog_xref, (set_xref(A) :- (current_prolog_flag(xref, A), set_prolog_flag(xref, true)))).
src(prolog_xref, :-(meta_predicate(with_xref(0)))).
src(prolog_xref, (with_xref(A) :- setup_call_cleanup(push_prolog_flag(xref, true), A, pop_prolog_flag(xref)))).
src(prolog_xref, (set_initial_mode(_, A) :- (option(module(B), A), ((!), '$set_source_module'(B))))).
src(prolog_xref, (set_initial_mode(A, _) :- (stream_property(A, file_name(B)), (source_file_property(B, load_context(C, _, D)), ((!), ('$set_source_module'(C), ((option(dialect(E), D) -> expects_dialect(E)) ; (true)))))))).
src(prolog_xref, (set_initial_mode(_, _) :- '$set_source_module'(user))).
src(prolog_xref, (xref_input_stream(A) :- (xref_input(_, B), ((!), (A = B))))).
src(prolog_xref, (xref_push_op(A, B, C, D) :- ('$current_source_module'(E), (strip_module(:(E, D), F, G), (((is_list(G), (G \== [])) -> maplist(push_op(A, B, C, F), G)) ; push_op(A, B, C, F, G)))))).
src(prolog_xref, (push_op(A, B, C, D, E) :- (strip_module(:(D, E), F, G), ((H = :(F, G)), (valid_op(op(B, C, H)), (push_op(B, C, H), (assert_op(A, op(B, C, H)), debug(xref(op), ':- ~w.', [op(B, C, H)])))))))).
src(prolog_xref, (valid_op(op(A, B, :(C, D))) :- (atom(C), (valid_op_name(D), (integer(A), (between(0, 1200, A), (atom(B), op_type(B)))))))).
src(prolog_xref, (valid_op_name(A) :- (atom(A), (!)))).
src(prolog_xref, (valid_op_name(A) :- (A == []))).
src(prolog_xref, op_type(xf)).
src(prolog_xref, op_type(yf)).
src(prolog_xref, op_type(fx)).
src(prolog_xref, op_type(fy)).
src(prolog_xref, op_type(xfx)).
src(prolog_xref, op_type(xfy)).
src(prolog_xref, op_type(yfx)).
src(prolog_xref, (xref_set_prolog_flag(A, B, C, D) :- (atom(A), ((!), assertz(xflag(A, B, C, D)))))).
src(prolog_xref, xref_set_prolog_flag(_, _, _, _)).
src(prolog_xref, (xref_clean(A) :- (prolog_canonical_source(A, B), (retractall(called(_, B, _, _, _)), (retractall(dynamic(_, B, C)), (retractall(multifile(_, B, C)), (retractall(public(_, B, C)), (retractall(declared(_, _, B, C)), (retractall(defined(_, B, C)), (retractall(meta_goal(_, _, B)), (retractall(foreign(_, B, C)), (retractall(constraint(_, B, C)), (retractall(imported(_, B, _)), (retractall(exported(_, B)), (retractall(uses_file(_, B, _)), (retractall(xmodule(_, B)), (retractall(xop(B, _)), (retractall(grammar_rule(_, B)), (retractall(xoption(B, _)), (retractall(xflag(_, _, B, C)), (retractall(source(B, _)), (retractall(used_class(_, B)), (retractall(defined_class(_, _, _, B, _)), (retractall(mode(_, B)), (retractall(module_comment(B, _, _)), (retractall(pred_comment(_, B, _, _)), (retractall(pred_comment_link(_, B, _)), (retractall(pred_mode(_, B, _)), (retractall(object_comment(_, B, _, _)), retractall(object_signature(_, B, _))))))))))))))))))))))))))))))).
src(prolog_xref, (xref_current_source(A) :- source(A, _))).
src(prolog_xref, (xref_done(A, B) :- (prolog_canonical_source(A, C), source(C, B)))).
src(prolog_xref, (xref_called(A, B, C) :- xref_called(A, B, C, _))).
src(prolog_xref, (xref_called(A, B, C, D) :- (canonical_source(A, E), distinct((B - C), called(B, E, C, D, _))))).
src(prolog_xref, (xref_called(A, B, C, D, E) :- (canonical_source(A, F), called(B, F, C, D, E)))).
src(prolog_xref, (xref_defined(A, B, C) :- (nonvar(A), ((!), (canonical_source(A, D), xref_defined2(C, D, B)))))).
src(prolog_xref, (xref_defined(A, B, C) :- (xref_defined2(C, D, B), canonical_source(A, D)))).
src(prolog_xref, (xref_defined2(dynamic(A), B, C) :- dynamic(C, B, A))).
src(prolog_xref, (xref_defined2(thread_local(A), B, C) :- thread_local(C, B, A))).
src(prolog_xref, (xref_defined2(multifile(A), B, C) :- multifile(C, B, A))).
src(prolog_xref, (xref_defined2(public(A), B, C) :- public(C, B, A))).
src(prolog_xref, (xref_defined2(local(A), B, C) :- defined(C, B, A))).
src(prolog_xref, (xref_defined2(foreign(A), B, C) :- foreign(C, B, A))).
src(prolog_xref, (xref_defined2(constraint(A), B, C) :- ((constraint(C, B, A) -> (true)) ; declared(C, chr_constraint, B, A)))).
src(prolog_xref, (xref_defined2(imported(A), B, C) :- imported(C, B, A))).
src(prolog_xref, (xref_defined2(dcg, A, B) :- grammar_rule(B, A))).
src(prolog_xref, xref_definition_line(local(A), A)).
src(prolog_xref, xref_definition_line(dynamic(A), A)).
src(prolog_xref, xref_definition_line(thread_local(A), A)).
src(prolog_xref, xref_definition_line(multifile(A), A)).
src(prolog_xref, xref_definition_line(public(A), A)).
src(prolog_xref, xref_definition_line(constraint(A), A)).
src(prolog_xref, xref_definition_line(foreign(A), A)).
src(prolog_xref, (xref_exported(A, B) :- (prolog_canonical_source(A, C), exported(B, C)))).
src(prolog_xref, (xref_module(A, B) :- (nonvar(A), ((!), (prolog_canonical_source(A, C), xmodule(B, C)))))).
src(prolog_xref, (xref_module(A, B) :- (xmodule(B, C), prolog_canonical_source(A, C)))).
src(prolog_xref, (xref_uses_file(A, B, C) :- (prolog_canonical_source(A, D), uses_file(B, D, C)))).
src(prolog_xref, (xref_op(A, B) :- (prolog_canonical_source(A, C), xop(C, B)))).
src(prolog_xref, (xref_prolog_flag(A, B, C, D) :- (prolog_canonical_source(A, E), xflag(B, C, E, D)))).
src(prolog_xref, (xref_built_in(A) :- system_predicate(A))).
src(prolog_xref, (xref_used_class(A, B) :- (prolog_canonical_source(A, C), used_class(B, C)))).
src(prolog_xref, (xref_defined_class(A, B, local(C, D, E)) :- (prolog_canonical_source(A, F), (defined_class(B, D, E, F, C), integer(C))))).
src(prolog_xref, (xref_defined_class(A, B, file(C)) :- (prolog_canonical_source(A, D), defined_class(B, _, _, D, file(C))))).
src(prolog_xref, :-(thread_local((((current_cond) / 1), (((source_line) / 1), (((current_test_unit) / 2), (((deferred_meta_call) / 4), ((qp_foreign_head) / 3)))))))).
src(prolog_xref, (current_source_line(A) :- (source_line(B), ((!), (A = B))))).
src(prolog_xref, (collect(A, B, C, D) :- ((((A == B) -> (E = F)) ; (E = :(B, F))), (((current_prolog_flag(xref_store_comments, G) -> (true)) ; (G = (false))), (option(comments(H), D, collect), ((((H == (ignore)) -> ((I = []), (J = []))) ; (((H == (store)) -> ((I = [process_comment(true)]), ((J = []), set_prolog_flag(xref_store_comments, true)))) ; (I = [comments(J)]))), ((repeat), ((K = error(_, _)), (catch(prolog_read_source_term(C, L, M, [term_position(N), variable_names(O)|I]), K, report_syntax_error(K, A, [])), (update_condition(L), (stream_position_data(line_count, N, F), (setup_call_cleanup(asserta(source_line(E), P), catch(process(M, J, L, O, N, A, Q), K, print_message(error, K)), erase(P)), ((Q == (true)), ((!), set_prolog_flag(xref_store_comments, G))))))))))))))).
src(prolog_xref, (report_syntax_error(_, _, A) :- (option(silent(true), A), ((!), (fail))))).
src(prolog_xref, (report_syntax_error(A, B, _) :- (((verbose(B) -> print_message(error, A)) ; (true)), (fail)))).
src(prolog_xref, (update_condition(:-(A)) :- ((!), update_cond(A)))).
src(prolog_xref, update_condition(_)).
src(prolog_xref, (update_cond(if(A)) :- ((!), asserta(current_cond(A))))).
src(prolog_xref, (update_cond(else) :- (retract(current_cond(A)), ((!), assert(current_cond(\+(A))))))).
src(prolog_xref, (update_cond(elif(A)) :- (retract(current_cond(B)), ((!), assert(current_cond((\+(B), A))))))).
src(prolog_xref, (update_cond(endif) :- (retract(current_cond(_)), (!)))).
src(prolog_xref, update_cond(_)).
src(prolog_xref, (current_condition(A) :- (\+(current_cond(_)), ((!), (A = (true)))))).
src(prolog_xref, (current_condition(A) :- (findall(B, current_cond(B), C), list_to_conj(C, A)))).
src(prolog_xref, list_to_conj([], true)).
src(prolog_xref, (list_to_conj([A], A) :- (!))).
src(prolog_xref, (list_to_conj([A|B], (A, C)) :- list_to_conj(B, C))).
src(prolog_xref, (process([], A, B, C, D, E, false) :- ((!), (process_nil_expanded(B, E), xref_comments(A, D, B, C, E))))).
src(prolog_xref, (process(A, B, C, D, E, F, G) :- (is_list(A), ((!), ((((member(H, A), (process(H, C, F), (H == (end_of_file)))) -> (G = (true))) ; (G = (false))), xref_comments(B, E, C, D, F)))))).
src(prolog_xref, (process(end_of_file, _, _, _, _, _, true) :- (!))).
src(prolog_xref, (process(A, B, C, D, E, F, false) :- (process(A, C, F), xref_comments(B, E, C, D, F)))).
src(prolog_xref, (process_nil_expanded(:-(pce_class_directive(A)), B) :- ((!), (current_source_line(C), assert_called(B, '<directive>'(C), A, C))))).
src(prolog_xref, process_nil_expanded(_, _)).
src(prolog_xref, (process(_, A, _) :- (ignore_raw_term(A), (!)))).
src(prolog_xref, (process((A :- B), (C --> _), D) :- (pi_head((E / F), A), (pi_head((E / G), C), ((F =:= (G + 2)), ((!), (assert_grammar_rule(D, A), process((A :- B), D)))))))).
src(prolog_xref, (process(A, _, B) :- process(A, B))).
src(prolog_xref, ignore_raw_term(:-(predicate_options(_, _, _)))).
src(prolog_xref, (process(A, _) :- (var(A), (!)))).
src(prolog_xref, (process(end_of_file, _) :- (!))).
src(prolog_xref, (process(:-(A), B) :- ((!), (process_directive(A, B), (!))))).
src(prolog_xref, (process(?-(A), B) :- ((!), (process_directive(A, B), (!))))).
src(prolog_xref, (process((A :- B), C) :- ((!), (assert_defined(C, A), process_body(B, A, C))))).
src(prolog_xref, (process(=>(A, B), C) :- ((!), (((nonvar(A), (A = (D, E))) -> (assert_defined(C, D), (process_body(E, D, C), process_body(B, D, C)))) ; (assert_defined(C, A), process_body(B, A, C)))))).
src(prolog_xref, (process(?=>(A, B), C) :- ((!), (assert_defined(C, A), process_body(B, A, C))))).
src(prolog_xref, (process(:('$source_location'(_, _), A), B) :- ((!), process(A, B)))).
src(prolog_xref, (process(A, B) :- (process_chr(A, B), (!)))).
src(prolog_xref, (process(:(A, (B :- C)), D) :- ((!), process((:(A, B) :- :(A, C)), D)))).
src(prolog_xref, (process(A, B) :- (assert_defined(B, A), qp_foreign_declaration(A, B)))).
src(prolog_xref, (qp_foreign_declaration(foreign(_, A), B) :- ((!), qp_foreign_head(A, B)))).
src(prolog_xref, (qp_foreign_declaration(foreign(_, _, A), B) :- ((!), qp_foreign_head(A, B)))).
src(prolog_xref, qp_foreign_declaration(_, _)).
src(prolog_xref, (qp_foreign_head(A, B) :- (callable(A), ((!), (generalise(A, C), (current_source_line(D), assertz(qp_foreign_head(C, B, D)))))))).
src(prolog_xref, qp_foreign_head(_, _)).
src(prolog_xref, (process_qp_foreign(A) :- forall(retract(qp_foreign_head(B, A, C)), ((foreign(B, A, _) -> (true)) ; assert(foreign(B, A, C)))))).
src(prolog_xref, xref_comments([], _, _, _, _)).
src(prolog_xref, :-(if(current_predicate(((parse_comment) / 5))))).
src(prolog_xref, (xref_comments([(A - B)|C], D, E, F, G) :- (((A @> D) -> (true)) ; (stream_position_data(line_count, A, H), ((I = :(G, H)), (((last_comment(C, D) -> (J = E)) ; (true)), (((parse_comment(B, I, J, F, K) -> assert_comments(K, G)) ; (true)), xref_comments(C, D, E, F, G)))))))).
src(prolog_xref, last_comment([], _)).
src(prolog_xref, (last_comment([(A - _)|_], B) :- (A @> B))).
src(prolog_xref, assert_comments([], _)).
src(prolog_xref, (assert_comments([A|B], C) :- (assert_comment(A, C), assert_comments(B, C)))).
src(prolog_xref, (assert_comment(section(A, B, C), D) :- (((A = module(_)) -> assertz(module_comment(D, B, C))) ; (true)))).
src(prolog_xref, (assert_comment(predicate(A, B, C), D) :- (pi_to_head(A, D, E), assertz(pred_comment(E, D, B, C))))).
src(prolog_xref, (assert_comment(link(A, B), C) :- (pi_to_head(A, C, D), (pi_to_head(B, C, E), assertz(pred_comment_link(D, C, E)))))).
src(prolog_xref, (assert_comment(mode(A, B), C) :- assertz(pred_mode(A, C, B)))).
src(prolog_xref, (assert_comment(object(A, B, C), D) :- assertz(object_comment(A, D, B, C)))).
src(prolog_xref, (assert_comment(signature(A, B), C) :- assertz(object_signature(A, C, B)))).
src(prolog_xref, (pi_to_head(A, B, C) :- (pi_to_head(A, D), (((D = :(_, _)) -> (strip_module(D, E, F), ((xmodule(E, B) -> (C = F)) ; (C = :(E, F))))) ; (C = D))))).
src(prolog_xref, :-(endif)).
src(prolog_xref, (xref_comment(A, B, C) :- (canonical_source(A, D), module_comment(D, B, C)))).
src(prolog_xref, (xref_comment(A, B, C, D) :- (canonical_source(A, E), (pred_comment(B, E, C, D) ; (pred_comment_link(B, E, F), pred_comment(F, E, C, D)))))).
src(prolog_xref, (xref_object_comment(A, B, C, D) :- (canonical_source(A, E), object_comment(B, E, C, D)))).
src(prolog_xref, (xref_object_signature(A, B, C) :- (canonical_source(A, D), object_signature(B, D, C)))).
src(prolog_xref, (xref_mode(A, B, C) :- (canonical_source(A, D), pred_mode(B, D, C)))).
src(prolog_xref, (xref_option(A, B) :- (canonical_source(A, C), xoption(C, B)))).
src(prolog_xref, (process_directive(A, _) :- (var(A), (!)))).
src(prolog_xref, (process_directive(A, _) :- (debug(xref(directive), 'Processing :- ~q', [A]), (fail)))).
src(prolog_xref, (process_directive((A, B), C) :- ((!), (process_directive(A, C), process_directive(B, C))))).
src(prolog_xref, (process_directive(A, B) :- (is_list(A), ((!), process_directive(consult(A), B))))).
src(prolog_xref, (process_directive(use_module(A, B), C) :- process_use_module2(A, B, C, false))).
src(prolog_xref, (process_directive(autoload(A, B), C) :- process_use_module2(A, B, C, false))).
src(prolog_xref, (process_directive(require(A), B) :- process_requires(A, B))).
src(prolog_xref, (process_directive(expects_dialect(A), B) :- (process_directive(use_module(library(((dialect) / A))), B), expects_dialect(A)))).
src(prolog_xref, (process_directive(reexport(A, B), C) :- process_use_module2(A, B, C, true))).
src(prolog_xref, (process_directive(reexport(A), B) :- process_use_module(A, B, true))).
src(prolog_xref, (process_directive(autoload(A), B) :- process_use_module(A, B, false))).
src(prolog_xref, (process_directive(use_module(A), B) :- process_use_module(A, B, false))).
src(prolog_xref, (process_directive(consult(A), B) :- process_use_module(A, B, false))).
src(prolog_xref, (process_directive(ensure_loaded(A), B) :- process_use_module(A, B, false))).
src(prolog_xref, (process_directive(load_files(A, _), B) :- process_use_module(A, B, false))).
src(prolog_xref, (process_directive(include(A), B) :- process_include(A, B))).
src(prolog_xref, (process_directive(dynamic(A), B) :- process_predicates(assert_dynamic, A, B))).
src(prolog_xref, (process_directive(dynamic(A, _), B) :- process_predicates(assert_dynamic, A, B))).
src(prolog_xref, (process_directive(thread_local(A), B) :- process_predicates(assert_thread_local, A, B))).
src(prolog_xref, (process_directive(multifile(A), B) :- process_predicates(assert_multifile, A, B))).
src(prolog_xref, (process_directive(public(A), B) :- process_predicates(assert_public, A, B))).
src(prolog_xref, (process_directive(export(A), B) :- process_predicates(assert_export, A, B))).
src(prolog_xref, (process_directive(import(A), B) :- process_import(A, B))).
src(prolog_xref, (process_directive(module(A, B), C) :- (assert_module(C, A), assert_module_export(C, B)))).
src(prolog_xref, (process_directive(module(A, B, C), D) :- (assert_module(D, A), (assert_module_export(D, B), assert_module3(C, D))))).
src(prolog_xref, (process_directive(begin_tests(A, _), B) :- enter_test_unit(A, B))).
src(prolog_xref, (process_directive(begin_tests(A), B) :- enter_test_unit(A, B))).
src(prolog_xref, (process_directive(end_tests(A), B) :- leave_test_unit(A, B))).
src(prolog_xref, (process_directive('$set_source_module'(system), A) :- assert_module(A, system))).
src(prolog_xref, (process_directive(pce_begin_class_definition(A, B, C, D), E) :- assert_defined_class(E, A, B, C, D))).
src(prolog_xref, (process_directive(pce_autoload(A, B), C) :- assert_defined_class(C, A, imported_from(B)))).
src(prolog_xref, (process_directive(op(A, B, C), D) :- xref_push_op(D, A, B, C))).
src(prolog_xref, (process_directive(set_prolog_flag(A, B), C) :- ((((A == (character_escapes)) -> set_prolog_flag(character_escapes, B)) ; (true)), (current_source_line(D), xref_set_prolog_flag(A, B, C, D))))).
src(prolog_xref, (process_directive(style_check(A), _) :- style_check(A))).
src(prolog_xref, (process_directive(encoding(A), _) :- ((xref_input_stream(B) -> catch(set_stream(B, encoding(A)), error(_, _), true)) ; (true)))).
src(prolog_xref, (process_directive(:(pce_expansion, push_compile_operators), _) :- ('$current_source_module'(A), call(:(pce_expansion, push_compile_operators(A)))))).
src(prolog_xref, (process_directive(:(pce_expansion, pop_compile_operators), _) :- call(:(pce_expansion, pop_compile_operators)))).
src(prolog_xref, (process_directive(meta_predicate(A), B) :- process_meta_predicate(A, B))).
src(prolog_xref, (process_directive(arithmetic_function(A), B) :- (arith_callable(A, C), ((!), (current_source_line(D), assert_called(B, '<directive>'(D), C, D)))))).
src(prolog_xref, (process_directive(format_predicate(_, A), B) :- ((!), (current_source_line(C), assert_called(B, '<directive>'(C), A, C))))).
src(prolog_xref, (process_directive(if(A), B) :- ((!), (current_source_line(C), assert_called(B, '<directive>'(C), A, C))))).
src(prolog_xref, (process_directive(elif(A), B) :- ((!), (current_source_line(C), assert_called(B, '<directive>'(C), A, C))))).
src(prolog_xref, (process_directive(else, _) :- (!))).
src(prolog_xref, (process_directive(endif, _) :- (!))).
src(prolog_xref, (process_directive(A, B) :- (current_source_line(C), process_body(A, '<directive>'(C), B)))).
src(prolog_xref, (process_meta_predicate((A, B), C) :- ((!), (process_meta_predicate(A, C), process_meta_predicate(B, C))))).
src(prolog_xref, (process_meta_predicate(A, B) :- process_meta_head(B, A))).
src(prolog_xref, (process_meta_head(A, B) :- (compound(B), (compound_name_arity(B, C, D), (compound_name_arity(E, C, D), (meta_args(1, D, B, E, F), (((:(prolog, meta_goal(E, _)) ; (:(prolog, called_by(E, _, _, _)) ; (:(prolog, called_by(E, _)) ; meta_goal(E, F, _)))) -> (true)) ; (warn_late_meta_predicate(B, A), (retractall(meta_goal(E, _, A)), (assert(meta_goal(E, F, A)), process_deferred_meta_calls(E, A))))))))))).
src(prolog_xref, (defer_meta_call(A, B, C, D) :- (compound(A), ((A \= :(_, _)), (arg(_, A, E), (nonvar(E), (callable(E), ((!), assertz(deferred_meta_call(A, B, C, D)))))))))).
src(prolog_xref, defer_meta_call(_, _, _, _)).
src(prolog_xref, (process_deferred_meta_calls(A, B) :- (compound_name_arity(A, C, D), (compound_name_arity(E, C, D), forall(retract(deferred_meta_call(E, F, B, G)), setup_call_cleanup(asserta(source_line(G), H), ignore(process_deferred_meta_call(E, F, B)), erase(H))))))).
src(prolog_xref, (process_deferred_meta_call(A, B, C) :- (xref_meta_src(A, D, C), forall(limit(100, process_called_list(D, B, C, _)), true)))).
src(prolog_xref, (meta_args(A, B, _, _, []) :- ((A > B), (!)))).
src(prolog_xref, (meta_args(A, B, C, D, [E|F]) :- (arg(A, C, 0), ((!), (arg(A, D, E), ((G is (A + 1)), meta_args(G, B, C, D, F))))))).
src(prolog_xref, (meta_args(A, B, C, D, [E|F]) :- (arg(A, C, (^)), ((!), (arg(A, D, G), (setof_goal(G, E), ((H is (A + 1)), meta_args(H, B, C, D, F)))))))).
src(prolog_xref, (meta_args(A, B, C, D, [//(E)|F]) :- (arg(A, C, (//)), ((!), (arg(A, D, E), ((G is (A + 1)), meta_args(G, B, C, D, F))))))).
src(prolog_xref, (meta_args(A, B, C, D, [(E + F)|G]) :- (arg(A, C, F), (integer(F), ((F > 0), ((!), (arg(A, D, E), ((H is (A + 1)), meta_args(H, B, C, D, G))))))))).
src(prolog_xref, (meta_args(A, B, C, D, E) :- ((F is (A + 1)), meta_args(F, B, C, D, E)))).
src(prolog_xref, (warn_late_meta_predicate(A, B) :- (xref_called(B, A, C), ((!), print_message(warning, meta_predicate_after_call(A, C)))))).
src(prolog_xref, warn_late_meta_predicate(_, _)).
src(prolog_xref, (xref_meta(A, B, C) :- (canonical_source(A, D), xref_meta_src(B, C, D)))).
src(prolog_xref, (xref_meta_src(A, B, C) :- (meta_goal(A, B, C), (!)))).
src(prolog_xref, (xref_meta_src(A, B, _) :- (xref_meta(A, B), (!)))).
src(prolog_xref, (xref_meta_src(A, B, _) :- (compound(A), (compound_name_arity(A, C, D), (apply_pred(C), ((D > 5), ((!), ((E is (D - 1)), (arg(1, A, F), (B = [(F + E)])))))))))).
src(prolog_xref, (xref_meta_src(A, B, _) :- (with_xref(predicate_property(:('$xref_tmp', A), meta_predicate(C))), ((!), ((C =.. [_|D]), meta_args(D, 1, A, B)))))).
src(prolog_xref, meta_args([], _, _, [])).
src(prolog_xref, (meta_args([A|B], C, D, [E|F]) :- (xargs(A, G), ((!), (arg(C, D, H), ((((G == 0) -> (E = H)) ; (E = (H + G))), ((I is (C + 1)), meta_args(B, I, D, F)))))))).
src(prolog_xref, (meta_args([_|A], B, C, D) :- ((E is (B + 1)), meta_args(A, E, C, D)))).
src(prolog_xref, (xargs(A, A) :- (integer(A), (!)))).
src(prolog_xref, xargs((//), 2)).
src(prolog_xref, xargs((^), 0)).
src(prolog_xref, apply_pred(call)).
src(prolog_xref, apply_pred(maplist)).
src(prolog_xref, xref_meta((A, B), [A, B])).
src(prolog_xref, xref_meta((A ; B), [A, B])).
src(prolog_xref, xref_meta('|'(A, B), [A, B])).
src(prolog_xref, xref_meta((A -> B), [A, B])).
src(prolog_xref, xref_meta(*->(A, B), [A, B])).
src(prolog_xref, xref_meta(findall(_, A, _), [A])).
src(prolog_xref, xref_meta(findall(_, A, _, _), [A])).
src(prolog_xref, xref_meta(findnsols(_, _, A, _), [A])).
src(prolog_xref, xref_meta(findnsols(_, _, A, _, _), [A])).
src(prolog_xref, (xref_meta(setof(_, A, _), [B]) :- setof_goal(A, B))).
src(prolog_xref, (xref_meta(bagof(_, A, _), [B]) :- setof_goal(A, B))).
src(prolog_xref, (xref_meta(aggregate(_, A, _), [B]) :- setof_goal(A, B))).
src(prolog_xref, (xref_meta(aggregate(_, _, A, _), [B]) :- setof_goal(A, B))).
src(prolog_xref, xref_meta(forall(A, B), [A, B])).
src(prolog_xref, xref_meta(maplist(A, _), [(A + 1)])).
src(prolog_xref, xref_meta(maplist(A, _, _), [(A + 2)])).
src(prolog_xref, xref_meta(maplist(A, _, _, _), [(A + 3)])).
src(prolog_xref, xref_meta(maplist(A, _, _, _, _), [(A + 4)])).
src(prolog_xref, xref_meta(map_list_to_pairs(A, _, _), [(A + 2)])).
src(prolog_xref, xref_meta(map_assoc(A, _), [(A + 1)])).
src(prolog_xref, xref_meta(map_assoc(A, _, _), [(A + 2)])).
src(prolog_xref, xref_meta(checklist(A, _), [(A + 1)])).
src(prolog_xref, xref_meta(sublist(A, _, _), [(A + 1)])).
src(prolog_xref, xref_meta(include(A, _, _), [(A + 1)])).
src(prolog_xref, xref_meta(exclude(A, _, _), [(A + 1)])).
src(prolog_xref, xref_meta(partition(A, _, _, _, _), [(A + 2)])).
src(prolog_xref, xref_meta(partition(A, _, _, _), [(A + 1)])).
src(prolog_xref, xref_meta(call(A), [A])).
src(prolog_xref, xref_meta(call(A, _), [(A + 1)])).
src(prolog_xref, xref_meta(call(A, _, _), [(A + 2)])).
src(prolog_xref, xref_meta(call(A, _, _, _), [(A + 3)])).
src(prolog_xref, xref_meta(call(A, _, _, _, _), [(A + 4)])).
src(prolog_xref, xref_meta(not(A), [A])).
src(prolog_xref, xref_meta(notrace(A), [A])).
src(prolog_xref, xref_meta('$notrace'(A), [A])).
src(prolog_xref, xref_meta(\+(A), [A])).
src(prolog_xref, xref_meta(ignore(A), [A])).
src(prolog_xref, xref_meta(once(A), [A])).
src(prolog_xref, xref_meta(initialization(A), [A])).
src(prolog_xref, xref_meta(initialization(A, _), [A])).
src(prolog_xref, (xref_meta(retract(A), [B]) :- head_of(A, B))).
src(prolog_xref, xref_meta(clause(A, _), [A])).
src(prolog_xref, xref_meta(clause(A, _, _), [A])).
src(prolog_xref, xref_meta(phrase(A, _), [//(A)])).
src(prolog_xref, xref_meta(phrase(A, _, _), [//(A)])).
src(prolog_xref, xref_meta(call_dcg(A, _, _), [//(A)])).
src(prolog_xref, xref_meta(phrase_from_file(A, _), [//(A)])).
src(prolog_xref, xref_meta(catch(A, _, B), [A, B])).
src(prolog_xref, xref_meta(catch_with_backtrace(A, _, B), [A, B])).
src(prolog_xref, xref_meta(thread_create(A, _, _), [A])).
src(prolog_xref, xref_meta(thread_create(A, _), [A])).
src(prolog_xref, xref_meta(thread_signal(_, A), [A])).
src(prolog_xref, xref_meta(thread_idle(A, _), [A])).
src(prolog_xref, xref_meta(thread_at_exit(A), [A])).
src(prolog_xref, xref_meta(thread_initialization(A), [A])).
src(prolog_xref, xref_meta(engine_create(_, A, _), [A])).
src(prolog_xref, xref_meta(engine_create(_, A, _, _), [A])).
src(prolog_xref, xref_meta(transaction(A), [A])).
src(prolog_xref, xref_meta(transaction(A, B, _), [A, B])).
src(prolog_xref, xref_meta(snapshot(A), [A])).
src(prolog_xref, xref_meta(predsort(A, _, _), [(A + 3)])).
src(prolog_xref, xref_meta(call_cleanup(A, B), [A, B])).
src(prolog_xref, xref_meta(call_cleanup(A, _, B), [A, B])).
src(prolog_xref, xref_meta(setup_call_cleanup(A, B, C), [A, B, C])).
src(prolog_xref, xref_meta(setup_call_catcher_cleanup(A, B, _, C), [A, B, C])).
src(prolog_xref, xref_meta(call_residue_vars(A, _), [A])).
src(prolog_xref, xref_meta(with_mutex(_, A), [A])).
src(prolog_xref, xref_meta(assume(A), [A])).
src(prolog_xref, xref_meta(assertion(A), [A])).
src(prolog_xref, xref_meta(freeze(_, A), [A])).
src(prolog_xref, xref_meta(when(A, B), [A, B])).
src(prolog_xref, xref_meta(time(A), [A])).
src(prolog_xref, xref_meta(call_time(A, _), [A])).
src(prolog_xref, xref_meta(call_time(A, _, _), [A])).
src(prolog_xref, xref_meta(profile(A), [A])).
src(prolog_xref, xref_meta(at_halt(A), [A])).
src(prolog_xref, xref_meta(call_with_time_limit(_, A), [A])).
src(prolog_xref, xref_meta(call_with_depth_limit(A, _, _), [A])).
src(prolog_xref, xref_meta(call_with_inference_limit(A, _, _), [A])).
src(prolog_xref, xref_meta(alarm(_, A, _), [A])).
src(prolog_xref, xref_meta(alarm(_, A, _, _), [A])).
src(prolog_xref, xref_meta('$add_directive_wic'(A), [A])).
src(prolog_xref, xref_meta(with_output_to(_, A), [A])).
src(prolog_xref, xref_meta(if(A), [A])).
src(prolog_xref, xref_meta(elif(A), [A])).
src(prolog_xref, xref_meta(meta_options(A, _, _), [(A + 1)])).
src(prolog_xref, (xref_meta(on_signal(_, _, A), [(A + 1)]) :- (A \== (default)))).
src(prolog_xref, xref_meta(distinct(A), [A])).
src(prolog_xref, xref_meta(distinct(_, A), [A])).
src(prolog_xref, xref_meta(order_by(_, A), [A])).
src(prolog_xref, xref_meta(limit(_, A), [A])).
src(prolog_xref, xref_meta(offset(_, A), [A])).
src(prolog_xref, xref_meta(reset(A, _, _), [A])).
src(prolog_xref, (xref_meta(prolog_listen(A, B), [(B + C)]) :- event_xargs(A, C))).
src(prolog_xref, (xref_meta(prolog_listen(A, B, _), [(B + C)]) :- event_xargs(A, C))).
src(prolog_xref, xref_meta(tnot(A), [A])).
src(prolog_xref, xref_meta(not_exists(A), [A])).
src(prolog_xref, xref_meta(with_tty_raw(A), [A])).
src(prolog_xref, xref_meta(residual_goals(A), [(A + 2)])).
src(prolog_xref, (xref_meta(pce_global(_, new(_)), _) :- ((!), (fail)))).
src(prolog_xref, xref_meta(pce_global(_, A), [(A + 1)])).
src(prolog_xref, xref_meta(ifmaintainer(A), [A])).
src(prolog_xref, xref_meta(listen(_, A), [A])).
src(prolog_xref, xref_meta(listen(_, _, A), [A])).
src(prolog_xref, xref_meta(in_pce_thread(A), [A])).
src(prolog_xref, (xref_meta(A, B) :- :(prolog, meta_goal(A, B)))).
src(prolog_xref, (xref_meta(A, B) :- meta_goal(A, B, _))).
src(prolog_xref, (setof_goal(A, B) :- (var(A), ((!), (B = A))))).
src(prolog_xref, (setof_goal((_ ^ A), B) :- ((!), setof_goal(A, B)))).
src(prolog_xref, setof_goal(A, A)).
src(prolog_xref, event_xargs(abort, 0)).
src(prolog_xref, event_xargs(erase, 1)).
src(prolog_xref, event_xargs(break, 3)).
src(prolog_xref, event_xargs(frame_finished, 1)).
src(prolog_xref, event_xargs(thread_exit, 1)).
src(prolog_xref, event_xargs(this_thread_exit, 0)).
src(prolog_xref, (event_xargs(A, 2) :- pi_to_head(A, _))).
src(prolog_xref, (head_of(A, _) :- (var(A), ((!), (fail))))).
src(prolog_xref, head_of((A :- _), A)).
src(prolog_xref, head_of(A, A)).
src(prolog_xref, (xref_hook(A) :- :(prolog, hook(A)))).
src(prolog_xref, (xref_hook(A) :- hook(A))).
src(prolog_xref, hook(attr_portray_hook(_, _))).
src(prolog_xref, hook(attr_unify_hook(_, _))).
src(prolog_xref, hook(attribute_goals(_, _, _))).
src(prolog_xref, hook(goal_expansion(_, _))).
src(prolog_xref, hook(term_expansion(_, _))).
src(prolog_xref, hook(goal_expansion(_, _, _, _))).
src(prolog_xref, hook(term_expansion(_, _, _, _))).
src(prolog_xref, hook(resource(_, _, _))).
src(prolog_xref, hook('$pred_option'(_, _, _, _))).
src(prolog_xref, hook('$nowarn_autoload'(_, _))).
src(prolog_xref, hook(:(emacs_prolog_colours, goal_classification(_, _)))).
src(prolog_xref, hook(:(emacs_prolog_colours, goal_colours(_, _)))).
src(prolog_xref, hook(:(emacs_prolog_colours, identify(_, _)))).
src(prolog_xref, hook(:(emacs_prolog_colours, style(_, _)))).
src(prolog_xref, hook(:(emacs_prolog_colours, term_colours(_, _)))).
src(prolog_xref, hook(:(pce_principal, get_implementation(_, _, _, _)))).
src(prolog_xref, hook(:(pce_principal, pce_class(_, _, _, _, _, _)))).
src(prolog_xref, hook(:(pce_principal, pce_lazy_get_method(_, _, _)))).
src(prolog_xref, hook(:(pce_principal, pce_lazy_send_method(_, _, _)))).
src(prolog_xref, hook(:(pce_principal, pce_uses_template(_, _)))).
src(prolog_xref, hook(:(pce_principal, send_implementation(_, _, _)))).
src(prolog_xref, hook(:(predicate_options, option_decl(_, _, _)))).
src(prolog_xref, hook(:(prolog, debug_control_hook(_)))).
src(prolog_xref, hook(:(prolog, error_message(_, _, _)))).
src(prolog_xref, hook(:(prolog, expand_answer(_, _, _)))).
src(prolog_xref, hook(:(prolog, general_exception(_, _)))).
src(prolog_xref, hook(:(prolog, help_hook(_)))).
src(prolog_xref, hook(:(prolog, locate_clauses(_, _)))).
src(prolog_xref, hook(:(prolog, message(_, _, _)))).
src(prolog_xref, hook(:(prolog, message_context(_, _, _)))).
src(prolog_xref, hook(:(prolog, message_line_element(_, _)))).
src(prolog_xref, hook(:(prolog, message_location(_, _, _)))).
src(prolog_xref, hook(:(prolog, predicate_summary(_, _)))).
src(prolog_xref, hook(:(prolog, prolog_exception_hook(_, _, _, _, _)))).
src(prolog_xref, hook(:(prolog, residual_goals(_, _)))).
src(prolog_xref, hook(:(prolog_edit, load))).
src(prolog_xref, hook(:(prolog_edit, locate(_, _, _)))).
src(prolog_xref, hook(:(sandbox, safe_directive(_)))).
src(prolog_xref, hook(:(sandbox, safe_global_variable(_)))).
src(prolog_xref, hook(:(sandbox, safe_meta(_, _)))).
src(prolog_xref, hook(:(sandbox, safe_meta_predicate(_)))).
src(prolog_xref, hook(:(sandbox, safe_primitive(_)))).
src(prolog_xref, hook(:(sandbox, safe_prolog_flag(_, _)))).
src(prolog_xref, hook(:(shlib, unload_all_foreign_libraries))).
src(prolog_xref, hook(:(system, '$foreign_registered'(_, _)))).
src(prolog_xref, hook(:(user, exception(_, _, _)))).
src(prolog_xref, hook(:(user, expand_answer(_, _)))).
src(prolog_xref, hook(:(user, expand_query(_, _, _, _)))).
src(prolog_xref, hook(:(user, file_search_path(_, _)))).
src(prolog_xref, hook(:(user, library_directory(_)))).
src(prolog_xref, hook(:(user, message_hook(_, _, _)))).
src(prolog_xref, hook(:(prolog, message_action(_, _)))).
src(prolog_xref, hook(:(user, portray(_)))).
src(prolog_xref, hook(:(user, prolog_clause_name(_, _)))).
src(prolog_xref, hook(:(user, prolog_list_goal(_)))).
src(prolog_xref, hook(:(user, prolog_predicate_name(_, _)))).
src(prolog_xref, hook(:(user, prolog_trace_interception(_, _, _, _)))).
src(prolog_xref, (arith_callable(A, _) :- (var(A), ((!), (fail))))).
src(prolog_xref, (arith_callable(:(A, B), :(A, C)) :- ((!), arith_callable(B, C)))).
src(prolog_xref, (arith_callable((A / B), C) :- ((D is (B + 1)), functor(C, A, D)))).
src(prolog_xref, (process_body(A, B, C) :- forall(limit(100, process_goal(A, B, C, _)), true))).
src(prolog_xref, (process_goal(A, _, _, _) :- (var(A), (!)))).
src(prolog_xref, (process_goal(:(_, A), _, _, _) :- (var(A), (!)))).
src(prolog_xref, (process_goal(A, B, C, D) :- ((A = (_, _)), ((!), (phrase(conjunction(A), E), process_conjunction(E, B, C, D)))))).
src(prolog_xref, (process_goal(A, B, C, _) :- ((A = (_ ; _)), ((!), (phrase(disjunction(A), D), forall(member(E, D), process_body(E, B, C))))))).
src(prolog_xref, (process_goal(A, B, C, D) :- (((((xmodule(E, C) -> (true)) ; (E = (user))), (pi_head(F, :(E, A)), ((((current_predicate(F), predicate_property(:(E, A), imported_from(G))) -> (true)) ; ((((F = :(E, (H / I))), '$find_library'(E, H, I, G, _)) -> (true)) ; (G = E))), :(prolog, called_by(A, G, E, J))))) ; :(prolog, called_by(A, J))), ((!), (must_be(list, J), (current_source_line(K), (assert_called(C, B, A, K), process_called_list(J, B, C, D)))))))).
src(prolog_xref, (process_goal(A, B, C, _) :- (process_xpce_goal(A, B, C), (!)))).
src(prolog_xref, (process_goal(load_foreign_library(A), _, B, _) :- process_foreign(A, B))).
src(prolog_xref, (process_goal(load_foreign_library(A, _), _, B, _) :- process_foreign(A, B))).
src(prolog_xref, (process_goal(use_foreign_library(A), _, B, _) :- process_foreign(A, B))).
src(prolog_xref, (process_goal(use_foreign_library(A, _), _, B, _) :- process_foreign(A, B))).
src(prolog_xref, (process_goal(load_foreign_resource(_), _, A, _) :- process_qp_foreign(A))).
src(prolog_xref, (process_goal(load_foreign_resource(_, _), _, A, _) :- process_qp_foreign(A))).
src(prolog_xref, (process_goal(A, B, C, D) :- (xref_meta_src(A, E, C), ((!), (current_source_line(F), (assert_called(C, B, A, F), process_called_list(E, B, C, D))))))).
src(prolog_xref, (process_goal(A, B, C, _) :- (asserting_goal(A, D), ((!), (current_source_line(E), (assert_called(C, B, A, E), process_assert(D, B, C))))))).
src(prolog_xref, (process_goal(A, B, C, D) :- (partial_evaluate(A, D), (current_source_line(E), (assert_called(C, B, A, E), defer_meta_call(A, B, C, E)))))).
src(prolog_xref, (disjunction(A) --> ({(var(A), (!))}, [A]))).
src(prolog_xref, (disjunction((A ; B)) --> ((!), (disjunction(A), disjunction(B))))).
src(prolog_xref, (disjunction(A) --> [A])).
src(prolog_xref, (conjunction(A) --> ({(var(A), (!))}, [A]))).
src(prolog_xref, (conjunction((A, B)) --> ((!), (conjunction(A), conjunction(B))))).
src(prolog_xref, (conjunction(A) --> [A])).
src(prolog_xref, (shares_vars(A, B) :- (term_variables(B, C), (sort(C, D), ord_intersect(A, D))))).
src(prolog_xref, process_conjunction([], _, _, _)).
src(prolog_xref, (process_conjunction([A|B], C, D, E) :- (nonvar(A), ((A = (_ ; _)), ((B \== []), ((!), (phrase(disjunction(A), F), (term_variables(B, G), (sort(G, H), (partition(shares_vars(H), F, I, J), (forall(member(K, J), process_body(K, C, D)), ((((I == []) -> (true)) ; (maplist(term_variables, I, L), (append(L, M), (sort(M, N), (ord_intersection(N, H, O), ((P =.. [v|O]), (findall(P, (member(K, I), (process_goal(K, C, D, Q), (Q == (true)))), R), (((R == []) -> (true)) ; ((true) ; ((E = (true)), (sort(R, S), (variants(S, 10, T), member(P, T))))))))))))), process_conjunction(B, C, D, E))))))))))))).
src(prolog_xref, (process_conjunction([A|B], C, D, E) :- (process_goal(A, C, D, E), process_conjunction(B, C, D, E)))).
src(prolog_xref, process_called_list([], _, _, _)).
src(prolog_xref, (process_called_list([A|B], C, D, E) :- (process_meta(A, C, D, E), process_called_list(B, C, D, E)))).
src(prolog_xref, (process_meta((A + B), C, D, E) :- ((!), ((extend(A, B, F) -> process_goal(F, C, D, E)) ; (true))))).
src(prolog_xref, (process_meta(//(A), B, C, D) :- ((!), process_dcg_goal(A, B, C, D)))).
src(prolog_xref, (process_meta(A, B, C, D) :- process_goal(A, B, C, D))).
src(prolog_xref, (process_dcg_goal(A, _, _, _) :- (var(A), (!)))).
src(prolog_xref, (process_dcg_goal((A, B), C, D, E) :- ((!), (process_dcg_goal(A, C, D, E), process_dcg_goal(B, C, D, E))))).
src(prolog_xref, (process_dcg_goal((A ; B), C, D, E) :- ((!), (process_dcg_goal(A, C, D, E), process_dcg_goal(B, C, D, E))))).
src(prolog_xref, (process_dcg_goal('|'(A, B), C, D, E) :- ((!), (process_dcg_goal(A, C, D, E), process_dcg_goal(B, C, D, E))))).
src(prolog_xref, (process_dcg_goal((A -> B), C, D, E) :- ((!), (process_dcg_goal(A, C, D, E), process_dcg_goal(B, C, D, E))))).
src(prolog_xref, (process_dcg_goal(*->(A, B), C, D, E) :- ((!), (process_dcg_goal(A, C, D, E), process_dcg_goal(B, C, D, E))))).
src(prolog_xref, (process_dcg_goal({A}, B, C, D) :- ((!), process_goal(A, B, C, D)))).
src(prolog_xref, (process_dcg_goal(A, _, _, _) :- (is_list(A), (!)))).
src(prolog_xref, (process_dcg_goal(A, _, _, _) :- (string(A), (!)))).
src(prolog_xref, (process_dcg_goal(A, B, C, D) :- (extend(A, 2, E), ((!), process_goal(E, B, C, D))))).
src(prolog_xref, process_dcg_goal(_, _, _, _)).
src(prolog_xref, (extend(A, _, _) :- (var(A), ((!), (fail))))).
src(prolog_xref, (extend(:(A, B), C, :(A, D)) :- ((!), (callable(B), extend(B, C, D))))).
src(prolog_xref, (extend(A, B, C) :- (((B =:= 0) -> (C = A)) ; ((compound(A) -> (compound_name_arguments(A, D, E), (length(F, B), (append(E, F, G), compound_name_arguments(C, D, G))))) ; (atom(A) -> (length(G, B), compound_name_arguments(C, A, G))))))).
src(prolog_xref, asserting_goal(assert(A), A)).
src(prolog_xref, asserting_goal(asserta(A), A)).
src(prolog_xref, asserting_goal(assertz(A), A)).
src(prolog_xref, asserting_goal(assert(A, _), A)).
src(prolog_xref, asserting_goal(asserta(A, _), A)).
src(prolog_xref, asserting_goal(assertz(A, _), A)).
src(prolog_xref, (process_assert(0, _, _) :- (!))).
src(prolog_xref, (process_assert((_ :- A), B, C) :- ((!), process_body(A, B, C)))).
src(prolog_xref, process_assert(_, _, _)).
src(prolog_xref, variants([], _, [])).
src(prolog_xref, (variants([A|B], C, D) :- variants(B, A, C, D))).
src(prolog_xref, variants([], A, _, [A])).
src(prolog_xref, (variants(_, _, 0, []) :- (!))).
src(prolog_xref, (variants([A|B], C, D, E) :- ((=@=(A, C) -> variants(B, C, D, E)) ; ((E = [C|F]), ((G is (D - 1)), variants(B, A, G, F)))))).
src(prolog_xref, (partial_evaluate(A, B) :- (eval(A), ((!), (B = (true)))))).
src(prolog_xref, partial_evaluate(_, _)).
src(prolog_xref, (eval((A = B)) :- unify_with_occurs_check(A, B))).
src(prolog_xref, (enter_test_unit(A, _) :- (current_source_line(B), asserta(current_test_unit(A, B))))).
src(prolog_xref, (leave_test_unit(A, _) :- retractall(current_test_unit(A, _)))).
src(prolog_xref, pce_goal(new(_, _), new((-), new))).
src(prolog_xref, pce_goal(send(_, _), send(arg, msg))).
src(prolog_xref, pce_goal(send_class(_, _, _), send_class(arg, arg, msg))).
src(prolog_xref, pce_goal(get(_, _, _), get(arg, msg, (-)))).
src(prolog_xref, pce_goal(get_class(_, _, _, _), get_class(arg, arg, msg, (-)))).
src(prolog_xref, pce_goal(get_chain(_, _, _), get_chain(arg, msg, (-)))).
src(prolog_xref, pce_goal(get_object(_, _, _), get_object(arg, msg, (-)))).
src(prolog_xref, (process_xpce_goal(A, B, C) :- (pce_goal(A, D), ((!), (current_source_line(E), (assert_called(C, B, A, E), ((arg(F, D, G), (arg(F, A, H), (process_xpce_arg(G, H, B, C), (fail)))) ; (true)))))))).
src(prolog_xref, (process_xpce_arg(new, A, B, C) :- (callable(A), process_new(A, B, C)))).
src(prolog_xref, (process_xpce_arg(arg, A, B, C) :- (compound(A), process_new(A, B, C)))).
src(prolog_xref, (process_xpce_arg(msg, A, B, C) :- (compound(A), ((arg(_, A, D), (process_xpce_arg(arg, D, B, C), (fail))) ; (true))))).
src(prolog_xref, (process_new(:(_, _), _, _) :- (!))).
src(prolog_xref, (process_new(A, B, C) :- (assert_new(C, B, A), ((compound(A), (arg(_, A, D), (process_xpce_arg(arg, D, B, C), (fail)))) ; (true))))).
src(prolog_xref, (assert_new(_, _, A) :- (\+(callable(A)), (!)))).
src(prolog_xref, (assert_new(A, B, C) :- (functor_name(C, D), (pce_control_class(D), ((!), forall(arg(_, C, E), assert_new(A, B, E))))))).
src(prolog_xref, (assert_new(A, B, C) :- (compound(C), (arg(1, C, D), ((D == @(prolog)), (((((C =.. [message, _, E|F]), atom(E)) -> ((G =.. [E|F]), process_body(G, B, A))) ; (((C =.. [(?), _, E|F]), atom(E)) -> (append(F, [_], H), ((G =.. [E|H]), process_body(G, B, A))))), (fail))))))).
src(prolog_xref, (assert_new(_, _, @(_)) :- (!))).
src(prolog_xref, (assert_new(A, _, B) :- (functor_name(B, C), assert_used_class(A, C)))).
src(prolog_xref, pce_control_class(and)).
src(prolog_xref, pce_control_class(or)).
src(prolog_xref, pce_control_class(if)).
src(prolog_xref, pce_control_class(not)).
src(prolog_xref, (process_use_module(:(_, _), _, _) :- (!))).
src(prolog_xref, (process_use_module([], _, _) :- (!))).
src(prolog_xref, (process_use_module([A|B], C, D) :- ((!), (process_use_module(A, C, D), process_use_module(B, C, D))))).
src(prolog_xref, (process_use_module(library(pce), A, B) :- ((!), (xref_public_list(library(pce), C, D, A), forall(member(E, D), process_pce_import(E, A, C, B)))))).
src(prolog_xref, (process_use_module(A, B, C) :- (load_module_if_needed(A), (((xoption(B, silent(D)) -> (E = [silent(D)])) ; (E = [silent(true)])), ((xref_public_list(A, B, [path(F), module(G), exports(H), public(I), meta(J)|E]) -> (assert(uses_file(A, B, F)), (assert_import(B, H, _, F, C), (assert_xmodule_callable(H, G, B, F), (assert_xmodule_callable(I, G, B, F), (maplist(process_meta_head(B), J), (((A = library(chr)) -> assert(mode(chr, B))) ; (true)))))))) ; assert(uses_file(A, B, '<not_found>'))))))).
src(prolog_xref, (process_pce_import((A / B), C, D, E) :- (atom(A), (integer(B), ((!), (functor(F, A, B), (((\+(system_predicate(F)), \+((F = pce_error(_)))) -> assert_import(C, [(A / B)], _, D, E)) ; (true)))))))).
src(prolog_xref, (process_pce_import(op(A, B, C), D, _, _) :- xref_push_op(D, A, B, C))).
src(prolog_xref, (process_use_module2(A, B, C, D) :- (load_module_if_needed(A), ((catch(xref_public_list(A, C, [path(E), exports(F), meta(G)]), error(_, _), fail) -> (assertz(uses_file(A, C, E)), (assert_import(C, B, F, E, D), forall((member(H, G), imported(H, _, E)), process_meta_head(C, H))))) ; assertz(uses_file(A, C, '<not_found>')))))).
src(prolog_xref, (load_module_if_needed(A) :- (:(prolog, no_autoload_module(A)), ((!), use_module(A, []))))).
src(prolog_xref, load_module_if_needed(_)).
src(prolog_xref, :(prolog, no_autoload_module(library(apply_macros)))).
src(prolog_xref, :(prolog, no_autoload_module(library(arithmetic)))).
src(prolog_xref, :(prolog, no_autoload_module(library(record)))).
src(prolog_xref, :(prolog, no_autoload_module(library(persistency)))).
src(prolog_xref, :(prolog, no_autoload_module(library(pldoc)))).
src(prolog_xref, :(prolog, no_autoload_module(library(settings)))).
src(prolog_xref, :(prolog, no_autoload_module(library(debug)))).
src(prolog_xref, :(prolog, no_autoload_module(library(plunit)))).
src(prolog_xref, :(prolog, no_autoload_module(library(macros)))).
src(prolog_xref, :(prolog, no_autoload_module(library(yall)))).
src(prolog_xref, (process_requires(A, B) :- (is_list(A), ((!), require_list(A, B))))).
src(prolog_xref, (process_requires(A, _) :- (var(A), (!)))).
src(prolog_xref, (process_requires((A, B), C) :- ((!), (process_requires(A, C), process_requires(B, C))))).
src(prolog_xref, (process_requires(A, B) :- requires(A, B))).
src(prolog_xref, require_list([], _)).
src(prolog_xref, (require_list([A|B], C) :- (requires(A, C), require_list(B, C)))).
src(prolog_xref, (requires(A, _) :- ('$pi_head'(A, B), ('$get_predicate_attribute'(:(system, B), defined, 1), (!))))).
src(prolog_xref, (requires(A, B) :- ('$pi_head'(A, C), ('$pi_head'((D / E), C), ('$find_library'(_, D, E, _, F), ((imported(C, B, F) -> (true)) ; assertz(imported(C, B, F)))))))).
src(prolog_xref, (xref_public_list(A, B, C) :- (option(path(D), C, _), (option(module(E), C, _), (option(exports(F), C, _), (option(public(G), C, _), (option(meta(H), C, _), (xref_source_file(A, I, B, C), public_list(I, D, E, H, F, G, C))))))))).
src(prolog_xref, (xref_public_list(A, B, C, D) :- (xref_source_file(A, E, D), public_list(E, B, _, _, C, _, [])))).
src(prolog_xref, (xref_public_list(A, B, C, D, E, F) :- (xref_source_file(A, G, F), public_list(G, B, C, E, D, _, [])))).
src(prolog_xref, (xref_public_list(A, B, C, D, E, F, G) :- (xref_source_file(A, H, G), public_list(H, B, C, F, D, E, [])))).
src(prolog_xref, :-(dynamic(((public_list_cache) / 7)))).
src(prolog_xref, :-(volatile(((public_list_cache) / 7)))).
src(prolog_xref, (public_list(A, B, C, D, E, F, _) :- (\+(is_stream(A)), (public_list_cache(A, B, G, H, I, J, K), (time_file(A, L), (((abs((G - L)) < 0.0001) -> ((!), (t(C, D, E, F) = t(H, I, J, K)))) ; (retractall(public_list_cache(A, _, _, _, _, _, _)), (fail)))))))).
src(prolog_xref, (public_list(A, B, C, D, E, F, G) :- (public_list_nc(A, B, H, I, J, K, G), (((((L = error(_, _)), catch(time_file(A, M), L, fail)) -> asserta(public_list_cache(A, B, M, H, I, J, K))) ; (true)), (t(C, D, E, F) = t(H, I, J, K)))))).
src(prolog_xref, (public_list_nc(A, B, C, D, E, F, _) :- (\+(is_stream(A)), (public_list_from_index(A, C, D, E, F), ((!), qlf_pl_file(A, B)))))).
src(prolog_xref, (public_list_nc(A, A, B, C, D, E, F) :- ((is_stream(A) ; exists_file(A)), ((!), (prolog_file_directives(A, G, F), public_list(G, A, B, C, [], D, [], E, [])))))).
src(prolog_xref, (public_list([:-(module(A, B))|C], D, A, E, F, G, H, I, J) :- ((!), (((is_list(B) -> append(B, K, G)) ; (K = G)), public_list_(C, D, E, F, K, H, I, J))))).
src(prolog_xref, (public_list([:-(encoding(_))|A], B, C, D, E, F, G, H, I) :- public_list(A, B, C, D, E, F, G, H, I))).
src(prolog_xref, public_list_([], _, A, A, B, B, C, C)).
src(prolog_xref, (public_list_([:-(A)|B], C, D, E, F, G, H, I) :- (public_list_1(A, C, D, J, F, K, H, L), ((!), public_list_(B, C, J, E, K, G, L, I))))).
src(prolog_xref, (public_list_([_|A], B, C, D, E, F, G, H) :- public_list_(A, B, C, D, E, F, G, H))).
src(prolog_xref, (public_list_1(reexport(A), B, C, D, E, F, G, H) :- reexport_files(A, B, C, D, E, F, G, H))).
src(prolog_xref, (public_list_1(reexport(A, B), C, D, D, E, F, G, G) :- public_from_import(B, A, C, E, F))).
src(prolog_xref, (public_list_1(meta_predicate(A), _, B, C, D, D, E, E) :- phrase(meta_decls(A), B, C))).
src(prolog_xref, (public_list_1(public(A), _, B, B, C, C, D, E) :- phrase(public_decls(A), D, E))).
src(prolog_xref, (reexport_files([], _, A, A, B, B, C, C) :- (!))).
src(prolog_xref, (reexport_files([A|B], C, D, E, F, G, H, I) :- ((!), (xref_source_file(A, J, C), (public_list(J, _, _, K, L, M, []), (append(K, N, D), (append(L, O, F), (append(M, P, H), reexport_files(B, C, N, E, O, G, P, I))))))))).
src(prolog_xref, (reexport_files(A, B, C, D, E, F, G, H) :- (xref_source_file(A, I, B), (public_list(I, _, _, J, K, L, []), (append(J, D, C), (append(K, F, E), append(L, H, G))))))).
src(prolog_xref, (public_from_import(except(A), B, C, D, E) :- ((!), (xref_public_list(B, _, F, C), (except(A, F, G), append(G, E, D)))))).
src(prolog_xref, (public_from_import(A, _, _, B, C) :- import_name_map(A, B, C))).
src(prolog_xref, except([], A, A)).
src(prolog_xref, (except([as(A, B)|C], D, E) :- ((!), (canonical_pi(A, F), (map_as(D, F, B, G), except(C, G, E)))))).
src(prolog_xref, (except([A|B], C, D) :- (canonical_pi(A, E), (select(F, C, G), (same_pi(E, F), ((!), except(B, G, D))))))).
src(prolog_xref, (map_as([A|B], C, D, [E|B]) :- (same_pi(C, A), ((!), pi_as(A, D, E))))).
src(prolog_xref, (map_as([A|B], C, D, [A|E]) :- map_as(B, C, D, E))).
src(prolog_xref, pi_as((_ / A), B, (B / A))).
src(prolog_xref, pi_as((_ // A), B, (B // A))).
src(prolog_xref, import_name_map([], A, A)).
src(prolog_xref, (import_name_map([as((_ / A), B)|C], [(B / A)|D], E) :- ((!), import_name_map(C, D, E)))).
src(prolog_xref, (import_name_map([as((_ // A), B)|C], [(B // A)|D], E) :- ((!), import_name_map(C, D, E)))).
src(prolog_xref, (import_name_map([A|B], [A|C], D) :- import_name_map(B, C, D))).
src(prolog_xref, (canonical_pi((A // B), C) :- (integer(B), ((!), ((C = (A / D)), (D is (B + 2))))))).
src(prolog_xref, canonical_pi(A, A)).
src(prolog_xref, (same_pi(A, B) :- canonical_pi(B, A))).
src(prolog_xref, (meta_decls(A) --> ({var(A)}, (!)))).
src(prolog_xref, (meta_decls((A, B)) --> ((!), (meta_decls(A), meta_decls(B))))).
src(prolog_xref, (meta_decls(A) --> [A])).
src(prolog_xref, (public_decls(A) --> ({var(A)}, (!)))).
src(prolog_xref, (public_decls((A, B)) --> ((!), (public_decls(A), public_decls(B))))).
src(prolog_xref, (public_decls(A) --> [A])).
src(prolog_xref, (public_list_from_index(A, B, C, D, E) :- (file_name_extension(F, _, A), (file_directory_name(F, G), (atom_concat(G, '/INDEX.pl', H), (exists_file(H), (file_base_name(F, I), setup_call_cleanup('$push_input_context'(autoload_index), setup_call_cleanup(open(H, read, J), index_public_list(J, I, B, C, D, E), close(J)), '$pop_input_context')))))))).
src(prolog_xref, (index_public_list(A, B, C, D, E, F) :- (read_term(A, G, []), index_public_list(G, A, B, C, D, E, F)))).
src(prolog_xref, index_public_list(end_of_file, _, _, _, [], [], [])).
src(prolog_xref, (index_public_list(index(:(op, A), B, C), D, C, B, E, [A|F], G) :- ((!), (read_term(D, H, []), index_public_list(H, D, C, B, E, F, G))))).
src(prolog_xref, (index_public_list(index(:((public), A), B, C), D, C, B, E, F, [G|H]) :- ((!), (pi_head(G, A), (read_term(D, I, []), index_public_list(I, D, C, B, E, F, H)))))).
src(prolog_xref, (index_public_list(index(A, B, C), D, C, B, E, [F|G], H) :- ((!), (pi_head(F, A), (((meta_mode(A) -> (E = [A|I])) ; (E = I)), (read_term(D, J, []), index_public_list(J, D, C, B, I, G, H))))))).
src(prolog_xref, (index_public_list(index(A, B, C, D), E, D, C, F, [(A / B)|G], H) :- ((!), (read_term(E, I, []), index_public_list(I, E, D, C, F, G, H))))).
src(prolog_xref, (index_public_list(_, A, B, C, D, E, F) :- (read_term(A, G, []), index_public_list(G, A, B, C, D, E, F)))).
src(prolog_xref, (meta_mode(A) :- (compound(A), (arg(_, A, B), (meta_arg(B), (!)))))).
src(prolog_xref, (meta_arg(A) :- (integer(A), (!)))).
src(prolog_xref, meta_arg((:))).
src(prolog_xref, meta_arg((^))).
src(prolog_xref, meta_arg((//))).
src(prolog_xref, (process_include([], _) :- (!))).
src(prolog_xref, (process_include([A|B], C) :- ((!), (process_include(A, C), process_include(B, C))))).
src(prolog_xref, (process_include(A, B) :- (callable(A), ((!), (((once(xref_input(C, _)), xref_source_file(A, D, C)) -> (((uses_file(_, B, D) ; (D == B)) -> (true)) ; (assert(uses_file(A, B, D)), ((xoption(B, process_include(true)) -> (findall(E, xoption(B, E), F), setup_call_cleanup(open_include_file(D, G, H), collect(B, D, G, F), close_include(G, H)))) ; (true))))) ; assert(uses_file(A, B, '<not_found>'))))))).
src(prolog_xref, process_include(_, _)).
src(prolog_xref, (open_include_file(A, B, [C]) :- (once(xref_input(_, D)), (stream_property(D, encoding(E)), ('$push_input_context'(xref_include), (catch(((:(prolog, xref_open_source(A, B)) -> catch(set_stream(B, encoding(E)), error(_, _), true)) ; (include_encoding(E, F), open(A, read, B, F))), G, (('$pop_input_context'), throw(G))), (catch(((peek_char(B, #) -> skip(B, 10)) ; (true)), G, (close_include(B, []), throw(G))), asserta(xref_input(A, B), C)))))))).
src(prolog_xref, (include_encoding(wchar_t, []) :- (!))).
src(prolog_xref, include_encoding(A, [encoding(A)])).
src(prolog_xref, (close_include(A, B) :- (maplist(erase, B), (close(A, [force(true)]), ('$pop_input_context'))))).
src(prolog_xref, (process_foreign(A, B) :- (ground(A), (current_foreign_library(A, C), ((!), (((xmodule(D, B) -> (true)) ; (D = (user))), process_foreign_defined(C, D, B))))))).
src(prolog_xref, process_foreign(_, _)).
src(prolog_xref, process_foreign_defined([], _, _)).
src(prolog_xref, (process_foreign_defined([A|B], C, D) :- ((((A = :(C, E)) -> assert_foreign(D, E)) ; assert_foreign(D, A)), process_foreign_defined(B, C, D)))).
src(prolog_xref, (process_chr(@(_, A), B) :- (mode(chr, B), process_chr(A, B)))).
src(prolog_xref, (process_chr(pragma(A, _), B) :- (mode(chr, B), process_chr(A, B)))).
src(prolog_xref, (process_chr(<=>(A, B), C) :- (mode(chr, C), (chr_head(A, C, D), chr_body(B, D, C))))).
src(prolog_xref, (process_chr(==>(A, B), C) :- (mode(chr, C), (chr_head(A, D, C), chr_body(B, D, C))))).
src(prolog_xref, (process_chr(:-(chr_constraint(A)), B) :- (((mode(chr, B) -> (true)) ; assert(mode(chr, B))), chr_decls(A, B)))).
src(prolog_xref, =>(chr_decls((A, B), C), (chr_decls(A, C), chr_decls(B, C)))).
src(prolog_xref, =>(chr_decls(A, B), (generalise_term(A, C), ((declared(C, chr_constraint, B, _) -> (true)) ; (current_source_line(D), assertz(declared(C, chr_constraint, B, D))))))).
src(prolog_xref, (chr_head(A, _, _) :- (var(A), (!)))).
src(prolog_xref, (chr_head(\(A, B), C, D) :- (chr_head(A, C, D), process_body(B, D, C)))).
src(prolog_xref, (chr_head((A, B), C, D) :- (chr_defined(A, C, D), process_body(B, D, C)))).
src(prolog_xref, (chr_head(A, B, C) :- chr_defined(A, B, C))).
src(prolog_xref, (chr_defined(A, _, _) :- (var(A), (!)))).
src(prolog_xref, (chr_defined(#(A, _), B, A) :- ((!), assert_constraint(B, A)))).
src(prolog_xref, (chr_defined(A, B, A) :- assert_constraint(B, A))).
src(prolog_xref, (chr_body(A, B, C) :- (var(A), ((!), process_body(A, B, C))))).
src(prolog_xref, (chr_body('|'(A, B), C, D) :- ((!), (chr_body(A, C, D), chr_body(B, C, D))))).
src(prolog_xref, (chr_body(A, B, C) :- process_body(A, B, C))).
src(prolog_xref, (assert_constraint(_, A) :- (var(A), (!)))).
src(prolog_xref, (assert_constraint(A, B) :- (constraint(B, A, _), (!)))).
src(prolog_xref, (assert_constraint(A, B) :- (generalise_term(B, C), (current_source_line(D), assert(constraint(C, A, D)))))).
src(prolog_xref, (assert_called(_, _, A, _) :- (var(A), (!)))).
src(prolog_xref, (assert_called(A, B, C, D) :- (var(B), ((!), assert_called(A, '<unknown>', C, D))))).
src(prolog_xref, (assert_called(_, _, A, _) :- (expand_hide_called(A), (!)))).
src(prolog_xref, (assert_called(A, B, :(C, D), E) :- ((!), (((atom(C), callable(D)) -> (current_condition(F), ((xmodule(C, A) -> assert_called(A, B, D, E)) ; ((called(:(C, D), A, B, F, E) -> (true)) ; ((hide_called(:(C, D), A) -> (true)) ; (((generalise(B, G), generalise(D, H)) -> assert(called(:(C, H), A, G, F, E))) ; (true))))))) ; (true))))).
src(prolog_xref, (assert_called(A, _, B, _) :- (((xmodule(C, A) -> (C \== (system))) ; (C = (user))), (hide_called(:(C, B), A), (!))))).
src(prolog_xref, (assert_called(A, B, C, D) :- (current_condition(E), ((called(C, A, B, E, D) -> (true)) ; (((generalise(B, F), generalise(C, G)) -> assert(called(G, A, F, E, D))) ; (true)))))).
src(prolog_xref, expand_hide_called(:(pce_principal, send_implementation(_, _, _)))).
src(prolog_xref, expand_hide_called(:(pce_principal, get_implementation(_, _, _, _)))).
src(prolog_xref, expand_hide_called(:(pce_principal, pce_lazy_get_method(_, _, _)))).
src(prolog_xref, expand_hide_called(:(pce_principal, pce_lazy_send_method(_, _, _)))).
src(prolog_xref, (assert_defined(A, B) :- ((B = test(_)), (current_test_unit(C, D), (assert_called(A, '<test_unit>'(C), B, D), (fail)))))).
src(prolog_xref, (assert_defined(A, B) :- ((B = test(_, _)), (current_test_unit(C, D), (assert_called(A, '<test_unit>'(C), B, D), (fail)))))).
src(prolog_xref, (assert_defined(A, B) :- (defined(B, A, _), (!)))).
src(prolog_xref, (assert_defined(A, B) :- (generalise(B, C), (current_source_line(D), assert(defined(C, A, D)))))).
src(prolog_xref, (assert_foreign(A, B) :- (foreign(B, A, _), (!)))).
src(prolog_xref, (assert_foreign(A, B) :- (generalise(B, C), (current_source_line(D), assert(foreign(C, A, D)))))).
src(prolog_xref, (assert_grammar_rule(A, B) :- (grammar_rule(B, A), (!)))).
src(prolog_xref, (assert_grammar_rule(A, B) :- (generalise(B, C), assert(grammar_rule(C, A))))).
src(prolog_xref, (assert_import(_, [], _, _, _) :- (!))).
src(prolog_xref, (assert_import(A, [B|C], D, E, F) :- ((!), (assert_import(A, B, D, E, F), assert_import(A, C, D, E, F))))).
src(prolog_xref, (assert_import(A, except(B), C, D, E) :- ((!), (is_list(C), ((!), (except(B, C, F), assert_import(A, F, _, D, E))))))).
src(prolog_xref, (assert_import(A, as(B, C), D, E, F) :- ((!), (pi_to_head(B, G), (rename_goal(G, C, H), ((in_export_list(G, D) -> (assert(imported(H, A, E)), assert_reexport(F, A, H))) ; (current_source_line(I), assert_called(A, '<directive>'(I), G, I)))))))).
src(prolog_xref, (assert_import(A, B, C, D, E) :- (pi_to_head(B, F), ((!), ((in_export_list(F, C) -> (assert(imported(F, A, D)), assert_reexport(E, A, F))) ; (current_source_line(G), assert_called(A, '<directive>'(G), F, G))))))).
src(prolog_xref, (assert_import(A, op(B, C, D), _, _, _) :- xref_push_op(A, B, C, D))).
src(prolog_xref, (in_export_list(_, A) :- (var(A), (!)))).
src(prolog_xref, (in_export_list(A, B) :- (member(C, B), pi_to_head(C, A)))).
src(prolog_xref, (assert_reexport(false, _, _) :- (!))).
src(prolog_xref, (assert_reexport(true, A, B) :- assert(exported(B, A)))).
src(prolog_xref, (process_import(:(A, B), C) :- (pi_to_head(B, D), ((!), ((((atom(A), (current_module(A), module_property(A, file(E)))) -> (true)) ; (E = ('<unknown>'))), assert(imported(D, C, E))))))).
src(prolog_xref, process_import(_, _)).
src(prolog_xref, assert_xmodule_callable([], _, _, _)).
src(prolog_xref, (assert_xmodule_callable([A|B], C, D, E) :- (((pi_to_head(:(C, A), F) -> assert(imported(F, D, E))) ; (true)), assert_xmodule_callable(B, C, D, E)))).
src(prolog_xref, (assert_op(A, op(B, C, :(D, E))) :- ((('$current_source_module'(D) -> (F = E)) ; (F = :(D, E))), ((xop(A, op(B, C, F)) -> (true)) ; assert(xop(A, op(B, C, F))))))).
src(prolog_xref, (assert_module(A, B) :- (xmodule(B, A), (!)))).
src(prolog_xref, (assert_module(A, B) :- ('$set_source_module'(B), (assert(xmodule(B, A)), ((module_property(B, class(system)) -> (retractall(xoption(A, register_called(_))), assert(xoption(A, register_called(all))))) ; (true)))))).
src(prolog_xref, (assert_module_export(_, []) :- (!))).
src(prolog_xref, (assert_module_export(A, [B|C]) :- ((!), (assert_module_export(A, B), assert_module_export(A, C))))).
src(prolog_xref, (assert_module_export(A, B) :- (pi_to_head(B, C), ((!), assert(exported(C, A)))))).
src(prolog_xref, (assert_module_export(A, op(B, C, D)) :- xref_push_op(A, B, C, D))).
src(prolog_xref, (assert_module3([], _) :- (!))).
src(prolog_xref, (assert_module3([A|B], C) :- ((!), (assert_module3(A, C), assert_module3(B, C))))).
src(prolog_xref, (assert_module3(A, B) :- process_use_module(library(((dialect) / A)), B, false))).
src(prolog_xref, (process_predicates(A, B, C) :- (is_list(B), ((!), process_predicate_list(B, A, C))))).
src(prolog_xref, (process_predicates(A, as(B, _), C) :- ((!), process_predicates(A, B, C)))).
src(prolog_xref, (process_predicates(A, B, C) :- process_predicate_comma(B, A, C))).
src(prolog_xref, process_predicate_list([], _, _)).
src(prolog_xref, (process_predicate_list([A|B], C, D) :- (((nonvar(A) -> call(C, A, D)) ; (true)), process_predicate_list(B, C, D)))).
src(prolog_xref, (process_predicate_comma(A, _, _) :- (var(A), (!)))).
src(prolog_xref, (process_predicate_comma(:(A, (B, C)), D, E) :- ((!), (process_predicate_comma(:(A, B), D, E), process_predicate_comma(:(A, C), D, E))))).
src(prolog_xref, (process_predicate_comma((A, B), C, D) :- ((!), (process_predicate_comma(A, C, D), process_predicate_comma(B, C, D))))).
src(prolog_xref, (process_predicate_comma(as(A, _), B, C) :- ((!), process_predicate_comma(A, B, C)))).
src(prolog_xref, (process_predicate_comma(A, B, C) :- call(B, A, C))).
src(prolog_xref, (assert_dynamic(A, B) :- (pi_to_head(A, C), ((thread_local(C, B, _) -> (true)) ; (current_source_line(D), assert(dynamic(C, B, D))))))).
src(prolog_xref, (assert_thread_local(A, B) :- (pi_to_head(A, C), (current_source_line(D), assert(thread_local(C, B, D)))))).
src(prolog_xref, (assert_multifile(A, B) :- (pi_to_head(A, C), (current_source_line(D), assert(multifile(C, B, D)))))).
src(prolog_xref, (assert_public(A, B) :- (pi_to_head(A, C), (current_source_line(D), (assert_called(B, '<public>'(D), C, D), assert(public(C, B, D))))))).
src(prolog_xref, (assert_export(A, B) :- (pi_to_head(A, C), ((!), assert(exported(C, B)))))).
src(prolog_xref, (pi_to_head(A, _) :- (var(A), ((!), (fail))))).
src(prolog_xref, (pi_to_head(:(A, B), :(A, C)) :- ((!), pi_to_head(B, C)))).
src(prolog_xref, (pi_to_head((A / B), C) :- functor(C, A, B))).
src(prolog_xref, (pi_to_head((A // B), C) :- ((D is (B + 2)), functor(C, A, D)))).
src(prolog_xref, (assert_used_class(A, B) :- (used_class(B, A), (!)))).
src(prolog_xref, (assert_used_class(A, B) :- assert(used_class(B, A)))).
src(prolog_xref, (assert_defined_class(A, B, _, _, _) :- (defined_class(B, _, _, A, _), (!)))).
src(prolog_xref, (assert_defined_class(_, _, _, (-), _) :- (!))).
src(prolog_xref, (assert_defined_class(A, B, C, D, E) :- (current_source_line(F), ((((E == @(default)) -> (G = (''))) ; ((is_list(E) -> atom_codes(G, E)) ; (string(E) -> atom_concat(E, '', G)))), (assert(defined_class(B, D, G, A, F)), ((((C = @(_)) -> (true)) ; assert_used_class(A, C)), assert_used_class(A, D))))))).
src(prolog_xref, (assert_defined_class(A, B, imported_from(_)) :- (defined_class(B, _, _, A, _), (!)))).
src(prolog_xref, (assert_defined_class(A, B, imported_from(C)) :- assert(defined_class(B, _, '', A, file(C))))).
src(prolog_xref, (generalise(A, A) :- (var(A), (!)))).
src(prolog_xref, (generalise(:(pce_principal, send_implementation(A, _, _)), :(pce_principal, send_implementation(A, _, _))) :- (atom(A), (!)))).
src(prolog_xref, (generalise(:(pce_principal, get_implementation(A, _, _, _)), :(pce_principal, get_implementation(A, _, _, _))) :- (atom(A), (!)))).
src(prolog_xref, (generalise('<directive>'(A), '<directive>'(A)) :- (!))).
src(prolog_xref, (generalise(test(A), test(A)) :- (current_test_unit(_, _), (ground(A), (!))))).
src(prolog_xref, (generalise(test(A, _), test(A, _)) :- (current_test_unit(_, _), (ground(A), (!))))).
src(prolog_xref, (generalise('<test_unit>'(A), '<test_unit>'(A)) :- (!))).
src(prolog_xref, (generalise(:(A, B), :(A, C)) :- (atom(A), ((!), generalise(B, C))))).
src(prolog_xref, (generalise(A, B) :- (callable(A), generalise_term(A, B)))).
src(prolog_xref, :-(multifile((:(prolog, ((xref_source_directory) / 2)), :(prolog, ((xref_source_file) / 3)))))).
src(prolog_xref, (xref_source_file(A, B, C) :- xref_source_file(A, B, C, []))).
src(prolog_xref, (xref_source_file(A, B, C, D) :- (nonvar(A), ((A = :(_, E)), ((!), (must_be(acyclic, E), xref_source_file(E, B, C, D))))))).
src(prolog_xref, (xref_source_file(A, B, _, _) :- (is_stream(A), ((!), (B = A))))).
src(prolog_xref, (xref_source_file(A, B, C, D) :- (nonvar(A), (:(prolog, xref_source_file(A, B, [relative_to(C)|D])), (!))))).
src(prolog_xref, (xref_source_file(A, B, C, D) :- (atom(A), (\+(is_absolute_file_name(A)), (((:(prolog, xref_source_directory(C, E)) -> (true)) ; (atom(C), file_directory_name(C, E))), (atomic_list_concat([E, (/), A], F), (absolute_file_name(F, G), (do_xref_source_file(G, B, D), (!))))))))).
src(prolog_xref, (xref_source_file(A, B, C, D) :- (do_xref_source_file(A, B, [relative_to(C)|D]), (!)))).
src(prolog_xref, (xref_source_file(_, _, _, A) :- (option(silent(true), A), ((!), (fail))))).
src(prolog_xref, (xref_source_file(A, _, B, _) :- (verbose(B), (\+(current_cond(_)), (print_message(warning, error(existence_error(file, A), _)), (fail)))))).
src(prolog_xref, (do_xref_source_file(A, B, C) :- (nonvar(A), (option(file_type(D), C, prolog), (absolute_file_name(A, E, [file_type(D), access(read), file_errors(fail)]), ((!), qlf_pl_file(E, B))))))).
src(prolog_xref, (do_xref_source_file(A, B, C) :- (atom(A), (file_name_extension(D, E, A), (:(user, prolog_file_type(E, source)), (option(file_type(prolog), C, prolog), (absolute_file_name(D, F, [file_type(prolog), access(read), file_errors(fail)]), qlf_pl_file(F, B)))))))).
src(prolog_xref, qlf_pl_file(A, A)).
src(prolog_xref, (is_qlf_file(A) :- (file_name_extension(_, B, A), (:(user, prolog_file_type(B, qlf)), (!))))).
src(prolog_xref, (canonical_source(A, B) :- ((ground(A) -> prolog_canonical_source(A, B)) ; (A = B)))).
src(prolog_xref, (goal_name_arity(A, B, C) :- ((compound(A) -> compound_name_arity(A, B, C)) ; (atom(A) -> ((B = A), (C = 0)))))).
src(prolog_xref, (generalise_term(A, B) :- ((compound(A) -> (compound_name_arity(A, C, D), compound_name_arity(B, C, D))) ; (B = A)))).
src(prolog_xref, (functor_name(A, B) :- ((compound(A) -> compound_name_arity(A, B, _)) ; (atom(A) -> (B = A))))).
src(prolog_xref, (rename_goal(A, B, C) :- ((compound(A) -> (compound_name_arity(A, _, D), compound_name_arity(C, B, D))) ; (C = B)))).
src(prolog_xref, ((<) :- multifile(:(prolog, ((message) // 1))))).
src(prolog_xref, (:(prolog, message(meta_predicate_after_call(A, B))) --> ({pi_head(C, B)}, [ansi(code, ':- meta_predicate(~p)', [A]), ((' declaration appears after call from ') - []), ansi(code, '~p', [C])]))).
src(prolog_codewalk, :-(module(prolog_codewalk, [((prolog_walk_code) / 1), ((prolog_program_clause) / 2)]))).
src(prolog_codewalk, :-(use_module(library(record), [((record) / 1), op(_, _, record)]))).
src(prolog_codewalk, :-(use_module(library(debug), [((debug) / 3), ((debugging) / 1), ((assertion) / 1)]))).
src(prolog_codewalk, :-(autoload(library(apply), [((maplist) / 2)]))).
src(prolog_codewalk, :-(autoload(library(error), [((must_be) / 2)]))).
src(prolog_codewalk, :-(autoload(library(listing), [((portray_clause) / 1)]))).
src(prolog_codewalk, :-(autoload(library(lists), [((member) / 2), ((nth1) / 3), ((append) / 3)]))).
src(prolog_codewalk, :-(autoload(library(option), [((meta_options) / 3)]))).
src(prolog_codewalk, :-(autoload(library(prolog_clause), [((clause_info) / 4), ((initialization_layout) / 4), ((clause_name) / 2)]))).
src(prolog_codewalk, :-(autoload(library(prolog_metainference), [((inferred_meta_predicate) / 2), ((infer_meta_predicate) / 2)]))).
src(prolog_codewalk, :-(meta_predicate(prolog_walk_code((:))))).
src(prolog_codewalk, :-(multifile((:(prolog, ((called_by) / 4)), :(prolog, ((called_by) / 2)))))).
src(prolog_codewalk, :-(predicate_options(((prolog_walk_code) / 1), 1, [undefined(oneof([ignore, error, trace])), autoload(boolean), clauses(list), module(atom), module_class(list(oneof([user, system, library, test, development]))), source(boolean), trace_reference(any), trace_condition(callable), on_trace(callable), on_edge(callable), infer_meta_predicates(oneof([false, true, all])), walk_meta_predicates(boolean), evaluate(boolean), verbose(boolean)]))).
src(prolog_codewalk, :-(record(walk_option((:(undefined, oneof([ignore, error, trace])) = (ignore)), (:(autoload, boolean) = (true)), (:(source, boolean) = (true)), :(module, atom), (:(module_class, list(oneof([user, system, library, test, development]))) = [user, library]), (:(infer_meta_predicates, oneof([false, true, all])) = (true)), (:(walk_meta_predicates, boolean) = (true)), :(clauses, list), (:(trace_reference, any) = (-)), :(trace_condition, callable), :(on_edge, callable), :(on_trace, callable), clause, caller, (initialization), undecided, :(evaluate, boolean), (:(verbose, boolean) = (false)))))).
src(prolog_codewalk, :-(thread_local(((multifile_predicate) / 3)))).
src(prolog_codewalk, (prolog_walk_code(A) :- (meta_options(is_meta, A, B), prolog_walk_code(1, B)))).
src(prolog_codewalk, (prolog_walk_code(A, B) :- (statistics(cputime, C), (make_walk_option(B, D, _), ((((walk_option_clauses(D, E), nonvar(E)) -> walk_clauses(E, D)) ; (forall((walk_option_module(D, F), (copy_term(F, G), (current_module(G), scan_module(G, D)))), find_walk_from_module(G, D)), (walk_from_multifile(D), walk_from_initialization(D)))), (infer_new_meta_predicates(H, D), (statistics(cputime, I), (((H \== []) -> ((J is (I - C)), (((walk_option_verbose(D, true) -> (K = (informational))) ; (K = (silent))), (print_message(K, codewalk(reiterate(H, A, J))), (succ(A, L), prolog_walk_code(L, B)))))) ; (true))))))))).
src(prolog_codewalk, is_meta(on_edge)).
src(prolog_codewalk, is_meta(on_trace)).
src(prolog_codewalk, is_meta(trace_condition)).
src(prolog_codewalk, (walk_clauses(A, B) :- (must_be(list, A), forall(member(C, A), (:(user, clause(D, E, C)), ((((D = :(F, G)) -> (true)) ; ((F = (user)), (G = D))), (walk_option_clause(B, C), (walk_option_caller(B, :(F, G)), walk_called_by_body(E, F, B))))))))).
src(prolog_codewalk, (scan_module(A, B) :- (walk_option_module(B, C), (nonvar(C), ((!), \+((A \= C))))))).
src(prolog_codewalk, (scan_module(A, B) :- (walk_option_module_class(B, C), (module_property(A, class(D)), (memberchk(D, C), (!)))))).
src(prolog_codewalk, (walk_from_initialization(A) :- (walk_option_caller(A, '<initialization>'), forall(init_goal_in_scope(B, C, A), (walk_option_initialization(A, C), walk_from_initialization(B, A)))))).
src(prolog_codewalk, (init_goal_in_scope(A, B, C) :- ('$init_goal'(_, A, B), ((B = :(D, _)), (((walk_option_module(C, E), nonvar(E)) -> module_property(E, file(D))) ; (((walk_option_module_class(C, F), source_file_property(D, module(G))) -> (module_property(G, class(H)), (memberchk(H, F), walk_option_module(C, G)))) ; (true))))))).
src(prolog_codewalk, (walk_from_initialization(:(A, B), C) :- (scan_module(A, C), ((!), walk_called_by_body(B, A, C))))).
src(prolog_codewalk, walk_from_initialization(_, _)).
src(prolog_codewalk, (find_walk_from_module(A, B) :- (debug(autoload, 'Analysing module ~q', [A]), (walk_option_module(B, A), forall(predicate_in_module(A, C), walk_called_by_pred(:(A, C), B)))))).
src(prolog_codewalk, (walk_called_by_pred(:(A, (B / C)), _) :- (multifile_predicate(B, C, A), (!)))).
src(prolog_codewalk, (walk_called_by_pred(:(A, (B / C)), _) :- (functor(D, B, C), (predicate_property(:(A, D), (multifile)), ((!), assertz(multifile_predicate(B, C, A))))))).
src(prolog_codewalk, (walk_called_by_pred(:(A, (B / C)), D) :- (functor(E, B, C), (((no_walk_property(F), predicate_property(:(A, E), F)) -> (true)) ; (walk_option_caller(D, :(A, E)), (walk_option_clause(D, G), forall(catch(clause(:(A, E), H, G), _, fail), walk_called_by_body(H, A, D)))))))).
src(prolog_codewalk, no_walk_property(number_of_rules(0))).
src(prolog_codewalk, no_walk_property(foreign)).
src(prolog_codewalk, (walk_from_multifile(A) :- forall(retract(multifile_predicate(B, C, D)), walk_called_by_multifile(:(D, (B / C)), A)))).
src(prolog_codewalk, (walk_called_by_multifile(:(A, (B / C)), D) :- (functor(E, B, C), forall(catch(clause_not_from_development(:(A, E), F, G, D), _, fail), (walk_option_clause(D, G), (walk_option_caller(D, :(A, E)), walk_called_by_body(F, A, D))))))).
src(prolog_codewalk, (clause_not_from_development(:(A, B), C, D, E) :- (clause(:(A, B), C, D), \+((clause_property(D, file(F)), (module_property(G, file(F)), \+(scan_module(G, E)))))))).
src(prolog_codewalk, (walk_called_by_body(A, _, _) :- ((A == (true)), (!)))).
src(prolog_codewalk, (walk_called_by_body(A, B, C) :- (set_undecided_of_walk_option(error, C, D), (set_evaluate_of_walk_option(false, D, E), (catch(walk_called(A, B, _, E), missing(F), walk_called_by_body(F, A, B, C)), (!)))))).
src(prolog_codewalk, (walk_called_by_body(A, B, C) :- (format(user_error, 'Failed to analyse:~n', []), (portray_clause((('<head>') :- A)), debug_walk(A, B, C))))).
src(prolog_codewalk, :-(if(debugging(codewalk(trace))))).
src(prolog_codewalk, (debug_walk(A, B, C) :- ((gtrace), walk_called_by_body(A, B, C)))).
src(prolog_codewalk, :-(else)).
src(prolog_codewalk, debug_walk(_, _, _)).
src(prolog_codewalk, :-(endif)).
src(prolog_codewalk, (walk_called_by_body(A, B, _, C) :- (debugging(codewalk), (format(user_error, 'Retrying due to ~w (~p)~n', [A, C]), (portray_clause((('<head>') :- B)), (fail)))))).
src(prolog_codewalk, (walk_called_by_body(undecided_call, A, B, C) :- catch(forall(walk_called(A, B, _, C), true), missing(D), walk_called_by_body(D, A, B, C)))).
src(prolog_codewalk, (walk_called_by_body(subterm_positions, A, B, C) :- (((((walk_option_clause(C, D), (nonvar(D), (clause_info(D, _, E, _), (E = term_position(_, _, _, _, [_, F]))))) -> (G = A)) ; (walk_option_initialization(C, H), (ground(H), ((H = :(_, _)), initialization_layout(H, :(B, A), G, F))))) -> catch(forall(walk_called(G, B, F, C), true), missing(subterm_positions), walk_called_by_body(no_positions, A, B, C))) ; (set_source_of_walk_option(false, C, I), forall(walk_called(A, B, _, I), true))))).
src(prolog_codewalk, (walk_called_by_body(no_positions, A, B, C) :- (set_source_of_walk_option(false, C, D), forall(walk_called(A, B, _, D), true)))).
src(prolog_codewalk, (walk_called(A, B, parentheses_term_position(_, _, C), D) :- (nonvar(C), ((!), walk_called(A, B, C, D))))).
src(prolog_codewalk, (walk_called(A, _, B, C) :- (var(A), ((!), undecided(A, B, C))))).
src(prolog_codewalk, (walk_called(:(A, B), _, term_position(_, _, _, _, [C, D]), E) :- ((!), ((nonvar(A) -> walk_called(B, A, D, E)) ; undecided(A, C, E))))).
src(prolog_codewalk, (walk_called((A, B), C, term_position(_, _, _, _, [D, E]), F) :- ((!), (walk_called(A, C, D, F), walk_called(B, C, E, F))))).
src(prolog_codewalk, (walk_called((A -> B), C, term_position(_, _, _, _, [D, E]), F) :- ((!), (walk_called(A, C, D, F), walk_called(B, C, E, F))))).
src(prolog_codewalk, (walk_called(*->(A, B), C, term_position(_, _, _, _, [D, E]), F) :- ((!), (walk_called(A, C, D, F), walk_called(B, C, E, F))))).
src(prolog_codewalk, (walk_called(\+(A), B, term_position(_, _, _, _, [C]), D) :- ((!), \+(\+(walk_called(A, B, C, D)))))).
src(prolog_codewalk, (walk_called((A ; B), C, term_position(_, _, _, _, [D, E]), F) :- ((!), (((walk_option_evaluate(F, G), (G == (true))) -> ((H = (A ; B)), (setof(H, (walk_called(A, C, D, F) ; walk_called(B, C, E, F)), I), (variants(I, J), member(H, J))))) ; (\+(\+(walk_called(A, C, D, F))), \+(\+(walk_called(B, C, E, F)))))))).
src(prolog_codewalk, (walk_called(A, B, C, D) :- (walk_option_trace_reference(D, E), ((E \== (-)), (((subsumes_term(E, :(B, A)) -> (F = B)) ; (predicate_property(:(B, A), imported_from(F)), subsumes_term(E, :(F, A)))), (trace_condition(:(F, A), C, D), (print_reference(:(F, A), C, trace, D), (fail)))))))).
src(prolog_codewalk, (walk_called(A, B, _, C) :- (evaluate(A, B, C), (!)))).
src(prolog_codewalk, (walk_called(autoload_call(_), _, _, _) :- (!))).
src(prolog_codewalk, (walk_called(call(_), _, _, _) :- (!))).
src(prolog_codewalk, (walk_called(A, B, C, D) :- (((((predicate_property(:(B, A), imported_from(E)) -> (true)) ; (E = B)), :(prolog, called_by(A, E, B, F))) ; (:(prolog, called_by(A, F)) ; called_by(A, F))), ((F \== []), ((!), walk_called_by(F, B, A, C, D)))))).
src(prolog_codewalk, (walk_called(A, B, term_position(_, C, _, _, D), E) :- (walk_option_walk_meta_predicates(E, true), (((walk_option_autoload(E, false) -> (nonvar(B), '$get_predicate_attribute'(:(B, A), defined, 1))) ; (true)), ((predicate_property(:(B, A), meta_predicate(F)) ; inferred_meta_predicate(:(B, A), F)), ((!), (walk_option_clause(E, G), (register_possible_meta_clause(G), walk_meta_call(1, F, A, B, D, (C - C), E))))))))).
src(prolog_codewalk, (walk_called(A, _, _, _) :- (blob(A, closure), ((!), ('$closure_predicate'(A, :(B, (C / D))), (functor(E, C, D), '$get_predicate_attribute'(:(B, E), defined, 1))))))).
src(prolog_codewalk, (walk_called(A, _, _, _) :- (compound(A), (compound_name_arity(A, B, _), (blob(B, closure), ((!), ('$closure_predicate'(B, :(C, (D / E))), (functor(F, D, E), '$get_predicate_attribute'(:(C, F), defined, 1))))))))).
src(prolog_codewalk, (walk_called(A, B, _, _) :- (nonvar(B), ('$get_predicate_attribute'(:(B, A), defined, 1), (!))))).
src(prolog_codewalk, (walk_called(A, B, C, D) :- (callable(A), ((!), undefined(:(B, A), C, D))))).
src(prolog_codewalk, (walk_called(A, _, B, C) :- not_callable(A, B, C))).
src(prolog_codewalk, trace_condition(_, _, _)).
src(prolog_codewalk, (undecided(A, B, C) :- (walk_option_undecided(C, D), (((var(D) -> (E = (ignore))) ; (E = D)), undecided(E, A, B, C))))).
src(prolog_codewalk, (undecided(ignore, _, _, _) :- (!))).
src(prolog_codewalk, (undecided(error, _, _, _) :- throw(missing(undecided_call)))).
src(prolog_codewalk, (evaluate(A, B, C) :- (walk_option_evaluate(C, D), ((D \== (false)), evaluate(A, B))))).
src(prolog_codewalk, (evaluate((A = B), _) :- unify_with_occurs_check(A, B))).
src(prolog_codewalk, (undefined(_, _, A) :- (walk_option_undefined(A, ignore), (!)))).
src(prolog_codewalk, (undefined(A, _, _) :- (predicate_property(A, autoload(_)), (!)))).
src(prolog_codewalk, (undefined(A, B, C) :- (((walk_option_undefined(C, trace) -> (D = (trace))) ; (D = (undefined))), print_reference(A, B, D, C)))).
src(prolog_codewalk, (not_callable(A, B, C) :- print_reference(A, B, not_callable, C))).
src(prolog_codewalk, (print_reference(A, B, C, D) :- (walk_option_clause(D, E), (nonvar(E), ((!), ((((compound(B), (arg(1, B, F), integer(F))) -> (G = clause_term_position(E, B))) ; ((walk_option_source(D, false) -> (G = clause(E))) ; ((G = _), throw(missing(subterm_positions))))), print_reference2(A, G, C, D))))))).
src(prolog_codewalk, (print_reference(A, B, C, D) :- (walk_option_initialization(D, E), (nonvar(E), ((E = :(F, G)), ((!), ((((compound(B), (arg(1, B, H), integer(H))) -> (I = file_term_position(F, B))) ; ((walk_option_source(D, false) -> (I = file(F, G, (-1), _))) ; ((I = _), throw(missing(subterm_positions))))), print_reference2(A, I, C, D)))))))).
src(prolog_codewalk, (print_reference(A, _, B, C) :- print_reference2(A, _, B, C))).
src(prolog_codewalk, (print_reference2(A, B, trace, C) :- (walk_option_on_trace(C, D), (nonvar(D), (walk_option_caller(C, E), (call(D, A, E, B), (!))))))).
src(prolog_codewalk, (print_reference2(A, B, trace, C) :- (walk_option_on_edge(C, D), (nonvar(D), (walk_option_caller(C, E), (translate_location(B, F), (call(D, A, E, F), (!)))))))).
src(prolog_codewalk, (print_reference2(A, B, C, _) :- (make_message(C, A, B, D, E), print_message(E, D)))).
src(prolog_codewalk, (make_message(undefined, A, B, error(existence_error(procedure, C), B), error) :- goal_pi(A, C))).
src(prolog_codewalk, make_message(not_callable, A, B, error(type_error(callable, A), B), error)).
src(prolog_codewalk, (make_message(trace, A, B, trace_call_to(C, B), informational) :- goal_pi(A, C))).
src(prolog_codewalk, (goal_pi(A, :(B, (C / D))) :- (strip_module(A, B, E), (callable(E), ((!), functor(E, C, D)))))).
src(prolog_codewalk, goal_pi(A, A)).
src(prolog_codewalk, :-(dynamic(((possible_meta_predicate) / 2)))).
src(prolog_codewalk, (register_possible_meta_clause(A) :- (nonvar(A), (clause_property(A, predicate(B)), (pi_head(B, C, D), (module_property(D, class(user)), (\+(predicate_property(:(D, C), meta_predicate(_))), (\+(inferred_meta_predicate(:(D, C), _)), (\+(possible_meta_predicate(C, D)), ((!), assertz(possible_meta_predicate(C, D)))))))))))).
src(prolog_codewalk, register_possible_meta_clause(_)).
src(prolog_codewalk, (pi_head(:(A, (B / C)), D, A) :- ((!), functor(D, B, C)))).
src(prolog_codewalk, (pi_head(_, _, _) :- assertion(fail))).
src(prolog_codewalk, (infer_new_meta_predicates([], A) :- (walk_option_infer_meta_predicates(A, false), (!)))).
src(prolog_codewalk, (infer_new_meta_predicates(A, B) :- findall(:(C, D), (retract(possible_meta_predicate(E, C)), (infer_meta_predicate(:(C, E), D), ((walk_option_infer_meta_predicates(B, all) -> (true)) ; calling_metaspec(D)))), A))).
src(prolog_codewalk, (calling_metaspec(A) :- (arg(_, A, B), (calling_metaarg(B), (!))))).
src(prolog_codewalk, (calling_metaarg(A) :- (integer(A), (!)))).
src(prolog_codewalk, calling_metaarg((^))).
src(prolog_codewalk, calling_metaarg((//))).
src(prolog_codewalk, (walk_meta_call(A, B, C, D, E, F, G) :- (arg(A, B, H), ((!), ((((E = [I|J]) -> (true)) ; ((I = F), (J = []))), (((integer(H) -> (arg(A, C, K), (extend(K, H, L, I, M, G), walk_called(L, D, M, G)))) ; (((H == (^)) -> (arg(A, C, K), (remove_quantifier(K, L, I, M, D, N, G), walk_called(L, N, M, G)))) ; (((H == (//)) -> (arg(A, C, O), walk_dcg_body(O, D, I, G))) ; (true)))), (succ(A, P), walk_meta_call(P, B, C, D, J, F, G)))))))).
src(prolog_codewalk, walk_meta_call(_, _, _, _, _, _, _)).
src(prolog_codewalk, (remove_quantifier(A, _, B, B, C, C, D) :- (var(A), ((!), undecided(A, B, D))))).
src(prolog_codewalk, (remove_quantifier((_ ^ A), B, term_position(_, _, _, _, [_, C]), D, E, F, G) :- ((!), remove_quantifier(A, B, C, D, E, F, G)))).
src(prolog_codewalk, (remove_quantifier(:(A, B), C, term_position(_, _, _, _, [_, D]), E, _, F, G) :- ((!), remove_quantifier(B, C, D, E, A, F, G)))).
src(prolog_codewalk, remove_quantifier(A, A, B, B, C, C, _)).
src(prolog_codewalk, (called_by(prolog_listen(A, B), [(B + C)]) :- event_xargs(A, C))).
src(prolog_codewalk, (called_by(prolog_listen(A, B, _), [(B + C)]) :- event_xargs(A, C))).
src(prolog_codewalk, (event_xargs(A, _) :- (var(A), ((!), (fail))))).
src(prolog_codewalk, event_xargs(abort, 0)).
src(prolog_codewalk, event_xargs(erase, 1)).
src(prolog_codewalk, event_xargs(break, 3)).
src(prolog_codewalk, event_xargs(frame_finished, 1)).
src(prolog_codewalk, event_xargs(thread_exit, 1)).
src(prolog_codewalk, event_xargs(this_thread_exit, 0)).
src(prolog_codewalk, (event_xargs(A, 2) :- event_pi(A))).
src(prolog_codewalk, (event_pi(:(_, A)) :- ((!), event_pi(A)))).
src(prolog_codewalk, event_pi((_ / _))).
src(prolog_codewalk, event_pi((_ // _))).
src(prolog_codewalk, walk_called_by([], _, _, _, _)).
src(prolog_codewalk, (walk_called_by([A|B], C, D, E, F) :- ((((A = (G + H)) -> (subterm_pos(G, C, D, E, I, J), ((extend(I, H, K, J, L, F) -> walk_called(K, C, L, F)) ; (true)))) ; (subterm_pos(A, C, D, E, I, J), walk_called(I, C, J, F))), walk_called_by(B, C, D, E, F)))).
src(prolog_codewalk, (subterm_pos(A, _, B, C, A, D) :- (subterm_pos(A, B, C, D), (!)))).
src(prolog_codewalk, (subterm_pos(A, B, C, D, E, F) :- (nonvar(A), ((A = :(B, G)), ((!), subterm_pos(G, B, C, D, E, F)))))).
src(prolog_codewalk, subterm_pos(A, _, _, _, A, _)).
src(prolog_codewalk, (subterm_pos(A, B, C, D) :- (subterm_pos(A, B, same_term, C, D), (!)))).
src(prolog_codewalk, (subterm_pos(A, B, C, D) :- (subterm_pos(A, B, (==), C, D), (!)))).
src(prolog_codewalk, (subterm_pos(A, B, C, D) :- (subterm_pos(A, B, (=@=), C, D), (!)))).
src(prolog_codewalk, (subterm_pos(A, B, C, D) :- (subterm_pos(A, B, subsumes_term, C, D), (!)))).
src(prolog_codewalk, (walk_dcg_body(A, _, B, C) :- (var(A), ((!), undecided(A, B, C))))).
src(prolog_codewalk, (walk_dcg_body([], _, _, _) :- (!))).
src(prolog_codewalk, (walk_dcg_body([_|_], _, _, _) :- (!))).
src(prolog_codewalk, (walk_dcg_body(A, _, _, _) :- (string(A), (!)))).
src(prolog_codewalk, (walk_dcg_body(!, _, _, _) :- (!))).
src(prolog_codewalk, (walk_dcg_body(:(A, B), _, term_position(_, _, _, _, [C, D]), E) :- ((!), ((nonvar(A) -> walk_dcg_body(B, A, D, E)) ; undecided(A, C, E))))).
src(prolog_codewalk, (walk_dcg_body((A, B), C, term_position(_, _, _, _, [D, E]), F) :- ((!), (walk_dcg_body(A, C, D, F), walk_dcg_body(B, C, E, F))))).
src(prolog_codewalk, (walk_dcg_body((A -> B), C, term_position(_, _, _, _, [D, E]), F) :- ((!), (walk_dcg_body(A, C, D, F), walk_dcg_body(B, C, E, F))))).
src(prolog_codewalk, (walk_dcg_body(*->(A, B), C, term_position(_, _, _, _, [D, E]), F) :- ((!), (walk_dcg_body(A, C, D, F), walk_dcg_body(B, C, E, F))))).
src(prolog_codewalk, (walk_dcg_body((A ; B), C, term_position(_, _, _, _, [D, E]), F) :- ((!), (walk_dcg_body(A, C, D, F) ; walk_dcg_body(B, C, E, F))))).
src(prolog_codewalk, (walk_dcg_body('|'(A, B), C, term_position(_, _, _, _, [D, E]), F) :- ((!), (walk_dcg_body(A, C, D, F) ; walk_dcg_body(B, C, E, F))))).
src(prolog_codewalk, (walk_dcg_body({A}, B, brace_term_position(_, _, C), D) :- ((!), walk_called(A, B, C, D)))).
src(prolog_codewalk, (walk_dcg_body(A, B, C, D) :- (extend(A, 2, E, C, F, D), walk_called(E, B, F, D)))).
src(prolog_codewalk, :-(meta_predicate((subterm_pos((+), (+), 2, (+), (-)), sublist_pos((+), (+), (+), (+), 2, (-)))))).
src(prolog_codewalk, :-(public(((subterm_pos) / 5)))).
src(prolog_codewalk, (subterm_pos(_, _, _, A, _) :- (var(A), ((!), (fail))))).
src(prolog_codewalk, (subterm_pos(A, B, C, D, D) :- (call(C, A, B), (!)))).
src(prolog_codewalk, (subterm_pos(A, B, C, term_position(_, _, _, _, D), E) :- (is_list(D), (compound(B), (nth1(F, D, G), (arg(F, B, H), subterm_pos(A, H, C, G, E))))))).
src(prolog_codewalk, (subterm_pos(A, B, C, list_position(_, _, D, E), F) :- sublist_pos(D, E, A, B, C, F))).
src(prolog_codewalk, (subterm_pos(A, {B}, C, brace_term_position(_, _, D), E) :- subterm_pos(A, B, C, D, E))).
src(prolog_codewalk, (sublist_pos([A|B], C, D, [E|F], G, H) :- (subterm_pos(D, E, G, A, H) ; sublist_pos(B, C, D, F, G, H)))).
src(prolog_codewalk, (sublist_pos([], A, B, C, D, E) :- ((A \== (none)), subterm_pos(B, C, D, A, E)))).
src(prolog_codewalk, (extend(A, 0, A, B, B, _) :- (!))).
src(prolog_codewalk, (extend(A, _, _, B, B, C) :- (var(A), ((!), undecided(A, B, C))))).
src(prolog_codewalk, (extend(:(A, B), C, :(A, D), term_position(E, F, G, H, [I, J]), term_position(E, F, G, H, [I, K]), L) :- ((!), (((var(A) -> undecided(C, I, L)) ; (true)), extend(B, C, D, J, K, L))))).
src(prolog_codewalk, (extend(A, B, C, D, E, _) :- (callable(A), ((!), ((A =.. F), (length(G, B), (extend_term_pos(D, B, E), (append(F, G, H), (C =.. H))))))))).
src(prolog_codewalk, (extend(A, B, :(C, D), E, F, G) :- (blob(A, closure), ((!), ('$closure_predicate'(A, :(C, (H / I))), (length(J, B), (extend_term_pos(E, B, F), ((D =.. [H|J]), (((B =:= I) -> (true)) ; print_reference(A, E, closure_arity_mismatch, G)))))))))).
src(prolog_codewalk, (extend(A, _, _, B, _, C) :- print_reference(A, B, not_callable, C))).
src(prolog_codewalk, (extend_term_pos(A, _, _) :- (var(A), (!)))).
src(prolog_codewalk, (extend_term_pos(term_position(A, B, C, D, E), F, term_position(A, B, C, D, G)) :- ((!), (length(H, F), (maplist(=((0 - 0)), H), append(E, H, G)))))).
src(prolog_codewalk, (extend_term_pos((A - B), C, term_position(A, B, A, B, D)) :- (length(D, C), maplist(=((0 - 0)), D)))).
src(prolog_codewalk, variants([], [])).
src(prolog_codewalk, (variants([A|B], C) :- variants(B, A, C))).
src(prolog_codewalk, variants([], A, [A])).
src(prolog_codewalk, (variants([A|B], C, D) :- ((=@=(A, C) -> variants(B, C, D)) ; ((D = [C|E]), variants(B, A, E))))).
src(prolog_codewalk, (predicate_in_module(A, B) :- (current_predicate(:(A, B)), ((B = (C / D)), (\+(hidden_predicate(C, D)), (functor(E, C, D), \+(predicate_property(:(A, E), imported_from(_))))))))).
src(prolog_codewalk, (hidden_predicate(A, _) :- (atom(A), sub_atom(A, 0, _, _, '$wrap$')))).
src(prolog_codewalk, (prolog_program_clause(A, B) :- (make_walk_option(B, C, _), setup_call_cleanup(true, ((current_module(D), (scan_module(D, C), module_clause(D, A, C))) ; ((retract(multifile_predicate(E, F, G)), multifile_clause(A, :(G, (E / F)), C)) ; initialization_clause(A, C))), retractall(multifile_predicate(_, _, _)))))).
src(prolog_codewalk, (module_clause(A, B, _) :- (predicate_in_module(A, (C / D)), (\+(multifile_predicate(C, D, A)), (functor(E, C, D), ((predicate_property(:(A, E), (multifile)) -> (assertz(multifile_predicate(C, D, A)), (fail))) ; (((predicate_property(:(A, E), F), no_enum_property(F)) -> (fail)) ; catch(nth_clause(:(A, E), _, B), _, fail)))))))).
src(prolog_codewalk, no_enum_property(foreign)).
src(prolog_codewalk, (multifile_clause(A, :(B, (C / D)), E) :- (functor(F, C, D), catch(clauseref_not_from_development(:(B, F), A, E), _, fail)))).
src(prolog_codewalk, (clauseref_not_from_development(:(A, B), C, D) :- (nth_clause(:(A, B), _, C), \+((clause_property(C, file(E)), (module_property(F, file(E)), \+(scan_module(F, D)))))))).
src(prolog_codewalk, (initialization_clause(A, B) :- (catch(clause(:(system, '$init_goal'(_, :(C, _), D)), true, A), _, fail), (walk_option_initialization(B, D), scan_module(C, B))))).
src(prolog_codewalk, :-(multifile((:(prolog, ((message) // 1)), :(prolog, ((message_location) // 1)))))).
src(prolog_codewalk, (:(prolog, message(trace_call_to(A, B))) --> ([(('Call to ~q at ') - [A])], :('$messages', swi_location(B))))).
src(prolog_codewalk, (:(prolog, message_location(clause_term_position(A, B))) --> ({clause_property(A, file(C))}, message_location_file_term_position(C, B)))).
src(prolog_codewalk, (:(prolog, message_location(clause(A))) --> ({(clause_property(A, file(B)), clause_property(A, line_count(C)))}, ((!), [url(:(B, C)), ': '])))).
src(prolog_codewalk, (:(prolog, message_location(clause(A))) --> ({clause_name(A, B)}, [(('~w: ') - [B])]))).
src(prolog_codewalk, (:(prolog, message_location(file_term_position(A, B))) --> message_location_file_term_position(A, B))).
src(prolog_codewalk, (:(prolog, message(codewalk(reiterate(A, B, C)))) --> ([(('Found new meta-predicates in iteration ~w (~3f sec)') - [B, C]), nl], (meta_decls(A), [(('Restarting analysis ...') - []), nl])))).
src(prolog_codewalk, (meta_decls([]) --> [])).
src(prolog_codewalk, (meta_decls([A|B]) --> ([((':- meta_predicate ~q.') - [A]), nl], meta_decls(B)))).
src(prolog_codewalk, (message_location_file_term_position(A, B) --> ({(arg(1, B, C), filepos_line(A, C, D, E))}, [url(:(A, :(D, E))), ': ']))).
src(prolog_codewalk, (filepos_line(A, B, C, D) :- setup_call_cleanup((open(A, read, E), open_null_stream(F)), (copy_stream_data(E, F, B), (stream_property(E, position(G)), (stream_position_data(line_count, G, C), stream_position_data(line_position, G, D)))), (close(F), close(E))))).
src(listing, :-(module(prolog_listing, [((listing) / 0), ((listing) / 1), ((listing) / 2), ((portray_clause) / 1), ((portray_clause) / 2), ((portray_clause) / 3)]))).
src(listing, :-(use_module(library(settings), [((setting) / 4), ((setting) / 2)]))).
src(listing, :-(autoload(library(ansi_term), [((ansi_format) / 3), ((ansi_hyperlink) / 2)]))).
src(listing, :-(autoload(library(apply), [((foldl) / 4), ((exclude) / 3)]))).
src(listing, :-(use_module(library(debug), [((debug) / 3)]))).
src(listing, :-(autoload(library(error), [((instantiation_error) / 1), ((must_be) / 2)]))).
src(listing, :-(autoload(library(lists), [((member) / 2), ((append) / 3)]))).
src(listing, :-(autoload(library(option), [((option) / 2), ((option) / 3), ((meta_options) / 3)]))).
src(listing, :-(autoload(library(prolog_clause), [((clause_info) / 5)]))).
src(listing, :-(autoload(library(prolog_code), [((most_general_goal) / 2), ((pi_head) / 2)]))).
src(listing, :-(if(exists_source(library(thread))))).
src(listing, :-(autoload(library(thread), [((call_in_thread) / 3)]))).
src(listing, :-(endif)).
src(listing, :-(module_transparent(((listing) / 0)))).
src(listing, :-(meta_predicate((listing((:)), (listing((:), (+)), portray_clause((+), (+), (:))))))).
src(listing, :-(predicate_options(((listing) / 2), 2, [thread(atom), source(boolean), pass_to(((portray_clause) / 3), 3)]))).
src(listing, :-(predicate_options(((portray_clause) / 3), 3, [indent(nonneg), pass_to(:(system, ((write_term) / 3)), 3)]))).
src(listing, :-(multifile(:(prolog, ((locate_clauses) / 2))))).
src(listing, :-(setting(:(listing, body_indentation), nonneg, 4, 'Indentation used goals in the body'))).
src(listing, :-(setting(:(listing, tab_distance), nonneg, 0, 'Distance between tab-stops.  0 uses only spaces'))).
src(listing, :-(setting(:(listing, cut_on_same_line), boolean, false, 'Place cuts (!) on the same line'))).
src(listing, :-(setting(:(listing, line_width), nonneg, 78, 'Width of a line.  0 is infinite'))).
src(listing, :-(setting(:(listing, comment_ansi_attributes), list, [fg(green)], 'ansi_format/3 attributes to print comments'))).
src(listing, ((listing) :- (context_module(A), list_module(A, [])))).
src(listing, (list_module(A, B) :- ((current_predicate(_, :(A, C)), (\+(predicate_property(:(A, C), imported_from(_))), (strip_module(C, _, D), (functor(D, E, _), ((((predicate_property(:(A, C), built_in) ; sub_atom(E, 0, _, _, ($))) -> current_prolog_flag(access_level, system)) ; (true)), ((nl), (list_predicate(:(A, D), A, B), (fail)))))))) ; (true)))).
src(listing, (listing(A) :- listing(A, []))).
src(listing, (listing(A, B) :- call_cleanup(listing_(A, B), close_sources))).
src(listing, (listing_(:(A, B), C) :- (var(B), ((!), list_module(A, C))))).
src(listing, (listing_(:(A, B), C) :- (is_list(B), ((!), forall(member(D, B), listing_(:(A, D), C)))))).
src(listing, (listing_(:(A, B), C) :- (blob(B, clause), ((!), list_clauserefs([B], A, C))))).
src(listing, (listing_(A, B) :- ((:(prolog, locate_clauses(A, C)) -> (strip_module(A, D, _), list_clauserefs(C, D, B))) ; ('$find_predicate'(A, E), list_predicates(E, A, B))))).
src(listing, (list_clauserefs([], _, _) :- (!))).
src(listing, (list_clauserefs([A|B], C, D) :- ((!), (list_clauserefs(A, C, D), list_clauserefs(B, C, D))))).
src(listing, (list_clauserefs(A, B, C) :- (@(rule(:(D, _), E, A), B), list_clause(:(D, E), A, B, C)))).
src(listing, (list_predicates(A, :(B, C), D) :- (member(E, A), (pi_to_head(E, F), (unify_args(F, C), (list_define(F, G), (list_predicate(G, B, D), ((nl), (fail))))))))).
src(listing, list_predicates(_, _, _)).
src(listing, (list_define(A, :(B, A)) :- (compound(A), ((A \= :(_, _)), (functor(A, C, D), ('$find_library'(_, C, D, B, E), ((!), use_module(E, [])))))))).
src(listing, (list_define(:(A, B), :(C, B)) :- ('$define_predicate'(:(A, B)), ((predicate_property(:(A, B), imported_from(C)) -> (true)) ; (C = A))))).
src(listing, (pi_to_head(A, _) :- (var(A), ((!), instantiation_error(A))))).
src(listing, (pi_to_head(:(A, B), :(A, C)) :- ((!), pi_to_head(B, C)))).
src(listing, (pi_to_head((A / B), C) :- functor(C, A, B))).
src(listing, (unify_args(_, (_ / _)) :- (!))).
src(listing, (unify_args(A, A) :- (!))).
src(listing, (unify_args(:(_, A), A) :- (!))).
src(listing, unify_args(_, _)).
src(listing, (list_predicate(A, B, _) :- (predicate_property(A, undefined), ((!), (decl_term(A, B, C), comment([(('%   Undefined: ~q~n') - [C])])))))).
src(listing, (list_predicate(A, B, _) :- (predicate_property(A, foreign), ((!), (decl_term(A, B, C), (comment([(('%   Foreign: ~q~n') - [C])]), (('$foreign_predicate_source'(A, D) -> comment([(('%   Implemented by ~w~n') - [D])])) ; (true)))))))).
src(listing, (list_predicate(A, B, C) :- (notify_changed(A, B), (list_declarations(A, B), list_clauses(A, B, C))))).
src(listing, (decl_term(A, B, C) :- (strip_module(A, D, E), (functor(E, F, G), ((hide_module(D, B, E) -> (C = (F / G))) ; (C = :(D, (F / G)))))))).
src(listing, decl((thread_local), (thread_local))).
src(listing, decl((dynamic), (dynamic))).
src(listing, decl((volatile), (volatile))).
src(listing, decl((multifile), (multifile))).
src(listing, decl((public), (public))).
src(listing, (declaration(A, B, C) :- (predicate_property(A, tabled), ((A = :(D, E)), ((:(D, '$table_mode'(E, E, _)) -> (decl_term(A, B, F), (table_options(A, F, G), (C = table(G))))) ; (comment('[% tabled using answer subsumption~n]'), (fail))))))).
src(listing, (declaration(A, B, C) :- (decl(D, E), (predicate_property(A, D), (decl_term(A, B, F), (C =.. [E, F])))))).
src(listing, (declaration(A, B, C) :- (predicate_property(A, meta_predicate(D)), (strip_module(A, E, _), (((((E == (system)) ; (B == E)) -> (C = meta_predicate(D))) ; (C = meta_predicate(:(E, D)))), ((meta_implies_transparent(D) -> (!)) ; (true))))))).
src(listing, (declaration(A, B, C) :- (predicate_property(A, transparent), (decl_term(A, B, D), (C = module_transparent(D)))))).
src(listing, (meta_implies_transparent(A) :- (compound(A), (arg(_, A, B), (implies_transparent(B), (!)))))).
src(listing, (implies_transparent(A) :- (integer(A), (!)))).
src(listing, implies_transparent((:))).
src(listing, implies_transparent((//))).
src(listing, implies_transparent((^))).
src(listing, (table_options(A, B, as(B, C)) :- (findall(D, predicate_property(A, tabled(D)), [E|F]), ((!), foldl(table_option, F, E, C))))).
src(listing, table_options(_, A, A)).
src(listing, table_option(A, B, (A, B))).
src(listing, (list_declarations(A, B) :- (findall(C, declaration(A, B, C), D), (((D == []) -> (true)) ; (write_declarations(D, B), format('~n', [])))))).
src(listing, (write_declarations([], _) :- (!))).
src(listing, (write_declarations([A|B], C) :- (format(':- ~q.~n', [A]), write_declarations(B, C)))).
src(listing, (list_clauses(A, B, C) :- (predicate_property(A, (thread_local)), (option(thread(D), C), ((!), (strip_module(A, E, F), (most_general_goal(F, G), (option(timeout(H), C, 0.2), (call_in_thread(D, find_clauses(:(E, G), F, I), [timeout(H), on_timeout(print_message(warning, listing(thread_local(A, D, timeout(H)))))]), forall(member(J, I), (rule(:(E, G), K, J), list_clause(:(E, K), J, B, C)))))))))))).
src(listing, :-(if(current_predicate((('$local_definitions') / 2))))).
src(listing, (list_clauses(A, B, _) :- (predicate_property(A, (thread_local)), (\+((predicate_property(A, number_of_clauses(C)), (C > 0))), ((!), (decl_term(A, B, D), ('$local_definitions'(A, E), (((E == []) -> comment([(('%   No thread has clauses for ~p~n') - [D])])) ; ((F = 10), (length(E, G), (thread_self(H), (thread_name(H, I), (comment([(('%   Calling thread (~p) has no clauses for ~p. Other threads have:~n') - [I, D])]), (sort(2, (>=), E, J), ((((G > F) -> (length(K, F), append(K, _, J))) ; (K = J)), (((member((L - M), K), (thread_name(L, N), (comment([(('%~t~D~8| clauses in thread ~p~n') - [M, N])]), (fail)))) ; (true)), (((G > F) -> ((O is (G - F)), comment([(('%   ~D more threads have clauses for ~p~n') - [O, D])]))) ; (true)))))))))))))))))).
src(listing, :-(endif)).
src(listing, (list_clauses(A, B, C) :- (strip_module(A, D, E), (most_general_goal(E, F), forall(find_clause(:(D, F), E, G, H), list_clause(:(D, G), H, B, C)))))).
src(listing, (thread_name(A, B) :- ((atom(A) -> (B = A)) ; catch(thread_property(A, id(B)), error(_, _), (B = A))))).
src(listing, (find_clauses(A, B, C) :- findall(D, find_clause(A, B, _, D), C))).
src(listing, (find_clause(A, B, C, D) :- (rule(A, C, D), \+(\+(rule_head(C, B)))))).
src(listing, (rule_head((A :- _), B) :- ((!), (B = A)))).
src(listing, (rule_head(=>((A, _), _), B) :- ((!), (B = A)))).
src(listing, (rule_head(=>(A, _), B) :- ((!), (B = A)))).
src(listing, (rule_head(?=>(A, _), B) :- ((!), (B = A)))).
src(listing, rule_head(A, A)).
src(listing, (list_clause(_, A, _, B) :- (option(source(true), B), (((clause_property(A, file(C)), (clause_property(A, line_count(D)), (catch(source_clause_string(C, D, E, F), _, fail), debug(listing(source), 'Read ~w:~d: "~s"~n', [C, D, E])))) -> ((!), ((((F == (true)) -> comment(['% From ', url(:(C, D)), '~n'])) ; (true)), writeln(E)))) ; (((decompiled) -> (fail)) ; (asserta(decompiled), (comment('[% From database (decompiled)~n]'), (fail)))))))).
src(listing, (list_clause(:(A, (B :- C)), D, E, F) :- ((!), list_clause(:(A, B), C, (:-), D, E, F)))).
src(listing, (list_clause(:(A, =>(B, C)), D, E, F) :- list_clause(:(A, B), C, (=>), D, E, F))).
src(listing, (list_clause(:(A, B), C, D, E) :- ((!), list_clause(:(A, B), true, (:-), C, D, E)))).
src(listing, (list_clause(:(A, B), C, D, E, F, G) :- (restore_variable_names(A, B, C, E, G), (write_module(A, F, B), ((H =.. [D, B, C]), (write_options(G, I), (current_output(J), portray_clause(J, H, I)))))))).
src(listing, (write_options(A, B) :- exclude(listing_option, A, B))).
src(listing, (listing_option(A) :- (functor(A, B, 1), listing_option_name(B)))).
src(listing, listing_option_name(variable_names)).
src(listing, listing_option_name(source)).
src(listing, listing_option_name(thread)).
src(listing, listing_option_name(timeout)).
src(listing, (restore_variable_names(A, B, C, D, E) :- (option(variable_names(source), E, source), (catch(clause_info(D, _, _, _, [head(F), body(C), variable_names(G)]), _, true), (unify_head(A, B, F), ((!), (bind_vars(G), name_other_vars((B :- C), G)))))))).
src(listing, restore_variable_names(_, _, _, _, _)).
src(listing, (unify_head(A, B, :(A, B)) :- (!))).
src(listing, (unify_head(_, A, A) :- (!))).
src(listing, unify_head(_, _, _)).
src(listing, (bind_vars([]) :- (!))).
src(listing, (bind_vars([(A = B)|C]) :- (ignore((B = '$VAR'(A))), bind_vars(C)))).
src(listing, (name_other_vars(A, B) :- (term_singletons(A, C), (bind_singletons(C), (term_variables(A, D), name_vars(D, 0, B)))))).
src(listing, bind_singletons([])).
src(listing, (bind_singletons([_|A]) :- bind_singletons(A))).
src(listing, name_vars([], _, _)).
src(listing, (name_vars([A|B], C, D) :- (between(C, infinite, E), (var_name(E, F), (\+(memberchk((F = _), D)), ((!), ((A = '$VAR'(E)), ((G is (E + 1)), name_vars(B, G, D))))))))).
src(listing, (var_name(A, B) :- ((C is ((A mod 26) + 65)), ((D is (A // 26)), (((D == 0) -> char_code(B, C)) ; format(atom(B), '~c~d', [C, D])))))).
src(listing, (write_module(A, B, C) :- (hide_module(A, B, C), (!)))).
src(listing, (write_module(A, _, _) :- format('~q:', [A]))).
src(listing, (hide_module(system, A, B) :- (predicate_property(:(A, B), imported_from(C)), (predicate_property(:(system, B), imported_from(C)), (!))))).
src(listing, (hide_module(A, A, _) :- (!))).
src(listing, (notify_changed(A, B) :- (strip_module(A, user, C), (predicate_property(C, built_in), (\+(predicate_property(C, (dynamic))), ((!), (decl_term(A, B, D), comment([(('%   NOTE: system definition has been overruled for ~q~n') - [D])])))))))).
src(listing, notify_changed(_, _)).
src(listing, (source_clause_string(A, B, C, D) :- (open_source(A, B, E, D), (stream_property(E, position(F)), ('$raw_read'(E, _), (stream_property(E, position(G)), (stream_position_data(char_count, F, H), (stream_position_data(char_count, G, I), ((J is (I - H)), (set_stream_position(E, F), (read_string(E, J, C), skip_blanks_and_comments(E, blank)))))))))))).
src(listing, (skip_blanks_and_comments(A, _) :- (at_end_of_stream(A), (!)))).
src(listing, (skip_blanks_and_comments(A, B) :- (peek_string(A, 80, C), (string_chars(C, D), (phrase(blanks_and_comments(B, E), D, F), (((F == []) -> (read_string(A, 80, _), skip_blanks_and_comments(A, E))) ; (length(D, G), (length(F, H), ((I is (G - H)), read_string(A, I, _)))))))))).
src(listing, (blanks_and_comments(A, B) --> ([C], ({transition(C, A, D)}, ((!), blanks_and_comments(D, B)))))).
src(listing, (blanks_and_comments(A, A) --> [])).
src(listing, (transition(A, blank, blank) :- char_type(A, space))).
src(listing, transition('%', blank, line_comment)).
src(listing, transition('\n', line_comment, blank)).
src(listing, transition(_, line_comment, line_comment)).
src(listing, transition((/), blank, comment_0)).
src(listing, transition((/), comment(A), comment(A, (/)))).
src(listing, (transition((*), comment(A, (/)), comment(B)) :- (B is (A + 1)))).
src(listing, transition((*), comment_0, comment(1))).
src(listing, transition((*), comment(A), comment(A, (*)))).
src(listing, (transition((/), comment(A, (*)), B) :- (((A == 1) -> (B = (blank))) ; ((C is (A - 1)), (B = comment(C)))))).
src(listing, (open_source(A, B, C, D) :- (source_stream(A, C, E, D), (line_count(C, F), ((((B >= F) -> (G is (B - F))) ; (set_stream_position(C, E), (G is (B - 1)))), (debug(listing(source), '~w: skip ~d to ~d', [A, F, B]), ((((G =\= 0) -> (D = (true))) ; (true)), forall(between(1, G, _), skip(C, 10))))))))).
src(listing, :-(thread_local((((opened_source) / 3), ((decompiled) / 0))))).
src(listing, (source_stream(A, B, C, _) :- (opened_source(A, B, C), (!)))).
src(listing, (source_stream(A, B, C, true) :- (open(A, read, B), (stream_property(B, position(C)), asserta(opened_source(A, B, C)))))).
src(listing, ((close_sources) :- (retractall(decompiled), forall(retract(opened_source(_, A, _)), close(A))))).
src(listing, (portray_clause(A) :- (current_output(B), portray_clause(B, A)))).
src(listing, (portray_clause(A, B) :- (must_be(stream, A), portray_clause(A, B, [])))).
src(listing, (portray_clause(A, B, :(C, D)) :- (must_be(list, D), (meta_options(is_meta, :(C, D), E), \+(\+(name_vars_and_portray_clause(A, B, E))))))).
src(listing, (name_vars_and_portray_clause(A, B, C) :- (term_attvars(B, []), ((!), (clause_vars(B, C), do_portray_clause(A, B, C)))))).
src(listing, (name_vars_and_portray_clause(A, B, C) :- (option(variable_names(D), C), ((!), (copy_term_nat((B + D), (E + F)), (bind_vars(F), (name_other_vars(E, F), do_portray_clause(A, E, C)))))))).
src(listing, (name_vars_and_portray_clause(A, B, C) :- (copy_term_nat(B, D), (clause_vars(D, C), do_portray_clause(A, D, C))))).
src(listing, (clause_vars(A, B) :- (option(variable_names(C), B), ((!), (bind_vars(C), name_other_vars(A, C)))))).
src(listing, (clause_vars(A, _) :- numbervars(A, 0, _, [singletons(true)]))).
src(listing, is_meta(portray_goal)).
src(listing, (do_portray_clause(A, B, C) :- (var(B), ((!), (option(indent(D), C, 0), (indent(A, D), pprint(A, B, 1200, C))))))).
src(listing, (do_portray_clause(A, (B :- (true)), C) :- ((!), (option(indent(D), C, 0), (indent(A, D), (pprint(A, B, 1200, C), full_stop(A))))))).
src(listing, (do_portray_clause(A, B, C) :- (clause_term(B, D, E, F), ((!), (option(indent(G), C, 0), (inc_indent(G, 1, H), (infix_op(E, I, J), (indent(A, G), (pprint(A, D, J, C), (format(A, ' ~w', [E]), ((((nonvar(F), ((F = :(K, L)), \+(primitive(L)))) -> (nlindent(A, H), (format(A, '~q', [K]), ('$put_token'(A, (:)), (nlindent(A, H), (write(A, '(   '), (inc_indent(H, 1, M), (portray_body(L, M, noindent, 1200, A, C), (nlindent(A, H), write(A, ')')))))))))) ; (setting(:(listing, body_indentation), N), ((M is (G + N)), portray_body(F, M, indent, I, A, C)))), full_stop(A)))))))))))).
src(listing, (do_portray_clause(A, :-(B), C) :- (wrapped_list_directive(B), ((!), ((B =.. [D, E, F]), (option(indent(G), C, 0), (indent(A, G), (format(A, ':- ~q(', [D]), (line_position(A, H), (format(A, '~q,', [E]), (nlindent(A, H), (portray_list(F, H, A, C), write(A, ').\n'))))))))))))).
src(listing, (do_portray_clause(A, B, C) :- (directive(B, D, E), ((!), (option(indent(F), C, 0), (indent(A, F), (format(A, '~w ', [D]), ((G is (F + 3)), (portray_body(E, G, noindent, 1199, A, C), full_stop(A)))))))))).
src(listing, (do_portray_clause(A, B, C) :- (option(indent(D), C, 0), (indent(A, D), (portray_body(B, D, noindent, 1200, A, C), full_stop(A)))))).
src(listing, clause_term((A :- B), A, (:-), B)).
src(listing, clause_term(=>(A, B), A, (=>), B)).
src(listing, clause_term(?=>(A, B), A, ?=>, B)).
src(listing, clause_term((A --> B), A, (-->), B)).
src(listing, (full_stop(A) :- ('$put_token'(A, ('.')), nl(A)))).
src(listing, directive(:-(A), (:-), A)).
src(listing, directive(?-(A), (?-), A)).
src(listing, wrapped_list_directive(module(_, _))).
src(listing, (portray_body(A, _, _, B, C, D) :- (var(A), ((!), pprint(C, A, B, D))))).
src(listing, (portray_body(!, _, _, _, A, _) :- (setting(:(listing, cut_on_same_line), true), ((!), write(A, ' !'))))).
src(listing, (portray_body(((!), A), B, _, C, D, E) :- (setting(:(listing, cut_on_same_line), true), (\+(term_needs_braces((_, _), C)), ((!), (write(D, ' !,'), portray_body(A, B, indent, 1000, D, E))))))).
src(listing, (portray_body(A, B, indent, C, D, E) :- ((!), (nlindent(D, B), portray_body(A, B, noindent, C, D, E))))).
src(listing, (portray_body(A, B, _, _, C, D) :- (or_layout(A), ((!), (write(C, '(   '), (portray_or(A, B, 1200, C, D), (nlindent(C, B), write(C, ')')))))))).
src(listing, (portray_body(A, B, _, C, D, E) :- (term_needs_braces(A, C), ((!), (write(D, '( '), ((F is (B + 2)), (portray_body(A, F, noindent, 1200, D, E), (nlindent(D, B), write(D, ')'))))))))).
src(listing, (portray_body((A, B), C, _, _, D, E) :- (nonvar(A), ((A = (F, G)), ((!), (infix_op((','), H, I), (portray_body(F, C, noindent, H, D, E), (write(D, (',')), portray_body((G, B), C, indent, I, D, E))))))))).
src(listing, (portray_body((A, B), C, _, _, D, E) :- ((!), (infix_op((','), F, G), (portray_body(A, C, noindent, F, D, E), (write(D, (',')), portray_body(B, C, indent, G, D, E))))))).
src(listing, (portray_body(\+(A), B, _, _, C, D) :- ((!), (write(C, (\+)), (write(C, ' '), (prefix_op((\+), E), ((F is (B + 3)), portray_body(A, F, noindent, E, C, D)))))))).
src(listing, (portray_body(A, _, _, _, B, C) :- (m_callable(A), (option(module(D), C, user), (predicate_property(:(D, A), meta_predicate(E)), ((!), portray_meta(B, A, E, C))))))).
src(listing, (portray_body(A, _, _, B, C, D) :- pprint(C, A, B, D))).
src(listing, (m_callable(A) :- (strip_module(A, _, B), (callable(B), (B \= :(_, _)))))).
src(listing, (term_needs_braces(A, B) :- (callable(A), (functor(A, C, _), (current_op(D, _, C), ((D > B), (!))))))).
src(listing, (portray_or(A, B, C, D, E) :- (term_needs_braces(A, C), ((!), (inc_indent(B, 1, F), (write(D, '(   '), (portray_or(A, F, D, E), (nlindent(D, F), write(D, ')'))))))))).
src(listing, (portray_or(A, B, _, C, D) :- (or_layout(A), ((!), portray_or(A, B, C, D))))).
src(listing, (portray_or(A, B, C, D, E) :- (inc_indent(B, 1, F), portray_body(A, F, noindent, C, D, E)))).
src(listing, (portray_or(((A -> B) ; C), D, E, F) :- ((!), (inc_indent(D, 1, G), (infix_op((->), H, I), (portray_body(A, G, noindent, H, E, F), (nlindent(E, D), (write(E, '->  '), (portray_body(B, G, noindent, I, E, F), (nlindent(E, D), (write(E, ';   '), (infix_op((;), _, J), portray_or(C, D, J, E, F))))))))))))).
src(listing, (portray_or((*->(A, B) ; C), D, E, F) :- ((!), (inc_indent(D, 1, G), (infix_op((*->), H, I), (portray_body(A, G, noindent, H, E, F), (nlindent(E, D), (write(E, '*-> '), (portray_body(B, G, noindent, I, E, F), (nlindent(E, D), (write(E, ';   '), (infix_op((;), _, J), portray_or(C, D, J, E, F))))))))))))).
src(listing, (portray_or((A -> B), C, D, E) :- ((!), (inc_indent(C, 1, F), (infix_op((->), G, H), (portray_body(A, F, noindent, G, D, E), (nlindent(D, C), (write(D, '->  '), portray_or(B, C, H, D, E))))))))).
src(listing, (portray_or(*->(A, B), C, D, E) :- ((!), (inc_indent(C, 1, F), (infix_op((->), G, H), (portray_body(A, F, noindent, G, D, E), (nlindent(D, C), (write(D, '*-> '), portray_or(B, C, H, D, E))))))))).
src(listing, (portray_or((A ; B), C, D, E) :- ((!), (inc_indent(C, 1, F), (infix_op((;), G, H), (portray_body(A, F, noindent, G, D, E), (nlindent(D, C), (write(D, ';   '), portray_or(B, C, H, D, E))))))))).
src(listing, (portray_or('|'(A, B), C, D, E) :- ((!), (inc_indent(C, 1, F), (infix_op(('|'), G, H), (portray_body(A, F, noindent, G, D, E), (nlindent(D, C), (write(D, '|   '), portray_or(B, C, H, D, E))))))))).
src(listing, (infix_op(A, B, C) :- (current_op(D, E, A), (infix_assoc(E, F, G), ((!), ((B is (D - F)), (C is (D - G)))))))).
src(listing, infix_assoc(xfx, 1, 1)).
src(listing, infix_assoc(xfy, 1, 0)).
src(listing, infix_assoc(yfx, 0, 1)).
src(listing, (prefix_op(A, B) :- (current_op(C, D, A), (pre_assoc(D, E), ((!), (B is (C - E))))))).
src(listing, pre_assoc(fx, 1)).
src(listing, pre_assoc(fy, 0)).
src(listing, (postfix_op(A, B) :- (current_op(C, D, A), (post_assoc(D, E), ((!), (B is (C - E))))))).
src(listing, post_assoc(xf, 1)).
src(listing, post_assoc(yf, 0)).
src(listing, (or_layout(A) :- (var(A), ((!), (fail))))).
src(listing, or_layout((_ ; _))).
src(listing, or_layout((_ -> _))).
src(listing, or_layout(*->(_, _))).
src(listing, (primitive(A) :- (or_layout(A), ((!), (fail))))).
src(listing, (primitive((_, _)) :- ((!), (fail)))).
src(listing, primitive(_)).
src(listing, (portray_meta(A, B, C, D) :- (contains_non_primitive_meta_arg(B, C), ((!), ((B =.. [E|F]), ((C =.. [_|G]), (format(A, '~q(', [E]), (line_position(A, H), (portray_meta_args(G, F, H, A, D), format(A, ')', [])))))))))).
src(listing, (portray_meta(A, B, _, C) :- pprint(A, B, 999, C))).
src(listing, (contains_non_primitive_meta_arg(A, B) :- (arg(C, A, D), (arg(C, B, E), (integer(E), (\+(primitive(D)), (!))))))).
src(listing, portray_meta_args([], [], _, _, _)).
src(listing, (portray_meta_args([A|B], [C|D], E, F, G) :- (portray_meta_arg(A, C, F, G), (((B == []) -> (true)) ; (format(F, (','), []), (nlindent(F, E), portray_meta_args(B, D, E, F, G))))))).
src(listing, (portray_meta_arg(A, B, C, D) :- (integer(A), ((!), (line_position(C, E), portray_body(B, E, noindent, 999, C, D)))))).
src(listing, (portray_meta_arg(_, A, B, C) :- pprint(B, A, 999, C))).
src(listing, (portray_list([], _, A, _) :- ((!), write(A, [])))).
src(listing, (portray_list(A, B, C, D) :- (write(C, '[ '), ((E is (B + 2)), (portray_list_elements(A, E, C, D), (nlindent(C, B), write(C, ']'))))))).
src(listing, (portray_list_elements([A|B], C, D, E) :- (pprint(D, A, 999, E), (((B == []) -> (true)) ; (((nonvar(B), (B = [_|_])) -> (write(D, (',')), (nlindent(D, C), portray_list_elements(B, C, D, E)))) ; ((F is (C - 2)), (nlindent(D, F), (write(D, '| '), pprint(D, B, 999, E))))))))).
src(listing, (pprint(A, B, _, C) :- (nonvar(B), ((B = {D}), (line_position(A, E), ((F is (E + 2)), (format(A, '{ ', []), (portray_body(D, F, noident, 1000, A, C), (nlindent(A, E), format(A, '}', [])))))))))).
src(listing, (pprint(A, B, C, D) :- (((compound(B) -> (compound_name_arity(B, _, E), (E > 0))) ; is_dict(B)), (\+(nowrap_term(B)), (line_width(F), ((F > 0), (((write_size(B, G, _, [max_width(F)|D]) -> (true)) ; (G = F)), (line_position(A, H), (((H + G) > F), ((G > (F / 4)), ((!), pprint_wrapped(A, B, C, D)))))))))))).
src(listing, (pprint(A, B, C, D) :- (listing_write_options(C, E, D), write_term(A, B, [blobs(portray), portray_goal(portray_blob)|E])))).
src(listing, :-(public(((portray_blob) / 2)))).
src(listing, (portray_blob(A, _) :- (blob(A, _), (\+(atom(A)), ((!), (format(string(B), '~q', [A]), format('~q', ['$BLOB'(B)]))))))).
src(listing, (nowrap_term('$VAR'(_)) :- (!))).
src(listing, (nowrap_term(A) :- (functor(A, B, C), (current_op(_, _, B), (((C == 2) -> infix_op(B, _, _)) ; ((C == 1) -> ((prefix_op(B, _) -> (true)) ; postfix_op(B, _)))))))).
src(listing, (pprint_wrapped(A, B, _, C) :- ((B = [_|_]), ((!), (line_position(A, D), portray_list(B, D, A, C)))))).
src(listing, (pprint_wrapped(A, B, _, C) :- (is_dict(B), ((!), (dict_pairs(B, D, E), (pprint(A, D, 1200, C), (format(A, '{ ', []), (line_position(A, F), (pprint_nv(E, F, A, C), (nlindent(A, (F - 2)), format(A, '}', []))))))))))).
src(listing, (pprint_wrapped(A, B, _, C) :- ((B =.. [D|E]), (format(A, '~q(', [D]), (line_position(A, F), (pprint_args(E, F, A, C), format(A, ')', []))))))).
src(listing, pprint_args([], _, _, _)).
src(listing, (pprint_args([A|B], C, D, E) :- (pprint(D, A, 999, E), (((B == []) -> (true)) ; (format(D, (','), []), (nlindent(D, C), pprint_args(B, C, D, E))))))).
src(listing, pprint_nv([], _, _, _)).
src(listing, (pprint_nv([(A - B)|C], D, E, F) :- (pprint(E, A, 999, F), (format(E, (:), []), (pprint(E, B, 999, F), (((C == []) -> (true)) ; (format(E, (','), []), (nlindent(E, D), pprint_nv(C, D, E, F))))))))).
src(listing, listing_write_options(A, [quoted(true), numbervars(true), priority(A), spacing(next_argument)|B], B)).
src(listing, (nlindent(A, B) :- (nl(A), indent(A, B)))).
src(listing, (indent(A, B) :- (setting(:(listing, tab_distance), C), (((C =:= 0) -> tab(A, B)) ; ((D is (B // C)), ((E is (B mod C)), (put_tabs(A, D), tab(A, E)))))))).
src(listing, (put_tabs(A, B) :- ((B > 0), ((!), (put(A, 9), ((C is (B - 1)), put_tabs(A, C))))))).
src(listing, put_tabs(_, _)).
src(listing, (line_width(A) :- (stream_property(current_output, tty(true)), (catch(tty_size(_, B), error(_, _), fail), ((!), (A is (B - 2))))))).
src(listing, (line_width(A) :- (setting(:(listing, line_width), A), (!)))).
src(listing, line_width(78)).
src(listing, (inc_indent(A, B, C) :- (C is (A + (B * 4))))).
src(listing, :-(multifile(:(sandbox, ((safe_meta) / 2))))).
src(listing, (:(sandbox, safe_meta(listing(A), [])) :- not_qualified(A))).
src(listing, (not_qualified(A) :- (var(A), (!)))).
src(listing, (not_qualified(:(_, _)) :- ((!), (fail)))).
src(listing, not_qualified(_)).
src(listing, (comment(A) :- (stream_property(current_output, tty(true)), (setting(:(listing, comment_ansi_attributes), B), ((B \== []), ((!), forall(member(C, A), ansi_comment_element(B, C)))))))).
src(listing, (comment(A) :- forall(member(B, A), comment_element(B)))).
src(listing, =>(ansi_comment_element(A, (B - C)), ansi_format(A, B, C))).
src(listing, =>(ansi_comment_element(_, url(A)), ansi_hyperlink(current_output, A))).
src(listing, =>((ansi_comment_element(A, B), atomic(B)), ansi_format(A, B, []))).
src(listing, =>(comment_element((A - B)), format(A, B))).
src(listing, =>(comment_element(url(:(A, B))), format('~w:~d', [A, B]))).
src(listing, =>((comment_element(A), atomic(A)), format(A, []))).
src(listing, :-(multifile(:(prolog, ((message) // 1))))).
src(listing, (:(prolog, message(listing(thread_local(A, B, timeout(C))))) --> ({pi_head(D, A)}, [(('Could not list ~p for thread ~p: timeout after ~p sec.') - [D, B, C])]))).
src(prolog_source, :-(module(prolog_source, [((prolog_read_source_term) / 4), ((read_source_term_at_location) / 3), ((prolog_file_directives) / 3), ((prolog_open_source) / 2), ((prolog_close_source) / 1), ((prolog_canonical_source) / 2), ((load_quasi_quotation_syntax) / 2), ((file_name_on_path) / 2), ((file_alias_path) / 2), ((path_segments_atom) / 2), ((directory_source_files) / 3), ((valid_term_position) / 2)]))).
src(prolog_source, :-(use_module(library(debug), [((debug) / 3), ((assertion) / 1)]))).
src(prolog_source, :-(autoload(library(apply), [((maplist) / 2), ((maplist) / 3), ((foldl) / 4)]))).
src(prolog_source, :-(autoload(library(error), [((domain_error) / 2), ((is_of_type) / 2)]))).
src(prolog_source, :-(autoload(library(lists), [((member) / 2), ((last) / 2), ((select) / 3), ((append) / 3), ((selectchk) / 3)]))).
src(prolog_source, :-(autoload(library(operators), [((push_op) / 3), ((push_operators) / 1), ((pop_operators) / 0)]))).
src(prolog_source, :-(autoload(library(option), [((select_option) / 4), ((option) / 3), ((option) / 2), ((merge_options) / 3)]))).
src(prolog_source, :-(autoload(library(modules), [((in_temporary_module) / 3)]))).
src(prolog_source, :-(thread_local((((open_source) / 2), (((mode) / 2), ((syntax_option) / 2)))))).
src(prolog_source, :-(multifile((((requires_library) / 2), (:(prolog, ((xref_source_identifier) / 2)), (:(prolog, ((xref_source_time) / 2)), (:(prolog, ((xref_open_source) / 2)), (:(prolog, ((xref_close_source) / 2)), (:(prolog, ((alternate_syntax) / 4)), (:(prolog, ((xref_update_syntax) / 2)), :(prolog, ((quasi_quotation_syntax) / 2)))))))))))).
src(prolog_source, :-(predicate_options(((prolog_read_source_term) / 4), 4, [pass_to(:(system, ((read_clause) / 3)), 3)]))).
src(prolog_source, :-(predicate_options(((read_source_term_at_location) / 3), 3, [line(integer), offset(integer), module(atom), operators(list), error(-(any)), pass_to(:(system, ((read_term) / 3)), 3)]))).
src(prolog_source, :-(predicate_options(((directory_source_files) / 3), 3, [recursive(boolean), if(oneof([true, loaded])), pass_to(:(system, ((absolute_file_name) / 3)), 3)]))).
src(prolog_source, (prolog_read_source_term(A, B, C, D) :- (add_syntax_options(A, D, E), read_source_term(A, B, C, E)))).
src(prolog_source, (read_source_term(A, B, C, D) :- (maplist(read_clause_option, D), ((!), (select_option(subterm_positions(E), D, F, E), (read_clause(A, B, [subterm_positions(E)|F]), (expand(B, E, A, C), ('$current_source_module'(G), update_state(B, C, G, A))))))))).
src(prolog_source, (read_source_term(A, B, C, D) :- ('$current_source_module'(E), (select_option(syntax_errors(F), D, G, dec10), (select_option(subterm_positions(H), G, I, H), (((style_check(?(singleton)) -> (J = [singletons(warning)|I])) ; (J = I)), (read_term(A, B, [module(E), syntax_errors(F), subterm_positions(H)|J]), (expand(B, H, A, C), update_state(B, C, E, A))))))))).
src(prolog_source, read_clause_option(syntax_errors(_))).
src(prolog_source, read_clause_option(term_position(_))).
src(prolog_source, read_clause_option(process_comment(_))).
src(prolog_source, read_clause_option(comments(_))).
src(prolog_source, read_clause_option(var_prefix(_))).
src(prolog_source, read_clause_option(variable_names(_))).
src(prolog_source, (add_syntax_options(A, B, C) :- (findall(D, syntax_option(A, D), E), merge_options(B, E, C)))).
src(prolog_source, :-(public(((expand) / 3)))).
src(prolog_source, (expand(A, B, C) :- expand(A, _, B, C))).
src(prolog_source, (expand(A, _, _, A) :- (var(A), (!)))).
src(prolog_source, (expand(A, _, _, A) :- (no_expand(A), (!)))).
src(prolog_source, (expand(A, _, _, _) :- (requires_library(A, B), (ensure_loaded(:(user, B)), (fail))))).
src(prolog_source, (expand(A, _, B, A) :- (chr_expandable(A, B), (!)))).
src(prolog_source, (expand(A, B, _, C) :- expand_term(A, B, C, _))).
src(prolog_source, no_expand(:-(if(_)))).
src(prolog_source, no_expand(:-(elif(_)))).
src(prolog_source, no_expand(:-(else))).
src(prolog_source, no_expand(:-(endif))).
src(prolog_source, no_expand(:-(require(_)))).
src(prolog_source, (chr_expandable(:-(chr_constraint(_)), A) :- add_mode(A, chr))).
src(prolog_source, (chr_expandable(handler(_), A) :- mode(A, chr))).
src(prolog_source, (chr_expandable(rules(_), A) :- mode(A, chr))).
src(prolog_source, (chr_expandable(<=>(_, _), A) :- mode(A, chr))).
src(prolog_source, (chr_expandable(@(_, _), A) :- mode(A, chr))).
src(prolog_source, (chr_expandable(==>(_, _), A) :- mode(A, chr))).
src(prolog_source, (chr_expandable(pragma(_, _), A) :- mode(A, chr))).
src(prolog_source, (chr_expandable(option(_, _), A) :- mode(A, chr))).
src(prolog_source, (add_mode(A, B) :- (mode(A, B), (!)))).
src(prolog_source, (add_mode(A, B) :- asserta(mode(A, B)))).
src(prolog_source, requires_library(:-(emacs_begin_mode(_, _, _, _, _)), library(emacs_extend))).
src(prolog_source, requires_library(:-(draw_begin_shape(_, _, _, _)), library(pcedraw))).
src(prolog_source, requires_library(:-(use_module(library(pce))), library(pce))).
src(prolog_source, requires_library(:-(pce_begin_class(_, _)), library(pce))).
src(prolog_source, requires_library(:-(pce_begin_class(_, _, _)), library(pce))).
src(prolog_source, requires_library(:-(html_meta(_)), library(((http) / (html_decl))))).
src(prolog_source, :-(multifile((:(pce_expansion, ((push_compile_operators) / 1)), :(pce_expansion, ((pop_compile_operators) / 0)))))).
src(prolog_source, =>(update_state(:-(pce_end_class), _, _, _), ignore(:(pce_expansion, pop_compile_operators)))).
src(prolog_source, =>(update_state(:-(pce_extend_class(_)), _, A, _), :(pce_expansion, push_compile_operators(A)))).
src(prolog_source, =>((update_state(A, _, B, _), catch(:(prolog, xref_update_syntax(A, B)), error(_, _), fail)), true)).
src(prolog_source, =>(update_state(_, A, B, C), update_state(A, B, C))).
src(prolog_source, (update_state(A, _, _) :- (var(A), (!)))).
src(prolog_source, (update_state([], _, _) :- (!))).
src(prolog_source, (update_state([A|B], C, D) :- ((!), (update_state(A, C, D), update_state(B, C, D))))).
src(prolog_source, (update_state(:-(A), B, C) :- (nonvar(A), ((!), catch(update_directive(A, B, C), _, true))))).
src(prolog_source, (update_state(?-(A), B, C) :- ((!), update_state(:-(A), B, C)))).
src(prolog_source, (update_state(A, _, _) :- ((A = :(html_write, html_meta_head(_, _, _))), ((clause(A, true) -> (true)) ; assertz(A))))).
src(prolog_source, update_state(_, _, _)).
src(prolog_source, (update_directive(A, B, _) :- (:(prolog, xref_update_syntax(:-(A), B)), (!)))).
src(prolog_source, (update_directive(encoding(A), _, B) :- ((!), set_stream(B, encoding(A))))).
src(prolog_source, (update_directive(module(A, B), _, _) :- (atom(A), (is_list(B), ((!), ('$set_source_module'(A), maplist(import_syntax(_, A, _), B))))))).
src(prolog_source, (update_directive(:(A, op(B, C, D)), E, F) :- (atom(A), (ground(op(B, C, D)), ((!), update_directive(op(B, C, D), E, F)))))).
src(prolog_source, (update_directive(op(A, B, C), D, _) :- (ground(op(A, B, C)), ((!), (strip_module(:(D, C), E, F), push_op(A, B, :(E, F))))))).
src(prolog_source, (update_directive(set_prolog_flag(var_prefix, A), _, B) :- (atom(A), ((!), (retractall(syntax_option(B, var_prefix(_))), assertz(syntax_option(B, var_prefix(A)))))))).
src(prolog_source, (update_directive(style_check(A), _, _) :- (ground(A), (style_check(A), (!))))).
src(prolog_source, (update_directive(use_module(A), B, _) :- (ground(A), (catch(module_decl(A, C, D), _, fail), (is_list(D), ((!), maplist(import_syntax(C, B, _), D))))))).
src(prolog_source, (update_directive(use_module(A, B), C, _) :- (ground(A), (is_list(B), (catch(module_decl(A, D, E), _, fail), (is_list(E), ((!), maplist(import_syntax(D, C, B), E)))))))).
src(prolog_source, (update_directive(pce_begin_class_definition(_, _, _, _), A, _) :- (:(pce_expansion, push_compile_operators(A)), (!)))).
src(prolog_source, update_directive(_, _, _)).
src(prolog_source, (import_syntax(_, _, _, A) :- (var(A), (!)))).
src(prolog_source, (import_syntax(_, A, B, C) :- ((C = op(_, _, _)), (\+(\+(member(C, B))), ((!), update_directive(C, A, _)))))).
src(prolog_source, (import_syntax(A, B, C, (D / 4)) :- (\+(\+(member((D / 4), C))), (load_quasi_quotation_syntax(:(B, A), D), (!))))).
src(prolog_source, import_syntax(_, _, _, _)).
src(prolog_source, (load_quasi_quotation_syntax(:(A, B), C) :- (atom(B), (atom(C), (source_file_property(B, module(D)), (functor(E, C, 4), (predicate_property(:(D, E), quasi_quotation_syntax), ((!), use_module(:(A, B), [(C / 4)]))))))))).
src(prolog_source, (load_quasi_quotation_syntax(:(A, B), C) :- (atom(B), (atom(C), (:(prolog, quasi_quotation_syntax(C, D)), (absolute_file_name(D, E, [file_type(prolog), file_errors(fail), access(read)]), ((B == E), ((!), use_module(:(A, B), [(C / 4)]))))))))).
src(prolog_source, (module_decl(A, B, C) :- (absolute_file_name(A, D, [file_type(prolog), file_errors(fail), access(read)]), module_decl_(D, B, C)))).
src(prolog_source, (module_decl_(A, A, B) :- setup_call_cleanup(prolog_open_source(A, C), read_module_decl(C, B), prolog_close_source(C)))).
src(prolog_source, (read_module_decl(A, B) :- (read(A, C), read_module_decl(C, A, B)))).
src(prolog_source, =>(read_module_decl(:-(module(_, A)), _, B), (B = A))).
src(prolog_source, =>(read_module_decl(:-(encoding(A)), B, C), (set_stream(B, encoding(A)), (read(B, D), read_module_decl(D, B, C))))).
src(prolog_source, =>(read_module_decl(_, _, _), fail)).
src(prolog_source, :-(thread_local(((last_syntax_error) / 2)))).
src(prolog_source, (read_source_term_at_location(A, B, C) :- (retractall(last_syntax_error(_, _)), (seek_to_start(A, C), (stream_property(A, position(D)), ('$current_source_module'(E), (option(module(F), C, E), (option(operators(G), C, []), (alternate_syntax(H, F, I, J), (set_stream_position(A, D), (debug(read, 'Trying with syntax ~w', [H]), (push_operators(:(F, G)), (call(I), ((K = error(L, _)), (setup_call_cleanup(asserta(:(user, thread_message_hook(_, _, _)), M), catch(qq_read_term(A, N, [module(F)|C]), K, true), erase(M)), (call(J), ((pop_operators), ((var(L) -> ((!), (B = N))) ; (assert_error(K, C), (fail)))))))))))))))))))).
src(prolog_source, (read_source_term_at_location(_, _, A) :- (option(error(B), A), ((!), (setof(:(C, D), retract(last_syntax_error(C, D)), E), last(E, B)))))).
src(prolog_source, (assert_error(A, B) :- (option(error(_), B), ((!), ((((A = error(syntax_error(C), stream(_, _, _, D))) ; (A = error(syntax_error(C), file(_, _, _, D)))) -> (message_to_string(error(syntax_error(C), _), E), assertz(last_syntax_error(D, E)))) ; (debug(read, 'Error: ~q', [A]), throw(A))))))).
src(prolog_source, assert_error(_, _)).
src(prolog_source, alternate_syntax(prolog, _, true, true)).
src(prolog_source, (alternate_syntax(A, B, C, D) :- :(prolog, alternate_syntax(A, B, C, D)))).
src(prolog_source, (seek_to_start(A, B) :- (option(line(C), B), ((!), (seek(A, 0, bof, _), seek_to_line(A, C)))))).
src(prolog_source, (seek_to_start(A, B) :- (option(offset(C), B), ((!), seek(A, C, bof, _))))).
src(prolog_source, seek_to_start(_, _)).
src(prolog_source, (seek_to_line(A, B) :- ((B > 1), ((!), (skip(A, 10), ((C is (B - 1)), seek_to_line(A, C))))))).
src(prolog_source, seek_to_line(_, _)).
src(prolog_source, (qq_read_term(A, B, C) :- (select(syntax_errors(D), C, E), ((D \== (error)), ((!), (((D == (dec10)) -> ((repeat), (qq_read_syntax_ex(A, B, E, F), ((var(F) -> (!)) ; (print_message(error, F), (fail)))))) ; (qq_read_syntax_ex(A, B, E, F), (((D == (fail)) -> (print_message(error, F), (fail))) ; (((D == (quiet)) -> (fail)) ; domain_error(syntax_errors, D)))))))))).
src(prolog_source, (qq_read_term(A, B, C) :- qq_read_term_ex(A, B, C))).
src(prolog_source, (qq_read_syntax_ex(A, B, C, D) :- catch(qq_read_term_ex(A, B, C), error(syntax_error(E), F), (D = error(E, F))))).
src(prolog_source, (qq_read_term_ex(A, B, C) :- (stream_property(A, position(D)), catch(read_term(A, B, C), error(syntax_error(unknown_quasi_quotation_syntax(E, F)), G), load_qq_and_retry(D, E, F, G, A, B, C))))).
src(prolog_source, (load_qq_and_retry(A, B, C, _, D, E, F) :- (set_stream_position(D, A), (:(prolog, quasi_quotation_syntax(B, G)), ((!), (use_module(:(C, G), [(B / 4)]), read_term(D, E, F))))))).
src(prolog_source, (load_qq_and_retry(_, A, B, C, _, _, _) :- (print_message(warning, quasi_quotation(undeclared, A)), throw(error(syntax_error(unknown_quasi_quotation_syntax(A, B)), C))))).
src(prolog_source, :(prolog, quasi_quotation_syntax(html, library(((http) / (html_write)))))).
src(prolog_source, :(prolog, quasi_quotation_syntax(javascript, library(((http) / (js_write)))))).
src(prolog_source, (prolog_file_directives(A, B, C) :- (option(canonical_source(D), C, _), (prolog_canonical_source(A, D), in_temporary_module(E, true, read_directives(E, D, B, C)))))).
src(prolog_source, (read_directives(A, B, C, D) :- setup_call_cleanup(read_directives_setup(A, B, E, F), phrase(read_directives(E, D, [true]), C), read_directives_cleanup(E, F)))).
src(prolog_source, (read_directives_setup(A, B, C, D) :- (prolog_open_source(B, C), ('$set_source_module'(D, A), push_prolog_flag(xref, true))))).
src(prolog_source, (read_directives_cleanup(A, B) :- ('$set_source_module'(B), (pop_prolog_flag(xref), prolog_close_source(A))))).
src(prolog_source, (read_directives(A, B, C) --> ({(((D = error(_, _)), ((repeat), catch(prolog_read_source_term(A, E, F, [process_comment(true), syntax_errors(error)]), D, report_syntax_error(D, B)))) -> (nonvar(E), (E = :-(_))))}, ((!), (terms(F, C, G), read_directives(A, B, G)))))).
src(prolog_source, (read_directives(_, _, _) --> [])).
src(prolog_source, (report_syntax_error(_, A) :- (option(silent(true), A), ((!), (fail))))).
src(prolog_source, (report_syntax_error(A, _) :- (print_message(warning, A), (fail)))).
src(prolog_source, (terms(A, B, B) --> ({var(A)}, (!)))).
src(prolog_source, (terms([A|B], C, D) --> ((!), (terms(A, C, E), terms(B, E, D))))).
src(prolog_source, (terms(:-(if(A)), B, [C|B]) --> ((!), {eval_cond(A, C)}))).
src(prolog_source, (terms(:-(elif(A)), [B|C], [D|C]) --> ((!), {(eval_cond(A, E), elif(B, E, D))}))).
src(prolog_source, (terms(:-(else), [A|B], [C|B]) --> ((!), {negate(A, C)}))).
src(prolog_source, (terms(:-(endif), [_|A], A) --> (!))).
src(prolog_source, (terms(A, B, B) --> (({(B = [true|_])} -> [A]) ; []))).
src(prolog_source, (eval_cond(A, true) :- (safe_cond(A), (catch(A, error(_, _), fail), (!))))).
src(prolog_source, eval_cond(_, false)).
src(prolog_source, (safe_cond(A) :- (var(A), ((!), (fail))))).
src(prolog_source, (safe_cond((A, B)) :- ((!), (safe_cond(A), safe_cond(B))))).
src(prolog_source, (safe_cond((A ; B)) :- ((!), (safe_cond(A), safe_cond(B))))).
src(prolog_source, (safe_cond((A -> B)) :- ((!), (safe_cond(A), safe_cond(B))))).
src(prolog_source, (safe_cond(*->(A, B)) :- ((!), (safe_cond(A), safe_cond(B))))).
src(prolog_source, (safe_cond(\+(A)) :- ((!), safe_cond(A)))).
src(prolog_source, (safe_cond(A) :- (callable(A), ((A \= :(_, _)), (functor(A, B, C), safe_cond_predicate((B / C))))))).
src(prolog_source, safe_cond_predicate(((true) / 0))).
src(prolog_source, safe_cond_predicate(((fail) / 0))).
src(prolog_source, safe_cond_predicate(((false) / 0))).
src(prolog_source, safe_cond_predicate(((current_prolog_flag) / 2))).
src(prolog_source, safe_cond_predicate(((current_predicate) / 1))).
src(prolog_source, safe_cond_predicate(((current_predicate) / 2))).
src(prolog_source, safe_cond_predicate(((predicate_property) / 2))).
src(prolog_source, safe_cond_predicate(((current_module) / 1))).
src(prolog_source, safe_cond_predicate(((current_op) / 3))).
src(prolog_source, safe_cond_predicate(((exists_source) / 1))).
src(prolog_source, safe_cond_predicate(((exists_source) / 2))).
src(prolog_source, safe_cond_predicate(((exists_file) / 1))).
src(prolog_source, safe_cond_predicate(((exists_directory) / 1))).
src(prolog_source, safe_cond_predicate(((absolute_file_name) / 2))).
src(prolog_source, safe_cond_predicate(((absolute_file_name) / 3))).
src(prolog_source, safe_cond_predicate(((getenv) / 2))).
src(prolog_source, safe_cond_predicate(((statistics) / 2))).
src(prolog_source, safe_cond_predicate(((debugging) / 1))).
src(prolog_source, safe_cond_predicate(((=) / 2))).
src(prolog_source, safe_cond_predicate(((\=) / 2))).
src(prolog_source, safe_cond_predicate(((==) / 2))).
src(prolog_source, safe_cond_predicate(((\==) / 2))).
src(prolog_source, safe_cond_predicate(((@<) / 2))).
src(prolog_source, safe_cond_predicate(((@>) / 2))).
src(prolog_source, safe_cond_predicate(((@=<) / 2))).
src(prolog_source, safe_cond_predicate(((@>=) / 2))).
src(prolog_source, safe_cond_predicate(((<) / 2))).
src(prolog_source, safe_cond_predicate(((>) / 2))).
src(prolog_source, safe_cond_predicate(((=<) / 2))).
src(prolog_source, safe_cond_predicate(((>=) / 2))).
src(prolog_source, safe_cond_predicate(((=:=) / 2))).
src(prolog_source, safe_cond_predicate(((=\=) / 2))).
src(prolog_source, safe_cond_predicate(((var) / 1))).
src(prolog_source, safe_cond_predicate(((nonvar) / 1))).
src(prolog_source, safe_cond_predicate(((atom) / 1))).
src(prolog_source, safe_cond_predicate(((integer) / 1))).
src(prolog_source, safe_cond_predicate(((ground) / 1))).
src(prolog_source, (elif(true, _, else_false) :- (!))).
src(prolog_source, (elif(false, true, true) :- (!))).
src(prolog_source, elif(A, _, A)).
src(prolog_source, negate(true, false)).
src(prolog_source, negate(false, true)).
src(prolog_source, negate(else_false, else_false)).
src(prolog_source, (prolog_open_source(A, B) :- ('$push_input_context'(source), (catch(do_open_source(A, B, C), D, (('$pop_input_context'), throw(D))), (skip_hashbang(B), (push_operators([]), ('$current_source_module'(E), ('$save_lex_state'(F, []), asserta(open_source(B, state(C, A, F, E))))))))))).
src(prolog_source, (do_open_source(A, B, stream) :- (is_stream(A), ((!), (B = A))))).
src(prolog_source, (do_open_source(A, B, hooked) :- (:(prolog, xref_open_source(A, B)), (!)))).
src(prolog_source, (do_open_source(A, B, opened) :- open(A, read, B))).
src(prolog_source, (skip_hashbang(A) :- catch(((peek_char(A, #) -> skip(A, 10)) ; (true)), B, (close(A, [force(true)]), (('$pop_input_context'), throw(B)))))).
src(prolog_source, (prolog_close_source(A) :- call_cleanup(restore_source_context(A, B, C), close_source(B, C, A)))).
src(prolog_source, (close_source(stream, _, _) :- ((!), ('$pop_input_context')))).
src(prolog_source, (close_source(hooked, A, B) :- (catch(:(prolog, xref_close_source(A, B)), _, false), ((!), ('$pop_input_context'))))).
src(prolog_source, (close_source(_, _, A) :- (close(A, [force(true)]), ('$pop_input_context')))).
src(prolog_source, (restore_source_context(A, B, C) :- (((at_end_of_stream(A) -> (true)) ; ignore(catch(expand(end_of_file, _, A, _), _, true))), ((pop_operators), (retractall(mode(A, _)), (retractall(syntax_option(A, _)), ((retract(open_source(A, state(B, C, D, E))) -> ('$restore_lex_state'(D), '$set_source_module'(E))) ; assertion(fail)))))))).
src(prolog_source, (prolog_canonical_source(A, B) :- (var(A), ((!), (B = A))))).
src(prolog_source, (prolog_canonical_source(A, user) :- ((A == (user)), (!)))).
src(prolog_source, (prolog_canonical_source(A, B) :- (is_stream(A), ((!), (B = A))))).
src(prolog_source, (prolog_canonical_source(A, B) :- (:(prolog, xref_source_identifier(A, B)), (!)))).
src(prolog_source, (prolog_canonical_source(A, B) :- (loaded_source_file(A), ((!), (B = A))))).
src(prolog_source, (prolog_canonical_source(A, B) :- (absolute_file_name(A, B, [file_type(prolog), access(read), file_errors(fail)]), (!)))).
src(prolog_source, (loaded_source_file(A) :- (atom(A), ('$time_source_file'(A, B, _), (float(B), (!)))))).
src(prolog_source, (file_name_on_path(A, B) :- (((file_alias_path(C, D), atom_concat(D, E, A)) -> (((C == ('.')) -> (B = E)) ; ((file_name_extension(F, pl, E) -> (B =.. [C, F])) ; (B =.. [C, E])))) ; (B = A)))).
src(prolog_source, :-(dynamic(((alias_cache) / 2)))).
src(prolog_source, (file_alias_path(A, B) :- (((alias_cache(_, _) -> (true)) ; (build_alias_cache)), ((nonvar(B) -> (ensure_slash(B, C), alias_cache(A, C))) ; alias_cache(A, B))))).
src(prolog_source, ((build_alias_cache) :- (findall(t(A, B, C, D), search_path(C, D, B, A), E), (sort(0, (>), E, F), forall(member(t(_, _, C, D), F), assert(alias_cache(C, D))))))).
src(prolog_source, (search_path(('.'), A, 999, B) :- (working_directory(C, C), (ensure_slash(C, A), atom_length(A, B))))).
src(prolog_source, (search_path(A, B, C, D) :- (:(user, file_search_path(A, _)), ((A \== (autoload)), ((A \== (noautoload)), ((E =.. [A, ('.')]), (atom_length(A, F), ((C is (1000 - F)), (absolute_file_name(E, G, [file_type(directory), access(read), solutions(all), file_errors(fail)]), (ensure_slash(G, B), atom_length(B, D))))))))))).
src(prolog_source, (ensure_slash(A, A) :- (sub_atom(A, _, _, 0, (/)), (!)))).
src(prolog_source, (ensure_slash(A, B) :- atom_concat(A, (/), B))).
src(prolog_source, (path_segments_atom(A, B) :- (var(B), ((!), ((atomic(A) -> (B = A)) ; ((segments_to_list(A, C, []) -> atomic_list_concat(C, (/), B)) ; throw(error(type_error(file_path, A), _)))))))).
src(prolog_source, (path_segments_atom(A, B) :- (atomic_list_concat(C, (/), B), parts_to_path(C, A)))).
src(prolog_source, (segments_to_list(A, _, _) :- (var(A), ((!), (fail))))).
src(prolog_source, (segments_to_list((A / B), C, D) :- (segments_to_list(A, C, E), segments_to_list(B, E, D)))).
src(prolog_source, (segments_to_list(A, [A|B], B) :- atomic(A))).
src(prolog_source, (parts_to_path([A], A) :- (!))).
src(prolog_source, (parts_to_path(A, (B / C)) :- (append(D, [C], A) -> parts_to_path(D, B)))).
src(prolog_source, (directory_source_files(A, B, C) :- (option(if(loaded), C, loaded), ((!), (absolute_file_name(A, D, [file_type(directory), access(read)]), ((option(recursive(true), C) -> (ensure_slash(D, E), findall(F, (source_file(F), sub_atom(F, 0, _, _, E)), B))) ; findall(F, (source_file(F), file_directory_name(F, D)), B))))))).
src(prolog_source, (directory_source_files(A, B, C) :- (absolute_file_name(A, D, [file_type(directory), access(read)]), (directory_files(D, E), phrase(src_files(E, D, C), B))))).
src(prolog_source, (src_files([], _, _) --> [])).
src(prolog_source, (src_files([A|B], C, D) --> ({(file_name_extension(_, E, A), (:(user, prolog_file_type(E, prolog)), (\+(:(user, prolog_file_type(E, qlf))), (dir_file_path(C, A, F), absolute_file_name(F, G, [file_errors(fail)|D])))))}, ((!), ([G], src_files(B, C, D)))))).
src(prolog_source, (src_files([A|B], C, D) --> ({(\+(special(A)), (option(recursive(true), D), (dir_file_path(C, A, E), (exists_directory(E), ((!), catch(directory_files(E, F), _, fail))))))}, ((!), (src_files(F, E, D), src_files(B, C, D)))))).
src(prolog_source, (src_files([_|A], B, C) --> src_files(A, B, C))).
src(prolog_source, special(('.'))).
src(prolog_source, special(..)).
src(prolog_source, (dir_file_path(A, B, C) :- ((sub_atom(A, _, _, 0, (/)) -> atom_concat(A, B, C)) ; (atom_concat(A, (/), D), atom_concat(D, B, C))))).
src(prolog_source, (valid_term_position(A, B) :- valid_term_position(0, 2147483647, A, B))).
src(prolog_source, =>((valid_term_position(A, B, _, C), (var(C), (A =< B))), true)).
src(prolog_source, =>((valid_term_position(A, B, C, (D - E)), (var(C), valid_term_position_from_to(A, B, D, E))), true)).
src(prolog_source, =>((valid_term_position(A, B, C, (D - E)), (atom(C), valid_term_position_from_to(A, B, D, E))), true)).
src(prolog_source, =>((valid_term_position(A, B, C, (D - E)), (number(C), valid_term_position_from_to(A, B, D, E))), true)).
src(prolog_source, =>((valid_term_position(A, B, [], (C - D)), valid_term_position_from_to(A, B, C, D)), true)).
src(prolog_source, =>((valid_term_position(A, B, C, string_position(D, E)), (((string(C) -> (true)) ; ((is_of_type(codes, C) -> (true)) ; ((is_of_type(chars, C) -> (true)) ; atom(C)))), valid_term_position_from_to(A, B, D, E))), true)).
src(prolog_source, =>((valid_term_position(A, B, {C}, brace_term_position(D, E, F)), valid_term_position_from_to(A, B, D, E)), valid_term_position(D, E, C, F))).
src(prolog_source, =>((valid_term_position(A, B, [C|D], list_position(E, F, G, none)), valid_term_position_from_to(A, B, E, F)), (term_position_list_tail([C|D], _, []), maplist(valid_term_position, [C|D], G)))).
src(prolog_source, =>((valid_term_position(A, B, [C|D], list_position(E, F, G, H)), valid_term_position_from_to(A, B, E, F)), (term_position_list_tail([C|D], I, J), (maplist(valid_term_position(E, F), I, G), valid_term_position(J, H))))).
src(prolog_source, =>((valid_term_position(A, B, C, term_position(D, E, F, G, H)), valid_term_position_from_to(A, B, D, E)), (compound_name_arguments(C, I, J), (valid_term_position(I, (F - G)), maplist(valid_term_position(D, E), J, H))))).
src(prolog_source, =>((valid_term_position(A, B, C, dict_position(D, E, F, G, H)), valid_term_position_from_to(A, B, D, E)), (dict_pairs(C, I, J), (valid_term_position(I, (F - G)), foldl(valid_term_position_dict(D, E), J, H, []))))).
src(prolog_source, =>((valid_term_position(A, B, C, parentheses_term_position(D, E, F)), valid_term_position_from_to(A, B, D, E)), valid_term_position(D, E, C, F))).
src(prolog_source, =>((valid_term_position(A, B, _, quasi_quotation_position(C, D, E, F, _)), valid_term_position_from_to(A, B, C, D)), valid_term_position(C, D, E, F))).
src(prolog_source, (valid_term_position_from_to(A, B, C, D) :- (integer(A), (integer(B), (integer(C), (integer(D), ((A =< B), ((C =< D), ((A =< C), (D =< B)))))))))).
src(prolog_source, :-(det(((valid_term_position_dict) / 5)))).
src(prolog_source, (valid_term_position_dict(A, B, (C - D), E, F) :- (selectchk(key_value_position(G, H, I, J, C, K, L), E, F), (valid_term_position_from_to(A, B, G, H), (valid_term_position_from_to(A, B, I, J), ((I >= A), (valid_term_position(G, I, C, K), valid_term_position(J, H, D, L)))))))).
src(prolog_source, :-(det(((term_position_list_tail) / 3)))).
src(prolog_source, =>(term_position_list_tail([A|B], C, D), ((C = [A|E]), term_position_list_tail(B, E, D)))).
src(prolog_source, =>(term_position_list_tail(A, B, C), ((B = []), (A = C)))).
src(prolog_source, :-(multifile(:(prolog, ((message) // 1))))).
src(prolog_source, (:(prolog, message(quasi_quotation(undeclared, A))) --> [(('Undeclared quasi quotation syntax: ~w') - [A]), nl, 'Autoloading can be defined using prolog:quasi_quotation_syntax/2'])).
src(sort, :-(module(sort, [((predsort) / 3), ((locale_sort) / 2)]))).
src(sort, :-(set_prolog_flag(generate_debug_info, false))).
src(sort, :-(meta_predicate(predsort(3, (+), (-))))).
src(sort, (predsort(A, B, C) :- ('$skip_list'(D, B, E), (((E == []) -> (predsort(A, D, B, _, F), (C = F))) ; must_be(B, list))))).
src(sort, (predsort(A, 2, [B, C|D], D, E) :- ((!), (call(A, F, B, C), sort2(F, B, C, E))))).
src(sort, (predsort(_, 1, [A|B], B, [A]) :- (!))).
src(sort, (predsort(_, 0, A, A, []) :- (!))).
src(sort, (predsort(A, B, C, D, E) :- ((F is (B // 2)), (plus(F, G, B), (predsort(A, F, C, H, I), (predsort(A, G, H, D, J), predmerge(A, I, J, E))))))).
src(sort, sort2((<), A, B, [A, B])).
src(sort, sort2((=), A, _, [A])).
src(sort, sort2((>), A, B, [B, A])).
src(sort, (predmerge(_, [], A, A) :- (!))).
src(sort, (predmerge(_, A, [], A) :- (!))).
src(sort, (predmerge(A, [B|C], [D|E], F) :- (call(A, G, B, D), ((!), predmerge(G, A, B, D, C, E, F))))).
src(sort, (predmerge((>), A, B, C, D, E, [C|F]) :- predmerge(A, [B|D], E, F))).
src(sort, (predmerge((=), A, B, _, C, D, [B|E]) :- predmerge(A, C, D, E))).
src(sort, (predmerge((<), A, B, C, D, E, [B|F]) :- predmerge(A, D, [C|E], F))).
src(sort, (locale_sort(A, B) :- (collation_keys(A, C), (keysort(C, D), unkey(D, B))))).
src(sort, collation_keys([], [])).
src(sort, (collation_keys([A|B], [(C - A)|D]) :- (collation_key(A, C), collation_keys(B, D)))).
src(sort, unkey([], [])).
src(sort, (unkey([(_ - A)|B], [A|C]) :- unkey(B, C))).
src(ugraphs, :-(module(ugraphs, [((add_edges) / 3), ((add_vertices) / 3), ((complement) / 2), ((compose) / 3), ((del_edges) / 3), ((del_vertices) / 3), ((edges) / 2), ((neighbors) / 3), ((neighbours) / 3), ((reachable) / 3), ((top_sort) / 2), ((ugraph_layers) / 2), ((transitive_closure) / 2), ((transpose_ugraph) / 2), ((vertices) / 2), ((vertices_edges_to_ugraph) / 3), ((ugraph_union) / 3), ((connect_ugraph) / 3)]))).
src(ugraphs, :-(autoload(library(lists), [((append) / 3)]))).
src(ugraphs, :-(autoload(library(ordsets), [((ord_subtract) / 3), ((ord_union) / 3), ((ord_add_element) / 3), ((ord_union) / 4)]))).
src(ugraphs, :-(autoload(library(error), [((instantiation_error) / 1)]))).
src(ugraphs, (vertices([], []) :- (!))).
src(ugraphs, (vertices([(A - _)|B], [A|C]) :- vertices(B, C))).
src(ugraphs, (vertices_edges_to_ugraph(A, B, C) :- (sort(B, D), (p_to_s_vertices(D, E), (append(A, E, F), (sort(F, G), p_to_s_group(G, D, C))))))).
src(ugraphs, (add_vertices(A, B, C) :- (msort(B, D), add_vertices_to_s_graph(D, A, C)))).
src(ugraphs, (add_vertices_to_s_graph(A, [], B) :- ((!), add_empty_vertices(A, B)))).
src(ugraphs, (add_vertices_to_s_graph([], A, A) :- (!))).
src(ugraphs, (add_vertices_to_s_graph([A|B], [(C - D)|E], F) :- (compare(G, A, C), add_vertices_to_s_graph(G, A, B, C, D, E, F)))).
src(ugraphs, (add_vertices_to_s_graph((=), _, A, B, C, D, [(B - C)|E]) :- add_vertices_to_s_graph(A, D, E))).
src(ugraphs, (add_vertices_to_s_graph((<), A, B, C, D, E, [(A - [])|F]) :- add_vertices_to_s_graph(B, [(C - D)|E], F))).
src(ugraphs, (add_vertices_to_s_graph((>), A, B, C, D, E, [(C - D)|F]) :- add_vertices_to_s_graph([A|B], E, F))).
src(ugraphs, add_empty_vertices([], [])).
src(ugraphs, (add_empty_vertices([A|B], [(A - [])|C]) :- add_empty_vertices(B, C))).
src(ugraphs, (del_vertices(A, B, C) :- (sort(B, D), (((D = []) -> (A = C)) ; del_vertices(A, D, D, C))))).
src(ugraphs, (del_vertices(A, [], B, C) :- ((!), del_remaining_edges_for_vertices(A, B, C)))).
src(ugraphs, del_vertices([], _, _, [])).
src(ugraphs, (del_vertices([(A - B)|C], [D|E], F, G) :- (compare(H, A, D), (split_on_del_vertices(H, A, B, [D|E], I, F, G, J), del_vertices(C, I, F, J))))).
src(ugraphs, del_remaining_edges_for_vertices([], _, [])).
src(ugraphs, (del_remaining_edges_for_vertices([(A - B)|C], D, [(A - E)|F]) :- (ord_subtract(B, D, E), del_remaining_edges_for_vertices(C, D, F)))).
src(ugraphs, (split_on_del_vertices((<), A, B, C, C, D, [(A - E)|F], F) :- ord_subtract(B, D, E))).
src(ugraphs, (split_on_del_vertices((>), A, B, [_|C], C, D, [(A - E)|F], F) :- ord_subtract(B, D, E))).
src(ugraphs, split_on_del_vertices((=), _, _, [_|A], A, _, B, B)).
src(ugraphs, (add_edges(A, B, C) :- (p_to_s_graph(B, D), ugraph_union(A, D, C)))).
src(ugraphs, (ugraph_union(A, [], A) :- (!))).
src(ugraphs, (ugraph_union([], A, A) :- (!))).
src(ugraphs, (ugraph_union([(A - B)|C], [(D - E)|F], G) :- (compare(H, A, D), ugraph_union(H, (A - B), C, (D - E), F, G)))).
src(ugraphs, (ugraph_union((=), (A - B), C, (_ - D), E, [(A - F)|G]) :- (ord_union(B, D, F), ugraph_union(C, E, G)))).
src(ugraphs, (ugraph_union((<), A, B, C, D, [A|E]) :- ugraph_union(B, [C|D], E))).
src(ugraphs, (ugraph_union((>), A, B, C, D, [C|E]) :- ugraph_union([A|B], D, E))).
src(ugraphs, (del_edges(A, B, C) :- (p_to_s_graph(B, D), graph_subtract(A, D, C)))).
src(ugraphs, (graph_subtract(A, [], A) :- (!))).
src(ugraphs, graph_subtract([], _, [])).
src(ugraphs, (graph_subtract([(A - B)|C], [(D - E)|F], G) :- (compare(H, A, D), graph_subtract(H, (A - B), C, (D - E), F, G)))).
src(ugraphs, (graph_subtract((=), (A - B), C, (_ - D), E, [(A - F)|G]) :- (ord_subtract(B, D, F), graph_subtract(C, E, G)))).
src(ugraphs, (graph_subtract((<), A, B, C, D, [A|E]) :- graph_subtract(B, [C|D], E))).
src(ugraphs, (graph_subtract((>), A, B, _, C, D) :- graph_subtract([A|B], C, D))).
src(ugraphs, (edges(A, B) :- s_to_p_graph(A, B))).
src(ugraphs, (p_to_s_graph(A, B) :- (sort(A, C), (p_to_s_vertices(C, D), (sort(D, E), p_to_s_group(E, C, B)))))).
src(ugraphs, p_to_s_vertices([], [])).
src(ugraphs, (p_to_s_vertices([(A - B)|C], [A, B|D]) :- p_to_s_vertices(C, D))).
src(ugraphs, p_to_s_group([], _, [])).
src(ugraphs, (p_to_s_group([A|B], C, [(A - D)|E]) :- (p_to_s_group(C, A, D, F), p_to_s_group(B, F, E)))).
src(ugraphs, (p_to_s_group([(A - B)|C], D, [B|E], F) :- ((A == D), ((!), p_to_s_group(C, D, E, F))))).
src(ugraphs, p_to_s_group(A, _, [], A)).
src(ugraphs, (s_to_p_graph([], []) :- (!))).
src(ugraphs, (s_to_p_graph([(A - B)|C], D) :- (s_to_p_graph(B, A, D, E), s_to_p_graph(C, E)))).
src(ugraphs, (s_to_p_graph([], _, A, A) :- (!))).
src(ugraphs, (s_to_p_graph([A|B], C, [(C - A)|D], E) :- s_to_p_graph(B, C, D, E))).
src(ugraphs, (transitive_closure(A, B) :- warshall(A, A, B))).
src(ugraphs, (warshall([], A, A) :- (!))).
src(ugraphs, (warshall([(A - _)|B], C, D) :- (memberchk((A - E), C), (warshall(C, A, E, F), warshall(B, F, D))))).
src(ugraphs, (warshall([(A - B)|C], D, E, [(A - F)|G]) :- (memberchk(D, B), ((!), (ord_union(B, E, F), warshall(C, D, E, G)))))).
src(ugraphs, (warshall([(A - B)|C], D, E, [(A - B)|F]) :- ((!), warshall(C, D, E, F)))).
src(ugraphs, warshall([], _, _, [])).
src(ugraphs, (transpose_ugraph(A, B) :- (edges(A, C), (vertices(A, D), (flip_edges(C, E), vertices_edges_to_ugraph(D, E, B)))))).
src(ugraphs, flip_edges([], [])).
src(ugraphs, (flip_edges([(A - B)|C], [(B - A)|D]) :- flip_edges(C, D))).
src(ugraphs, (compose(A, B, C) :- (vertices(A, D), (vertices(B, E), (ord_union(D, E, F), compose(F, A, B, C)))))).
src(ugraphs, (compose([], _, _, []) :- (!))).
src(ugraphs, (compose([A|B], [(A - C)|D], E, [(A - F)|G]) :- ((!), (compose1(C, E, [], F), compose(B, D, E, G))))).
src(ugraphs, (compose([A|B], C, D, [(A - [])|E]) :- compose(B, C, D, E))).
src(ugraphs, (compose1([A|B], [(C - D)|E], F, G) :- (compare(H, A, C), ((!), compose1(H, A, B, C, D, E, F, G))))).
src(ugraphs, compose1(_, _, A, A)).
src(ugraphs, (compose1((<), _, A, B, C, D, E, F) :- ((!), compose1(A, [(B - C)|D], E, F)))).
src(ugraphs, (compose1((>), A, B, _, _, C, D, E) :- ((!), compose1([A|B], C, D, E)))).
src(ugraphs, (compose1((=), A, B, A, C, D, E, F) :- (ord_union(C, E, G), compose1(B, D, G, F)))).
src(ugraphs, (top_sort(A, B) :- (ugraph_layers(A, C), append(C, B)))).
src(ugraphs, (ugraph_layers(A, B) :- (vertices_and_zeros(A, C, D), (count_edges(A, C, D, E), (select_zeros(E, C, F), top_sort(F, B, A, C, E)))))).
src(ugraphs, (vertices_and_zeros([], [], []) :- (!))).
src(ugraphs, (vertices_and_zeros([(A - _)|B], [A|C], [0|D]) :- vertices_and_zeros(B, C, D))).
src(ugraphs, (count_edges([], _, A, A) :- (!))).
src(ugraphs, (count_edges([(_ - A)|B], C, D, E) :- (incr_list(A, C, D, F), count_edges(B, C, F, E)))).
src(ugraphs, (incr_list([], _, A, A) :- (!))).
src(ugraphs, (incr_list([A|B], [C|D], [E|F], [G|H]) :- ((A == C), ((!), ((G is (E + 1)), incr_list(B, D, F, H)))))).
src(ugraphs, (incr_list(A, [_|B], [C|D], [C|E]) :- incr_list(A, B, D, E))).
src(ugraphs, (select_zeros([], [], []) :- (!))).
src(ugraphs, (select_zeros([0|A], [B|C], [B|D]) :- ((!), select_zeros(A, C, D)))).
src(ugraphs, (select_zeros([_|A], [_|B], C) :- select_zeros(A, B, C))).
src(ugraphs, (top_sort([], A, B, _, C) :- ((!), (vertices_and_zeros(B, _, C), (A = []))))).
src(ugraphs, (top_sort(A, [A|B], C, D, E) :- (decr_zero_neighbors(A, C, D, E, F, G, []), top_sort(G, B, C, D, F)))).
src(ugraphs, decr_zero_neighbors([], _, _, A, A, B, B)).
src(ugraphs, (decr_zero_neighbors([A|B], C, D, E, F, G, H) :- (graph_memberchk((A - I), C), (decr_list(I, D, E, J, G, K), decr_zero_neighbors(B, C, D, J, F, K, H))))).
src(ugraphs, (graph_memberchk((A - B), [(C - D)|_]) :- ((A == C), ((!), (B = D))))).
src(ugraphs, (graph_memberchk(A, [_|B]) :- graph_memberchk(A, B))).
src(ugraphs, (decr_list([], _, A, A, B, B) :- (!))).
src(ugraphs, (decr_list([A|B], [C|D], [E|F], [G|H], I, J) :- ((A == C), ((!), ((G is (E - 1)), (((G == 0) -> ((I = [A|K]), decr_list(B, D, F, H, K, J))) ; decr_list(B, D, F, H, I, J))))))).
src(ugraphs, (decr_list(A, [_|B], [C|D], [C|E], F, G) :- decr_list(A, B, D, E, F, G))).
src(ugraphs, (neighbors(A, B, C) :- neighbours(A, B, C))).
src(ugraphs, (neighbours(A, [(B - C)|_], C) :- ((A == B), (!)))).
src(ugraphs, (neighbours(A, [_|B], C) :- neighbours(A, B, C))).
src(ugraphs, (connect_ugraph([], 0, []) :- (!))).
src(ugraphs, (connect_ugraph(A, B, [(B - C)|A]) :- (vertices(A, C), ((C = [D|_]), before(D, B))))).
src(ugraphs, (before(A, _) :- (var(A), ((!), instantiation_error(A))))).
src(ugraphs, (before(A, B) :- (number(A), ((!), (B is (A - 1)))))).
src(ugraphs, before(_, 0)).
src(ugraphs, (complement(A, B) :- (vertices(A, C), complement(A, C, B)))).
src(ugraphs, complement([], _, [])).
src(ugraphs, (complement([(A - B)|C], D, [(A - E)|F]) :- (ord_add_element(B, A, G), (ord_subtract(D, G, E), complement(C, D, F))))).
src(ugraphs, (reachable(A, B, C) :- reachable([A], B, [A], C))).
src(ugraphs, reachable([], _, A, A)).
src(ugraphs, (reachable([A|B], C, D, E) :- (neighbours(A, C, F), (ord_union(D, F, G, H), (append(B, H, I), reachable(I, C, G, E)))))).
src(rbtrees, :-(module(rbtrees, [((rb_new) / 1), ((rb_empty) / 1), ((rb_lookup) / 3), ((rb_update) / 4), ((rb_update) / 5), ((rb_apply) / 4), ((rb_insert) / 4), ((rb_insert_new) / 4), ((rb_delete) / 3), ((rb_delete) / 4), ((rb_visit) / 2), ((rb_visit_range) / 4), ((rb_keys) / 2), ((rb_map) / 2), ((rb_map) / 3), ((rb_partial_map) / 4), ((rb_fold) / 4), ((rb_clone) / 3), ((rb_min) / 3), ((rb_max) / 3), ((rb_del_min) / 4), ((rb_del_max) / 4), ((rb_next) / 4), ((rb_previous) / 4), ((list_to_rbtree) / 2), ((ord_list_to_rbtree) / 2), ((is_rbtree) / 1), ((rb_size) / 2), ((rb_in) / 3)]))).
src(rbtrees, :-(autoload(library(error), [((domain_error) / 2)]))).
src(rbtrees, :-(meta_predicate((rb_map((+), 2, (-)), (rb_map((?), 1), (rb_partial_map((+), (+), 2, (-)), (rb_apply((+), (+), 2, (-)), rb_fold(3, (+), (+), (-))))))))).
src(rbtrees, :-(det(((rb_new) / 1)))).
src(rbtrees, (rb_new(t(A, A)) :- (A = black('', _, _, '')))).
src(rbtrees, (rb_empty(t(A, A)) :- (A = black('', _, _, '')))).
src(rbtrees, =>(rb_lookup(A, B, t(_, C)), lookup(A, B, C))).
src(rbtrees, =>(lookup(_, _, black('', _, _, '')), fail)).
src(rbtrees, =>(lookup(A, B, C), (arg(2, C, D), (compare(E, D, A), lookup(E, A, B, C))))).
src(rbtrees, (lookup((>), A, B, C) :- (arg(1, C, D), lookup(A, B, D)))).
src(rbtrees, (lookup((<), A, B, C) :- (arg(4, C, D), lookup(A, B, D)))).
src(rbtrees, (lookup((=), _, A, B) :- arg(3, B, A))).
src(rbtrees, =>(rb_min(t(_, A), B, C), min(A, B, C))).
src(rbtrees, =>(min(red(black('', _, _, _), A, B, _), C, D), ((A = C), (B = D)))).
src(rbtrees, =>(min(black(black('', _, _, _), A, B, _), C, D), ((A = C), (B = D)))).
src(rbtrees, =>(min(red(A, _, _, _), B, C), min(A, B, C))).
src(rbtrees, =>(min(black(A, _, _, _), B, C), min(A, B, C))).
src(rbtrees, =>(min('', _, _), fail)).
src(rbtrees, =>(rb_max(t(_, A), B, C), max(A, B, C))).
src(rbtrees, =>(max(red(_, A, B, black('', _, _, _)), C, D), ((A = C), (B = D)))).
src(rbtrees, =>(max(black(_, A, B, black('', _, _, _)), C, D), ((A = C), (B = D)))).
src(rbtrees, =>(max(red(_, _, _, A), B, C), max(A, B, C))).
src(rbtrees, =>(max(black(_, _, _, A), B, C), max(A, B, C))).
src(rbtrees, =>(max('', _, _), fail)).
src(rbtrees, =>(rb_next(t(_, A), B, C, D), next(A, B, C, D, []))).
src(rbtrees, =>(next(black('', _, _, ''), _, _, _, _), fail)).
src(rbtrees, =>(next(A, B, C, D, E), (arg(2, A, F), (arg(3, A, G), (compare(H, F, B), next(H, B, F, G, C, D, A, E)))))).
src(rbtrees, (next((>), A, B, C, D, E, F, _) :- (arg(1, F, G), next(G, A, D, E, (B - C))))).
src(rbtrees, (next((<), A, _, _, B, C, D, E) :- (arg(4, D, F), next(F, A, B, C, E)))).
src(rbtrees, (next((=), _, _, _, A, B, C, D) :- (arg(4, C, E), ((min(E, A, B) -> (true)) ; (D = (A - B)))))).
src(rbtrees, =>(rb_previous(t(_, A), B, C, D), previous(A, B, C, D, []))).
src(rbtrees, =>(previous(black('', _, _, ''), _, _, _, _), fail)).
src(rbtrees, =>(previous(A, B, C, D, E), (arg(2, A, F), (arg(3, A, G), (compare(H, F, B), previous(H, B, F, G, C, D, A, E)))))).
src(rbtrees, (previous((>), A, _, _, B, C, D, E) :- (arg(1, D, F), previous(F, A, B, C, E)))).
src(rbtrees, (previous((<), A, B, C, D, E, F, _) :- (arg(4, F, G), previous(G, A, D, E, (B - C))))).
src(rbtrees, (previous((=), _, _, _, A, B, C, D) :- (arg(1, C, E), ((max(E, A, B) -> (true)) ; (D = (A - B)))))).
src(rbtrees, =>(rb_update(t(A, B), C, D, E, F), ((F = t(A, G)), update(B, C, D, E, G)))).
src(rbtrees, =>(rb_update(t(A, B), C, D, E), ((E = t(A, F)), update(B, C, _, D, F)))).
src(rbtrees, (update(black(A, B, C, D), E, F, G, H) :- ((A \= []), (compare(I, B, E), (((I == (=)) -> ((F = C), (H = black(A, B, G, D)))) ; (((I == (>)) -> ((H = black(J, B, C, D)), update(A, E, F, G, J))) ; ((H = black(A, B, C, K)), update(D, E, F, G, K)))))))).
src(rbtrees, (update(red(A, B, C, D), E, F, G, H) :- (compare(I, B, E), (((I == (=)) -> ((F = C), (H = red(A, B, G, D)))) ; (((I == (>)) -> ((H = red(J, B, C, D)), update(A, E, F, G, J))) ; ((H = red(A, B, C, K)), update(D, E, F, G, K))))))).
src(rbtrees, =>(rb_apply(t(A, B), C, D, E), ((E = t(A, F)), apply(B, C, D, F)))).
src(rbtrees, :-(meta_predicate(apply((+), (?), 2, (-))))).
src(rbtrees, (apply(black(A, B, C, D), E, F, black(G, B, H, I)) :- ((A \= []), (compare(J, B, E), (((J == (=)) -> ((G = A), ((I = D), call(F, C, H)))) ; (((J == (>)) -> ((I = D), ((H = C), apply(A, E, F, G)))) ; ((G = A), ((H = C), apply(D, E, F, I))))))))).
src(rbtrees, (apply(red(A, B, C, D), E, F, red(G, B, H, I)) :- (compare(J, B, E), (((J == (=)) -> ((G = A), ((I = D), call(F, C, H)))) ; (((J == (>)) -> ((I = D), ((H = C), apply(A, E, F, G)))) ; ((G = A), ((H = C), apply(D, E, F, I)))))))).
src(rbtrees, =>(rb_in(A, B, t(_, C)), enum(A, B, C))).
src(rbtrees, =>(enum(A, B, black(C, D, E, F)), ((C \= ('')), enum_cases(A, B, C, D, E, F)))).
src(rbtrees, =>(enum(A, B, red(C, D, E, F)), enum_cases(A, B, C, D, E, F))).
src(rbtrees, =>(enum(_, _, _), fail)).
src(rbtrees, (enum_cases(A, B, C, _, _, _) :- enum(A, B, C))).
src(rbtrees, enum_cases(A, B, _, A, B, _)).
src(rbtrees, (enum_cases(A, B, _, _, _, C) :- enum(A, B, C))).
src(rbtrees, :-(det(((rb_insert) / 4)))).
src(rbtrees, =>(rb_insert(t(A, B), C, D, E), ((E = t(A, F)), insert(B, C, D, A, F)))).
src(rbtrees, (insert(A, B, C, D, E) :- (insert2(A, B, C, D, F, _), fix_root(F, E)))).
src(rbtrees, =>(insert2(black('', _, _, ''), A, B, C, D, E), ((D = red(C, A, B, C)), (E = (not_done))))).
src(rbtrees, =>(insert2(red(A, B, C, D), E, F, G, H, I), (((E @< B) -> ((H = red(J, B, C, D)), insert2(A, E, F, G, J, I))) ; (((E == B) -> ((H = red(A, B, F, D)), (I = (done)))) ; ((H = red(A, B, C, K)), insert2(D, E, F, G, K, I)))))).
src(rbtrees, =>(insert2(black(A, B, C, D), E, F, G, H, I), (((E @< B) -> (insert2(A, E, F, G, J, K), fix_left(K, black(J, B, C, D), H, I))) ; (((E == B) -> ((H = black(A, B, F, D)), (I = (done)))) ; (insert2(D, E, F, G, L, K), fix_right(K, black(A, B, C, L), H, I)))))).
src(rbtrees, =>(rb_insert_new(t(A, B), C, D, E), ((E = t(A, F)), insert_new(B, C, D, A, F)))).
src(rbtrees, (insert_new(A, B, C, D, E) :- (insert_new_2(A, B, C, D, F, _), fix_root(F, E)))).
src(rbtrees, =>(insert_new_2(black('', _, _, ''), A, B, C, D, E), ((D = red(C, A, B, C)), (E = (not_done))))).
src(rbtrees, =>(insert_new_2(red(A, B, C, D), E, F, G, H, I), (((E @< B) -> ((H = red(J, B, C, D)), insert_new_2(A, E, F, G, J, I))) ; (((E == B) -> (fail)) ; ((H = red(A, B, C, K)), insert_new_2(D, E, F, G, K, I)))))).
src(rbtrees, =>(insert_new_2(black(A, B, C, D), E, F, G, H, I), (((E @< B) -> (insert_new_2(A, E, F, G, J, K), fix_left(K, black(J, B, C, D), H, I))) ; (((E == B) -> (fail)) ; (insert_new_2(D, E, F, G, L, K), fix_right(K, black(A, B, C, L), H, I)))))).
src(rbtrees, :-(det(((fix_root) / 2)))).
src(rbtrees, =>(fix_root(black(A, B, C, D), E), (E = black(A, B, C, D)))).
src(rbtrees, =>(fix_root(red(A, B, C, D), E), (E = black(A, B, C, D)))).
src(rbtrees, :-(det(((fix_left) / 4)))).
src(rbtrees, =>(fix_left(done, A, B, C), ((B = A), (C = (done))))).
src(rbtrees, =>(fix_left(not_done, A, B, C), fix_left(A, B, C))).
src(rbtrees, :-(det(((fix_left) / 3)))).
src(rbtrees, (fix_left(black(red(A, B, C, red(D, E, F, G)), H, I, red(J, K, L, M)), red(black(A, B, C, red(D, E, F, G)), H, I, black(J, K, L, M)), not_done) :- (!))).
src(rbtrees, (fix_left(black(red(red(A, B, C, D), E, F, G), H, I, red(J, K, L, M)), red(black(red(A, B, C, D), E, F, G), H, I, black(J, K, L, M)), not_done) :- (!))).
src(rbtrees, (fix_left(black(red(A, B, C, red(D, E, F, G)), H, I, J), black(red(A, B, C, D), E, F, red(G, H, I, J)), done) :- (!))).
src(rbtrees, (fix_left(black(red(red(A, B, C, D), E, F, G), H, I, J), black(red(A, B, C, D), E, F, red(G, H, I, J)), done) :- (!))).
src(rbtrees, fix_left(A, A, done)).
src(rbtrees, :-(det(((fix_right) / 4)))).
src(rbtrees, =>(fix_right(done, A, B, C), ((A = B), (C = (done))))).
src(rbtrees, =>(fix_right(not_done, A, B, C), fix_right(A, B, C))).
src(rbtrees, :-(det(((fix_right) / 3)))).
src(rbtrees, (fix_right(black(red(A, B, C, D), E, F, red(red(G, H, I, J), K, L, M)), red(black(A, B, C, D), E, F, black(red(G, H, I, J), K, L, M)), not_done) :- (!))).
src(rbtrees, (fix_right(black(red(A, B, C, D), E, F, red(G, H, I, red(J, K, L, M))), red(black(A, B, C, D), E, F, black(G, H, I, red(J, K, L, M))), not_done) :- (!))).
src(rbtrees, (fix_right(black(A, B, C, red(red(D, E, F, G), H, I, J)), black(red(A, B, C, D), E, F, red(G, H, I, J)), done) :- (!))).
src(rbtrees, (fix_right(black(A, B, C, red(D, E, F, red(G, H, I, J))), black(red(A, B, C, D), E, F, red(G, H, I, J)), done) :- (!))).
src(rbtrees, fix_right(A, A, done)).
src(rbtrees, =>(rb_delete(t(A, B), C, D), ((D = t(A, E)), delete(B, C, _, E, _)))).
src(rbtrees, =>(rb_delete(t(A, B), C, D, E), ((E = t(A, F)), (delete(B, C, G, F, _), (D = G))))).
src(rbtrees, =>(delete(red(A, B, C, D), E, F, G, H), delete_red(A, B, C, D, E, F, G, H))).
src(rbtrees, =>(delete(black(A, B, C, D), E, F, G, H), delete_black(A, B, C, D, E, F, G, H))).
src(rbtrees, =>(delete('', _, _, _, _), fail)).
src(rbtrees, =>((delete_red(A, B, C, D, E, F, G, H), (E @< B)), (delete(A, E, F, I, J), fixup_left(J, red(I, B, C, D), G, H)))).
src(rbtrees, =>((delete_red(A, B, C, D, E, F, G, H), (E @> B)), (delete(D, E, F, I, J), fixup_right(J, red(A, B, C, I), G, H)))).
src(rbtrees, =>(delete_red(A, _, B, C, _, D, E, F), ((B = D), delete_red_node(A, C, E, F)))).
src(rbtrees, =>((delete_black(A, B, C, D, E, F, G, H), (E @< B)), (delete(A, E, F, I, J), fixup_left(J, black(I, B, C, D), G, H)))).
src(rbtrees, =>((delete_black(A, B, C, D, E, F, G, H), (E @> B)), (delete(D, E, F, I, J), fixup_right(J, black(A, B, C, I), G, H)))).
src(rbtrees, =>(delete_black(A, _, B, C, _, D, E, F), ((B = D), delete_black_node(A, C, E, F)))).
src(rbtrees, =>(rb_del_min(t(A, B), C, D, E), ((E = t(A, F)), del_min(B, C, D, A, F, _)))).
src(rbtrees, (del_min(red(black('', _, _, _), A, B, C), A, B, D, E, F) :- ((!), delete_red_node(D, C, E, F)))).
src(rbtrees, (del_min(red(A, B, C, D), E, F, G, H, I) :- (del_min(A, E, F, G, J, K), fixup_left(K, red(J, B, C, D), H, I)))).
src(rbtrees, (del_min(black(black('', _, _, _), A, B, C), A, B, D, E, F) :- ((!), delete_black_node(D, C, E, F)))).
src(rbtrees, (del_min(black(A, B, C, D), E, F, G, H, I) :- (del_min(A, E, F, G, J, K), fixup_left(K, black(J, B, C, D), H, I)))).
src(rbtrees, =>(rb_del_max(t(A, B), C, D, E), ((E = t(A, F)), del_max(B, C, D, A, F, _)))).
src(rbtrees, (del_max(red(A, B, C, black('', _, _, _)), B, C, D, E, F) :- ((!), delete_red_node(A, D, E, F)))).
src(rbtrees, (del_max(red(A, B, C, D), E, F, G, H, I) :- (del_max(D, E, F, G, J, K), fixup_right(K, red(A, B, C, J), H, I)))).
src(rbtrees, (del_max(black(A, B, C, black('', _, _, _)), B, C, D, E, F) :- ((!), delete_black_node(A, D, E, F)))).
src(rbtrees, (del_max(black(A, B, C, D), E, F, G, H, I) :- (del_max(D, E, F, G, J, K), fixup_right(K, black(A, B, C, J), H, I)))).
src(rbtrees, (delete_red_node(A, B, A, done) :- ((A == B), (!)))).
src(rbtrees, (delete_red_node(black('', _, _, ''), A, A, done) :- (!))).
src(rbtrees, (delete_red_node(A, black('', _, _, ''), A, done) :- (!))).
src(rbtrees, (delete_red_node(A, B, C, D) :- (delete_next(B, E, F, G, H), fixup_right(H, red(A, E, F, G), C, D)))).
src(rbtrees, (delete_black_node(A, B, A, not_done) :- ((A == B), (!)))).
src(rbtrees, (delete_black_node(black('', _, _, ''), red(A, B, C, D), black(A, B, C, D), done) :- (!))).
src(rbtrees, (delete_black_node(black('', _, _, ''), A, A, not_done) :- (!))).
src(rbtrees, (delete_black_node(red(A, B, C, D), black('', _, _, ''), black(A, B, C, D), done) :- (!))).
src(rbtrees, (delete_black_node(A, black('', _, _, ''), A, not_done) :- (!))).
src(rbtrees, (delete_black_node(A, B, C, D) :- (delete_next(B, E, F, G, H), fixup_right(H, black(A, E, F, G), C, D)))).
src(rbtrees, (delete_next(red(black('', _, _, ''), A, B, C), A, B, C, done) :- (!))).
src(rbtrees, (delete_next(black(black('', _, _, ''), A, B, red(C, D, E, F)), A, B, black(C, D, E, F), done) :- (!))).
src(rbtrees, (delete_next(black(black('', _, _, ''), A, B, C), A, B, C, not_done) :- (!))).
src(rbtrees, (delete_next(red(A, B, C, D), E, F, G, H) :- (delete_next(A, E, F, I, J), fixup_left(J, red(I, B, C, D), G, H)))).
src(rbtrees, (delete_next(black(A, B, C, D), E, F, G, H) :- (delete_next(A, E, F, I, J), fixup_left(J, black(I, B, C, D), G, H)))).
src(rbtrees, fixup_left(done, A, A, done)).
src(rbtrees, (fixup_left(not_done, A, B, C) :- fixup2(A, B, C))).
src(rbtrees, (fixup2(black(black(A, B, C, D), E, F, red(black(G, H, I, J), K, L, black(M, N, O, P))), black(Q, K, L, black(M, N, O, P)), done) :- ((!), fixup2(red(black(A, B, C, D), E, F, black(G, H, I, J)), Q, _)))).
src(rbtrees, (fixup2(red(black(A, B, C, D), E, F, black(black(G, H, I, J), K, L, black(M, N, O, P))), black(black(A, B, C, D), E, F, red(black(G, H, I, J), K, L, black(M, N, O, P))), done) :- (!))).
src(rbtrees, (fixup2(black(black(A, B, C, D), E, F, black(black(G, H, I, J), K, L, black(M, N, O, P))), black(black(A, B, C, D), E, F, red(black(G, H, I, J), K, L, black(M, N, O, P))), not_done) :- (!))).
src(rbtrees, (fixup2(red(black(A, B, C, D), E, F, black(red(G, H, I, J), K, L, black(M, N, O, P))), red(black(black(A, B, C, D), E, F, G), H, I, black(J, K, L, black(M, N, O, P))), done) :- (!))).
src(rbtrees, (fixup2(black(black(A, B, C, D), E, F, black(red(G, H, I, J), K, L, black(M, N, O, P))), black(black(black(A, B, C, D), E, F, G), H, I, black(J, K, L, black(M, N, O, P))), done) :- (!))).
src(rbtrees, fixup2(red(black(A, B, C, D), E, F, black(G, H, I, red(J, K, L, M))), red(black(black(A, B, C, D), E, F, G), H, I, black(J, K, L, M)), done)).
src(rbtrees, fixup2(black(black(A, B, C, D), E, F, black(G, H, I, red(J, K, L, M))), black(black(black(A, B, C, D), E, F, G), H, I, black(J, K, L, M)), done)).
src(rbtrees, fixup_right(done, A, A, done)).
src(rbtrees, (fixup_right(not_done, A, B, C) :- fixup3(A, B, C))).
src(rbtrees, (fixup3(black(red(black(A, B, C, D), E, F, black(G, H, I, J)), K, L, black(M, N, O, P)), black(black(A, B, C, D), E, F, Q), done) :- ((!), fixup3(red(black(G, H, I, J), K, L, black(M, N, O, P)), Q, _)))).
src(rbtrees, (fixup3(red(black(black(A, B, C, D), E, F, black(G, H, I, J)), K, L, black(M, N, O, P)), black(red(black(A, B, C, D), E, F, black(G, H, I, J)), K, L, black(M, N, O, P)), done) :- (!))).
src(rbtrees, (fixup3(black(black(black(A, B, C, D), E, F, black(G, H, I, J)), K, L, black(M, N, O, P)), black(red(black(A, B, C, D), E, F, black(G, H, I, J)), K, L, black(M, N, O, P)), not_done) :- (!))).
src(rbtrees, (fixup3(red(black(black(A, B, C, D), E, F, red(G, H, I, J)), K, L, black(M, N, O, P)), red(black(black(A, B, C, D), E, F, G), H, I, black(J, K, L, black(M, N, O, P))), done) :- (!))).
src(rbtrees, (fixup3(black(black(black(A, B, C, D), E, F, red(G, H, I, J)), K, L, black(M, N, O, P)), black(black(black(A, B, C, D), E, F, G), H, I, black(J, K, L, black(M, N, O, P))), done) :- (!))).
src(rbtrees, fixup3(red(black(red(A, B, C, D), E, F, G), H, I, black(J, K, L, M)), red(black(A, B, C, D), E, F, black(G, H, I, black(J, K, L, M))), done)).
src(rbtrees, fixup3(black(black(red(A, B, C, D), E, F, G), H, I, black(J, K, L, M)), black(black(A, B, C, D), E, F, black(G, H, I, black(J, K, L, M))), done)).
src(rbtrees, :-(det(((rb_visit) / 2)))).
src(rbtrees, =>(rb_visit(t(_, A), B), visit(A, [], B))).
src(rbtrees, =>(visit(black('', _, _, _), A, B), (A = B))).
src(rbtrees, =>(visit(red(A, B, C, D), E, F), (visit(A, [(B - C)|G], F), visit(D, E, G)))).
src(rbtrees, =>(visit(black(A, B, C, D), E, F), (visit(A, [(B - C)|G], F), visit(D, E, G)))).
src(rbtrees, :-(det(((rb_visit_range) / 4)))).
src(rbtrees, =>(rb_visit_range(t(_, A), B, C, D), visit_range(A, B, C, [], D))).
src(rbtrees, =>(visit_range(black('', _, _, _), _, _, A, B), (A = B))).
src(rbtrees, =>(visit_range(red(A, B, C, D), E, F, G, H), (((B @< E) -> visit_range(D, E, F, G, H)) ; (((B @> F) -> visit_range(A, E, F, G, H)) ; (visit_range(A, E, F, [(B - C)|I], H), visit_range(D, E, F, G, I)))))).
src(rbtrees, =>(visit_range(black(A, B, C, D), E, F, G, H), (((B @< E) -> visit_range(D, E, F, G, H)) ; (((B @> F) -> visit_range(A, E, F, G, H)) ; (visit_range(A, E, F, [(B - C)|I], H), visit_range(D, E, F, G, I)))))).
src(rbtrees, :-(meta_predicate(map((?), 2, (?), (?))))).
src(rbtrees, =>(rb_map(t(A, B), C, D), ((D = t(A, E)), map(B, C, E, A)))).
src(rbtrees, =>(map(black('', _, _, ''), _, A, B), (A = B))).
src(rbtrees, =>(map(red(A, B, C, D), E, F, G), ((F = red(H, B, I, J)), (call(E, C, I), (map(A, E, H, G), map(D, E, J, G)))))).
src(rbtrees, =>(map(black(A, B, C, D), E, F, G), ((F = black(H, B, I, J)), (call(E, C, I), (map(A, E, H, G), map(D, E, J, G)))))).
src(rbtrees, :-(meta_predicate(map((?), 1)))).
src(rbtrees, =>(rb_map(t(_, A), B), map(A, B))).
src(rbtrees, =>(map(black('', _, _, ''), _), true)).
src(rbtrees, =>(map(red(A, _, B, C), D), (call(D, B), (map(A, D), map(C, D))))).
src(rbtrees, =>(map(black(A, _, B, C), D), (call(D, B), (map(A, D), map(C, D))))).
src(rbtrees, =>(rb_fold(A, t(_, B), C, D), fold(B, A, C, D))).
src(rbtrees, (fold(black(A, B, C, D), E) --> (({(A == (''))} -> []) ; fold_parts(E, A, (B - C), D)))).
src(rbtrees, (fold(red(A, B, C, D), E) --> fold_parts(E, A, (B - C), D))).
src(rbtrees, (fold_parts(A, B, C, D) --> (fold(B, A), (call(A, C), fold(D, A))))).
src(rbtrees, :-(det(((rb_clone) / 3)))).
src(rbtrees, =>(rb_clone(t(A, B), C, D), ((C = t(A, E)), clone(B, A, E, D, [])))).
src(rbtrees, =>(clone(black('', _, _, ''), A, B, C, D), ((A = B), (C = D)))).
src(rbtrees, =>(clone(red(A, B, _, C), D, E, F, G), ((E = red(H, B, I, J)), (clone(A, D, H, F, [(B - I)|K]), clone(C, D, J, K, G))))).
src(rbtrees, =>(clone(black(A, B, _, C), D, E, F, G), ((E = black(H, B, I, J)), (clone(A, D, H, F, [(B - I)|K]), clone(C, D, J, K, G))))).
src(rbtrees, =>(rb_partial_map(t(A, B), C, D, E), ((E = t(A, F)), partial_map(B, C, [], A, D, F)))).
src(rbtrees, (partial_map(A, [], [], _, _, A) :- (!))).
src(rbtrees, (partial_map(black('', _, _, _), A, A, B, _, B) :- (!))).
src(rbtrees, (partial_map(red(A, B, C, D), E, F, G, H, red(I, B, J, K)) :- (partial_map(A, E, L, G, H, I), (((L == []) -> ((K = D), ((J = C), (F = [])))) ; ((L = [M|N]), ((((B == M) -> (((call(H, C, J) -> (true)) ; (J = C)), (O = N))) ; ((J = C), (O = L))), partial_map(D, O, F, G, H, K))))))).
src(rbtrees, (partial_map(black(A, B, C, D), E, F, G, H, black(I, B, J, K)) :- (partial_map(A, E, L, G, H, I), (((L == []) -> ((K = D), ((J = C), (F = [])))) ; ((L = [M|N]), ((((B == M) -> (((call(H, C, J) -> (true)) ; (J = C)), (O = N))) ; ((J = C), (O = L))), partial_map(D, O, F, G, H, K))))))).
src(rbtrees, :-(det(((rb_keys) / 2)))).
src(rbtrees, =>(rb_keys(t(_, A), B), keys(A, [], B))).
src(rbtrees, =>(keys(black('', _, _, ''), A, B), (A = B))).
src(rbtrees, =>(keys(red(A, B, _, C), D, E), (keys(A, [B|F], E), keys(C, D, F)))).
src(rbtrees, =>(keys(black(A, B, _, C), D, E), (keys(A, [B|F], E), keys(C, D, F)))).
src(rbtrees, :-(det(((list_to_rbtree) / 2)))).
src(rbtrees, (list_to_rbtree(A, B) :- (sort(A, C), ord_list_to_rbtree(C, B)))).
src(rbtrees, :-(det(((ord_list_to_rbtree) / 2)))).
src(rbtrees, =>(ord_list_to_rbtree([], A), ((A = t(B, B)), (B = black('', _, _, ''))))).
src(rbtrees, =>(ord_list_to_rbtree([(A - B)], C), ((C = t(D, black(D, A, B, D))), (D = black('', _, _, ''))))).
src(rbtrees, =>(ord_list_to_rbtree(A, B), ((B = t(C, D)), ((C = black('', _, _, '')), ((E =.. [seq|A]), (functor(E, _, F), ((G is truncate((log(F) / log(2)))), construct_rbtree(1, F, E, G, C, D)))))))).
src(rbtrees, (construct_rbtree(A, B, _, _, C, C) :- ((B < A), (!)))).
src(rbtrees, (construct_rbtree(A, A, B, C, D, E) :- ((!), (arg(A, B, (F - G)), build_node(C, D, F, G, D, E))))).
src(rbtrees, (construct_rbtree(A, B, C, D, E, F) :- ((G is ((A + B) // 2)), (arg(G, C, (H - I)), (build_node(D, J, H, I, K, F), ((L is (G - 1)), ((M is (D - 1)), (construct_rbtree(A, L, C, M, E, J), ((N is (G + 1)), construct_rbtree(N, B, C, M, E, K)))))))))).
src(rbtrees, (build_node(0, A, B, C, D, red(A, B, C, D)) :- (!))).
src(rbtrees, build_node(_, A, B, C, D, black(A, B, C, D))).
src(rbtrees, :-(det(((rb_size) / 2)))).
src(rbtrees, =>(rb_size(t(_, A), B), size(A, 0, B))).
src(rbtrees, (size(black('', _, _, _), A, A) :- (!))).
src(rbtrees, (size(red(A, _, _, B), C, D) :- ((E is (C + 1)), (size(A, E, F), size(B, F, D))))).
src(rbtrees, (size(black(A, _, _, B), C, D) :- ((E is (C + 1)), (size(A, E, F), size(B, F, D))))).
src(rbtrees, =>((is_rbtree(A), var(A)), fail)).
src(rbtrees, =>(is_rbtree(t(A, A)), true)).
src(rbtrees, =>(is_rbtree(t(_, A)), ((B = error(_, _)), catch(check_rbtree(A), B, is_rbtree_error(B))))).
src(rbtrees, =>(is_rbtree(_), fail)).
src(rbtrees, =>((is_rbtree_error(A), (A = error(resource_error(_), _))), throw(A))).
src(rbtrees, =>(is_rbtree_error(_), fail)).
src(rbtrees, =>(check_rbtree(black(A, B, _, C)), (find_path_blacks(A, 0, D), (check_rbtree(A, -(inf), B, D), check_rbtree(C, B, +(inf), D))))).
src(rbtrees, =>((check_rbtree(A), (A = red(_, _, _, _))), domain_error(rb_black, A))).
src(rbtrees, =>(find_path_blacks(black('', _, _, ''), A, B), (B = A))).
src(rbtrees, =>(find_path_blacks(black(A, _, _, _), B, C), ((D is (B + 1)), find_path_blacks(A, D, C)))).
src(rbtrees, =>(find_path_blacks(red(A, _, _, _), B, C), find_path_blacks(A, B, C))).
src(rbtrees, =>(check_rbtree(black('', _, _, ''), A, B, C), check_height(C, A, B))).
src(rbtrees, =>(check_rbtree(red(A, B, _, C), D, E, F), (check_val(B, D, E), (check_red_child(A), (check_red_child(C), (check_rbtree(A, D, B, F), check_rbtree(C, B, E, F))))))).
src(rbtrees, =>(check_rbtree(black(A, B, _, C), D, E, F), (check_val(B, D, E), ((G is (F - 1)), (check_rbtree(A, D, B, G), check_rbtree(C, B, E, G)))))).
src(rbtrees, =>(check_height(0, _, _), true)).
src(rbtrees, =>(check_height(A, B, C), throw(error(rbtree(balance(A, B, C)), _)))).
src(rbtrees, =>((check_val(A, B, C), (((A @> B) ; (B == -(inf))), ((A @< C) ; (C == +(inf))))), true)).
src(rbtrees, =>(check_val(A, B, C), throw(error(rbtree(order(A, B, C)), _)))).
src(rbtrees, =>(check_red_child(black(_, _, _, _)), true)).
src(rbtrees, =>((check_red_child(A), (A = red(_, _, _, _))), domain_error(rb_black, A))).
src(rbtrees, :-(multifile(:(prolog, ((error_message) // 1))))).
src(rbtrees, (:(prolog, error_message(rbtree(balance(A, B, C)))) --> [(('Unbalance ~d between ~w and ~w') - [A, B, C])])).
src(rbtrees, (:(prolog, error_message(rbtree(order(A, B, C)))) --> [(('not ordered: ~w not between ~w and ~w') - [A, B, C])])).
src(yall, :-(module(yall, [((>>) / 2), ((>>) / 3), ((>>) / 4), ((>>) / 5), ((>>) / 6), ((>>) / 7), ((>>) / 8), ((>>) / 9), ((/) / 2), ((/) / 3), ((/) / 4), ((/) / 5), ((/) / 6), ((/) / 7), ((/) / 8), ((/) / 9), ((lambda_calls) / 2), ((lambda_calls) / 3), ((is_lambda) / 1)]))).
src(yall, :-(autoload(library(error), [((instantiation_error) / 1), ((must_be) / 2), ((domain_error) / 2), ((type_error) / 2)]))).
src(yall, :-(autoload(library(lists), [((append) / 3)]))).
src(yall, :-(meta_predicate((((?) >> 0), (>>((?), (:), (?)), (>>((?), (:), (?), (?)), (>>((?), (:), (?), (?), (?)), (>>((?), (:), (?), (?), (?), (?)), (>>((?), (:), (?), (?), (?), (?), (?)), (>>((?), (:), (?), (?), (?), (?), (?), (?)), >>((?), (:), (?), (?), (?), (?), (?), (?), (?)))))))))))).
src(yall, :-(meta_predicate((((?) / 0), (/((?), 1, (?)), (/((?), 2, (?), (?)), (/((?), 3, (?), (?), (?)), (/((?), 4, (?), (?), (?), (?)), (/((?), 5, (?), (?), (?), (?), (?)), (/((?), 6, (?), (?), (?), (?), (?), (?)), /((?), 7, (?), (?), (?), (?), (?), (?), (?)))))))))))).
src(yall, ((A >> B) :- (unify_lambda_parameters(A, [], C, B, D), ((E =.. [call, D|C]), call(E))))).
src(yall, (>>(A, B, C) :- (unify_lambda_parameters(A, [C], D, B, E), ((F =.. [call, E|D]), call(F))))).
src(yall, (>>(A, B, C, D) :- (unify_lambda_parameters(A, [C, D], E, B, F), ((G =.. [call, F|E]), call(G))))).
src(yall, (>>(A, B, C, D, E) :- (unify_lambda_parameters(A, [C, D, E], F, B, G), ((H =.. [call, G|F]), call(H))))).
src(yall, (>>(A, B, C, D, E, F) :- (unify_lambda_parameters(A, [C, D, E, F], G, B, H), ((I =.. [call, H|G]), call(I))))).
src(yall, (>>(A, B, C, D, E, F, G) :- (unify_lambda_parameters(A, [C, D, E, F, G], H, B, I), ((J =.. [call, I|H]), call(J))))).
src(yall, (>>(A, B, C, D, E, F, G, H) :- (unify_lambda_parameters(A, [C, D, E, F, G, H], I, B, J), ((K =.. [call, J|I]), call(K))))).
src(yall, (>>(A, B, C, D, E, F, G, H, I) :- (unify_lambda_parameters(A, [C, D, E, F, G, H, I], J, B, K), ((L =.. [call, K|J]), call(L))))).
src(yall, ((A / B) :- (lambda_free(A), (copy_term_nat((A + B), (A + C)), call(C))))).
src(yall, (/(A, B, C) :- (lambda_free(A), (copy_term_nat((A + B), (A + D)), call(D, C))))).
src(yall, (/(A, B, C, D) :- (lambda_free(A), (copy_term_nat((A + B), (A + E)), call(E, C, D))))).
src(yall, (/(A, B, C, D, E) :- (lambda_free(A), (copy_term_nat((A + B), (A + F)), call(F, C, D, E))))).
src(yall, (/(A, B, C, D, E, F) :- (lambda_free(A), (copy_term_nat((A + B), (A + G)), call(G, C, D, E, F))))).
src(yall, (/(A, B, C, D, E, F, G) :- (lambda_free(A), (copy_term_nat((A + B), (A + H)), call(H, C, D, E, F, G))))).
src(yall, (/(A, B, C, D, E, F, G, H) :- (lambda_free(A), (copy_term_nat((A + B), (A + I)), call(I, C, D, E, F, G, H))))).
src(yall, (/(A, B, C, D, E, F, G, H, I) :- (lambda_free(A), (copy_term_nat((A + B), (A + J)), call(J, C, D, E, F, G, H, I))))).
src(yall, (unify_lambda_parameters(A, _, _, _, _) :- (var(A), ((!), instantiation_error(A))))).
src(yall, (unify_lambda_parameters((A / B), C, D, E, F) :- ((!), (lambda_free(A), (must_be(list, B), (copy_term_nat(((A / B) >> E), ((A / G) >> F)), unify_lambda_parameters_(G, C, D, ((A / B) >> E)))))))).
src(yall, (unify_lambda_parameters(A, B, C, D, E) :- (must_be(list, A), (copy_term_nat((A >> D), (F >> E)), unify_lambda_parameters_(F, B, C, (A >> D)))))).
src(yall, (unify_lambda_parameters_([], A, A, _) :- (!))).
src(yall, (unify_lambda_parameters_([A|B], [C|D], E, F) :- ((!), ((A = C), unify_lambda_parameters_(B, D, E, F))))).
src(yall, (unify_lambda_parameters_(_, _, _, A) :- domain_error(lambda_parameters, A))).
src(yall, (lambda_free(A) :- (var(A), ((!), instantiation_error(A))))).
src(yall, (lambda_free({_}) :- (!))).
src(yall, (lambda_free({}) :- (!))).
src(yall, (lambda_free(A) :- type_error(lambda_free, A))).
src(yall, (expand_lambda(A, B) :- ((A =.. [(>>), C, D|E]), (is_callable(D), (nonvar(C), (lambda_functor((C >> D), F), ((((C = (G / E)) -> (is_lambda_free(G), free_to_list(G, H))) ; ((C = E), (H = []))), (append(H, E, I), ((B =.. [F|I]), compile_aux_clause_if_new(B, D)))))))))).
src(yall, (expand_lambda(A, B) :- ((A =.. [(/), C, D|E]), (is_lambda_free(C), (is_callable(D), (free_to_list(C, F), (lambda_functor((C / D), G), (append(F, E, H), ((B =.. [G|H]), ((D =.. [I|J]), (append(J, E, K), ((L =.. [I|K]), compile_aux_clause_if_new(B, L))))))))))))).
src(yall, (lambda_functor(A, B) :- (copy_term_nat(A, C), (variant_sha1(C, D), atom_concat('__aux_yall_', D, B))))).
src(yall, free_to_list({}, [])).
src(yall, (free_to_list({A}, B) :- conjunction_to_list(A, B))).
src(yall, (conjunction_to_list(A, [A]) :- (var(A), (!)))).
src(yall, (conjunction_to_list((A, B), [A|C]) :- ((!), conjunction_to_list(B, C)))).
src(yall, conjunction_to_list(A, [A])).
src(yall, (compile_aux_clause_if_new(A, B) :- (prolog_load_context(module, C), ((predicate_property(:(C, A), defined) -> (true)) ; (expand_goal(B, D), compile_aux_clauses([(A :- D)])))))).
src(yall, (lambda_like(A) :- (compound(A), (compound_name_arity(A, B, C), (lambda_functor(B), (C >= 2)))))).
src(yall, lambda_functor((>>))).
src(yall, lambda_functor((/))).
src(yall, :-(dynamic(:(system, ((goal_expansion) / 2))))).
src(yall, :-(multifile(:(system, ((goal_expansion) / 2))))).
src(yall, (:(system, goal_expansion(A, B)) :- (lambda_like(A), (prolog_load_context(source, _), (\+(current_prolog_flag(xref, true)), expand_lambda(A, B)))))).
src(yall, (is_lambda(A) :- (compound(A), (compound_name_arguments(A, B, C), is_lambda(B, C))))).
src(yall, (is_lambda((>>), [A, B|_]) :- (is_lamdba_params(A), is_callable(B)))).
src(yall, (is_lambda((/), [A, B|_]) :- (is_lambda_free(A), is_callable(B)))).
src(yall, (is_lamdba_params(A) :- (var(A), ((!), (fail))))).
src(yall, (is_lamdba_params((A / B)) :- ((!), (is_lambda_free(A), is_list(B))))).
src(yall, (is_lamdba_params(A) :- is_list(A))).
src(yall, (is_lambda_free(A) :- (nonvar(A), ((!), (((A = {_}) -> (true)) ; (A == ({}))))))).
src(yall, (is_callable(A) :- (strip_module(A, _, B), callable(B)))).
src(yall, (lambda_calls(A, B) :- (compound(A), (compound_name_arguments(A, C, [D, E|F]), (lambda_functor(C), (compound_name_arguments(G, C, [D, E]), lambda_calls(G, F, B))))))).
src(yall, (lambda_calls(A, B, C) :- (integer(B), ((!), (length(D, B), lambda_calls_(A, D, C)))))).
src(yall, (lambda_calls(A, B, C) :- (must_be(list, B), lambda_calls_(A, B, C)))).
src(yall, (lambda_calls_((A >> B), C, D) :- (unify_lambda_parameters(A, C, E, B, F), extend(F, E, D)))).
src(yall, (lambda_calls_((A / B), C, D) :- (copy_term_nat((A + B), (A + E)), extend(E, C, D)))).
src(yall, (extend(A, _, _) :- (var(A), ((!), instantiation_error(A))))).
src(yall, (extend(A, _, _) :- (cyclic_term(A), ((!), type_error(acyclic_term, A))))).
src(yall, (extend(:(A, B), C, :(A, D)) :- ((!), extend(B, C, D)))).
src(yall, (extend(A, B, C) :- (atom(A), ((!), (C =.. [A|B]))))).
src(yall, (extend(A, B, C) :- (compound(A), ((!), (compound_name_arguments(A, D, E), (append(E, B, F), compound_name_arguments(C, D, F))))))).
src(yall, :-(multifile(:(prolog_colour, ((goal_colours) / 2))))).
src(yall, (yall_colours(A, ((built_in) - [classify, body(B)|C])) :- (catch(lambda_calls(A, B), _, fail), ((A =.. [(>>), _, _|D]), classify_extra(D, C))))).
src(yall, classify_extra([], [])).
src(yall, (classify_extra([_|A], [classify|B]) :- classify_extra(A, B))).
src(yall, (:(prolog_colour, goal_colours(A, B)) :- (lambda_like(A), yall_colours(A, B)))).
src(yall, :-(multifile(:(prolog, ((called_by) / 4))))).
src(yall, (:(prolog, called_by(A, yall, _, [B])) :- (lambda_like(A), catch(lambda_calls(A, B), _, fail)))).
src(yall, :-(multifile((:(sandbox, ((safe_meta_predicate) / 1)), :(sandbox, ((safe_meta) / 2)))))).
src(yall, :(sandbox, safe_meta_predicate(:(yall, ((/) / 2))))).
src(yall, :(sandbox, safe_meta_predicate(:(yall, ((/) / 3))))).
src(yall, :(sandbox, safe_meta_predicate(:(yall, ((/) / 4))))).
src(yall, :(sandbox, safe_meta_predicate(:(yall, ((/) / 5))))).
src(yall, :(sandbox, safe_meta_predicate(:(yall, ((/) / 6))))).
src(yall, :(sandbox, safe_meta_predicate(:(yall, ((/) / 7))))).
src(yall, (:(sandbox, safe_meta(:(yall, A), [B])) :- (compound(A), (compound_name_arity(A, (>>), C), ((C >= 2), lambda_calls(A, B)))))).
src(apply_macros, :-(module(apply_macros, [((expand_phrase) / 2), ((expand_phrase) / 4), ((apply_macros_sentinel) / 0)]))).
src(apply_macros, :-(use_module(library(apply), [((maplist) / 2), ((maplist) / 3), ((maplist) / 4)]))).
src(apply_macros, :-(use_module(library(yall), [((is_lambda) / 1), ((lambda_calls) / 3)]))).
src(apply_macros, :-(autoload(library(lists), [((append) / 3)]))).
src(apply_macros, :-(autoload(library(prolog_code), [((mkconj) / 3), ((extend_goal) / 3)]))).
src(apply_macros, :-(create_prolog_flag(optimise_apply, default, [keep(true), type(oneof([default, false, true]))]))).
src(apply_macros, :-(create_prolog_flag(apply_macros_scope, global, [keep(true), type(oneof([global, imported]))]))).
src(apply_macros, :-(dynamic(:(user, ((goal_expansion) / 2))))).
src(apply_macros, :-(multifile(:(user, ((goal_expansion) / 2))))).
src(apply_macros, (expand_maplist(A, B, C) :- (maplist(is_list, B), (maplist(length, B, D), ((sort(D, [E]) -> ((E < 10), (unfold_maplist(B, A, C), (!)))) ; ((F =.. [maplist, A|B]), (print_message(warning, maplist(inconsistent_length(F, D))), (fail)))))))).
src(apply_macros, (expand_maplist(A, B, C) :- (length(B, D), (expand_closure_no_fail(A, D, E), ((((E = :(_, _)) -> (strip_module(E, F, G), ((H = :(F, I)), (J = :(F, K))))) ; ((G = E), ((H = I), (J = K)))), ((G =.. [K|L]), (length(L, M), (length(N, M), (length(O, D), ((P is (D + 1)), (format(atom(Q), '__aux_maplist/~d_~w+~d', [P, J, M]), (append(B, L, R), ((C =.. [Q|R]), ((S is (D + M)), (prolog_load_context(module, T), (functor(I, K, S), (\+(predicate_property(:(T, H), transparent)), ((predicate_property(:(T, C), defined) -> (true)) ; (empty_lists(D, U), (length(V, M), (append(U, V, W), ((X =.. [Q|W]), (heads_and_tails(D, Y, O, Z), (append(Y, N, A1), ((B1 =.. [Q|A1]), (append(N, O, C1), ((I =.. [K|C1]), (append(Z, N, D1), ((E1 =.. [Q|D1]), ((F1 = (B1 :- (H, E1))), compile_aux_clauses([X, F1]))))))))))))))))))))))))))))))).
src(apply_macros, (unfold_maplist(A, B, C) :- (maplist(cons, A, D, E), ((!), (maplist_extend_goal(B, D, F), (unfold_maplist(E, B, G), mkconj(F, G, C))))))).
src(apply_macros, unfold_maplist(_, _, true)).
src(apply_macros, cons([A|B], A, B)).
src(apply_macros, (maplist_extend_goal(A, B, C) :- (is_lambda(A), ((!), (lambda_calls(A, B, D), expand_goal_no_instantiate(D, C)))))).
src(apply_macros, (maplist_extend_goal(A, B, C) :- (extend_goal(A, B, D), expand_goal_no_instantiate(D, C)))).
src(apply_macros, (expand_goal_no_instantiate(A, B) :- (term_variables(A, C), (expand_goal(A, B), (term_variables(A, D), (C == D)))))).
src(apply_macros, (expand_closure_no_fail(A, B, C) :- ('$expand_closure'(A, B, C), (!)))).
src(apply_macros, expand_closure_no_fail(A, _, A)).
src(apply_macros, (empty_lists(0, []) :- (!))).
src(apply_macros, (empty_lists(A, [[]|B]) :- ((C is (A - 1)), empty_lists(C, B)))).
src(apply_macros, heads_and_tails(0, [], [], [])).
src(apply_macros, (heads_and_tails(A, [[B|C]|D], [B|E], [C|F]) :- ((G is (A - 1)), heads_and_tails(G, D, E, F)))).
src(apply_macros, (expand_apply(A, B) :- (compound(A), (compound_name_arity(A, maplist, C), ((C >= 2), ((A =.. [maplist, D|E]), (qcall_instantiated(D), ((!), expand_maplist(D, E, B))))))))).
src(apply_macros, (expand_apply(forall(A, B), C, D, E) :- ((D = \+((A, \+(B)))), (((nonvar(C), (C = term_position(_, _, _, _, [F, G]))) -> (E = term_position(0, 0, 0, 0, [term_position(0, 0, 0, 0, [F, term_position(0, 0, 0, 0, [G])])]))) ; (true))))).
src(apply_macros, (expand_apply(once(A), B, C, D) :- ((C = (A -> (true))), (((nonvar(B), ((B = term_position(_, _, _, _, [E])), compound(E))) -> ((D = term_position(0, 0, 0, 0, [E, (F - G)])), (arg(2, E, F), (G is (F + 1))))) ; (true))))).
src(apply_macros, (expand_apply(ignore(A), B, C, D) :- ((C = ((A -> (true)) ; (true))), (((nonvar(B), ((B = term_position(_, _, _, _, [E])), compound(E))) -> ((D = term_position(0, 0, 0, 0, [term_position(0, 0, 0, 0, [E, (F - G)]), (F - G)])), (arg(2, E, F), (G is (F + 1))))) ; (true))))).
src(apply_macros, (expand_apply(A, B, C, D) :- (expand_phrase(A, B, C, D), (!)))).
src(apply_macros, (expand_phrase(A, B) :- expand_phrase(A, _, B, _))).
src(apply_macros, (expand_phrase(phrase(A, B), C, D, E) :- ((!), (extend_pos(C, 1, F), expand_phrase(phrase(A, B, []), F, D, E))))).
src(apply_macros, (expand_phrase(A, B, C, D) :- (dcg_goal(A, E, F, G), (nonvar(E), (nt_pos(B, H), dcg_extend(E, H, C, D, F, G)))))).
src(apply_macros, dcg_goal(phrase(A, B, C), A, B, C)).
src(apply_macros, dcg_goal(call_dcg(A, B, C), A, B, C)).
src(apply_macros, (dcg_extend(A, B, (C = D), E, C, F) :- (terminal(A, D, F), ((!), t_pos(B, E))))).
src(apply_macros, (dcg_extend(A, B, :(C, D), E, F, G) :- (nonvar(A), ((A = :(C, H)), ((!), (:('$expand', f2_pos(B, I, J, E, I, K)), dcg_extend(H, J, D, K, F, G))))))).
src(apply_macros, (dcg_extend(A, _, _, _, _, _) :- (dcg_control(A), ((!), (fail))))).
src(apply_macros, (dcg_extend(A, B, C, D, E, F) :- (compound(A), ((!), (extend_pos(B, 2, D), (compound_name_arguments(A, G, H), (append(H, [E, F], I), compound_name_arguments(C, G, I)))))))).
src(apply_macros, (dcg_extend(A, B, C, D, E, F) :- (atom(A), ((!), (extend_pos(B, 2, D), compound_name_arguments(C, A, [E, F])))))).
src(apply_macros, dcg_control(!)).
src(apply_macros, dcg_control([])).
src(apply_macros, dcg_control([_|_])).
src(apply_macros, dcg_control({_})).
src(apply_macros, dcg_control((_, _))).
src(apply_macros, dcg_control((_ ; _))).
src(apply_macros, dcg_control((_ -> _))).
src(apply_macros, dcg_control(*->(_, _))).
src(apply_macros, =>(terminal([], A, B), (A = B))).
src(apply_macros, =>((terminal(A, B, C), string(A)), (string(A), (string_codes(A, D), append(D, C, B))))).
src(apply_macros, =>((terminal(A, B, C), is_list(A)), append(A, C, B))).
src(apply_macros, =>(terminal(_, _, _), fail)).
src(apply_macros, (extend_pos(A, _, A) :- (var(A), (!)))).
src(apply_macros, (extend_pos(term_position(A, B, C, D, E), F, term_position(A, B, C, D, G)) :- ((!), (extra_pos(F, B, H), append(E, H, G))))).
src(apply_macros, (extend_pos((A - B), C, term_position(A, B, A, B, D)) :- ((!), extra_pos(C, B, D)))).
src(apply_macros, extra_pos(1, A, [(A - A)])).
src(apply_macros, extra_pos(2, A, [(A - A), (A - A)])).
src(apply_macros, (nt_pos(A, _) :- (var(A), (!)))).
src(apply_macros, nt_pos(term_position(_, _, _, _, [A|_]), A)).
src(apply_macros, (t_pos(A, term_position(B, C, B, C, [(B - C), (B - C)])) :- (compound(A), ((!), (arg(1, A, B), arg(2, A, C)))))).
src(apply_macros, t_pos(_, _)).
src(apply_macros, (qcall_instantiated(A) :- (var(A), ((!), (fail))))).
src(apply_macros, (qcall_instantiated(:(A, B)) :- ((!), (atom(A), callable(B))))).
src(apply_macros, (qcall_instantiated(A) :- callable(A))).
src(apply_macros, :-(multifile(:(prolog_clause, ((unify_goal) / 5))))).
src(apply_macros, (:(prolog_clause, unify_goal(A, B, _, C, D)) :- (is_maplist(A), (maplist_expansion(B), ((C = term_position(E, F, G, H, [_|I])), (D = term_position(E, F, G, H, I))))))).
src(apply_macros, (is_maplist(A) :- (compound(A), (compound_name_arity(A, maplist, B), (B >= 2))))).
src(apply_macros, (maplist_expansion(A) :- (compound(A), (compound_name_arity(A, B, _), sub_atom(B, 0, _, _, '__aux_maplist/'))))).
src(apply_macros, :-(multifile(:(prolog_colour, ((vararg_goal_classification) / 3))))).
src(apply_macros, (:(prolog_colour, vararg_goal_classification(maplist, A, expanded)) :- (A >= 2))).
src(apply_macros, :-(multifile((:(system, ((goal_expansion) / 2)), :(system, ((goal_expansion) / 4)))))).
src(apply_macros, apply_macros_sentinel).
src(apply_macros, ((optimise_apply) :- ((current_prolog_flag(optimise_apply, true) -> (true)) ; ((current_prolog_flag(optimise_apply, default), current_prolog_flag(optimise, true)) -> (true))))).
src(apply_macros, ((apply_macros) :- (current_prolog_flag(xref, true), ((!), (fail))))).
src(apply_macros, ((apply_macros) :- ((optimise_apply), (current_prolog_flag(apply_macros_scope, A), apply_macros(A))))).
src(apply_macros, =>(apply_macros(global), true)).
src(apply_macros, =>(apply_macros(imported), (prolog_load_context(module, A), (predicate_property(:(A, apply_macros_sentinel), imported_from(apply_macros)), (!))))).
src(apply_macros, (:(system, goal_expansion(A, B)) :- ((apply_macros), expand_apply(A, B)))).
src(apply_macros, (:(system, goal_expansion(A, B, C, D)) :- ((apply_macros), expand_apply(A, B, C, D)))).
src(apply_macros, :-(multifile(:(prolog, ((message) // 1))))).
src(apply_macros, (:(prolog, message(maplist(inconsistent_length(A, B)))) --> ({functor(A, _, C)}, [(('maplist/~d called with proper lists of different lengths (~p) always fails') - [C, B])]))).
src(csv, :-(module(csv, [((csv) // 1), ((csv) // 2), ((csv_read_file) / 2), ((csv_read_file) / 3), ((csv_read_stream) / 3), ((csv_read_file_row) / 3), ((csv_read_row) / 3), ((csv_options) / 2), ((csv_write_file) / 2), ((csv_write_file) / 3), ((csv_write_stream) / 3)]))).
src(csv, :-(use_module(library(record), [((record) / 1), op(_, _, record)]))).
src(csv, :-(autoload(library(apply), [((maplist) / 2)]))).
src(csv, :-(use_module(library(debug), [((debug) / 3)]))).
src(csv, :-(autoload(library(error), [((must_be) / 2), ((domain_error) / 2)]))).
src(csv, :-(autoload(library(lists), [((append) / 3)]))).
src(csv, :-(autoload(library(option), [((option) / 2), ((select_option) / 4)]))).
src(csv, :-(autoload(library(pure_input), [((phrase_from_file) / 3), ((phrase_from_stream) / 2)]))).
src(csv, :-(autoload(library(readutil), [((read_line_to_codes) / 2)]))).
src(csv, :-(autoload(library(((dcg) / (basics))), [((string) // 1), ((eos) // 0)]))).
src(csv, :-(predicate_options(((csv) // 2), 2, [separator(code), strip(boolean), ignore_quotes(boolean), convert(boolean), case(oneof([down, preserve, up])), functor(atom), arity(-(nonneg)), match_arity(boolean)]))).
src(csv, :-(predicate_options(((csv_read_file) / 3), 3, [pass_to(((csv) // 2), 2), pass_to(((phrase_from_file) / 3), 3)]))).
src(csv, :-(predicate_options(((csv_read_file_row) / 3), 3, [line(-(integer)), pass_to(((csv) // 2), 2), pass_to(((open) / 4), 4)]))).
src(csv, :-(predicate_options(((csv_write_file) / 3), 3, [pass_to(((csv) // 2), 2), pass_to(((open) / 4), 4)]))).
src(csv, :-(predicate_options(((csv_write_stream) / 3), 3, [pass_to(((csv) // 2), 2)]))).
src(csv, :-(record(csv_options((:(separator, integer) = 44), (:(strip, boolean) = (false)), (:(ignore_quotes, boolean) = (false)), (:(convert, boolean) = (true)), (:(case, oneof([down, preserve, up])) = (preserve)), (:(functor, atom) = (row)), :(arity, integer), (:(match_arity, boolean) = (true)), :(skip_header, atom))))).
src(csv, (csv_read_file(A, B) :- csv_read_file(A, B, []))).
src(csv, (csv_read_file(A, B, C) :- (default_separator(A, C, D), (make_csv_options(D, E, F), phrase_from_file(csv_roptions(B, E), A, F))))).
src(csv, (default_separator(A, B, C) :- ((option(separator(_), B) -> (C = B)) ; (((file_name_extension(_, D, A), (downcase_atom(D, E), ext_separator(E, F))) -> (C = [separator(F)|B])) ; (C = B))))).
src(csv, ext_separator(csv, 44)).
src(csv, ext_separator(tsv, 9)).
src(csv, (csv_read_stream(A, B, C) :- (make_csv_options(C, D, _), phrase_from_stream(csv_roptions(B, D), A)))).
src(csv, (csv(A) --> csv(A, []))).
src(csv, (csv(A, B) --> ({make_csv_options(B, C, _)}, csv_roptions(A, C)))).
src(csv, (csv_roptions(A, B) --> ({ground(A)}, ((!), emit_csv(A, B))))).
src(csv, (csv_roptions(A, B) --> (skip_header(B), csv_data(A, B)))).
src(csv, (skip_header(A) --> ({(csv_options_skip_header(A, B), (nonvar(B), atom_codes(B, C)))}, ((!), (skip_header_lines(C), (skip_blank_lines)))))).
src(csv, (skip_header(_) --> [])).
src(csv, (skip_header_lines(A) --> (string(A), ((!), ((string(_), (end_of_record)) -> skip_header_lines(A)))))).
src(csv, (skip_header_lines(_) --> [])).
src(csv, ((skip_blank_lines) --> ((eos), (!)))).
src(csv, ((skip_blank_lines) --> ((end_of_record), ((!), (skip_blank_lines))))).
src(csv, ((skip_blank_lines) --> [])).
src(csv, (csv_data([], _) --> ((eos), (!)))).
src(csv, (csv_data([A|B], C) --> (row(A, C), ((!), ({debug(csv, 'Row: ~p', [A])}, csv_data(B, C)))))).
src(csv, (row(A, B) --> (fields(C, B), {(csv_options_functor(B, D), ((A =.. [D|C]), (functor(A, _, E), check_arity(B, E))))}))).
src(csv, (check_arity(A, B) :- (csv_options_arity(A, B), (!)))).
src(csv, (check_arity(A, _) :- (csv_options_match_arity(A, false), (!)))).
src(csv, (check_arity(A, B) :- (csv_options_arity(A, C), domain_error(row_arity(C), B)))).
src(csv, (fields([A|B], C) --> (field(A, C), ((separator(C) -> fields(B, C)) ; ((end_of_record) -> {(B = [])}))))).
src(csv, (field(A, B) --> ([34], ({csv_options_ignore_quotes(B, false)}, ((!), (string_codes(C), {make_value(C, A, B)})))))).
src(csv, (field(A, B) --> ({csv_options_strip(B, true)}, ((!), stripped_field(A, B))))).
src(csv, (field(A, B) --> ({csv_options_separator(B, C)}, (field_codes(D, C), {make_value(D, A, B)})))).
src(csv, (stripped_field(A, B) --> ((ws), (((([34], {csv_options_strip(B, false)}) -> (string_codes(C), (ws))) ; ({csv_options_separator(B, D)}, (field_codes(E, D), {strip_trailing_ws(E, C)}))), {make_value(C, A, B)})))).
src(csv, ((ws) --> ([32], ((!), (ws))))).
src(csv, ((ws) --> ([9], ((!), (ws))))).
src(csv, ((ws) --> [])).
src(csv, (strip_trailing_ws(A, B) :- (append(B, C, A), all_ws(C)))).
src(csv, all_ws([])).
src(csv, (all_ws([32|A]) :- all_ws(A))).
src(csv, (all_ws([9|A]) :- all_ws(A))).
src(csv, (string_codes(A) --> ([B], (({(B == 34)} -> (([34] -> ({(A = [B|C])}, string_codes(C))) ; {(A = [])})) ; ({(A = [B|C])}, string_codes(C)))))).
src(csv, ((field_codes([], A), [A]) --> ([A], (!)))).
src(csv, ((field_codes([], _), [10]) --> ([13, 10], (!)))).
src(csv, ((field_codes([], _), [10]) --> ([10], (!)))).
src(csv, ((field_codes([], _), [10]) --> ([13], (!)))).
src(csv, (field_codes([A|B], C) --> ([A], ((!), field_codes(B, C))))).
src(csv, (field_codes([], _) --> [])).
src(csv, (make_value(A, B, C) :- (csv_options_convert(C, D), (csv_options_case(C, E), make_value(D, E, A, B))))).
src(csv, (make_value(true, preserve, A, B) :- ((!), name(B, A)))).
src(csv, (make_value(true, A, B, C) :- ((!), ((number_string(C, B) -> (true)) ; make_value(false, A, B, C))))).
src(csv, (make_value(false, preserve, A, B) :- ((!), atom_codes(B, A)))).
src(csv, (make_value(false, down, A, B) :- ((!), (string_codes(C, A), downcase_atom(C, B))))).
src(csv, (make_value(false, up, A, B) :- (string_codes(C, A), upcase_atom(C, B)))).
src(csv, (separator(A) --> ({csv_options_separator(A, B)}, [B]))).
src(csv, ((end_of_record) --> [10])).
src(csv, ((end_of_record) --> [13, 10])).
src(csv, ((end_of_record) --> [13])).
src(csv, ((end_of_record) --> (eos))).
src(csv, (csv_read_file_row(A, B, C) :- (default_separator(A, C, D), (make_csv_options(D, E, F), (select_option(line(G), F, H, _), setup_call_cleanup(open(A, read, I, H), csv_read_stream_row(I, B, G, E), close(I))))))).
src(csv, (csv_read_stream_row(A, B, C, D) :- (between(1, infinite, C), (((csv_read_row(A, E, D), (E \== (end_of_file))) -> (B = E)) ; ((!), (fail)))))).
src(csv, (csv_read_row(A, B, _) :- (at_end_of_stream(A), ((!), (B = (end_of_file)))))).
src(csv, (csv_read_row(A, B, C) :- (read_lines_to_codes(A, D, C, even), (phrase(row(E, C), D), ((!), (B = E)))))).
src(csv, (read_lines_to_codes(A, B, C, D) :- (read_line_to_codes(A, E), ((E \== (end_of_file)), (((csv_options_ignore_quotes(C, true) ; check_quotes(E, D, even)) -> (B = E)) ; (append(E, [10|F], B), read_lines_to_codes(A, F, C, odd))))))).
src(csv, (check_quotes(A, B, C) :- (memberchk(34, A), ((!), check_quotes_(A, B, C))))).
src(csv, check_quotes(_, A, A)).
src(csv, check_quotes_([], A, A)).
src(csv, (check_quotes_([A|B], C, D) :- (((A == 34) -> (odd_even(C, E), check_quotes_(B, E, D))) ; check_quotes_(B, C, D)))).
src(csv, odd_even(odd, even)).
src(csv, odd_even(even, odd)).
src(csv, (csv_options(A, B) :- make_csv_options(B, A, _))).
src(csv, (csv_write_file(A, B) :- csv_write_file(A, B, []))).
src(csv, (csv_write_file(A, B, C) :- (must_be(list, B), (default_separator(A, C, D), (make_csv_options(D, E, F), setup_call_cleanup(open(A, write, G, F), maplist(csv_write_row(G, E), B), close(G))))))).
src(csv, (csv_write_row(A, B, C) :- (phrase(emit_row(C, B), D), format(A, '~s', [D])))).
src(csv, (emit_csv([], _) --> [])).
src(csv, (emit_csv([A|B], C) --> (emit_row(A, C), emit_csv(B, C)))).
src(csv, (emit_row(A, B) --> ({(A =.. [_|C])}, (emit_fields(C, B), [13, 10])))).
src(csv, (emit_fields([], _) --> [])).
src(csv, (emit_fields([A|B], C) --> (emit_field(A, C), (({(B == [])} -> []) ; ({csv_options_separator(C, D)}, ([D], emit_fields(B, C))))))).
src(csv, (emit_field(A, B) --> ({((atom(A) -> atom_codes(A, C)) ; (string(A) -> string_codes(A, C)))}, ((!), (({needs_quotes(A, B)} -> ([34], (emit_string(C), [34]))) ; emit_codes(C)))))).
src(csv, (emit_field([], _) --> ((!), ({atom_codes('[]', A)}, emit_codes(A))))).
src(csv, (emit_field(A, _) --> ({number_codes(A, B)}, emit_codes(B)))).
src(csv, (needs_quotes(A, _) :- (sub_atom(A, _, _, _, '"'), (!)))).
src(csv, (needs_quotes(A, _) :- (sub_atom(A, _, _, _, '\n'), (!)))).
src(csv, (needs_quotes(A, _) :- (sub_atom(A, _, _, _, '\r'), (!)))).
src(csv, (needs_quotes(A, B) :- (csv_options_separator(B, C), (char_code(D, C), (sub_atom(A, _, _, _, D), (!)))))).
src(csv, (emit_string([]) --> [])).
src(csv, (emit_string([34|A]) --> ((!), ([34, 34], emit_string(A))))).
src(csv, (emit_string([A|B]) --> ([A], emit_string(B)))).
src(csv, (emit_codes([]) --> [])).
src(csv, (emit_codes([34|A]) --> ((!), ([34, 34], emit_codes(A))))).
src(csv, (emit_codes([A|B]) --> ([A], emit_codes(B)))).
src(csv, (csv_write_stream(A, B, C) :- (must_be(list, B), (make_csv_options(C, D, _), maplist(csv_write_row(A, D), B))))).
src(url, :-(module(url, [((parse_url) / 2), ((parse_url) / 3), ((is_absolute_url) / 1), ((global_url) / 3), ((http_location) / 2), ((www_form_encode) / 2), ((parse_url_search) / 2), ((url_iri) / 2), ((file_name_to_url) / 2), ((set_url_encoding) / 2)]))).
src(url, :-(autoload(library(error), [((must_be) / 2), ((representation_error) / 1)]))).
src(url, :-(autoload(library(lists), [((append) / 3), ((select) / 3), ((delete) / 3)]))).
src(url, :-(autoload(library(utf8), [((utf8_codes) / 3)]))).
src(url, (global_url(A, B, C) :- (((is_absolute_url(A), \+(sub_atom(A, _, _, _, '%'))) -> (C = A)) ; ((sub_atom(A, 0, _, _, (//)) -> (parse_url(B, [], D), (memberchk(protocol(E), D), atomic_list_concat([E, (:), A], C)))) ; ((sub_atom(A, 0, _, _, #) -> ((sub_atom(B, _, _, 0, #) -> (sub_atom(A, 1, _, 0, F), atom_concat(B, F, C))) ; atom_concat(B, A, C))) ; ((parse_url(A, B, D) -> (phrase(curl(D), G), atom_codes(C, G))) ; throw(error(syntax_error(illegal_url), A)))))))).
src(url, (is_absolute_url(A) :- (sub_atom(A, 0, _, _, 'http://'), (!)))).
src(url, (is_absolute_url(A) :- (sub_atom(A, 0, _, _, 'https://'), (!)))).
src(url, (is_absolute_url(A) :- (sub_atom(A, 0, _, _, 'ftp://'), (!)))).
src(url, (is_absolute_url(A) :- (sub_atom(A, 0, _, _, 'file://'), (!)))).
src(url, (is_absolute_url(A) :- (atom_codes(A, B), (phrase(absolute_url, B, _), (!))))).
src(url, (http_location(A, B) :- (nonvar(A), ((!), (phrase(curi(A), C), ((!), atom_codes(B, C))))))).
src(url, (http_location(A, B) :- (atom(B), ((!), (atom_codes(B, C), phrase(http_location(A), C)))))).
src(url, (http_location(A, B) :- (is_list(B), phrase(http_location(A), B)))).
src(url, (curl(A) --> ({memberchk(protocol(B), A)}, ((!), (catomic(B), ([58], curl(B, A))))))).
src(url, (curl(A) --> curl(http, A))).
src(url, (curl(file, A) --> ((!), (([47, 47] -> cpath(A)) ; cpath(A))))).
src(url, (curl(_, A) --> ([47, 47], (cuser(A), (chost(A), (cport(A), (cpath(A), (csearch(A), cfragment(A))))))))).
src(url, (curi(A) --> (cpath(A), csearch(A)))).
src(url, (cpath(A) --> (({memberchk(path(B), A)} -> ({atom_codes(B, C)}, www_encode(C, [47, 43, 58, 44]))) ; []))).
src(url, (cuser(A) --> (({memberchk(user(B), A)} -> ({atom_codes(B, C)}, (www_encode(C, [58]), [64]))) ; []))).
src(url, (chost(A) --> (({memberchk(host(B), A)} -> ({atom_codes(B, C)}, www_encode(C, []))) ; []))).
src(url, (cport(A) --> (({(memberchk(port(B), A), (B \== 80))} -> ({number_codes(B, C)}, ([58], www_encode(C, [])))) ; []))).
src(url, (catomic(A, B, C) :- (atom_codes(A, D), append(D, C, B)))).
src(url, (csearch(A) --> (({memberchk(search(B), A)} -> csearch(B, [63])) ; []))).
src(url, (csearch([], _) --> [])).
src(url, (csearch([A|B], C) --> ((!), (codes(C), (cparam(A), csearch(B, [38])))))).
src(url, (cparam((A = B)) --> ((!), (cname(A), ([61], cvalue(B)))))).
src(url, (cparam(A) --> ({(compound(A), ((!), (A =.. [B, C])))}, (cname(B), ([61], cvalue(C)))))).
src(url, (cparam(A) --> cname(A))).
src(url, (codes([]) --> [])).
src(url, (codes([A|B]) --> ([A], codes(B)))).
src(url, (cname(A) --> ({atom_codes(A, B)}, www_encode(B, [])))).
src(url, (cvalue(A) --> ({(atomic(A), ((!), atom_codes(A, B)))}, www_encode(B, [])))).
src(url, (cvalue(A) --> ({must_be(codes, A)}, www_encode(A, [])))).
src(url, (cfragment(A) --> ({(memberchk(fragment(B), A), ((!), atom_codes(B, C)))}, ([35], www_encode(C, []))))).
src(url, (cfragment(_) --> [])).
src(url, (parse_url(A, B) :- (nonvar(A), ((!), (atom_codes(A, C), phrase(url(B), C)))))).
src(url, (parse_url(A, B) :- (phrase(curl(B), C), ((!), atom_codes(A, C))))).
src(url, (parse_url(A, B, C) :- (nonvar(A), ((!), (atom_codes(A, D), ((phrase(absolute_url, D, _) -> phrase(url(C), D)) ; (((atomic(B) -> parse_url(B, E)) ; (E = B)), (select(path(F), E, G), (delete(G, search(_), H), (delete(H, fragment(_), I), (phrase(relative_uri(J), D), (select(path(K), J, L), ((!), (globalise_path(K, F, M), append(I, [path(M)|L], C))))))))))))))).
src(url, (parse_url(A, B, C) :- (parse_url(B, D), (memberchk(path(E), D), (((memberchk(path(F), C) -> globalise_path(F, E, G)) ; (G = E)), (append([path(G)|C], D, H), (phrase(curl(H), I), atom_codes(A, I)))))))).
src(url, (globalise_path(A, _, A) :- (sub_atom(A, 0, _, _, (/)), (!)))).
src(url, (globalise_path(A, _, A) :- (is_absolute_file_name(A), (!)))).
src(url, (globalise_path(A, B, C) :- (base_dir(B, D), make_path(D, A, C)))).
src(url, (base_dir(A, B) :- ((atom_concat(B, (/), A) -> (true)) ; file_directory_name(A, B)))).
src(url, (make_path(A, B, C) :- (atom_concat(../, D, B), (file_directory_name(A, E), ((E \== A), ((!), make_path(E, D, C))))))).
src(url, (make_path((/), A, B) :- ((!), atom_concat((/), A, B)))).
src(url, (make_path(A, B, C) :- atomic_list_concat([A, (/), B], C))).
src(url, ((absolute_url) --> (lwalpha(_), (schema_chars(A), ({(A \== [])}, ([58], (!))))))).
src(url, (digits(A) --> digits(A, []))).
src(url, (digits([A|B], C) --> (digit(A), ((!), digits(B, C))))).
src(url, (digits(A, A) --> [])).
src(url, (digit(A, [A|B], B) :- code_type(A, digit))).
src(url, (url([protocol(A)|B]) --> (schema(A), ([58], ((!), (hier_part(A, B, C), (query(C, D), fragment(D, [])))))))).
src(url, (url([protocol(http)|A]) --> (authority(A, [path(B)]), path_abempty(B)))).
src(url, (relative_uri(A) --> (relative_part(A, B), (query(B, C), fragment(C, []))))).
src(url, (relative_part(A, B) --> ([47, 47], ((!), (authority(A, [path(C)|B]), path_abempty(C)))))).
src(url, (relative_part([path(A)|B], B) --> ((path_absolute(A) ; (path_noschema(A) ; path_empty(A))), (!)))).
src(url, (http_location([path(A)|B]) --> (path_abempty(A), (query(B, C), fragment(C, []))))).
src(url, (schema(A) --> (lwalpha(B), (schema_chars(C), {atom_codes(A, [B|C])})))).
src(url, (schema_chars([A|B]) --> (schema_char(A), ((!), schema_chars(B))))).
src(url, (schema_chars([]) --> [])).
src(url, (schema_char(A) --> ([B], {((B < 128), ((code_type(B, alpha) -> code_type(A, to_lower(B))) ; ((code_type(B, digit) -> (A = B)) ; (schema_extra(B) -> (A = B)))))}))).
src(url, schema_extra(43)).
src(url, schema_extra(45)).
src(url, schema_extra(46)).
src(url, (hier_part(file, [path(A)|B], B) --> ((!), ([47, 47], ((win_drive_path(A) ; (path_absolute(A) ; (path_rootless(A) ; path_empty(A)))), (!)))))).
src(url, (hier_part(_, A, B) --> ([47, 47], ((!), (authority(A, [path(C)|B]), path_abempty(C)))))).
src(url, (hier_part(_, [path(A)|B], B) --> ((path_absolute(A) ; (path_rootless(A) ; path_empty(A))), (!)))).
src(url, (authority(A, B) --> (user_info_chars(C), ([64], ((!), ({(atom_codes(D, C), (A = [user(D), host(E)|F]))}, (host(E), port(F, B)))))))).
src(url, (authority([host(A)|B], C) --> (host(A), port(B, C)))).
src(url, (user_info_chars([A|B]) --> (user_info_char(A), ((!), user_info_chars(B))))).
src(url, (user_info_chars([]) --> [])).
src(url, (user_info_char(_) --> ([64], ((!), {fail})))).
src(url, (user_info_char(A) --> pchar(A))).
src(url, (host(A) --> (ip4_address(A), (!)))).
src(url, (host(A) --> reg_name(A))).
src(url, (ip4_address(A) --> (i256_chars(B, [46|C]), (i256_chars(C, [46|D]), (i256_chars(D, [46|E]), (i256_chars(E, []), {atom_codes(A, B)})))))).
src(url, (i256_chars(A, B) --> (digits(A, B), {\+(\+(((B = []), ((A \== []), (number_codes(C, A), (C < 256))))))}))).
src(url, (reg_name(A) --> (reg_name_chars(B), {atom_codes(A, B)}))).
src(url, (reg_name_chars([A|B]) --> (reg_name_char(A), ((!), reg_name_chars(B))))).
src(url, (reg_name_chars([]) --> [])).
src(url, (reg_name_char(A) --> (pchar(A), {((A \== 58), (A \== 64))}))).
src(url, (port([port(A)|B], B) --> ([58], ((!), (digit(C), (digits(D), {number_codes(A, [C|D])})))))).
src(url, (port(A, A) --> [])).
src(url, (path_abempty(A) --> (segments_chars(B, []), {(((B == []) -> (A = (/))) ; atom_codes(A, B))}))).
src(url, (win_drive_path(A) --> (drive_letter(B), ([58], ((([47] -> {(C = [B, 58, 47|D])}) ; {(C = [B, 58|D])}), (segment_nz_chars(D, E), (segments_chars(E, []), {atom_codes(A, C)}))))))).
src(url, (path_absolute(A) --> ([47], (segment_nz_chars(B, C), (segments_chars(C, []), {atom_codes(A, [47|B])}))))).
src(url, (path_noschema(A) --> (segment_nz_nc_chars(B, C), (segments_chars(C, []), {atom_codes(A, B)})))).
src(url, (path_rootless(A) --> (segment_nz_chars(B, C), (segments_chars(C, []), {atom_codes(A, B)})))).
src(url, (path_empty((/)) --> [])).
src(url, (segments_chars([47|A], B) --> ([47], ((!), (segment_chars(A, C), segments_chars(C, B)))))).
src(url, (segments_chars(A, A) --> [])).
src(url, (segment_chars([A|B], C) --> (pchar(A), ((!), segment_chars(B, C))))).
src(url, (segment_chars(A, A) --> [])).
src(url, (segment_nz_chars([A|B], C) --> (pchar(A), segment_chars(B, C)))).
src(url, (segment_nz_nc_chars([A|B], C) --> (segment_nz_nc_char(A), ((!), segment_nz_nc_chars(B, C))))).
src(url, (segment_nz_nc_chars(A, A) --> [])).
src(url, (segment_nz_nc_char(_) --> ([58], ((!), {fail})))).
src(url, (segment_nz_nc_char(A) --> pchar(A))).
src(url, (query([search(A)|B], B) --> ([63], ((!), search(A))))).
src(url, (query(A, A) --> [])).
src(url, (search([A|B]) --> (parameter(A), ((!), (((search_sep) -> search(B)) ; {(B = [])}))))).
src(url, (search([]) --> [])).
src(url, (parameter(A) --> ((!), (search_chars(B), ({atom_codes(C, B)}, (([61] -> (search_value_chars(D), {(atom_codes(E, D), (A = (C = E)))})) ; {(A = C)})))))).
src(url, (search_chars([A|B]) --> (search_char(A), ((!), search_chars(B))))).
src(url, (search_chars([]) --> [])).
src(url, (search_char(_) --> ((search_sep), ((!), {fail})))).
src(url, (search_char(_) --> ([61], ((!), {fail})))).
src(url, (search_char(A) --> fragment_char(A))).
src(url, (search_value_chars([A|B]) --> (search_value_char(A), ((!), search_value_chars(B))))).
src(url, (search_value_chars([]) --> [])).
src(url, (search_value_char(_) --> ((search_sep), ((!), {fail})))).
src(url, (search_value_char(A) --> fragment_char(A))).
src(url, ((search_sep) --> ([38], (!)))).
src(url, ((search_sep) --> [59])).
src(url, (fragment([fragment(A)|B], B) --> ([35], ((!), (fragment_chars(C), {atom_codes(A, C)}))))).
src(url, (fragment(A, A) --> [])).
src(url, (fragment_chars([A|B]) --> (fragment_char(A), ((!), fragment_chars(B))))).
src(url, (fragment_chars([]) --> [])).
src(url, (fragment_char(A) --> (pchar(A), (!)))).
src(url, (fragment_char(47) --> ([47], (!)))).
src(url, (fragment_char(63) --> ([63], (!)))).
src(url, (fragment_char(91) --> ([91], (!)))).
src(url, (fragment_char(93) --> ([93], (!)))).
src(url, (pchar(32) --> ([43], (!)))).
src(url, (pchar(A) --> ([A], ({(unreserved(A) ; (sub_delim(A) ; ((A == 58) ; (A == 64))))}, (!))))).
src(url, (pchar(A) --> percent_coded(A))).
src(url, (lwalpha(A) --> ([B], {((B < 128), (code_type(B, alpha), code_type(A, to_lower(B))))}))).
src(url, (drive_letter(A) --> ([A], {((A < 128), code_type(A, alpha))}))).
src(url, sub_delim(33)).
src(url, sub_delim(36)).
src(url, sub_delim(38)).
src(url, sub_delim(39)).
src(url, sub_delim(40)).
src(url, sub_delim(41)).
src(url, sub_delim(42)).
src(url, sub_delim(43)).
src(url, sub_delim(44)).
src(url, sub_delim(59)).
src(url, sub_delim(61)).
src(url, (term_expansion(unreserved(map), A) :- findall(unreserved(B), unreserved_(B), A))).
src(url, (unreserved_(A) :- (between(1, 128, A), code_type(A, alnum)))).
src(url, unreserved_(45)).
src(url, unreserved_(46)).
src(url, unreserved_(95)).
src(url, unreserved_(126)).
src(url, unreserved(map)).
src(url, (www_form_encode(A, B) :- (atomic(A), ((!), (atom_codes(A, C), (phrase(www_encode(C, []), D), atom_codes(B, D))))))).
src(url, (www_form_encode(A, B) :- (atom_codes(B, C), (phrase(www_decode(D), C), atom_codes(A, D))))).
src(url, (www_encode([13, 10|A], B) --> ((!), ([37, 48, 68, 37, 48, 65], www_encode(A, B))))).
src(url, (www_encode([10|A], B) --> ((!), ([37, 48, 68, 37, 48, 65], www_encode(A, B))))).
src(url, (www_encode([A|B], C) --> (percent_encode(A, C), www_encode(B, C)))).
src(url, (www_encode([], _) --> [])).
src(url, (percent_encode(A, _) --> ({unreserved(A)}, ((!), [A])))).
src(url, (percent_encode(A, B) --> ({memberchk(A, B)}, ((!), [A])))).
src(url, (percent_encode(A, _) --> ({(A =< 127)}, ((!), percent_byte(A))))).
src(url, (percent_encode(A, _) --> ({(current_prolog_flag(url_encoding, utf8), ((!), phrase(utf8_codes([A]), B)))}, percent_bytes(B)))).
src(url, (percent_encode(A, _) --> ({(A =< 255)}, ((!), percent_byte(A))))).
src(url, (percent_encode(_, _) --> {representation_error(url_character)})).
src(url, (percent_bytes([]) --> [])).
src(url, (percent_bytes([A|B]) --> (percent_byte(A), percent_bytes(B)))).
src(url, (percent_byte(A) --> ([37, B, C], {((nonvar(A) -> ((D is ((A >> 4) /\ 15)), ((E is (A /\ 15)), (code_type(B, xdigit(D)), code_type(C, xdigit(E)))))) ; (code_type(B, xdigit(D)), (code_type(C, xdigit(E)), (A is ((D << 4) + E)))))}))).
src(url, (percent_coded(A) --> (percent_byte(B), ((!), ((({(B == 13)}, ([37, 48], ([65] ; [97]))) -> {(A = 10)}) ; ((({(B >= 192)}, (utf8_cont(C), {phrase(utf8_codes([A]), [B|C])})) -> []) ; {(A = B)})))))).
src(url, (www_decode([32|A]) --> ([43], ((!), www_decode(A))))).
src(url, (www_decode([A|B]) --> (percent_coded(A), ((!), www_decode(B))))).
src(url, (www_decode([A|B]) --> ([A], ((!), www_decode(B))))).
src(url, (www_decode([]) --> [])).
src(url, (utf8_cont([A|B]) --> (percent_byte(A), ({between(128, 191, A)}, ((!), utf8_cont(B)))))).
src(url, (utf8_cont([]) --> [])).
src(url, :-(create_prolog_flag(url_encoding, utf8, [type(atom)]))).
src(url, (set_url_encoding(A, B) :- (current_prolog_flag(url_encoding, A), (((A == B) -> (true)) ; (must_be(oneof([utf8, iso_latin_1]), B), set_prolog_flag(url_encoding, B)))))).
src(url, (url_iri(A, B) :- (nonvar(A), ((!), ((sub_atom(A, _, _, _, '%') -> (atom_codes(A, C), (unescape_precent(C, D), (phrase(utf8_codes(E), D), atom_codes(B, E))))) ; (B = A)))))).
src(url, (url_iri(A, B) :- (atom_codes(B, C), (atom_codes(/:?#&=, D), (phrase(www_encode(C, D), E), atom_codes(A, E)))))).
src(url, unescape_precent([], [])).
src(url, (unescape_precent([37, A, B|C], [D|E]) :- ((!), (code_type(A, xdigit(F)), (code_type(B, xdigit(G)), ((D is ((F * 16) + G)), unescape_precent(C, E))))))).
src(url, (unescape_precent([A|B], [A|C]) :- unescape_precent(B, C))).
src(url, (parse_url_search(A, B) :- (atomic(A), ((!), (atom_codes(A, C), phrase(search(B), C)))))).
src(url, (parse_url_search(A, B) :- (is_list(A), ((!), phrase(search(B), A))))).
src(url, (parse_url_search(A, B) :- (must_be(list, B), phrase(csearch(B, []), A)))).
src(url, (file_name_to_url(A, B) :- (nonvar(A), ((!), (absolute_file_name(A, C), (atom_concat('file://', C, B), (!))))))).
src(url, (file_name_to_url(A, B) :- (atom_concat('file://', A, B), (!)))).
src(date, :-(module(date, [((date_time_value) / 3), ((parse_time) / 2), ((parse_time) / 3), ((day_of_the_week) / 2), ((day_of_the_year) / 2)]))).
src(date, date_time_value(year, date(A, _, _, _, _, _, _, _, _), A)).
src(date, date_time_value(month, date(_, A, _, _, _, _, _, _, _), A)).
src(date, date_time_value(day, date(_, _, A, _, _, _, _, _, _), A)).
src(date, date_time_value(hour, date(_, _, _, A, _, _, _, _, _), A)).
src(date, date_time_value(minute, date(_, _, _, _, A, _, _, _, _), A)).
src(date, date_time_value(second, date(_, _, _, _, _, A, _, _, _), A)).
src(date, date_time_value(utc_offset, date(_, _, _, _, _, _, A, _, _), A)).
src(date, (date_time_value(time_zone, date(_, _, _, _, _, _, _, A, _), A) :- (A \== (-)))).
src(date, (date_time_value(daylight_saving, date(_, _, _, _, _, _, _, _, A), A) :- (A \== (-)))).
src(date, date_time_value(date, date(A, B, C, _, _, _, _, _, _), date(A, B, C))).
src(date, date_time_value(time, date(_, _, _, A, B, C, _, _, _), time(A, B, C))).
src(date, (parse_time(A, B) :- parse_time(A, _, B))).
src(date, (parse_time(A, B, C) :- (to_codes(A, D), (phrase(date(B, E, F, G, H, I, J, K), D), ((!), (tz_dst(time(H, I, J), K, L, M), date_time_stamp(date(E, F, G, H, I, J, K, L, M), C))))))).
src(date, (to_codes(A, B) :- ((is_list(A) -> (B = A)) ; atom_codes(A, B)))).
src(date, =>((tz_dst(_, A, B, C), nonvar(A)), ((B = (-)), (C = (-))))).
src(date, =>((tz_dst(time(A, B, C), D, E, F), (var(A), (var(B), var(C)))), ((D = 0), ((E = (-)), (F = (-)))))).
src(date, =>(tz_dst(_, _, _, _), true)).
src(date, (date(iso_8601, A, B, C, D, E, F, G) --> ([45], (date(iso_8601, H, B, C, D, E, F, G), {(A is ((-1) * H))})))).
src(date, (date(iso_8601, A, B, C, D, E, F, G) --> (year(A), iso_8601_rest(A, B, C, D, E, F, G)))).
src(date, (date(rfc_1123, A, B, C, D, E, F, G) --> (day_name(_), ([44, 32], ((ws), (day_of_the_month(C), ((ws), (month_name(B), ((ws), (year(A), ((ws), (iso_time3(D, E, F), ((ws), timezone(G)))))))))))))).
src(date, (date(rfc_1036, A, B, C, D, E, F, G) --> (full_day_name(_), ([44, 32], ((ws), (day_of_the_month(C), ([45], (month_name(B), ([45], (year2d(A), ((ws), (iso_time3(D, E, F), ((ws), timezone(G)))))))))))))).
src(date, (date(asctime, A, B, C, D, E, F, _) --> (day_name(_), ([32], (month_name(B), ([32], (asctime_day_of_the_month(C), ([32], (iso_time3(D, E, F), ([32], year(A))))))))))).
src(date, (iso_8601_rest(_, A, B, C, D, E, F) --> ([45], (month(A), ([45], (day(B), opt_time(C, D, E, F))))))).
src(date, (iso_8601_rest(_, A, _, _, _, _, _) --> ([45], month(A)))).
src(date, (iso_8601_rest(_, A, B, C, D, E, F) --> (month(A), (day(B), opt_time(C, D, E, F))))).
src(date, (iso_8601_rest(_, 1, A, B, C, D, E) --> ([45], (ordinal(A), opt_time(B, C, D, E))))).
src(date, (iso_8601_rest(A, 1, B, C, D, E, F) --> ([45, 87], (week(G), ([45], (day_of_the_week(H), (opt_time(C, D, E, F), {week_ordinal(A, G, H, B)}))))))).
src(date, (iso_8601_rest(A, 1, B, C, D, E, F) --> ([87], (week(G), (day_of_the_week(H), (opt_time(C, D, E, F), {week_ordinal(A, G, H, B)})))))).
src(date, (iso_8601_rest(A, 1, B, _, _, _, _) --> ([87], (week(C), {week_ordinal(A, C, 1, B)})))).
src(date, (opt_time(A, B, C, D) --> (([84] ; [32]), ((!), (iso_time(A, B, C), timezone(D)))))).
src(date, (opt_time(_, _, _, _) --> [])).
src(date, (iso_time(A, B, C) --> iso_time3(A, B, C))).
src(date, (iso_time(A, B, _) --> (hour(A), ([58], minute(B))))).
src(date, (iso_time(A, B, C) --> (hour(A), (minute(B), second(C))))).
src(date, (iso_time(A, B, _) --> (hour(A), minute(B)))).
src(date, (iso_time(A, _, _) --> hour(A))).
src(date, (iso_time3(A, B, C) --> (hour(A), ([58], (minute(B), ([58], second(C))))))).
src(date, (timezone(A) --> ([43], (hour(B), ([58], (minute(C), {(A is -(((B * 3600) + (C * 60))))})))))).
src(date, (timezone(A) --> ([43], (hour(B), (minute(C), {(A is -(((B * 3600) + (C * 60))))}))))).
src(date, (timezone(A) --> ([43], (hour(B), {(A is -((B * 3600)))})))).
src(date, (timezone(A) --> ([45], (hour(B), ([58], (minute(C), {(A is ((B * 3600) + (C * 60)))})))))).
src(date, (timezone(A) --> ([45], (hour(B), (minute(C), {(A is ((B * 3600) + (C * 60)))}))))).
src(date, (timezone(A) --> ([45], (hour(B), {(A is (B * 3600))})))).
src(date, (timezone(0) --> [90])).
src(date, (timezone(0) --> ((ws), [85, 84, 67]))).
src(date, (timezone(0) --> ((ws), [71, 77, 84]))).
src(date, (timezone(_) --> [])).
src(date, (day_name(0) --> [83, 117, 110])).
src(date, (day_name(1) --> [77, 111, 110])).
src(date, (day_name(2) --> [84, 117, 101])).
src(date, (day_name(3) --> [87, 101, 100])).
src(date, (day_name(4) --> [84, 104, 117])).
src(date, (day_name(5) --> [70, 114, 105])).
src(date, (day_name(6) --> [83, 97, 116])).
src(date, (day_name(7) --> [83, 117, 110])).
src(date, (full_day_name(0) --> [83, 117, 110, 100, 97, 121])).
src(date, (full_day_name(1) --> [77, 111, 110, 100, 97, 121])).
src(date, (full_day_name(2) --> [84, 117, 101, 115, 100, 97, 121])).
src(date, (full_day_name(3) --> [87, 101, 100, 110, 101, 115, 100, 97, 121])).
src(date, (full_day_name(4) --> [84, 104, 117, 114, 115, 100, 97, 121])).
src(date, (full_day_name(5) --> [70, 114, 105, 100, 97, 121])).
src(date, (full_day_name(6) --> [83, 97, 116, 117, 114, 100, 97, 121])).
src(date, (full_day_name(7) --> [83, 117, 110, 100, 97, 121])).
src(date, (month_name(1) --> [74, 97, 110])).
src(date, (month_name(2) --> [70, 101, 98])).
src(date, (month_name(3) --> [77, 97, 114])).
src(date, (month_name(4) --> [65, 112, 114])).
src(date, (month_name(5) --> [77, 97, 121])).
src(date, (month_name(6) --> [74, 117, 110])).
src(date, (month_name(7) --> [74, 117, 108])).
src(date, (month_name(8) --> [65, 117, 103])).
src(date, (month_name(9) --> [83, 101, 112])).
src(date, (month_name(10) --> [79, 99, 116])).
src(date, (month_name(11) --> [78, 111, 118])).
src(date, (month_name(12) --> [68, 101, 99])).
src(date, (asctime_day_of_the_month(A) --> ([32], ((!), (digit(A), {(A > 0)}))))).
src(date, (asctime_day_of_the_month(A) --> day_of_the_month(A))).
src(date, (day_of_the_month(A) --> (int2digit(A), {between(1, 31, A)}))).
src(date, (day_of_the_week(A) --> (digit(A), {between(1, 7, A)}))).
src(date, (month(A) --> (int2digit(A), {between(1, 12, A)}))).
src(date, (week(A) --> (int2digit(A), {between(1, 53, A)}))).
src(date, (day(A) --> (int2digit(A), {between(1, 31, A)}))).
src(date, (hour(A) --> (int2digit(A), {between(0, 23, A)}))).
src(date, (minute(A) --> (int2digit(A), {between(0, 59, A)}))).
src(date, (second(A) --> (int2digit(B), ({between(0, 60, B)}, opt_fraction(B, A))))).
src(date, (opt_fraction(A, B) --> (([46] ; [44]), ((!), (digits(C), {(length(C, D), ((D > 0), (number_codes(E, C), (B is (A + (E / (10 ^ D)))))))}))))).
src(date, (opt_fraction(A, A) --> [])).
src(date, (int2digit(A) --> (digit(B), (digit(C), {(A is ((B * 10) + C))})))).
src(date, (year(A) --> (digit(B), (digit(C), (digit(D), (digit(E), {(A is ((((B * 1000) + (C * 100)) + (D * 10)) + E))})))))).
src(date, (year2d(A) --> (digit(B), (digit(C), {((D is ((B * 10) + C)), ((((D >= 70), (D =< 99)) -> (A is (D + 1900))) ; (A is (D + 2000))))})))).
src(date, (ordinal(A) --> (digit(B), (digit(C), (digit(D), {((A is (((B * 100) + (C * 10)) + D)), between(1, 366, A))}))))).
src(date, (digit(A) --> ([B], {code_type(B, digit(A))}))).
src(date, (digits([A|B]) --> ([A], ({code_type(A, digit)}, ((!), digits(B)))))).
src(date, (digits([]) --> [])).
src(date, ((ws) --> ([32], ((!), (ws))))).
src(date, ((ws) --> [])).
src(date, (day_of_the_week(date(A, B, C), D) :- (format_time(atom(E), '%u', date(A, B, C, 0, 0, 0, 0, (-), (-))), atom_number(E, D)))).
src(date, (week_ordinal(A, B, C, D) :- (format_time(atom(E), '%w', date(A, 1, 1, 0, 0, 0, 0, (-), (-))), (atom_number(E, F), (D is (((((B - 1) * 7) - F) + C) + 1)))))).
src(date, (day_of_the_year(date(A, B, C), D) :- (format_time(atom(E), '%j', date(A, B, C, 0, 0, 0, 0, (-), (-))), atom_number(E, D)))).
src(main, :-(module(prolog_main, [((main) / 0), ((argv_options) / 3), ((argv_options) / 4), ((argv_usage) / 1), ((cli_parse_debug_options) / 2), ((cli_debug_opt_type) / 3), ((cli_debug_opt_help) / 2), ((cli_debug_opt_meta) / 2), ((cli_enable_development_system) / 0)]))).
src(main, :-(use_module(library(debug), [((debug) / 1)]))).
src(main, :-(autoload(library(apply), [((maplist) / 2), ((maplist) / 3), ((partition) / 4)]))).
src(main, :-(autoload(library(lists), [((append) / 3), ((max_list) / 2), ((sum_list) / 2), ((list_to_set) / 2), ((member) / 2)]))).
src(main, :-(autoload(library(pairs), [((pairs_keys) / 2), ((pairs_values) / 2)]))).
src(main, :-(autoload(library(prolog_code), [((pi_head) / 2)]))).
src(main, :-(autoload(library(prolog_debug), [((spy) / 1)]))).
src(main, :-(autoload(library(((dcg) / (high_order))), [((sequence) // 3), ((sequence) // 2)]))).
src(main, :-(autoload(library(option), [((option) / 2), ((option) / 3)]))).
src(main, :-(if(exists_source(library(doc_markdown))))).
src(main, :-(autoload(library(doc_markdown), [((print_markdown) / 2)]))).
src(main, :-(endif)).
src(main, :-(meta_predicate((argv_options((:), (-), (-)), (argv_options((:), (-), (-), (+)), argv_usage((:))))))).
src(main, :-(dynamic(((interactive) / 0)))).
src(main, :-(module_transparent(((main) / 0)))).
src(main, ((main) :- (current_prolog_flag(break_level, _), ((!), (current_prolog_flag(argv, A), (context_module(B), :(B, main(A)))))))).
src(main, ((main) :- (context_module(A), ((set_signals), (current_prolog_flag(argv, B), (catch_with_backtrace(:(A, main(B)), C, throw(C)), (((interactive) -> (cli_enable_development_system)) ; (true)))))))).
src(main, ((set_signals) :- on_signal(int, _, interrupt))).
src(main, (interrupt(_) :- halt(1))).
src(main, (argv_options(:(A, B), C, D) :- (in(:(A, opt_type(_, _, _))), ((!), argv_options(:(A, B), C, D, [on_error(halt(1))]))))).
src(main, (argv_options(:(_, A), B, C) :- argv_untyped_options(A, B, C))).
src(main, (argv_options(A, B, C, D) :- (option(on_error(halt(E)), D), ((!), ((F = error(_, _)), catch(opt_parse(A, B, C, D), F, (print_message(error, F), halt(E)))))))).
src(main, (argv_options(A, B, C, D) :- opt_parse(A, B, C, D))).
src(main, =>(argv_untyped_options([], A, B), ((A = []), (B = [])))).
src(main, =>(argv_untyped_options([--|A], B, C), ((B = A), (C = [])))).
src(main, =>((argv_untyped_options([A|B], C, D), sub_atom(A, 0, _, _, --)), ((D = [E|F]), (((sub_atom(A, G, _, H, (=)) -> ((I is (G - 2)), (sub_atom(A, 2, I, _, J), (sub_string(A, _, H, 0, K), convert_option(J, K, L))))) ; (sub_atom(A, 2, _, 0, M), ((sub_atom(M, 0, _, _, 'no-') -> (sub_atom(M, 3, _, 0, J), (L = (false)))) ; ((J = M), (L = (true)))))), (canonical_name(J, N), ((E =.. [N, L]), argv_untyped_options(B, C, F))))))).
src(main, =>(argv_untyped_options([A|B], C, D), ((C = [A|E]), argv_untyped_options(B, E, D)))).
src(main, (convert_option(password, A, A) :- (!))).
src(main, (convert_option(_, A, B) :- (number_string(B, A), (!)))).
src(main, (convert_option(_, A, B) :- atom_string(B, A))).
src(main, (canonical_name(A, B) :- (split_string(A, [45, 95], [], C), atomic_list_concat(C, '_', B)))).
src(main, (opt_parse(:(A, B), _, _, _) :- (opt_needs_help(:(A, B)), ((!), (argv_usage(:(A, debug)), halt(0)))))).
src(main, (opt_parse(:(A, B), C, D, E) :- opt_parse(B, C, D, A, E))).
src(main, (opt_needs_help(:(A, [B])) :- (in(:(A, opt_type(_, help, boolean))), ((!), (in(:(A, opt_type(C, help, boolean))), (((short_opt(C) -> atom_concat((-), C, B)) ; atom_concat(--, C, B)), (!))))))).
src(main, opt_needs_help(:(_, ['-h']))).
src(main, opt_needs_help(:(_, [-?]))).
src(main, opt_needs_help(:(_, ['--help']))).
src(main, =>(opt_parse([], A, B, _, _), ((A = []), (B = [])))).
src(main, =>(opt_parse([--|A], B, C, _, _), ((B = A), (C = [])))).
src(main, =>((opt_parse([A|B], C, D, E, F), atom_concat(--, G, A)), take_long(G, B, C, D, E, F))).
src(main, =>((opt_parse([A|B], C, D, E, F), ((A \== (-)), string_concat((-), G, A))), (string_chars(G, H), take_shorts(H, B, C, D, E, F)))).
src(main, =>((opt_parse(A, B, C, _, D), option(options_after_arguments(false), D)), ((B = A), (C = [])))).
src(main, =>(opt_parse([A|B], C, D, E, F), ((C = [A|G]), opt_parse(B, G, D, E, F)))).
src(main, (take_long(A, B, C, D, E, F) :- (sub_atom(A, G, _, H, (=)), ((!), (sub_atom(A, 0, G, _, I), (sub_atom(A, _, H, 0, J), (canonical_name(I, K), ((in(:(E, opt_type(K, L, M))) -> (opt_value(M, A, J, N), ((O =.. [L, N]), ((D = [O|P]), opt_parse(B, C, P, E, F))))) ; ((option(unknown_option(pass), F, error) -> (atom_concat(--, A, O), ((C = [O|Q]), opt_parse(B, Q, D, E, F)))) ; opt_error(unknown_option(:(E, I)))))))))))).
src(main, (take_long(A, B, C, D, E, F) :- (canonical_name(A, G), take_long_(G, B, C, D, E, F)))).
src(main, (take_long_(A, B, C, D, E, F) :- (opt_bool_type(A, G, H, E), ((!), ((I =.. [G, H]), ((D = [I|J]), opt_parse(B, C, J, E, F))))))).
src(main, (take_long_(A, B, C, D, E, F) :- ((atom_concat(no_, G, A) ; atom_concat(no, G, A)), (in(:(E, opt_type(G, H, I))), (type_optional_bool(I, J), ((!), (negate(J, K), ((L =.. [H, K]), ((D = [L|M]), opt_parse(B, C, M, E, F)))))))))).
src(main, (take_long_(A, B, C, D, E, F) :- (in(:(E, opt_type(A, G, H))), (type_optional_bool(H, I), ((!), ((J =.. [G, I]), ((D = [J|K]), opt_parse(B, C, K, E, F)))))))).
src(main, (take_long_(A, B, C, D, E, F) :- (in(:(E, opt_type(A, G, H))), ((!), (((B = [I|J]) -> (opt_value(H, A, I, K), ((L =.. [G, K]), ((D = [L|M]), opt_parse(J, C, M, E, F))))) ; opt_error(missing_value(A, H))))))).
src(main, (take_long_(A, B, C, D, E, F) :- (option(unknown_option(pass), F, error), ((!), (atom_concat(--, A, G), ((C = [G|H]), opt_parse(B, H, D, E, F))))))).
src(main, (take_long_(A, _, _, _, B, _) :- opt_error(unknown_option(:(B, A))))).
src(main, (take_shorts(A, B, C, D, E, F) :- (take_shorts_(A, G, B, H, D, E, F), (((G == []) -> (C = H)) ; (atom_chars(I, [(-)|G]), (C = [I|H])))))).
src(main, (take_shorts_([], [], A, B, C, D, E) :- opt_parse(A, B, C, D, E))).
src(main, (take_shorts_([A|B], C, D, E, F, G, H) :- (opt_bool_type(A, I, J, G), ((!), ((K =.. [I, J]), ((F = [K|L]), take_shorts_(B, C, D, E, L, G, H))))))).
src(main, (take_shorts_([A|B], C, D, E, F, G, H) :- (in(:(G, opt_type(A, I, J))), ((!), (((B == []) -> (((D = [K|L]) -> (opt_value(J, A, K, M), ((N =.. [I, M]), ((F = [N|O]), take_shorts_(B, C, L, E, O, G, H))))) ; opt_error(missing_value(A, J)))) ; (atom_chars(K, B), (opt_value(J, A, K, M), ((N =.. [I, M]), ((F = [N|O]), take_shorts_([], C, D, E, O, G, H)))))))))).
src(main, (take_shorts_([A|B], [A|C], D, E, F, G, H) :- (option(unknown_option(pass), H, error), ((!), take_shorts_(B, C, D, E, F, G, H))))).
src(main, (take_shorts_([A|_], _, _, _, _, B, _) :- opt_error(unknown_option(:(B, A))))).
src(main, (opt_bool_type(A, B, C, D) :- (in(:(D, opt_type(A, B, E))), type_bool(E, C)))).
src(main, (type_bool(A, B) :- (((A == (boolean)) -> (B = (true))) ; (A = boolean(B))))).
src(main, =>(type_optional_bool('|'(A, B), C), ((type_optional_bool(A, C) -> (true)) ; type_optional_bool(B, C)))).
src(main, =>(type_optional_bool(A, B), type_bool(A, B))).
src(main, negate(true, false)).
src(main, negate(false, true)).
src(main, (opt_value(A, _, B, C) :- (opt_convert(A, B, C), (!)))).
src(main, (opt_value(A, B, C, _) :- opt_error(value_type(B, A, C)))).
src(main, (opt_convert('|'(A, B), C, D) :- ((opt_convert(A, C, D) -> (true)) ; opt_convert(B, C, D)))).
src(main, (opt_convert(boolean, A, B) :- to_bool(A, B))).
src(main, (opt_convert(boolean(_), A, B) :- to_bool(A, B))).
src(main, (opt_convert(number, A, B) :- atom_number(A, B))).
src(main, (opt_convert(integer, A, B) :- (atom_number(A, B), integer(B)))).
src(main, (opt_convert(float, A, B) :- (atom_number(A, C), (B is float(C))))).
src(main, (opt_convert(nonneg, A, B) :- (atom_number(A, B), (integer(B), (B >= 0))))).
src(main, (opt_convert(natural, A, B) :- (atom_number(A, B), (integer(B), (B >= 1))))).
src(main, (opt_convert(between(A, B), C, D) :- (atom_number(C, E), ((((float(A) ; float(B)) -> (D is float(E))) ; (integer(E), (D = E))), ((D >= A), (D =< B)))))).
src(main, opt_convert(atom, A, A)).
src(main, (opt_convert(oneof(A), B, B) :- memberchk(B, A))).
src(main, (opt_convert(string, A, B) :- atom_string(A, B))).
src(main, (opt_convert(file, A, B) :- prolog_to_os_filename(B, A))).
src(main, (opt_convert(file(A), B, C) :- (((B == (-)) -> (C = (-))) ; (prolog_to_os_filename(C, B), ((access_file(C, A) -> (true)) ; opt_error(access_file(B, A))))))).
src(main, (opt_convert(directory, A, B) :- prolog_to_os_filename(B, A))).
src(main, (opt_convert(directory(A), B, C) :- (prolog_to_os_filename(C, B), access_directory(C, A)))).
src(main, (opt_convert(term, A, B) :- term_string(B, A, []))).
src(main, (opt_convert(term(A), B, C) :- (term_string(D, B, A), ((option(variable_names(E), A) -> (C = (D - E))) ; (C = D))))).
src(main, =>(access_directory(A, read), (exists_directory(A), access_file(A, read)))).
src(main, =>(access_directory(A, write), (exists_directory(A), access_file(A, write)))).
src(main, =>(access_directory(A, create), ((exists_directory(A) -> access_file(A, write)) ; (\+(exists_file(A)), (file_directory_name(A, B), (exists_directory(B), access_file(B, write))))))).
src(main, to_bool(true, true)).
src(main, to_bool('True', true)).
src(main, to_bool('TRUE', true)).
src(main, to_bool(on, true)).
src(main, to_bool('On', true)).
src(main, to_bool(yes, true)).
src(main, to_bool('Yes', true)).
src(main, to_bool('1', true)).
src(main, to_bool(false, false)).
src(main, to_bool('False', false)).
src(main, to_bool('FALSE', false)).
src(main, to_bool(off, false)).
src(main, to_bool('Off', false)).
src(main, to_bool(no, false)).
src(main, to_bool('No', false)).
src(main, to_bool('0', false)).
src(main, (argv_usage(:(A, B)) :- print_message(B, opt_usage(A)))).
src(main, :-(multifile(:(prolog, ((message) // 1))))).
src(main, (:(prolog, message(opt_usage(A))) --> usage(A))).
src(main, (usage(A) --> (usage_text(:(A, header)), (usage_line(A), (usage_text(:(A, description)), (usage_options(A), usage_text(:(A, footer)))))))).
src(main, (usage_text(:(A, B)) --> ({in(:(A, opt_help(help(B), C)))}, ((!), (({((B == (header)) ; (B == (description)))} -> (user_text(:(A, C)), [nl, nl])) ; ([nl, nl], user_text(:(A, C)))))))).
src(main, (usage_text(_) --> [])).
src(main, (user_text(:(A, B)) --> ({is_list(B)}, ((!), sequence(help_elem(A), B))))).
src(main, :-(if(current_predicate(((print_markdown) / 2))))).
src(main, (user_text(:(_, md(A))) --> ((!), ({with_output_to(string(B), (current_output(C), (set_stream(C, tty(true)), print_markdown(A, []))))}, [(('~s') - [B])])))).
src(main, :-(else)).
src(main, (user_text(:(_, md(A))) --> ((!), [(('~w') - [A])]))).
src(main, :-(endif)).
src(main, (user_text(:(_, A)) --> [(('~w') - [A])])).
src(main, (help_elem(A, \(B)) --> ({callable(B)}, (call(:(A, B)), (!))))).
src(main, (help_elem(_, A) --> [A])).
src(main, (usage_line(A) --> ({findall(B, in(:(A, opt_help(help(usage), B))), C)}, ([ansi(comment, 'Usage: ', [])], ((({(C == [])} -> (cmdline(A), [((' [options]') - [])])) ; sequence(usage_line(A), [nl], C)), [nl, nl]))))).
src(main, (usage_line(A, B) --> ([(('~t~8|') - [])], (cmdline(A), user_text(:(A, B)))))).
src(main, (cmdline(_) --> ({(current_prolog_flag(app_name, A), ((!), current_prolog_flag(os_argv, [B|_])))}, (cmdarg(B), [((' ') - []), ansi(bold, '~w', [A])])))).
src(main, (cmdline(_) --> ({(current_prolog_flag(associated_file, A), (file_base_name(A, B), (current_prolog_flag(os_argv, C), (append(D, [E|_], C), (file_base_name(E, B), (append(D, [E], F), (!)))))))}, sequence(cmdarg, [((' ') - [])], F)))).
src(main, (cmdline(_) --> ({(current_prolog_flag(saved_program, true), (current_prolog_flag(os_argv, A), (append(_, ['-x', B|_], A), (!))))}, cmdarg(B)))).
src(main, (cmdline(_) --> ({current_prolog_flag(os_argv, [A|_])}, cmdarg(A)))).
src(main, (cmdarg(A) --> [(('~w') - [A])])).
src(main, (usage_options(A) --> ({(findall(B, get_option(A, B), C), (maplist(options_width, C, D), (max_list(D, E), (tty_width(F), ((G is min(E, 30)), (H is ((F - 4) - G)))))))}, ([ansi(comment, 'Options:', []), nl], sequence(opt_usage(G, H), [nl], C))))).
src(main, :-(if(current_predicate(((tty_size) / 2))))).
src(main, (tty_width(A) :- catch(tty_size(_, A), _, (A = 80)))).
src(main, :-(else)).
src(main, tty_width(80)).
src(main, :-(endif)).
src(main, (opt_usage(A, B, opt(_, C, D, E, F, G)) --> (options(C, D, E, G), ([(('~t~*:| ') - [A])], help_text(F, A, B))))).
src(main, (help_text([A|B], C, _) --> ((!), ([(('~w') - [A]), nl], sequence(rest_line(C), [nl], B))))).
src(main, (help_text(A, _, B) --> ({(string_length(A, C), (C =< B))}, ((!), [(('~w') - [A])])))).
src(main, (help_text(A, B, C) --> ({wrap_text(C, A, [D|E])}, ([(('~w') - [D]), nl], sequence(rest_line(B), [nl], E))))).
src(main, (rest_line(A, B) --> [(('~t~*| ~w') - [A, B])])).
src(main, (wrap_text(A, B, C) :- (split_string(B, [32, 9, 10], [32, 9, 10], D), wrap_lines(D, A, C)))).
src(main, wrap_lines([], _, [])).
src(main, (wrap_lines([A|B], C, [D|E]) :- ((!), (string_length(A, F), (take_line(B, G, C, F, H), (atomics_to_string([A|H], [32], D), wrap_lines(G, C, E))))))).
src(main, (take_line([A|B], C, D, E, [A|F]) :- (string_length(A, G), ((H is ((E + G) + 1)), ((H =< D), ((!), take_line(B, C, D, H, F))))))).
src(main, take_line(A, A, _, _, [])).
src(main, (options(A, B, C, D) --> ({append(B, C, E)}, sequence(option(A, D), [((', ') - [])], E)))).
src(main, (option(boolean, _, A) --> (opt(A), (!)))).
src(main, (option(_, [A], B) --> (\+({short_opt(B)}), ((!), (opt(B), [(('[=') - []), ansi(var, '~w', [A]), ((']') - [])]))))).
src(main, (option(_, A, B) --> (opt(B), ((({short_opt(B)} -> [((' ') - [])]) ; [((=) - [])]), [ansi(var, '~w', [A])])))).
src(main, =>(options_width(opt(_, boolean, A, B, _, _), C), (length(A, D), (length(B, E), (maplist(atom_length, B, F), (sum_list(F, G), (C is ((((((D + E) - 1) * 2) + (D * 2)) + (E * 2)) + G)))))))).
src(main, =>(options_width(opt(_, _, A, B, _, C), D), (length(A, E), (length(B, F), ((((C = [G]) -> (atom_length(G, H), (I is (H + 2)))) ; atom_length(C, I)), (maplist(atom_length, B, J), (sum_list(J, K), (D is ((((((((E + F) - 1) * 2) + (E * 3)) + (E * I)) + (F * 3)) + K) + (F * I)))))))))).
src(main, (get_option(A, opt(help, boolean, [h, (?)], [help], B, (-))) :- (\+(in(:(A, opt_type(_, help, boolean)))), ((in(:(A, opt_help(help, B))) -> (true)) ; (B = [83, 104, 111, 119, 32, 116, 104, 105, 115, 32, 104, 101, 108, 112, 32, 109, 101, 115, 115, 97, 103, 101, 32, 97, 110, 100, 32, 101, 120, 105, 116]))))).
src(main, (get_option(A, opt(B, C, D, E, F, G)) :- (findall(B, in(:(A, opt_type(_, B, _))), H), (list_to_set(H, I), (member(B, I), (findall((J - K), in(:(A, opt_type(J, B, K))), L), (option_type(B, L, M), (functor(M, C, _), (pairs_keys(L, N), (partition(short_opt, N, D, E), (((in(:(A, opt_help(B, F))) -> (true)) ; (F = (''))), (((in(:(A, opt_meta(B, O))) -> (true)) ; ((type_name(M, O) -> (true)) ; upcase_atom(C, O))), (((\+(type_bool(M, _)), type_optional_bool(M, _)) -> (G = [O])) ; (G = O)))))))))))))).
src(main, (type_name(oneof(A), B) :- (atomics_to_string(A, [44], C), format(atom(B), '{~w}', [C])))).
src(main, (option_type(A, B, C) :- (pairs_values(B, D), (sort(D, [C|E]), (((E = []) -> (true)) ; print_message(warning, error(opt_error(multiple_types(A, [C|E])), _))))))).
src(main, (in(A) :- (pi_head(B, A), (current_predicate(B), call(A))))).
src(main, (short_opt(A) :- atom_length(A, 1))).
src(main, (opt_error(A) :- throw(error(opt_error(A), _)))).
src(main, :-(multifile(:(prolog, ((error_message) // 1))))).
src(main, (:(prolog, error_message(opt_error(A))) --> opt_error(A))).
src(main, (opt_error(unknown_option(:(A, B))) --> ([(('Unknown option: ') - [])], (opt(B), hint_help(A))))).
src(main, (opt_error(missing_value(A, B)) --> ([(('Option ') - [])], (opt(A), [((' requires an argument (of type ~p)') - [B])])))).
src(main, (opt_error(value_type(A, B, C)) --> ([(('Option ') - [])], (opt(A), ([' requires'], (type(B), [((' (found ') - []), ansi(code, '~w', [C]), ((')') - [])])))))).
src(main, (opt_error(access_file(A, exist)) --> [(('File ') - []), ansi(code, '~w', [A]), ((' does not exist') - [])])).
src(main, (opt_error(access_file(A, B)) --> ({access_verb(B, C)}, [(('Cannot access file ') - []), ansi(code, '~w', [A]), ((' for ') - []), ansi(code, '~w', [C])]))).
src(main, access_verb(read, reading)).
src(main, access_verb(write, writing)).
src(main, access_verb(append, writing)).
src(main, access_verb(execute, executing)).
src(main, (hint_help(A) --> ({in(:(A, opt_type(B, help, boolean)))}, ((!), ([' ('], (opt(B), [' for help)'])))))).
src(main, (hint_help(_) --> [((' (-h for help)') - [])])).
src(main, (opt(A) --> ({short_opt(A)}, ((!), [ansi(bold, '-~w', [A])])))).
src(main, (opt(A) --> [ansi(bold, '--~w', [A])])).
src(main, (type('|'(A, B)) --> (type(A), ([' or'], type(B))))).
src(main, (type(oneof([A])) --> ((!), ([' '], atom(A))))).
src(main, (type(oneof(A)) --> ((!), ([((' one of ') - [])], sequence(atom, [', '], A))))).
src(main, (type(between(A, B)) --> ((!), [((' a number ') - []), ansi(code, '~w', [A]), .., ansi(code, '~w', [B])]))).
src(main, (type(nonneg) --> [((' a non-negative integer') - [])])).
src(main, (type(natural) --> [((' a positive integer (>= 1)') - [])])).
src(main, (type(file(A)) --> [((' a file with ~w access') - [A])])).
src(main, (type(A) --> [((' an argument of type ') - []), ansi(code, '~w', [A])])).
src(main, (atom(A) --> [ansi(code, '~w', [A])])).
src(main, cli_parse_debug_options([], [])).
src(main, (cli_parse_debug_options([A|B], C) :- (debug_option(A), ((!), cli_parse_debug_options(B, C))))).
src(main, (cli_parse_debug_options([A|B], [A|C]) :- cli_parse_debug_options(B, C))).
src(main, cli_debug_opt_type(debug, debug, string)).
src(main, cli_debug_opt_type(spy, spy, string)).
src(main, cli_debug_opt_type(gspy, gspy, string)).
src(main, cli_debug_opt_type(interactive, interactive, boolean)).
src(main, cli_debug_opt_help(debug, [67, 97, 108, 108, 32, 100, 101, 98, 117, 103, 40, 84, 111, 112, 105, 99, 41, 46, 32, 32, 83, 101, 101, 32, 100, 101, 98, 117, 103, 47, 49, 32, 97, 110, 100, 32, 100, 101, 98, 117, 103, 47, 51, 46, 32, 77, 117, 108, 116, 105, 112, 108, 101, 32, 116, 111, 112, 105, 99, 115, 32, 109, 97, 121, 32, 98, 101, 32, 115, 101, 112, 97, 114, 97, 116, 101, 100, 32, 98, 121, 32, 58, 32, 111, 114, 32, 59])).
src(main, cli_debug_opt_help(spy, [80, 108, 97, 99, 101, 32, 97, 32, 115, 112, 121, 45, 112, 111, 105, 110, 116, 32, 111, 110, 32, 80, 114, 101, 100, 105, 99, 97, 116, 101, 46, 32, 77, 117, 108, 116, 105, 112, 108, 101, 32, 116, 111, 112, 105, 99, 115, 32, 109, 97, 121, 32, 98, 101, 32, 115, 101, 112, 97, 114, 97, 116, 101, 100, 32, 98, 121, 32, 58, 32, 111, 114, 32, 59])).
src(main, cli_debug_opt_help(gspy, [65, 115, 32, 45, 45, 115, 112, 121, 32, 117, 115, 105, 110, 103, 32, 116, 104, 101, 32, 103, 114, 97, 112, 104, 105, 99, 97, 108, 32, 100, 101, 98, 117, 103, 103, 101, 114, 46, 32, 32, 83, 101, 101, 32, 116, 115, 112, 121, 47, 49, 32, 77, 117, 108, 116, 105, 112, 108, 101, 32, 116, 111, 112, 105, 99, 115, 32, 109, 97, 121, 32, 98, 101, 32, 115, 101, 112, 97, 114, 97, 116, 101, 100, 32, 98, 121, 32, 96, 59, 96])).
src(main, cli_debug_opt_help(interactive, [83, 116, 97, 114, 116, 32, 116, 104, 101, 32, 80, 114, 111, 108, 111, 103, 32, 116, 111, 112, 108, 101, 118, 101, 108, 32, 97, 102, 116, 101, 114, 32, 109, 97, 105, 110, 47, 49, 32, 99, 111, 109, 112, 108, 101, 116, 101, 115, 46])).
src(main, cli_debug_opt_meta(debug, 'TOPICS')).
src(main, cli_debug_opt_meta(spy, 'PREDICATES')).
src(main, cli_debug_opt_meta(gspy, 'PREDICATES')).
src(main, :-(meta_predicate(spy_from_string(1, (+))))).
src(main, (debug_option(interactive(true)) :- asserta(interactive))).
src(main, (debug_option(debug(A)) :- (split_string(A, [59], [], B), maplist(debug_from_string, B)))).
src(main, (debug_option(spy(A)) :- (split_string(A, [59], [], B), maplist(spy_from_string(spy), B)))).
src(main, (debug_option(gspy(A)) :- (split_string(A, [59], [], B), maplist(spy_from_string(cli_gspy), B)))).
src(main, (debug_from_string(A) :- (term_string(B, A), debug(B)))).
src(main, (spy_from_string(A, B) :- (atom_pi(B, C), call(A, :(user, C))))).
src(main, (cli_gspy(A) :- (((exists_source(library(threadutil)) -> (use_module(library(threadutil), [((tspy) / 1)]), (B = tspy(A)))) ; ((exists_source(library(gui_tracer)) -> (use_module(library(gui_tracer), [((gspy) / 1)]), (B = gspy(A)))) ; (B = spy(A)))), call(B)))).
src(main, (atom_pi(A, :(B, C)) :- (split(A, (:), B, D), ((!), atom_pi(D, C))))).
src(main, (atom_pi(A, (B // C)) :- (split(A, (//), B, C), (!)))).
src(main, (atom_pi(A, (B / C)) :- (split(A, (/), B, C), (!)))).
src(main, (atom_pi(A, _) :- (format(user_error, 'Invalid predicate indicator: "~w"~n', [A]), halt(1)))).
src(main, (split(A, B, C, D) :- (sub_atom(A, E, _, F, B), ((!), (sub_atom(A, 0, E, _, C), (sub_atom(A, _, F, 0, G), ((atom_number(G, D) -> (true)) ; (D = G)))))))).
src(main, ((cli_enable_development_system) :- (on_signal(int, _, debug), (set_prolog_flag(xpce_threaded, true), (set_prolog_flag(message_ide, true), (((current_prolog_flag(xpce_version, _) -> (use_module(library(pce_dispatch)), (memberchk(A, [pce_dispatch([])]), call(A)))) ; (true)), set_prolog_flag(toplevel_goal, prolog))))))).
src(main, :-(multifile(:(prolog, ((called_by) / 2))))).
src(main, :(prolog, called_by(main, [main(_)]))).
src(main, :(prolog, called_by(argv_options(_, _, _), [opt_type(_, _, _), opt_help(_, _), opt_meta(_, _)]))).
src(main, (:(prolog, called_by(argv_options(_, _, _, _), A)) :- :(prolog, called_by(argv_options(_, _, _), A)))).
src(optparse, :-(module(optparse, [((opt_parse) / 5), ((opt_parse) / 4), ((opt_arguments) / 3), ((opt_help) / 2)]))).
src(optparse, :-(autoload(library(apply), [((maplist) / 3)]))).
src(optparse, :-(use_module(library(debug), [((assertion) / 1)]))).
src(optparse, :-(autoload(library(error), [((must_be) / 2), ((current_type) / 3)]))).
src(optparse, :-(autoload(library(lists), [((member) / 2), ((max_list) / 2), ((reverse) / 2), ((append) / 3)]))).
src(optparse, :-(autoload(library(option), [((merge_options) / 3), ((option) / 3)]))).
src(optparse, :-(set_prolog_flag(double_quotes, codes))).
src(optparse, :-(predicate_options(((opt_parse) / 5), 5, [allow_empty_flag_spec(boolean), duplicated_flags(oneof([keepfirst, keeplast, keepall])), output_functor(atom), suppress_empty_meta(boolean)]))).
src(optparse, :-(multifile((:(error, ((has_type) / 2)), ((parse_type) / 3))))).
src(optparse, (opt_arguments(A, B, C) :- (current_prolog_flag(argv, D), opt_parse(A, D, B, C)))).
src(optparse, (opt_parse(A, B, C, D) :- opt_parse(A, B, C, D, []))).
src(optparse, (opt_parse(A, B, C, D, E) :- opt_parse_(A, B, C, D, E))).
src(optparse, (opt_help(A, B) :- opt_help(A, B, []))).
src(optparse, (opt_help(A, B, C) :- ((D = [line_width(80), min_help_width(40), break_long_flags(false), suppress_empty_meta(true)]), (merge_options(C, D, E), opt_help_(A, B, E))))).
src(optparse, (opt_parse_(A, B, C, D, E) :- (must_be(list(atom), B), (check_opts_spec(A, E, F), (maplist(atom_codes, B, G), (parse_options(F, G, H, D), (add_default_opts(F, H, I), (option(duplicated_flags(J), E, keeplast), (remove_duplicates(J, I, K), (option(output_functor(L), E, 'OPTION'), refunctor_opts(L, K, C))))))))))).
src(optparse, (opt_help_(A, B, C) :- (check_opts_spec(A, C, D), (include_in_help(D, E), (format_help_fields(E, F), (col_widths(F, [shortflags, metatypedef], G), (long_flag_col_width(F, H), (maplist(format_opt(H, G, C), F, I), atomic_list_concat(I, B))))))))).
src(optparse, include_in_help([], [])).
src(optparse, (include_in_help([A|B], C) :- (((flags(A, [_|_]) -> (C = [A|D])) ; (C = D)), include_in_help(B, D)))).
src(optparse, (format_help_fields(A, B) :- (maplist(embellish_flag(short), A, C), (maplist(embellish_flag(long), C, D), maplist(merge_meta_type_def, D, B))))).
src(optparse, (merge_meta_type_def(A, [metatypedef(B)|A]) :- (memberchk(meta(C), A), (memberchk(type(D), A), (memberchk(default(E), A), (atom_length(C, F), (((F > 0) -> format(atom(B), '~w:~w=~w', [C, D, E])) ; format(atom(B), '~w=~w', [D, E])))))))).
src(optparse, (embellish_flag(short, A, B) :- (memberchk(shortflags(C), A), (maplist(atom_concat((-)), C, D), (atomic_list_concat(D, (','), E), merge_options([shortflags(E)], A, B)))))).
src(optparse, (embellish_flag(long, A, B) :- (memberchk(longflags(C), A), (maplist(atom_concat(--), C, D), merge_options([longflags(D)], A, B))))).
src(optparse, (col_widths(A, B, C) :- maplist(col_width(A), B, C))).
src(optparse, (col_width(A, B, C) :- (findall(D, (member(E, A), ((F =.. [B, G]), (member(F, E), (format(atom(H), '~w', [G]), (atom_length(H, I), (D is (I + 2))))))), J), max_list([0|J], C)))).
src(optparse, (long_flag_col_width(A, B) :- (findall(C, (member(D, A), (memberchk(longflags(E), D), (member(F, E), atom_length(F, C)))), G), max_list([0|G], B)))).
src(optparse, (format_opt(A, [B, C], D, E, F) :- (memberchk(shortflags(G), E), (memberchk(longflags(H), E), (group_length(A, H, I), ((J is (A + 2)), (option(break_long_flags(K), D, true), (((K -> maplist(atomic_list_concat_(',\n'), I, L)) ; maplist(atomic_list_concat_(', '), I, L)), (atomic_list_concat(L, ',\n', M), (memberchk(metatypedef(N), E), (memberchk(help(O), E), ((P is (((J + B) + C) + 2)), (option(line_width(Q), D, 80), (option(min_help_width(R), D, 40), ((S is max(R, (Q - P))), ((((atom(O) ; string(O)) -> line_breaks(O, S, P, T)) ; (assertion(is_list_of_atoms(O)) -> indent_lines(O, P, T))), format(atom(F), '~w~t~*+~w~t~*+~w~t~*+~w~n', [M, J, G, B, N, C, T]))))))))))))))))).
src(optparse, (line_breaks(A, B, C, D) :- (atomic_list_concat(E, ' ', A), (group_length(B, E, F), (maplist(atomic_list_concat_(' '), F, G), indent_lines(G, C, D)))))).
src(optparse, (indent_lines(A, B, C) :- (format(atom(D), '~n~*|', [B]), atomic_list_concat(A, D, C)))).
src(optparse, (atomic_list_concat_(A, B, C) :- atomic_list_concat(B, A, C))).
src(optparse, (group_length(A, B, C) :- group_length_(B, A, A, [], [], C))).
src(optparse, (group_length_([], _, _, A, B, C) :- (maplist(reverse, [A|B], D), reverse(D, C)))).
src(optparse, (group_length_([A|B], C, D, E, F, G) :- (atom_length(A, H), ((((D >= H) ; (E = [])) -> ((I is ((D - H) - 1)), group_length_(B, C, I, [A|E], F, G))) ; group_length_([A|B], C, C, [], [E|F], G))))).
src(optparse, (add_default_defaults(A, B, C) :- (option(suppress_empty_meta(D), C, true), maplist(default_defaults(D), A, B)))).
src(optparse, (default_defaults(A, B, C) :- (((A -> (D = (''))) ; ((memberchk(type(E), B) -> meta_placeholder(E, D)) ; (D = ('T')))), ((F = [help(''), type(term), shortflags([]), longflags([]), default('_'), meta(D)]), merge_options(B, F, C))))).
src(optparse, meta_placeholder(boolean, 'B')).
src(optparse, meta_placeholder(atom, 'A')).
src(optparse, meta_placeholder(float, 'F')).
src(optparse, meta_placeholder(integer, 'I')).
src(optparse, meta_placeholder(term, 'T')).
src(optparse, (check_opts_spec(A, B, C) :- (validate_opts_spec(A, B), (add_default_defaults(A, C, B), validate_opts_spec(C, B))))).
src(optparse, (validate_opts_spec(A, B) :- \+(invalidate_opts_spec(A, B)))).
src(optparse, (invalidate_opts_spec(A, _) :- ((\+(ground(A)) -> throw(error(instantiation_error, context(((validate_opts_spec) / 1), 'option spec must be ground')))) ; (((member(B, A), (flags(B, C), (member(D, C), (member(E, A), (flags(E, F), (member(D, F), (B \= E))))))) -> throw(error(domain_error(unique_atom, D), context(((validate_opts_spec) / 1), 'ambiguous flag')))) ; (((member(G, A), (member(H, G), (functor(H, D, _), \+(member(D, [opt, shortflags, longflags, type, help, default, meta]))))) -> throw(error(domain_error(opt_spec, D), context(((validate_opts_spec) / 1), 'unknown opt spec')))) ; ((member(B, A), (member(opt(I), B), (member(E, A), (member(opt(I), E), (B \= E))))) -> throw(error(domain_error(unique_atom, I), context(_, 'ambiguous id'))))))))).
src(optparse, (invalidate_opts_spec(A, _) :- (member(B, A), (\+(member(opt(_), B)), throw(error(domain_error(unique_atom, B), context(_, 'opt(id) missing'))))))).
src(optparse, (invalidate_opts_spec(A, B) :- (member(C, A), (member(opt(D), C), (option(allow_empty_flag_spec(E), B, true), ((((E \== (true)), \+(flags(C, [_|_]))) -> (format(atom(F), 'no flag specified for option \'~w\'', [D]), throw(error(domain_error(unique_atom, _), context(_, F))))) ; (((memberchk(shortflags(G), C), (member(H, G), (atom_length(H, I), (I > 1)))) -> (format(atom(F), 'option \'~w\': flag too long to be short', [D]), throw(error(domain_error(short_flag, H), context(_, F))))) ; ((duplicate_optspec(C, [type, opt, default, help, shortflags, longflags, meta]) -> (format(atom(F), 'duplicate spec in option \'~w\'', [D]), throw(error(domain_error(unique_functor, _), context(_, F))))) ; (((memberchk(type(J), C), ((J \== (term)), \+((current_type(J, _, _) ; clause(parse_type(J, _, _), _))))) -> existence_error(type, J)) ; (((memberchk(type(J), C), (current_type(J, _, _), (memberchk(default(K), C), (K \== ('_'))))) -> \+(must_be(J, K))) ; (fail))))))))))).
src(optparse, (duplicate_optspec(_, []) :- ((!), (fail)))).
src(optparse, (duplicate_optspec(A, [B|C]) :- (functor(D, B, 1), (findall(D, member(D, A), E), (((E = [_, _|_]) -> (true)) ; duplicate_optspec(A, C)))))).
src(optparse, (parse_options(A, B, C, D) :- (append(B, [[]], E), (parse_args_(E, A, F), partition_args_(F, C, D))))).
src(optparse, (parse_args_([A, B|C], D, [opt(E, false)|F]) :- (flag_name_long_neg(G, H, A, []), (flag_id_type(D, H, E, boolean), ((!), parse_args_([G, [102, 97, 108, 115, 101], B|C], D, F)))))).
src(optparse, (parse_args_([A, B|C], D, E) :- (flag_name(F, A, []), (flag_id_type(D, F, _, boolean), (\+(member(B, [[116, 114, 117, 101], [102, 97, 108, 115, 101]])), ((!), parse_args_([A, [116, 114, 117, 101], B|C], D, E))))))).
src(optparse, (parse_args_([A|B], C, [opt(D, E)|F]) :- (flag_name_value(G, H, A, []), (\+(short_flag_w_equals(G, H)), (flag_name(I, G, []), ((!), (parse_option(C, I, H, opt(D, E)), parse_args_(B, C, F)))))))).
src(optparse, (parse_args_([A, B|C], D, [opt(E, F)|G]) :- (flag_name(H, A, []), ((!), (parse_option(D, H, B, opt(E, F)), parse_args_(C, D, G)))))).
src(optparse, (parse_args_([A, B|C], D, [pos(E)|F]) :- (\+(flag_name(_, A, [])), ((!), (atom_codes(E, A), parse_args_([B|C], D, F)))))).
src(optparse, (parse_args_([[]], _, []) :- (!))).
src(optparse, (parse_args_([], _, []) :- (!))).
src(optparse, (short_flag_w_equals([45, _], [61|_]) :- throw(error(syntax_error('disallowed: <shortflag>=<value>'), _)))).
src(optparse, (flag_id_type(A, B, C, D) :- (atom_codes(E, B), (member(F, A), (flags(F, G), (member(E, G), (member(type(D), F), member(opt(C), F)))))))).
src(optparse, (flag_name(A) --> flag_name_long(_, A))).
src(optparse, (flag_name(A) --> flag_name_short(_, A))).
src(optparse, (flag_name(A) --> flag_name_long_neg(_, A))).
src(optparse, (flag_name_long_neg([45, 45|A], A) --> ([45, 45, 110, 111, 45], name_long(A)))).
src(optparse, (flag_name_long([45, 45|A], A) --> ([45, 45], name_long(A)))).
src(optparse, (flag_name_short([45|A], A) --> ([45], name_1st(A)))).
src(optparse, (flag_value([A|B]) --> ([A], flag_value0(B)))).
src(optparse, (flag_value0([]) --> [])).
src(optparse, (flag_value0([A|B]) --> ([A], flag_value0(B)))).
src(optparse, (flag_name_value(A, B) --> (flag_name_long(A, _), ([61], flag_value0(B))))).
src(optparse, (flag_name_value(A, B) --> (flag_name_short(A, _), flag_value(B)))).
src(optparse, (name_long([A|B]) --> (name_1st([A]), name_rest(B)))).
src(optparse, (name_1st([A]) --> ([A], {name_1st(A)}))).
src(optparse, (name_rest([]) --> [])).
src(optparse, (name_rest([A|B]) --> ([A], ({name_char(A)}, name_rest(B))))).
src(optparse, (name_1st(A) :- char_type(A, alpha))).
src(optparse, (name_char(A) :- char_type(A, alpha))).
src(optparse, name_char(95)).
src(optparse, name_char(45)).
src(optparse, (parse_option(A, B, C, opt(D, E)) :- ((flag_id_type(A, B, D, F) -> parse_val(B, F, C, E)) ; (atom_codes(G, B), existence_error(commandline_option, G))))).
src(optparse, (parse_val(A, B, C, D) :- catch(parse_loc(B, C, D), E, (format('~nERROR: flag \'~s\': expected atom parsable as ~w, found \'~s\' ~n', [A, B, C]), throw(E))))).
src(optparse, (parse_loc(A, _, _) :- (var(A), ((!), throw(error(instantiation_error, _)))))).
src(optparse, (parse_loc(_, A, _) :- (var(A), ((!), throw(error(instantiation_error, _)))))).
src(optparse, (parse_loc(boolean, A, true) :- (atom_codes(true, A), (!)))).
src(optparse, (parse_loc(boolean, A, false) :- (atom_codes(false, A), (!)))).
src(optparse, (parse_loc(atom, A, B) :- (atom_codes(B, A), (!)))).
src(optparse, (parse_loc(integer, A, B) :- (number_codes(B, A), (integer(B), (!))))).
src(optparse, (parse_loc(float, A, B) :- (number_codes(B, A), (float(B), (!))))).
src(optparse, (parse_loc(term, A, B) :- (atom_codes(C, A), (term_to_atom(B, C), (!))))).
src(optparse, (parse_loc(A, B, C) :- (parse_type(A, B, C), (!)))).
src(optparse, (parse_loc(A, _, _) :- (throw(error(type_error(flag_value, A), _)), (!)))).
src(optparse, partition_args_([], [], [])).
src(optparse, (partition_args_([opt(A, B)|C], [opt(A, B)|D], E) :- ((!), partition_args_(C, D, E)))).
src(optparse, (partition_args_([pos(A)|B], C, [A|D]) :- ((!), partition_args_(B, C, D)))).
src(optparse, add_default_opts([], A, A)).
src(optparse, (add_default_opts([A|B], C, D) :- (memberchk(opt(E), A), (((memberchk(opt(E, _), C) -> (D = F)) ; ((memberchk(default('_'), A) -> (D = [opt(E, _)|F])) ; (memberchk(default(G), A), (D = [opt(E, G)|F])))), add_default_opts(B, C, F))))).
src(optparse, (remove_duplicates(_, [], []) :- (!))).
src(optparse, (remove_duplicates(keeplast, [opt(A, B)|C], D) :- ((!), (((memberchk(opt(A, _), C) -> (D = E)) ; (D = [opt(A, B)|E])), remove_duplicates(keeplast, C, E))))).
src(optparse, (remove_duplicates(keepfirst, A, B) :- ((!), (reverse(A, C), (remove_duplicates(keeplast, C, D), reverse(D, B)))))).
src(optparse, (remove_duplicates(keepall, A, A) :- (!))).
src(optparse, (remove_duplicates(A, [_|_], _) :- ((!), throw(error(domain_error(keep_flag, A), _))))).
src(optparse, (refunctor_opts(A, B, C) :- maplist(refunctor_opt(A), B, C))).
src(optparse, (refunctor_opt('OPTION', opt(A, B), C) :- ((!), (C =.. [A, B])))).
src(optparse, (refunctor_opt(A, opt(B, C), D) :- (D =.. [A, B, C]))).
src(optparse, (flags(A, B) :- memberchk(shortflags(B), A))).
src(optparse, (flags(A, B) :- memberchk(longflags(B), A))).
src(optparse, is_list_of_atoms([])).
src(optparse, (is_list_of_atoms([A|B]) :- (atom(A), is_list_of_atoms(B)))).
src(prolog_stack, :-(module(prolog_stack, [((get_prolog_backtrace) / 2), ((get_prolog_backtrace) / 3), ((prolog_stack_frame_property) / 2), ((print_prolog_backtrace) / 2), ((print_prolog_backtrace) / 3), ((backtrace) / 1), ((print_last_choicepoint) / 0), ((print_last_choicepoint) / 2)]))).
src(prolog_stack, :-(use_module(library(debug), [((debug) / 3)]))).
src(prolog_stack, :-(autoload(library(error), [((must_be) / 2)]))).
src(prolog_stack, :-(autoload(library(lists), [((nth1) / 3), ((append) / 3)]))).
src(prolog_stack, :-(autoload(library(option), [((option) / 2), ((option) / 3), ((merge_options) / 3)]))).
src(prolog_stack, :-(autoload(library(prolog_clause), [((clause_name) / 2), ((predicate_name) / 2), ((clause_info) / 4)]))).
src(prolog_stack, :-(dynamic(((stack_guard) / 1)))).
src(prolog_stack, :-(multifile(((stack_guard) / 1)))).
src(prolog_stack, :-(predicate_options(((print_prolog_backtrace) / 3), 3, [subgoal_positions(boolean), show_files(oneof([absolute, basename]))]))).
src(prolog_stack, :-(create_prolog_flag(backtrace, true, [type(boolean), keep(true)]))).
src(prolog_stack, :-(create_prolog_flag(backtrace_depth, 20, [type(integer), keep(true)]))).
src(prolog_stack, :-(create_prolog_flag(backtrace_goal_depth, 3, [type(integer), keep(true)]))).
src(prolog_stack, :-(create_prolog_flag(backtrace_show_lines, true, [type(boolean), keep(true)]))).
src(prolog_stack, (get_prolog_backtrace(A, B) :- get_prolog_backtrace(A, B, []))).
src(prolog_stack, (get_prolog_backtrace(A, B, C) :- (integer(A), (integer(B), (var(C), ((!), (get_prolog_backtrace_lc(B, C, [frame(A)]), (nlc)))))))).
src(prolog_stack, (get_prolog_backtrace(A, B, C) :- (get_prolog_backtrace_lc(A, B, C), (nlc)))).
src(prolog_stack, nlc).
src(prolog_stack, (get_prolog_backtrace_lc(A, B, C) :- (((option(frame(D), C) -> (E = (call))) ; (prolog_current_frame(F), (prolog_frame_attribute(F, pc, E), prolog_frame_attribute(F, parent, D)))), (((option(goal_term_depth(G), C) -> (true)) ; current_prolog_flag(backtrace_goal_depth, G)), (option(guard(H), C, none), (((def_no_clause_refs(H) -> (I = (false))) ; (I = (true))), (option(clause_references(J), C, I), (must_be(nonneg, G), backtrace(A, D, E, G, H, J, B, C))))))))).
src(prolog_stack, def_no_clause_refs(:(system, ((catch_with_backtrace) / 3)))).
src(prolog_stack, (backtrace(0, _, _, _, _, _, [], _) :- (!))).
src(prolog_stack, (backtrace(A, B, C, D, E, F, [frame(G, H, I)|J], K) :- (prolog_frame_attribute(B, level, G), ((((C == (foreign)) -> (prolog_frame_attribute(B, predicate_indicator, L), (H = foreign(L)))) ; (((C == (call)) -> (prolog_frame_attribute(B, predicate_indicator, L), (H = call(L)))) ; ((prolog_frame_attribute(B, clause, M) -> clause_where(F, M, C, H, K)) ; (H = (meta_call))))), ((((H == (meta_call)) -> (I = 0)) ; copy_goal(D, B, I)), (((prolog_frame_attribute(B, pc, N) -> (true)) ; (N = (foreign))), (((prolog_frame_attribute(B, parent, O), (prolog_frame_attribute(O, predicate_indicator, P), (P == E))) -> backtrace(1, O, N, D, E, F, J, K)) ; (((prolog_frame_attribute(B, parent, O), more_stack(O)) -> ((Q is (A - 1)), backtrace(Q, O, N, D, E, F, J, K))) ; (J = []))))))))).
src(prolog_stack, (more_stack(A) :- (prolog_frame_attribute(A, predicate_indicator, B), (\+(((B = :('$toplevel', C)), (C \== ((toplevel_call) / 1)))), (!))))).
src(prolog_stack, (more_stack(_) :- (current_prolog_flag(break_level, A), (A >= 1)))).
src(prolog_stack, clause_where(true, A, B, clause(A, B), _)).
src(prolog_stack, (clause_where(false, A, B, pred_line(C, :(D, E)), F) :- (option(subgoal_positions(true), F, true), (subgoal_position(A, B, D, G, _), ((D \= @(_)), (lineno(D, G, E), (clause_predicate_name(A, C), (!)))))))).
src(prolog_stack, (clause_where(false, A, _, pred_line(B, :(C, D)), _) :- (clause_property(A, file(C)), (clause_property(A, line_count(D)), (clause_predicate_name(A, B), (!)))))).
src(prolog_stack, (clause_where(false, A, _, clause_name(B), _) :- clause_name(A, B))).
src(prolog_stack, (copy_goal(0, _, 0) :- (!))).
src(prolog_stack, (copy_goal(A, B, C) :- (prolog_frame_attribute(B, goal, D), (((D = :(E, F)) -> (copy_term_limit(A, F, G), ((hidden_module(E) -> (C = G)) ; (C = :(E, G))))) ; copy_term_limit(A, D, C))))).
src(prolog_stack, hidden_module(system)).
src(prolog_stack, hidden_module(user)).
src(prolog_stack, (copy_term_limit(0, A, ...) :- (compound(A), (!)))).
src(prolog_stack, (copy_term_limit(A, B, C) :- (is_dict(B), ((!), (dict_pairs(B, D, E), ((F is (A - 1)), ((G = 16), (copy_pairs(E, F, G, H), dict_pairs(C, D, H))))))))).
src(prolog_stack, (copy_term_limit(A, B, C) :- (compound(B), ((!), (compound_name_arity(B, D, E), ((F is (A - 1)), ((G = 16), (((E =< G) -> (compound_name_arity(C, D, E), copy_term_args(0, E, F, B, C))) ; ((H is (G + 2)), (compound_name_arity(C, D, H), (copy_term_args(0, G, F, B, C), ((I is (G + 1)), ((J is ((E - G) - 1)), (format(atom(K), '<skipped ~D of ~D>', [J, E]), (arg(I, C, K), (arg(E, B, L), (arg(H, C, M), copy_term_limit(F, L, M)))))))))))))))))).
src(prolog_stack, (copy_term_limit(_, A, B) :- copy_term_nat(A, B))).
src(prolog_stack, (copy_term_args(A, B, C, D, E) :- ((A < B), ((!), ((F is (A + 1)), (arg(F, D, G), (arg(F, E, H), (copy_term_limit(C, G, H), copy_term_args(F, B, C, D, E))))))))).
src(prolog_stack, copy_term_args(_, _, _, _, _)).
src(prolog_stack, (copy_pairs([], _, _, []) :- (!))).
src(prolog_stack, (copy_pairs(A, _, 0, [(('<skipped>') - B)]) :- ((!), length(A, B)))).
src(prolog_stack, (copy_pairs([(A - B)|C], D, E, [(A - F)|G]) :- (copy_term_limit(D, B, F), ((H is (E - 1)), copy_pairs(C, D, H, G))))).
src(prolog_stack, prolog_stack_frame_property(frame(A, _, _), level(A))).
src(prolog_stack, (prolog_stack_frame_property(frame(_, A, _), predicate(B)) :- frame_predicate(A, B))).
src(prolog_stack, (prolog_stack_frame_property(frame(_, clause(A, B), _), location(:(C, D))) :- (subgoal_position(A, B, C, E, _), ((C \= @(_)), lineno(C, E, D))))).
src(prolog_stack, (prolog_stack_frame_property(frame(_, _, _, A), goal(A)) :- (A \== 0))).
src(prolog_stack, frame_predicate(foreign(A), A)).
src(prolog_stack, frame_predicate(call(A), A)).
src(prolog_stack, (frame_predicate(clause(A, _), B) :- clause_property(A, predicate(B)))).
src(prolog_stack, (default_backtrace_options(A) :- (((current_prolog_flag(backtrace_show_lines, true), current_prolog_flag(iso, false)) -> (A = [])) ; (A = [subgoal_positions(false)])))).
src(prolog_stack, (print_prolog_backtrace(A, B) :- print_prolog_backtrace(A, B, []))).
src(prolog_stack, (print_prolog_backtrace(A, B, C) :- (default_backtrace_options(D), (merge_options(C, D, E), (phrase(message(B, E), F), print_message_lines(A, '', F)))))).
src(prolog_stack, :-(public(((message) // 1)))).
src(prolog_stack, (message(A) --> ({default_backtrace_options(B)}, message(A, B)))).
src(prolog_stack, (message(A, B) --> (message_frames(A, B), warn_nodebug(A)))).
src(prolog_stack, (message_frames([], _) --> [])).
src(prolog_stack, (message_frames([A|B], C) --> (message_frames(A, C), (({(B == [])} -> []) ; ([nl], message_frames(B, C)))))).
src(prolog_stack, (message_frames(frame(A, B, 0), C) --> ((!), (level(A), where_no_goal(B, C))))).
src(prolog_stack, (message_frames(frame(A, _, :('$toplevel', toplevel_call(_))), _) --> ((!), (level(A), [(('<user>') - [])])))).
src(prolog_stack, (message_frames(frame(A, B, C), D) --> (level(A), ([ansi(code, '~p', [C])], where_goal(B, D))))).
src(prolog_stack, (where_no_goal(foreign(A), _) --> [(('~w <foreign>') - [A])])).
src(prolog_stack, (where_no_goal(call(A), _) --> [(('~w') - [A])])).
src(prolog_stack, (where_no_goal(pred_line(A, :(B, C)), D) --> ((!), ([(('~w at ') - [A])], file_line(:(B, C), D))))).
src(prolog_stack, (where_no_goal(clause_name(A), _) --> ((!), [(('~w <no source>') - [A])]))).
src(prolog_stack, (where_no_goal(clause(A, B), C) --> ({(nonvar(A), ((!), clause_where(false, A, B, D, C)))}, where_no_goal(D, C)))).
src(prolog_stack, (where_no_goal(meta_call, _) --> ['<meta call>'])).
src(prolog_stack, (where_goal(foreign(_), _) --> ([((' <foreign>') - [])], (!)))).
src(prolog_stack, (where_goal(pred_line(_, :(A, B)), C) --> ((!), ([' at '], file_line(:(A, B), C))))).
src(prolog_stack, (where_goal(clause_name(A), _) --> ((!), [(('~w <no source>') - [A])]))).
src(prolog_stack, (where_goal(clause(A, B), C) --> ({(nonvar(A), ((!), clause_where(false, A, B, D, C)))}, where_goal(D, C)))).
src(prolog_stack, (where_goal(clause(A, _), B) --> ({(clause_property(A, file(C)), clause_property(A, line_count(D)))}, ((!), [' at ', file_line(:(C, D), B)])))).
src(prolog_stack, (where_goal(clause(A, _), _) --> ({clause_name(A, B)}, ((!), [((' ~w <no source>') - [B])])))).
src(prolog_stack, (where_goal(_, _) --> [])).
src(prolog_stack, (level(A) --> [ansi(bold, '~|~t[~D]~6+ ', [A])])).
src(prolog_stack, ==>((file_line(:(A, B), C), option(show_files(basename), C)), ({(file_base_name(A, D), format(string(E), '~w:~d', [D, B]))}, [url(:(A, B), E)]))).
src(prolog_stack, ==>(file_line(:(A, B), _), [url(:(A, B))])).
src(prolog_stack, (warn_nodebug(A) --> ({contiguous(A)}, (!)))).
src(prolog_stack, (warn_nodebug(_) --> [nl, nl, (('Note: some frames are missing due to last-call optimization.') - []), nl, (('Re-run your program in debug mode (:- debug.) to get more detail.') - [])])).
src(prolog_stack, (contiguous([frame(A, _, _)|B]) :- contiguous(B, A))).
src(prolog_stack, contiguous([], _)).
src(prolog_stack, (contiguous([frame(A, _, _)|B], C) :- ((A =:= (C - 1)), contiguous(B, A)))).
src(prolog_stack, :-(multifile(:(user, ((prolog_clause_name) / 2))))).
src(prolog_stack, (clause_predicate_name(A, B) :- (:(user, prolog_clause_name(A, B)), (!)))).
src(prolog_stack, (clause_predicate_name(A, B) :- (nth_clause(C, _, A), ((!), predicate_name(:(user, C), B))))).
src(prolog_stack, (backtrace(A) :- (get_prolog_backtrace_lc(A, B, []), print_prolog_backtrace(user_error, B)))).
src(prolog_stack, (subgoal_position(A, B, C, D, E) :- (debug(backtrace, 'Term-position in ~p at PC=~w:', [A, B]), (clause_info(A, C, F, _), ('$clause_term_position'(A, B, G), (debug(backtrace, '\t~p~n', [G]), (find_subgoal(G, F, H), (compound(H), (arg(1, H, D), arg(2, H, E)))))))))).
src(prolog_stack, (find_subgoal(_, A, A) :- (var(A), (!)))).
src(prolog_stack, (find_subgoal([A|B], term_position(_, _, _, _, C), D) :- (nth1(A, C, E), ((!), find_subgoal(B, E, D))))).
src(prolog_stack, (find_subgoal([1|A], brace_term_position(_, _, B), C) :- ((!), find_subgoal(A, B, C)))).
src(prolog_stack, (find_subgoal(A, parentheses_term_position(_, _, B), C) :- ((!), find_subgoal(A, B, C)))).
src(prolog_stack, find_subgoal(_, A, A)).
src(prolog_stack, (lineno(A, B, C) :- setup_call_cleanup((:(prolog_clause, try_open_source(A, D)), set_stream(D, newline(detect))), lineno_(D, B, C), close(D)))).
src(prolog_stack, (lineno_(A, B, C) :- (stream_property(A, position(D)), (stream_position_data(char_count, D, E), ((E > B), ((!), (stream_position_data(line_count, D, F), (C is (F - 1))))))))).
src(prolog_stack, (lineno_(A, B, C) :- (skip(A, 10), lineno_(A, B, C)))).
src(prolog_stack, ((print_last_choicepoint) :- (prolog_current_choice(A), (prolog_choice_attribute(A, parent, B), print_last_choicepoint(B, []))))).
src(prolog_stack, print_last_choicepoint).
src(prolog_stack, (print_last_choicepoint(A, B) :- (real_choice(A, C), (prolog_choice_attribute(C, frame, D), (prolog_frame_attribute(D, goal, E), ((E \= '$execute_goal2'(_, _, _)), ((!), (option(message_level(F), B, warning), (get_prolog_backtrace(2, [_|G], [frame(D)]), ((predicate_property(E, foreign) -> print_message(F, choicepoint(foreign(E), G))) ; (prolog_frame_attribute(D, clause, H), (((prolog_choice_attribute(C, pc, I) -> (J = jump(I))) ; (prolog_choice_attribute(C, clause, K) -> (J = clause(K)))), print_message(F, choicepoint(clause(E, H, J), G)))))))))))))).
src(prolog_stack, print_last_choicepoint(_, _)).
src(prolog_stack, (real_choice(A, B) :- (prolog_choice_attribute(A, type, C), (dummy_type(C), ((!), (prolog_choice_attribute(A, parent, D), real_choice(D, B))))))).
src(prolog_stack, real_choice(A, A)).
src(prolog_stack, dummy_type(debug)).
src(prolog_stack, dummy_type(none)).
src(prolog_stack, (:(prolog, message(choicepoint(A, B))) --> (choice(A), ([nl, 'Called from', nl], message(B))))).
src(prolog_stack, (choice(foreign(A)) --> success_goal(A, 'a foreign choice point'))).
src(prolog_stack, (choice(clause(A, B, clause(C))) --> (success_goal(A, 'a choice point in alternate clause'), ([nl], (['  '], (clause_descr(B), ([': clause succeeded', nl], (['  '], (clause_descr(C), [': next candidate clause']))))))))).
src(prolog_stack, (choice(clause(A, B, jump(C))) --> ({clause_where(false, B, C, D, [subgoal_positions(true)])}, (success_goal(A, 'an in-clause choice point'), ([nl, '  '], where_no_goal(D)))))).
src(prolog_stack, (success_goal(A, B) --> [ansi(code, '~p', [A]), ((' left ~w (after success)') - [B])])).
src(prolog_stack, (where_no_goal(pred_line(_, :(A, B))) --> ((!), [url(:(A, B))]))).
src(prolog_stack, (where_no_goal(clause_name(A)) --> ((!), [(('~w <no source>') - [A])]))).
src(prolog_stack, (clause_descr(A) --> ({(clause_property(A, file(B)), clause_property(A, line_count(C)))}, ((!), [url(:(B, C))])))).
src(prolog_stack, (clause_descr(A) --> ({clause_name(A, B)}, [(('~w') - [B])]))).
src(prolog_stack, :-(multifile(:(prolog, ((prolog_exception_hook) / 5))))).
src(prolog_stack, :-(dynamic(:(prolog, ((prolog_exception_hook) / 5))))).
src(prolog_stack, (:(prolog, prolog_exception_hook(error(A, context(B, C)), error(A, context(prolog_stack(D), C)), E, F, G)) :- (current_prolog_flag(backtrace, true), (\+(is_stack(B, _)), (((atom(F) -> (debug(backtrace, 'Got uncaught (guard = ~q) exception ~p (Ctx0=~p)', [F, A, B]), (stack_guard(F), (H = F)))) ; (((prolog_frame_attribute(F, predicate_indicator, H), (debug(backtrace, 'Got exception ~p (Ctx0=~p, Catcher=~p)', [A, B, H]), stack_guard(H))) -> (true)) ; ((G == (true)), (stack_guard(debug), (H = (none)))))), (((current_prolog_flag(backtrace_depth, I) -> (I > 0)) ; (I = 20)), (get_prolog_backtrace(I, J, [frame(E), guard(H)]), (debug(backtrace, 'Stack = ~p', [J]), (clean_stack(J, K), join_stacks(B, K, D)))))))))).
src(prolog_stack, (clean_stack(A, A) :- (stack_guard(B), (var(B), (!))))).
src(prolog_stack, (clean_stack(A, B) :- clean_stack2(A, B))).
src(prolog_stack, clean_stack2([], [])).
src(prolog_stack, (clean_stack2([A|_], [A]) :- (guard_frame(A), (!)))).
src(prolog_stack, (clean_stack2([A|B], [A|C]) :- clean_stack2(B, C))).
src(prolog_stack, (guard_frame(frame(_, clause(A, _, _))) :- (nth_clause(:(B, C), _, A), (functor(C, D, E), stack_guard(:(B, (D / E))))))).
src(prolog_stack, (join_stacks(A, B, C) :- (nonvar(A), ((A = prolog_stack(D)), (is_list(D), ((!), append(D, B, C))))))).
src(prolog_stack, join_stacks(_, A, A)).
src(prolog_stack, stack_guard(none)).
src(prolog_stack, stack_guard(:(system, ((catch_with_backtrace) / 3)))).
src(prolog_stack, stack_guard(debug)).
src(prolog_stack, :-(multifile(:(prolog, ((message) // 1))))).
src(prolog_stack, (:(prolog, message(error(A, context(B, C)))) --> ({((C \== ('DWIM could not correct goal')), is_stack(B, D))}, ((!), (:('$messages', translate_message(error(A, context(_, C)))), ([nl, 'In:', nl], (({is_list(D)} -> message(D)) ; [(('~w') - [D])]))))))).
src(prolog_stack, (is_stack(A, B) :- (nonvar(A), (A = prolog_stack(B))))).
src(edinburgh, :-(module(edinburgh, [((display) / 1), ((display) / 2), ((unknown) / 2), ((reconsult) / 1), ((debug) / 0), ((nodebug) / 0), ((fileerrors) / 2)]))).
src(edinburgh, :-(meta_predicate((unknown((:), (:)), reconsult((:)))))).
src(edinburgh, (display(A) :- display(current_output, A))).
src(edinburgh, (display(A, B) :- write_term(A, B, [quoted(true), ignore_ops(true), no_lists(true), brace_terms(false)]))).
src(edinburgh, (unknown(:(A, B), :(A, C)) :- (current_prolog_flag(:(A, unknown), D), (map_unknown(D, B), (map_unknown(E, C), ((!), set_prolog_flag(:(A, unknown), E))))))).
src(edinburgh, map_unknown(error, trace)).
src(edinburgh, map_unknown(warning, trace)).
src(edinburgh, map_unknown(fail, fail)).
src(edinburgh, (reconsult(A) :- consult(A))).
src(edinburgh, ((debug) :- set_prolog_flag(debug, true))).
src(edinburgh, ((nodebug) :- ((notrace), set_prolog_flag(debug, false)))).
src(edinburgh, :-('$hide'(((nodebug) / 0)))).
src(edinburgh, (fileerrors(A, B) :- (current_prolog_flag(fileerrors, A), (((A == B) -> (true)) ; set_prolog_flag(fileerrors, B))))).
src(sicstus4, :-(module(sicstus4, [((nonmember) / 2), ((statistics) / 2), op(1100, xfy, (do))]))).
src(sicstus4, :-(use_module(library(arithmetic)))).
src(sicstus4, :-(reexport(sicstus, [((block) / 1), ((if) / 3), ((use_module) / 3), ((bb_put) / 2), ((bb_get) / 2), ((bb_delete) / 2), ((bb_update) / 3), as(((is_mutable) / 1), mutable), ((create_mutable) / 2), ((get_mutable) / 2), ((update_mutable) / 2), ((sicstus_is_readable_stream) / 1), ((read_line) / 1), ((read_line) / 2), ((trimcore) / 0), ((prolog_flag) / 3), op(1150, fx, (block)), op(1150, fx, (mode)), op(900, fy, (spy)), op(900, fy, (nospy))]))).
src(sicstus4, :-(op(1100, xfy, :(user, (do))))).
src(sicstus4, ((push_sicstus4_library) :- ((absolute_file_name(library(((dialect) / (sicstus4))), A, [file_type(directory), access(read), solutions(all), file_errors(fail)]), (asserta((:(user, file_search_path(library, A)) :- prolog_load_context(dialect, sicstus4))), (fail))) ; (true)))).
src(sicstus4, :-(push_sicstus4_library)).
src(sicstus4, ((setup_dialect) :- :(sicstus, setup_dialect))).
src(sicstus4, :-(multifile(((rename_module) / 2)))).
src(sicstus4, (:(system, goal_expansion(:(A, B), :(C, B))) :- (atom(A), (rename_module(A, C), prolog_load_context(dialect, sicstus4))))).
src(sicstus4, (:(user, goal_expansion(copy_term(A, B), copy_term_nat(A, B))) :- prolog_load_context(dialect, sicstus4))).
src(sicstus4, (nonmember(A, B) :- \+(memberchk(A, B)))).
src(sicstus4, (statistics(total_runtime, A) :- ((!), :(system, statistics(runtime, A))))).
src(sicstus4, (statistics(memory_used, A) :- ((!), :(system, statistics(memory, [A, _]))))).
src(sicstus4, (statistics(memory_free, A) :- ((!), :(system, statistics(memory, [_, A]))))).
src(sicstus4, (statistics(global_stack_used, A) :- ((!), :(system, statistics(global_stack, [A, _]))))).
src(sicstus4, (statistics(global_stack_free, A) :- ((!), :(system, statistics(global_stack, [_, A]))))).
src(sicstus4, (statistics(local_stack_used, A) :- ((!), :(system, statistics(local_stack, [A, _]))))).
src(sicstus4, (statistics(local_stack_free, A) :- ((!), :(system, statistics(local_stack, [_, A]))))).
src(sicstus4, (statistics(trail_used, A) :- ((!), :(system, statistics(trail, [A, _]))))).
src(sicstus4, (statistics(trail_free, A) :- ((!), :(system, statistics(trail, [_, A]))))).
src(sicstus4, (statistics(atoms_used, A) :- ((!), :(system, statistics(atom_space, A))))).
src(sicstus4, (statistics(atoms_nbused, A) :- ((!), :(system, statistics(atoms, A))))).
src(sicstus4, (statistics(atoms_nbfree, A) :- ((!), (A = 0)))).
src(sicstus4, (statistics(ss_global, A) :- ((!), :(system, statistics(stack_shifts, [A, _, _]))))).
src(sicstus4, (statistics(ss_local, A) :- ((!), :(system, statistics(stack_shifts, [_, A, _]))))).
src(sicstus4, (statistics(ss_time, A) :- ((!), :(system, statistics(stack_shifts, [_, _, A]))))).
src(sicstus4, (statistics(gc_count, A) :- ((!), :(system, statistics(garbage_collection, [A, _, _|_]))))).
src(sicstus4, (statistics(gc_freed, A) :- ((!), :(system, statistics(garbage_collection, [_, A, _|_]))))).
src(sicstus4, (statistics(gc_time, A) :- ((!), :(system, statistics(garbage_collection, [_, _, A|_]))))).
src(sicstus4, (statistics(agc_count, A) :- ((!), :(system, statistics(atom_garbage_collection, [A, _, _]))))).
src(sicstus4, (statistics(agc_freed, A) :- ((!), :(system, statistics(atom_garbage_collection, [_, A, _]))))).
src(sicstus4, (statistics(agc_time, A) :- ((!), :(system, statistics(atom_garbage_collection, [_, _, A]))))).
src(sicstus4, (statistics(dcgc_count, A) :- ((!), :(system, statistics(clause_garbage_collection, [A, _, _]))))).
src(sicstus4, (statistics(dcgc_time, A) :- ((!), :(system, statistics(clause_garbage_collection, [_, _, A]))))).
src(sicstus4, :-(use_module(sicstus, [as(((statistics) / 2), sicstus3_statistics)]))).
src(sicstus4, (statistics(A, B) :- sicstus3_statistics(A, B))).
src(sicstus4, :-(arithmetic_function(:(user, ((\) / 2))))).
src(sicstus4, (:(user, \(A, B, C)) :- (C is xor(A, B)))).
src(settings, :-(module(settings, [((setting) / 4), ((setting) / 2), ((set_setting) / 2), ((set_setting_default) / 2), ((restore_setting) / 1), ((load_settings) / 1), ((load_settings) / 2), ((save_settings) / 0), ((save_settings) / 1), ((current_setting) / 1), ((setting_property) / 2), ((list_settings) / 0), ((list_settings) / 1), ((convert_setting_text) / 3)]))).
src(settings, :-(use_module(library(arithmetic), [((arithmetic_function) / 1), ((arithmetic_expression_value) / 2)]))).
src(settings, :-(autoload(library(broadcast), [((broadcast) / 1)]))).
src(settings, :-(use_module(library(debug), [((debug) / 3)]))).
src(settings, :-(autoload(library(error), [((must_be) / 2), ((existence_error) / 2), ((type_error) / 2)]))).
src(settings, :-(autoload(library(option), [((option) / 3)]))).
src(settings, :-(set_prolog_flag(generate_debug_info, false))).
src(settings, :-(dynamic((((st_value) / 3), (((st_default) / 3), (((local_file) / 1), ((st_modified) / 0))))))).
src(settings, :-(multifile(((current_setting) / 6)))).
src(settings, :-(meta_predicate((setting((:), (+), (+), (+)), (setting((:), (?)), (set_setting((:), (+)), (set_setting_default((:), (+)), (current_setting((:)), restore_setting((:)))))))))).
src(settings, :-(predicate_options(((load_settings) / 2), 2, [undefined(oneof([load, error]))]))).
src(settings, (curr_setting(A, B, C, D, E, F) :- (current_setting(A, B, C, G, E, F), ((st_default(A, B, H) -> (D = H)) ; (D = G))))).
src(settings, (setting(A, B, C, D) :- throw(error(context_error(nodirective, setting(A, B, C, D)), _)))).
src(settings, :-(multifile(:(system, ((term_expansion) / 2))))).
src(settings, (:(system, term_expansion(:-(setting(A, B, C, D)), E)) :- (\+(current_prolog_flag(xref, true)), (prolog_load_context(module, F), (strip_module(:(F, A), G, H), (must_be(atom, H), (to_atom(D, I), (eval_default(C, G, B, J), (check_type(B, J), (source_location(K, L), (((current_setting(H, G, M, N, _, O), ((\=@=(M, B) ; \=@=(N, C)), (O \= :(K, _)))) -> (format(string(P), 'Already defined at: ~w', [O]), throw(error(permission_error(redefine, setting, :(G, H)), context(P, _))))) ; (E = :(settings, current_setting(H, G, B, C, I, :(K, L))))))))))))))).
src(settings, (to_atom(A, A) :- (atom(A), (!)))).
src(settings, (to_atom(A, B) :- format(atom(B), '~s', A))).
src(settings, (setting(:(A, B), C) :- (((nonvar(B), nonvar(A)) -> ((st_value(B, A, D) -> (C = D)) ; ((curr_setting(B, A, E, F, _, _) -> eval_default(F, A, E, C)) ; existence_error(setting, :(A, B))))) ; (current_setting(B, A, _, _, _, _), setting(:(A, B), C))))).
src(settings, :-(dynamic(((setting_cache) / 3)))).
src(settings, :-(volatile(((setting_cache) / 3)))).
src(settings, ((clear_setting_cache) :- retractall(setting_cache(_, _, _)))).
src(settings, :-(multifile(((eval_default) / 3)))).
src(settings, (eval_default(A, _, _, B) :- (var(A), ((!), (B = A))))).
src(settings, (eval_default(A, _, B, C) :- (eval_default(A, B, D), ((!), (C = D))))).
src(settings, (eval_default(A, _, _, B) :- (atomic(A), ((!), (B = A))))).
src(settings, (eval_default(A, _, B, C) :- (setting_cache(A, B, D), ((!), (C = D))))).
src(settings, (eval_default(env(A), _, B, C) :- ((!), ((getenv(A, D) -> (convert_setting_text(B, D, E), (assert(setting_cache(env(A), B, E)), (C = E)))) ; existence_error(environment_variable, A))))).
src(settings, (eval_default(env(A, B), _, C, D) :- ((!), (((getenv(A, E) -> convert_setting_text(C, E, F)) ; (F = B)), (assert(setting_cache(env(A), C, F)), (D = F)))))).
src(settings, (eval_default(setting(A), B, C, D) :- ((!), (strip_module(:(B, A), E, F), (setting(:(E, F), D), must_be(C, D)))))).
src(settings, (eval_default(A, _, B, C) :- (numeric_type(B, D), ((!), (arithmetic_expression_value(A, E), ((((D == (float)) -> (F is float(E))) ; (((D = (integer)) -> (F is round(E))) ; (F = E))), (assert(setting_cache(A, B, F)), (C = F)))))))).
src(settings, (eval_default((A + B), C, atom, D) :- ((!), (phrase(expr_to_list((A + B), C), E), (atomic_list_concat(E, F), (assert(setting_cache((A + B), atom, F)), (D = F))))))).
src(settings, (eval_default(A, B, list(C), D) :- ((!), (eval_list_default(A, B, C, E), (assert(setting_cache(A, list(C), E)), (D = E)))))).
src(settings, eval_default(A, _, _, A)).
src(settings, eval_list_default([], _, _, [])).
src(settings, (eval_list_default([A|B], C, D, [E|F]) :- (eval_default(A, C, D, E), eval_list_default(B, C, D, F)))).
src(settings, (expr_to_list((A + B), C) --> ((!), (expr_to_list(A, C), expr_to_list(B, C))))).
src(settings, (expr_to_list(env(A), _) --> ((!), (({getenv(A, B)} -> [B]) ; {existence_error(environment_variable, A)})))).
src(settings, (expr_to_list(env(A, B), _) --> ((!), (({getenv(A, C)} -> [C]) ; [B])))).
src(settings, (expr_to_list(setting(A), B) --> ((!), ({(strip_module(:(B, A), C, D), setting(:(C, D), E))}, [E])))).
src(settings, (expr_to_list(A, _) --> [A])).
src(settings, :-(arithmetic_function(((env) / 1)))).
src(settings, :-(arithmetic_function(((env) / 2)))).
src(settings, (env(A, B) :- ((getenv(A, C) -> convert_setting_text(number, C, B)) ; existence_error(environment_variable, A)))).
src(settings, (env(A, B, C) :- ((getenv(A, D) -> convert_setting_text(number, D, C)) ; (C = B)))).
src(settings, numeric_type(integer, integer)).
src(settings, numeric_type(nonneg, integer)).
src(settings, numeric_type(float, float)).
src(settings, (numeric_type(between(A, _), B) :- ((integer(A) -> (B = (integer))) ; (B = (float))))).
src(settings, (set_setting(A, B) :- (strip_module(A, C, D), (must_be(atom, D), (((curr_setting(D, C, E, F, _, _), eval_default(F, C, E, G)) -> (setting(:(C, D), H), ((((B == G) -> retract_setting(:(C, D))) ; ((st_value(D, C, B) -> (true)) ; (check_type(E, B) -> (retract_setting(:(C, D)), assert_setting(:(C, D), B))))), (((H == B) -> (true)) ; (broadcast(settings(changed(:(C, D), H, B))), (clear_setting_cache)))))) ; existence_error(setting, D)))))).
src(settings, (retract_setting(:(A, B)) :- ((set_settings_modified), retractall(st_value(B, A, _))))).
src(settings, (assert_setting(:(A, B), C) :- ((set_settings_modified), assert(st_value(B, A, C))))).
src(settings, ((set_settings_modified) :- ((st_modified), (!)))).
src(settings, ((set_settings_modified) :- assertz(st_modified))).
src(settings, (restore_setting(A) :- (strip_module(A, B, C), (must_be(atom, C), ((st_value(C, B, D) -> (retract_setting(:(B, C)), (setting(:(B, C), E), (((D \== E) -> broadcast(settings(changed(:(B, C), D, E)))) ; (true))))) ; (true)))))).
src(settings, (set_setting_default(A, B) :- (strip_module(A, C, D), (must_be(atom, D), ((current_setting(D, C, E, F, _, _) -> (retractall(:(settings, st_default(D, C, _))), (retract_setting(:(C, D)), ((((B == F) -> (true)) ; assert(:(settings, st_default(D, C, B)))), (eval_default(B, C, E, G), set_setting(:(C, D), G)))))) ; existence_error(setting, :(C, D))))))).
src(settings, (check_type(A, B) :- must_be(A, B))).
src(settings, (load_settings(A) :- load_settings(A, []))).
src(settings, (load_settings(A, B) :- (absolute_file_name(A, C, [access(read), file_errors(fail)]), ((!), (assert(local_file(C)), (open(C, read, D, [encoding(utf8)]), (read_setting(D, E), (call_cleanup(load_settings(E, D, B), close(D)), (clear_setting_cache))))))))).
src(settings, (load_settings(A, _) :- (absolute_file_name(A, B, [access(write), file_errors(fail)]), ((!), assert(local_file(B)))))).
src(settings, load_settings(_, _)).
src(settings, (load_settings(end_of_file, _, _) :- (!))).
src(settings, (load_settings(A, B, C) :- (catch(store_setting(A, C), D, print_message(warning, D)), (read_setting(B, E), load_settings(E, B, C))))).
src(settings, (read_setting(A, B) :- read_term(A, B, [syntax_errors(dec10)]))).
src(settings, (store_setting(setting(:(A, B), C), _) :- (curr_setting(B, A, D, E, _, _), ((!), (eval_default(E, A, D, F), (((C == F) -> (true)) ; (check_type(D, C) -> (retractall(st_value(B, A, _)), (assert(st_value(B, A, C)), broadcast(settings(changed(:(A, B), F, C)))))))))))).
src(settings, (store_setting(setting(:(A, B), C), D) :- ((!), ((option(undefined(load), D, load) -> (retractall(st_value(B, A, _)), assert(st_value(B, A, C)))) ; existence_error(setting, :(A, B)))))).
src(settings, (store_setting(A, _) :- type_error(setting, A))).
src(settings, ((save_settings) :- ((st_modified), ((!), ((local_file(A) -> save_settings(A)) ; throw(error(context_error(settings, no_default_file), _))))))).
src(settings, save_settings).
src(settings, (save_settings(A) :- (absolute_file_name(A, B, [access(write)]), setup_call_cleanup(open(B, write, C, [encoding(utf8), bom(true)]), (write_setting_header(C), forall(current_setting(D, E, _, _, _, _), save_setting(C, :(E, D)))), close(C))))).
src(settings, (write_setting_header(A) :- (get_time(B), (format_time(string(C), '%+', B), (format(A, '/*  Saved settings~n', []), (format(A, '    Date: ~w~n', [C]), format(A, '*/~n~n', []))))))).
src(settings, (save_setting(A, :(B, C)) :- (curr_setting(C, B, D, E, F, _), (((st_value(C, B, G), \+((eval_default(E, B, D, H), (debug(setting, '~w <-> ~w~n', [H, G]), =@=(H, G))))) -> (format(A, '~n%\t~w~n', [F]), format(A, 'setting(~q:~q, ~q).~n', [B, C, G]))) ; (true))))).
src(settings, (current_setting(A) :- (ground(A), ((!), (strip_module(A, B, C), current_setting(C, B, _, _, _, _)))))).
src(settings, (current_setting(:(A, B)) :- current_setting(B, A, _, _, _, _))).
src(settings, (setting_property(A, B) :- (ground(A), ((!), ((A = :(C, D)), (curr_setting(D, C, E, F, G, H), ((!), setting_property(B, C, E, F, G, H)))))))).
src(settings, (setting_property(A, B) :- ((A = :(C, D)), (curr_setting(D, C, E, F, G, H), setting_property(B, C, E, F, G, H))))).
src(settings, setting_property(type(A), _, A, _, _, _)).
src(settings, (setting_property(default(A), B, C, D, _, _) :- eval_default(D, B, C, A))).
src(settings, setting_property(comment(A), _, _, _, A, _)).
src(settings, setting_property(source(A), _, _, _, _, A)).
src(settings, ((list_settings) :- list_settings(_))).
src(settings, (list_settings(A) :- (spec_term(A, B), ((C = 25), ((D = 40), (format('~`=t~72|~n'), (format('~w~t~*| ~w~w~t~*| ~w~n', ['Name', C, 'Value (*=modified)', '', D, 'Comment']), (format('~`=t~72|~n'), forall(current_setting(B), list_setting(B, C, D)))))))))).
src(settings, (spec_term(:(A, B), :(A, B)) :- (!))).
src(settings, spec_term(A, :(A, _))).
src(settings, (list_setting(:(A, B), C, D) :- (curr_setting(B, A, E, F, G, _), (eval_default(F, A, E, H), (setting(:(A, B), I), ((((I \== H) -> (J = (*))) ; (J = (''))), format('~w~t~*| ~q~w~t~*| ~w~n', [:(A, B), C, I, J, D, G]))))))).
src(settings, :-(multifile(((convert_text) / 3)))).
src(settings, (convert_setting_text(A, B, C) :- (convert_text(A, B, C), (!)))).
src(settings, (convert_setting_text(atom, A, A) :- ((!), must_be(atom, A)))).
src(settings, (convert_setting_text(boolean, A, A) :- ((!), must_be(boolean, A)))).
src(settings, (convert_setting_text(integer, A, B) :- ((!), (term_to_atom(C, A), (B is round(C)))))).
src(settings, (convert_setting_text(float, A, B) :- ((!), (term_to_atom(C, A), (B is float(C)))))).
src(settings, (convert_setting_text(between(A, B), C, D) :- ((!), (((integer(A) -> convert_setting_text(integer, C, D)) ; convert_setting_text(float, C, D)), must_be(between(A, B), D))))).
src(settings, (convert_setting_text(A, B, C) :- (term_to_atom(C, B), must_be(A, C)))).
src(settings, :-(multifile(:(sandbox, ((safe_meta) / 2))))).
src(settings, (:(sandbox, safe_meta(:(settings, setting(A, _)), [])) :- \+((nonvar(A), (A = :(_, _)))))).
src(settings, :-(multifile(:(prolog, ((error_message) // 1))))).
src(settings, (:(prolog, error_message(context_error(settings, no_default_file))) --> ['save_settings/0: no default file'])).

% Built-in predicates used by the sources

builtin('[|]', 2).
builtin(meta_predicate, 1).
builtin(',', 2).
builtin(set_prolog_flag, 2).
builtin(false, 0).
builtin(;, 2).
builtin(->, 2).
builtin(var, 1).
builtin('$member', 4).
builtin(=, 2).
builtin(fail, 0).
builtin(!, 0).
builtin(\+, 1).
builtin(\=, 2).
builtin(integer, 1).
builtin('$seek_list', 4).
builtin(is, 2).
builtin(>=, 2).
builtin(succ, 2).
builtin('$skip_list', 3).
builtin(==, 2).
builtin(length, 2).
builtin(is_list, 1).
builtin(@=<, 2).
builtin(@>=, 2).
builtin(call, 3).
builtin(=<, 2).
builtin(sort, 2).
builtin(sort, 4).
builtin(memberchk, 2).
builtin(true, 0).
builtin(call, 2).
builtin(call, 4).
builtin(call, 5).
builtin(call, 6).
builtin(call, 7).
builtin(multifile, 1).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(:, 2).
builtin(term_expansion, 2).
builtin('$set_predicate_attribute', 3).
builtin(call, 1).
builtin(arg, 3).
builtin(nb_setarg, 3).
builtin(nonvar, 1).
builtin(>, 2).
builtin(number, 1).
builtin(<, 2).
builtin(compound, 1).
builtin(=.., 2).
builtin(callable, 1).
builtin(functor, 3).
builtin(term_variables, 2).
builtin('$unbind_template', 1).
builtin(not, 1).
builtin(\==, 2).
builtin(@<, 2).
builtin(compare, 3).
builtin(ground, 1).
builtin(current_predicate, 1).
builtin('$btree_avl_get', 3).
builtin(keysort, 2).
builtin('$btree_avl_put', 4).
builtin(compound_name_arity, 3).
builtin(use_module, 1).
builtin(@>, 2).
builtin(=:=, 2).
builtin(is_dict, 1).
builtin(get_dict, 3).
builtin(del_dict, 4).
builtin(put_dict, 3).
builtin(dict_pairs, 3).
builtin(strip_module, 3).
builtin(dict_create, 3).
builtin(use_module, 2).
builtin(throw, 1).
builtin('$clausable', 1).
builtin(public, 1).
builtin(is_address, 1).
builtin(atom, 1).
builtin(atomic, 1).
builtin(between, 3).
builtin('$is_char', 1).
builtin('$is_char_code', 1).
builtin('$is_char_list', 2).
builtin('$is_code_list', 2).
builtin(float, 1).
builtin(cyclic_term, 1).
builtin(acyclic_term, 1).
builtin(rational, 1).
builtin(string, 1).
builtin(is_stream, 1).
builtin(clause, 2).
builtin(create_prolog_flag, 3).
builtin(dynamic, 1).
builtin(with_mutex, 2).
builtin(*->, 2).
builtin(retract, 1).
builtin(assert, 1).
builtin(=@=, 2).
builtin(sub_atom_icasechk, 3).
builtin(numbervars, 4).
builtin(current_prolog_flag, 2).
builtin(nb_current, 2).
builtin(setup_call_cleanup, 3).
builtin(nb_setval, 2).
builtin(nb_delete, 1).
builtin(with_output_to, 2).
builtin(open, 4).
builtin(catch, 3).
builtin(trace, 0).
builtin(string_codes, 2).
builtin(code_type, 2).
builtin(format, 3).
builtin(number_codes, 2).
builtin(write, 1).
builtin(atom_codes, 2).
builtin(volatile, 1).
builtin(context_module, 1).
builtin(assertz, 1).
builtin(compile_predicates, 1).
builtin(initialization, 2).
builtin(get_code, 2).
builtin(read_string, 5).
builtin(read_term, 3).
builtin(absolute_file_name, 3).
builtin(close, 1).
builtin(read_string, 3).
builtin(thread_local, 1).
builtin(get_time, 1).
builtin(retractall, 1).
builtin(exists_file, 1).
builtin(time_file, 2).
builtin(sub_atom, 5).
builtin(asserta, 2).
builtin(push_prolog_flag, 2).
builtin(pop_prolog_flag, 1).
builtin('$set_source_module', 1).
builtin(stream_property, 2).
builtin('$current_source_module', 1).
builtin(op, 3).
builtin(repeat, 0).
builtin(erase, 1).
builtin(asserta, 1).
builtin(consult, 1).
builtin(reexport, 2).
builtin(reexport, 1).
builtin(ensure_loaded, 1).
builtin(load_files, 2).
builtin(export, 1).
builtin(import, 1).
builtin(set_stream, 2).
builtin(format_predicate, 2).
builtin(ignore, 1).
builtin(notrace, 1).
builtin('$notrace', 1).
builtin(once, 1).
builtin(clause, 3).
builtin(catch_with_backtrace, 3).
builtin(thread_create, 3).
builtin(thread_signal, 2).
builtin(thread_idle, 2).
builtin(call_cleanup, 2).
builtin(setup_call_catcher_cleanup, 4).
builtin(at_halt, 1).
builtin('$add_directive_wic', 1).
builtin(reset, 3).
builtin(prolog_listen, 2).
builtin(prolog_listen, 3).
builtin(with_tty_raw, 1).
builtin(abort, 0).
builtin(break, 0).
builtin('$foreign_registered', 2).
builtin(compound_name_arguments, 3).
builtin(assert, 2).
builtin(assertz, 2).
builtin(unify_with_occurs_check, 2).
builtin('$pi_head', 2).
builtin('$get_predicate_attribute', 3).
builtin(file_name_extension, 3).
builtin(file_directory_name, 2).
builtin(atom_concat, 3).
builtin(file_base_name, 2).
builtin('$push_input_context', 1).
builtin(open, 3).
builtin('$pop_input_context', 0).
builtin(peek_char, 2).
builtin(skip, 2).
builtin(close, 2).
builtin(@, 2).
builtin(is_absolute_file_name, 1).
builtin(atomic_list_concat, 2).
builtin(undefined, 0).
builtin(statistics, 2).
builtin(copy_term, 2).
builtin('$init_goal', 3).
builtin(subsumes_term, 2).
builtin(blob, 2).
builtin('$closure_predicate', 2).
builtin(nth_clause, 3).
builtin(nl, 0).
builtin(open_null_stream, 1).
builtin(copy_stream_data, 3).
builtin(module_transparent, 1).
builtin($, 0).
builtin('$foreign_predicate_source', 2).
builtin(format, 2).
builtin('$local_definitions', 2).
builtin(thread_self, 1).
builtin(thread_property, 2).
builtin(writeln, 1).
builtin(current_output, 1).
builtin(term_singletons, 2).
builtin(char_code, 2).
builtin('$raw_read', 2).
builtin(set_stream_position, 2).
builtin(at_end_of_stream, 1).
builtin(peek_string, 3).
builtin(string_chars, 2).
builtin(char_type, 2).
builtin(line_count, 2).
builtin(=\=, 2).
builtin(term_attvars, 2).
builtin(copy_term_nat, 2).
builtin('$put_token', 2).
builtin(write, 2).
builtin(line_position, 2).
builtin(nl, 1).
builtin(current_op, 3).
builtin(write_size, 4).
builtin(write_term, 3).
builtin(tab, 2).
builtin(put, 2).
builtin(tty_size, 2).
builtin(read_clause, 3).
builtin(read, 2).
builtin(seek, 4).
builtin('$set_source_module', 2).
builtin('$save_lex_state', 2).
builtin('$restore_lex_state', 1).
builtin('$time_source_file', 3).
builtin(atom_length, 2).
builtin(atomic_list_concat, 3).
builtin(directory_files, 2).
builtin(exists_directory, 1).
builtin(det, 1).
builtin(plus, 3).
builtin(collation_key, 2).
builtin(msort, 2).
builtin(call, 8).
builtin(variant_sha1, 2).
builtin(compile_aux_clauses, 1).
builtin(downcase_atom, 2).
builtin(name, 2).
builtin(number_string, 2).
builtin(upcase_atom, 2).
builtin(protocol, 1).
builtin(date_time_stamp, 2).
builtin(format_time, 3).
builtin(atom_number, 2).
builtin(halt, 1).
builtin(sub_string, 5).
builtin(atom_string, 2).
builtin(split_string, 4).
builtin(string_concat, 3).
builtin(atom_chars, 2).
builtin(prolog_to_os_filename, 2).
builtin(access_file, 2).
builtin(string_length, 2).
builtin(atomics_to_string, 3).
builtin(term_string, 2).
builtin(term_to_atom, 2).
builtin(prolog_current_frame, 1).
builtin(prolog_frame_attribute, 3).
builtin('$clause_term_position', 3).
builtin(prolog_current_choice, 1).
builtin(prolog_choice_attribute, 3).
builtin(notrace, 0).
builtin('$hide', 1).
builtin(source_location, 2).
builtin(\=@=, 2).
builtin(getenv, 2).
