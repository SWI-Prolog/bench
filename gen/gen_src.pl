% swipl gen_src.pl -- Out Lib ...   emit src(File, Clause) facts + builtin/2
:- initialization(main, main).
:- dynamic called/2.
iso_op(1200,xfx,(:-)). iso_op(1200,xfx,(-->)). iso_op(1200,fx,(:-)). iso_op(1200,fx,(?-)).
iso_op(1100,xfy,(;)). iso_op(1050,xfy,(->)). iso_op(1000,xfy,(',')). iso_op(900,fy,(\+)).
iso_op(700,xfx,X) :- member(X, [=,\=,==,\==,@<,@>,@=<,@>=,=..,is,=:=,=\=,<,>,=<,>=]).
iso_op(500,yfx,X) :- member(X, [+,-,/\,\/]).
iso_op(400,yfx,X) :- member(X, [*,/,//,rem,mod,<<,>>]).
iso_op(200,xfx,(**)). iso_op(200,xfy,(^)). iso_op(200,fy,(-)). iso_op(200,fy,(\)).
:- initialization(iso_ops).
iso_ops :-
    forall(( current_op(P, T, N), \+ iso_op(P, T, N) ),
           ( op_kind(T, K), \+ ( iso_op(_, T2, N), op_kind(T2, K) ) -> op(0, T, isoops:N) ; true )).
op_kind(T, prefix) :- memberchk(T, [fx,fy]).
op_kind(T, infix) :- memberchk(T, [xfx,xfy,yfx]).
op_kind(T, postfix) :- memberchk(T, [xf,yf]).
main :-
    current_prolog_flag(argv, [Out|Libs]),
    setup_call_cleanup(open(Out, write, S),
                       ( format(S, "~n% Source clauses of SWI-Prolog libraries: ~w~n~n", [Libs]),
                         maplist(emit(S), Libs),
                         emit_builtins(S) ),
                       close(S)).
emit(S, Lib) :-
    term_to_atom(LT, Lib), Spec = library(LT),
    use_module(Spec),
    absolute_file_name(Spec, File, [file_type(prolog), access(read)]),
    file_base_name(Lib, Id0), Id = Id0,
    setup_call_cleanup(open(File, read, In),
                       read_all(In, user, Id, S), close(In)).
read_all(In, M0, Id, S) :-
    catch(read_term(In, T, [module(M0), double_quotes(codes), back_quotes(codes)]), E,
          (print_message(warning, E), T = skip)),
    (   T == end_of_file -> true
    ;   ( T = (:- module(M, _)) -> true ; M = M0 ),
        (   T \== skip, \+ bad(T)
        ->  \+ \+ ( numbervars(T, 0, _, [singletons(true)]),
                    format(S, "src(~q, ", [Id]),
                    pw(S, T),
                    format(S, ").~n", []) ),
            collect(T)
        ;   true
        ),
        read_all(In, M, Id, S)
    ).
bad(T) :- sub_term(X, T), ( string(X) ; is_dict(X) ; blob(X, B), B \== text, B \== reserved_symbol ; float(X), \+ X =:= X ), !.
collect(T) :- forall(( sub_term(G, T), callable(G), functor(G, N, A), \+ called(N, A) ), assertz(called(N, A))).
emit_builtins(S) :-
    set_prolog_flag(autoload, false),
    format(S, "~n% Built-in predicates used by the sources~n~n", []),
    forall(( called(N, A), functor(H, N, A), predicate_property(system:H, built_in),
             \+ predicate_property(system:H, imported_from(_)) ),
           format(S, "builtin(~q, ~d).~n", [N, A])).

%   pw(+Stream, +Term): portable writer.  Operator terms only for ISO
%   infix operators, always in parentheses; atoms that are operators
%   in parentheses.
pw(S, T) :- T = '$VAR'(N), ( integer(N) ; N == '_' ), !, write_term(S, T, [numbervars(true)]).
pw(S, T) :- number(T), !, ( T < 0 -> format(S, "(~q)", [T]) ; format(S, "~q", [T]) ).
pw(S, T) :- T == [], !, write(S, '[]').
pw(S, T) :- atom(T), !, ( op_atom(T) -> format(S, "(~q)", [T]) ; format(S, "~q", [T]) ).
pw(S, [H|T]) :- !, write(S, '['), pw(S, H), pw_tail(S, T).
pw(S, {}(X)) :- !, write(S, '{'), pw(S, X), write(S, '}').
pw(S, T) :- compound_name_arguments(T, N, [A,B]), iso_op(_, Type, N), memberchk(Type, [xfx,xfy,yfx]), !,
    write(S, '('), pw_opnd(S, A), ( N == (',') -> write(S, ', ') ; format(S, " ~q ", [N]) ), pw_opnd(S, B), write(S, ')').
pw_opnd(S, A) :- atom(A), A \== [], !, format(S, "(~q)", [A]).
pw_opnd(S, A) :- pw(S, A).
pw(S, T) :- compound_name_arguments(T, N, [A|As]), format(S, "~q(", [N]), pw(S, A), pw_args(S, As), write(S, ')').
pw_args(_, []).
pw_args(S, [A|As]) :- write(S, ', '), pw(S, A), pw_args(S, As).
pw_tail(S, T) :- T == [], !, write(S, ']').
pw_tail(S, T) :- nonvar(T), T = [H|R], \+ T = '$VAR'(_), !, write(S, ', '), pw(S, H), pw_tail(S, R).
pw_tail(S, T) :- write(S, '|'), pw(S, T), write(S, ']').
op_atom(A) :- current_op(_, _, A), !.
op_atom(A) :- memberchk(A, [(dynamic),(discontiguous),(initialization),(multifile),(public),(table),(mode),(block),(meta_predicate),(module_transparent),(thread_local),(':'),('|'),(is),(rem),(mod),(xor),(rdiv),(div),(as)]).
