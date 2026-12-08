/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2023, SWI-Prolog Solutions b.v.
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

:- module(modularize,
          [ modularize_file/3,
            modularize_files/2 % +Files, +Options
          ]).
:- use_module(library(apply)).
:- use_module(library(filesex)).
:- use_module(library(listing)).
:- use_module(library(lists)).
:- use_module(library(main)).
:- use_module(library(option)).
:- use_module(library(prolog_code)).
:- use_module(library(terms)).

/** <module> Modularize benchmarks

This script allows to prefix all predicates in   a  file, so they can be
loaded together without conflicts.
*/

:- initialization(main, main).

main(Argv) :-
    argv_options(Argv, Files, Options),
    modularize_files(Files, [argv(Argv)|Options]).

opt_type(prefix,      prefix,      atom).
opt_type(file_prefix, file_prefix, atom).
opt_type(dir,         dir,         atom).
opt_type(has_program, has_program, boolean).
opt_type(multifile,   multifile,   boolean).
opt_type(include_all, include_all, file).

opt_help(prefix,      "Prefix to use rather than `<file>:`").
opt_help(file_prefix, "Rename all files by adding a prefix").
opt_help(dir,         "Directory for results").
opt_help(has_program, "Add has_program/1 multifile clause").
opt_help(multifile,   "Declare has_program/1 multifile in each file").
opt_help(include_all, "Generate file to include add").

%!  modularize_files(+Files, +Options) is det.

modularize_files(Files, Options) :-
    maplist(modularize(Options), Files),
    add_include_all(Files, Options).

modularize(Options, File) :-
    (   option(prefix(Prefix), Options)
    ->  true
    ;   file_program(File, Program),
        atom_concat(Program, :, Prefix)
    ),
    (   option(dir(Dir), Options)
    ->  ensure_directory(Dir),
        file_base_name(File, Base),
        prefix_file_name(Base, OutBase, Options),
        directory_file_path(Dir, OutBase, OutFile),
        setup_call_cleanup(
            open(OutFile, write, Out),
            with_output_to(Out,
                           ( add_header(File, Options),
                             modularize_file(File, Prefix, Options))),
            close(Out))
    ;   modularize_file(File, Prefix, Options)
    ).

file_program(File, Program) :-
    file_name_extension(Plain, _, File),
    file_base_name(Plain, Program).

prefix_file_name(Name, PrefixedName, Options) :-
    option(file_prefix(Prefix), Options, ''),
    atom_concat(Prefix, Name, PrefixedName).

add_header(File, Options) :-
    option(argv(Argv), Options, []),
    get_time(Now),
    format_time(string(Date), '%+', Now),
    format('% Created from "../~w" at ~w using~n', [File, Date]),
    format('%~n'),
    atomics_to_string(Argv, " ", ArgvS),
    format('%    swipl modularize.pl ~s~n', [ArgvS]),
    format('%~n'),
    format('% Copyright from the original file applies.~n'),
    format('% Do not edit.~n~n').

modularize_file(File, Prefix, Options) :-
    read_source_file(File, Terms, Options),
    convlist(pred, Terms, Preds0),
    sort(Preds0, Preds),
    maplist(prefix(Prefix, Preds), Terms, TermsOut),
    (   option(has_program(true), Options, true),
        memberchk(top/0, Preds)
    ->  format('% Make the fact that we have this program public.~n~n'),
        file_program(File, Program),
        (   option(multifile(true), Options)
        ->  my_portray_clause((:- multifile(has_program/1)))
        ;   true
        ),
        my_portray_clause(has_program(Program)),
        nl
    ;   true
    ),
    maplist(my_portray_clause, TermsOut).

my_portray_clause((:- dynamic(Terms))) =>
    format(':- dynamic((~q)).~n', [Terms]).
my_portray_clause((:- discontiguous(Terms))) =>
    format(':- discontiguous((~q)).~n', [Terms]).
my_portray_clause((:- multifile(Terms))) =>
    format(':- multifile((~q)).~n', [Terms]).
my_portray_clause(Term), directive(Term) =>
    portray_clause(current_output, Term, [module(iso_ops)]).
my_portray_clause(Term) =>
    \+ \+ ( numbervars(Term, 0, _, [singletons(true)]),
            pw(Term),
            format('.~n')
          ).

directive((:-_)) => true.
directive(_) => false.

%!  pw(+Term)
%
%   Portable writer for clauses: only ISO infix operators are written
%   as operators and these are always embraced, atom operands of
%   operators are embraced and other terms are written canonically.
%   The result can be read by any Prolog system, whatever operators
%   it defines, and does not depend on how a system resolves a chain
%   of operators of the same priority: XSB reads `X>>8 mod 7` as
%   `X>>(8 mod 7)`.

pw(T), T = '$VAR'(N), ( integer(N) ; N == '_' ) =>
    write_term(T, [numbervars(true)]).
pw(T), number(T) =>
    (   T < 0
    ->  format('(~q)', [T])
    ;   format('~q', [T])
    ).
pw(T), T == [] =>
    write('[]').
pw(T), atom(T) =>
    (   current_op(_, _, T)
    ->  format('(~q)', [T])
    ;   format('~q', [T])
    ).
pw(T), string(T) =>
    format('~q', [T]).
pw([H|T]) =>
    write('['), pw(H), pw_tail(T).
pw({}(X)) =>
    write('{'), pw(X), write('}').
pw(T), compound_name_arguments(T, N, [A,B]), iso_infix_op(N) =>
    write('('), pw_opnd(A),
    (   N == (',')
    ->  write(', ')
    ;   format(' ~q ', [N])
    ),
    pw_opnd(B), write(')').
pw(T), compound(T) =>
    compound_name_arguments(T, N, [A|As]),
    format('~q(', [N]), pw(A), pw_args(As), write(')').

iso_infix_op(N) :-
    iso_op(_, Type, N),
    op_kind(Type, infix),
    !.

pw_opnd(A), atom(A), A \== [] =>
    format('(~q)', [A]).
pw_opnd(A) =>
    pw(A).

pw_args([]) => true.
pw_args([A|As]) =>
    write(', '), pw(A), pw_args(As).

pw_tail(T), T == [] =>
    write(']').
pw_tail(T), nonvar(T), T = [H|R] =>
    write(', '), pw(H), pw_tail(R).
pw_tail(T) =>
    write('|'), pw(T), write(']').

%   Module iso_ops only has the ISO operators.  Writing in this module
%   writes terms using other operators in canonical form, such that
%   systems that do not define these operators can read them.

iso_op(1200, xfx, (:-)).
iso_op(1200, xfx, (-->)).
iso_op(1200, fx,  (:-)).
iso_op(1200, fx,  (?-)).
iso_op(1100, xfy, (;)).
iso_op(1050, xfy, (->)).
iso_op(1000, xfy, (',')).
iso_op(900,  fy,  (\+)).
iso_op(700,  xfx, Op) :-
    memberchk(Op, [=,\=,==,\==,@<,@>,@=<,@>=,=..,is,=:=,=\=,<,>,=<,>=]).
iso_op(500,  yfx, Op) :-
    memberchk(Op, [+,-,/\,\/]).
iso_op(400,  yfx, Op) :-
    memberchk(Op, [*,/,//,rem,mod,<<,>>]).
iso_op(200,  xfx, (**)).
iso_op(200,  xfy, (^)).
iso_op(200,  fy,  (-)).
iso_op(200,  fy,  (\)).
iso_op(200,  xfy, (:)).                 % not ISO, but all systems have it
iso_op(1150, fx,  (dynamic)).           % idem
iso_op(1150, fx,  (discontiguous)).
iso_op(1150, fx,  (multifile)).

iso_ops :-
    forall(( current_op(P, T, N),
             \+ iso_op(P, T, N),
             op_kind(T, K),
             \+ ( iso_op(_, T2, N), op_kind(T2, K) )
           ),
           op(0, T, iso_ops:N)).

op_kind(T, prefix)  :- memberchk(T, [fx,fy]).
op_kind(T, infix)   :- memberchk(T, [xfx,xfy,yfx]).
op_kind(T, postfix) :- memberchk(T, [xf,yf]).

:- initialization(iso_ops).

read_source_file(File, Terms, Options) :-
    style_check(-singleton),
    setup_call_cleanup(
        (   push_operators([]),
            prolog_open_source(File, In)
        ),
        read_source(In, Terms, Options),
        (   prolog_close_source(In),
            pop_operators
        )).

read_source(In, Terms, Options) :-
    prolog_read_source_term(In, Term, Expanded, []),
    (   Term == end_of_file
    ->  Terms = []
    ;   hide_term(Term)
    ->  read_source(In, Terms, Options)
    ;   noexpand(Term)
    ->  Terms = [Term|Tail],
        read_source(In, Tail, Options)
    ;   (   is_list(Expanded)
        ->  exclude(hide_term, Expanded, Expanded1),
            append(Expanded1, Tail, Terms)
        ;   Terms = [Expanded|Tail]
        ),
        read_source(In, Tail, Options)
    ).

noexpand((:- table(_))).

hide_term((:-op(_,_,_))) => true.
hide_term((:- non_terminal(_))) => true.
hide_term((:- mode(_))) => true.        % SWI-Prolog indexing hint only
hide_term(_) => fail.

pred((Head :- _), PI) =>
    pi_head(PI, Head).
pred((Head,_Guard => PI), _) =>
    pi_head(PI, Head).
pred((Head => _), PI) =>
    pi_head(PI, Head).
pred((:- _), _) =>
     fail.
pred(Head, PI) =>
    pi_head(PI, Head).

prefix(Prefix, Preds, TermIn, TermOut) :-
    foldsubterms(t_prefix(Prefix, Preds), TermIn, TermOut, _, _).

                                        % rewrite compounds
t_prefix(Prefix, Preds, TermIn, TermOut, _, _) :-
    callable(TermIn),
    TermIn \= _:_,                     % pi_head/2 needs a bound module
    pi_head(PI, TermIn),
    memberchk(PI, Preds),
    !,
    TermIn =.. [Name|Args0],
    prefix(Prefix, Preds, Args0, Args),
    atom_concat(Prefix, Name, PName),
    TermOut =.. [PName|Args].
                                        % rewrite predicate indicators
t_prefix(Prefix, Preds, PI, PIOut, _, _) :-
    PI = Name/Arity,
    ground(PI),
    memberchk(PI, Preds),
    atom_concat(Prefix, Name, PName),
    PIOut = PName/Arity.

add_include_all(Files, Options) :-
    option(include_all(InclFile), Options),
    option(dir(Dir), Options),
    !,
    directory_file_path(Dir, InclFile, File),
    setup_call_cleanup(
        open(File, write, Out),
        add_includes(Options, Out, Files),
        close(Out)).
add_include_all(_, _).

add_includes(Options, Out, Files) :-
    (   option(has_program(true), Options, true),
        option(multifile(false), Options, false)
    ->  format(Out, ':- discontiguous(has_program/1).~n~n', [])
    ;   true
    ),
    maplist(add_include(Out), Files).

add_include(Out, File) :-
    file_base_name(File, Base),
    portray_clause(Out, (:- include(Base))).
