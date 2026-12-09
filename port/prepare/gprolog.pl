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

:- module(gprolog,
          [ prepare/1
          ]).
:- use_module('../tools/modularize').
:- use_module(library(main)).
:- use_module(library(strings)).
:- use_module(library(apply)).
:- use_module(library(debug)).
:- use_module(library(filesex)).
:- use_module(library(option)).
:- use_module(library(process)).

:- initialization(main, main).

main(Argv) :-
    argv_options(Argv, _Pos, Options),
    prepare(Options).

prepare(Options) :-
    verbose(Options),
    option(dir(Dir), Options, 'port/programs/gprolog'),
    expand_file_name('programs/*.pl', Files),
    (   exists_directory(Dir)
    ->  delete_directory_contents(Dir)
    ;   true
    ),
    modularize_files(Files,
                     [ dir(Dir)
                     ]),
    generate_include_all(Dir).

opt_type(dir,     dir,     directory).
opt_type(verbose, verbose, boolean).
opt_type(v,       verbose, boolean).

verbose(Options) :-
    option(verbose(true), Options),
    !,
    debug(port).
verbose(_).

generate_include_all(Dir) :-
    atom_concat(Dir, '/*.pl', Pattern),
    expand_file_name(Pattern, Files),
    include(test_file, Files, OkFiles),
    directory_file_path(Dir, 'include_all.pl', File),
    setup_call_cleanup(
        open(File, write, Out),
        write_include(Out, OkFiles),
        close(Out)).

write_include(Out, OkFiles) :-
    format(Out, '~s',
           {|string||
            :- discontiguous(has_program/1).
            :- discontiguous(run_top/1).
            :- discontiguous(run_verify/1).
           |}),
    maplist(include_file(Out), OkFiles),
    format(Out, '~n', []),
    maplist(run_top_clause(Out), OkFiles),
    maplist(run_verify_clause(Out), OkFiles).

%   GNU Prolog runs a goal called through call/1 from the driver's
%   negation several times slower than a direct call, so we generate
%   run_top/1 to call top/0 of each program directly.

run_top_clause(Out, File) :-
    file_base_name(File, Base),
    file_name_extension(Prog, _, Base),
    atom_concat(Prog, ':top', Top),
    format(Out, '~q.~n', [(run_top(Prog) :- Top)]).

run_verify_clause(Out, File) :-
    file_base_name(File, Base),
    file_name_extension(Prog, _, Base),
    atom_concat(Prog, ':verify', Verify),
    format(Out, '~q.~n', [(run_verify(Prog) :- Verify)]).

include_file(Out, File) :-
    file_base_name(File, RelFile),
    format(Out, ':- include(~q).~n', [RelFile]).

%   test_file(+File) is semidet.
%
%   True when GNU Prolog can load File and both top/0 and verify/0
%   succeed.  We run them in separate processes because GNU Prolog has
%   no garbage collector and does not reclaim the memory used by top/0,
%   so some programs run out of stack if verify/0 runs in the same
%   process.  A goal that fails prints a warning.

test_file(File) :-
    debug(port, "Testing whether GNU-prolog can load ~q ...", [File]),
    file_base_name(File, Base),
    file_name_extension(Prog, _, Base),
    test_goal(File, Prog, top),
    test_goal(File, Prog, verify),
    debug(port, "   --> ok", []).

test_goal(File, Prog, Pred) :-
    format(string(Goal), "'~w:~w'", [Prog, Pred]),
    process_create(path('gprolog'),
                   [ '--quiet', '--consult-file', File,
                     '--entry-goal', Goal, '--entry-goal', halt ],
                   [ stdout(pipe(Out)),
                     stderr(pipe(Err)),
                     stdin(null),
                     process(PID)
                   ]),
    read_string(Out, _, OutString),
    close(Out),
    read_string(Err, _, ErrString),
    close(Err),
    process_wait(PID, Status),
    (   Status == exit(0),
        ErrString == "",
        OutString == ""
    ->  true
    ;   debug(port, "   --> ~w/0 FAILED: ~s", [Pred, OutString]),
        fail
    ).
