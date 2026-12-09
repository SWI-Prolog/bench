/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2026, SWI-Prolog Solutions b.v.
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

:- module(systems, []).
:- use_module(library(strings)). % for {|string||...|}

/** <module> Define the supported Prolog systems

This module defines the supported systems and how they should be called.
You can copy this file to  `local_systems.pl`   and  edit  it to support
local  installations.   Loading  `local_systems.pl`  is  preferred  over
`systems.pl`
*/

:- multifile
    compare:system/7.

compare:system(Id, Label, Exe, Speedup, Argv, Options, Script) :-
    system(Id, Label, Exe, Speedup, Argv, Options, Script).

%!  system_lacks(?Id, ?Feature) is nondet.
%!  system_excludes(?Id, ?Program, ?Reason) is nondet.
%!  system_port(?Id, ?Port) is nondet.
%
%   Explain why a system has no result for a program in the chart.
%   system_lacks/2 lists the features from program_condition/2 in
%   programs.pl that a system does not provide.  system_excludes/3
%   gives a reason for a specific program.  system_port/2 tells which
%   directory below `port/programs` holds the programs of a system, if
%   this is not the system id.

:- multifile
    compare:system_lacks/2,
    compare:system_excludes/3,
    compare:system_port/2.

compare:system_lacks(Id, Feature) :-
    lacks(Id, Feature).
compare:system_excludes(Id, Program, Reason) :-
    excludes(Id, Program, Reason).
compare:system_port('gprolog-native', gprolog).

lacks(Id, ssu) :-
    \+ sub_atom(Id, 0, _, _, swipl).
lacks(Id, Feature) :-
    gprolog(Id),
    gprolog_lacks(Feature).
lacks(yap,     answer_subsumption).
lacks(sicstus, tabling).
lacks(scryer,  answer_subsumption).
lacks(xsb,     unbounded).
lacks(xsb,     clpfd).
lacks(ciao,    answer_subsumption).
lacks(eclipse, tabling).

gprolog(gprolog).
gprolog('gprolog-native').

gprolog_lacks(tabling).
gprolog_lacks(unbounded).
gprolog_lacks(int64).
gprolog_lacks(clpfd).

excludes(ciao,   perfect,      'Ciao bug: big integers in compiled heads').
excludes(ciao,   queens_clpfd, 'clpfd: abs/1 constraint fails').
excludes(scryer, fib,          'Scryer bug: tabling after abolish_all_tables').
excludes(scryer, pingpong,     'tabling too slow (quadratic)').
excludes(trealla, moded_path,  'Trealla bug: fails after other tabled programs').

%!  run_args(+Speedup, -Args) is det.
%!  run_goal(+Speedup, -Goal) is det.
%!  csv_goal(+Speedup, -Goal) is det.
%
%   Map Speedup, a number or `verify`, to the command line arguments
%   for SWI-Prolog's `run.pl`, the goal for the port drivers in
%   `port/run` or the goal for systems that load `run.pl`.

run_args(verify, Args) =>
    Args = ['--verify', '--csv'].
run_args(Speedup, Args) =>
    Args = ['--csv', '--speedup', Speedup].

run_goal(verify, Goal) =>
    Goal = verify_all.
run_goal(Speedup, Goal) =>
    Factor is 1.0/Speedup,
    Goal = run(Factor).

csv_goal(verify, Goal) =>
    Goal = verify_all(csv).
csv_goal(Speedup, Goal) =>
    Factor is 1.0/Speedup,
    Goal = run(Factor, csv).

%!  system(+Id, -Label, -Exe, +Speedup, -Argv, -Options, -Script) is det.
%
%   Specify a system for running the benchmark.
%
%   @arg Id	is the system name as used in `swipl compare.pl id`
%   @arg Label	is the label used when generating the chart
%   @arg Exe	is the executable to run.  Typically a file name or
%               path(Prog) to find the executable in `$PATH`.
%   @arg Speedup is the desired speedup (reduction of the iteration count)
%               or `verify` to check the answers of the programs rather
%               than timing them.  See run_args/2, run_goal/2 and
%               csv_goal/2.
%   @arg Argv	are the command line arguments to pass to Exe
%   @arg Options are options to pass to process_create/3
%   @arg Script is a string that is send to the standard input of the
%               process.

system('swipl-stable',
       'SWI-Prolog (-O,stable)',
       '/home/jan/src/swipl/build/src/swipl',
       Speedup,
       ['-O', 'run.pl' | Args],
       [],
       "") :-
    run_args(Speedup, Args).
system('swipl-pgo',
       'SWI-Prolog (-O,PGO)',
       '../build.pgo/src/swipl',
       Speedup,
       ['-O', 'run.pl' | Args],
       [],
       "") :-
    run_args(Speedup, Args).
system('swipl',
       'SWI-Prolog (-O,no PGO)',
       '../build/src/swipl',
       Speedup,
       ['-O', 'run.pl' | Args],
       [],
       "") :-
    run_args(Speedup, Args).
system('swipl-clang',
       'SWI-Prolog (-O,Clang-21)',
       '../build.clang/src/swipl',
       Speedup,
       ['-O', 'run.pl' | Args],
       [],
       "") :-
    run_args(Speedup, Args).
system('swipl-no-O',
       'SWI-Prolog (PGO)',
       path(swipl),
       Speedup,
       ['run.pl' | Args],
       [],
       "") :-
    run_args(Speedup, Args).
system('swipl-st',
       'SWI-Prolog (no threads,-O)',
       '../build.single/src/swipl',
       Speedup,
       ['-O', 'run.pl' | Args],
       [],
       "") :-
    run_args(Speedup, Args).
system('swipl-wasm',
       'SWI-Prolog (WASM,-O)',
       path(node),
       Speedup,
       ['../build.wasm/src/swipl.js', '-O', 'run.pl' | Args],
       [],
       "") :-
    run_args(Speedup, Args).
system('swipl-win64',
       'SWI-Prolog (Win64,-O,PGO)',
       '../build.win64/src/swipl.exe',
       Speedup,
       [ '-O', 'run.pl' | Args],
       [],
       "") :-
    run_args(Speedup, Args).
system(gprolog,
       'GNU-Prolog',
       path(gprolog),
       Speedup,
       ['--quiet', '--consult-file', 'port/run/gprolog.pl',
        '--entry-goal', Goal, '--entry-goal', halt],
       [],
       "") :-
    run_goal(Speedup, Run),
    format(string(Goal), '~q', [Run]).
system('gprolog-native',
       'GNU-Prolog (native)',
       path(sh),
       Speedup,
       ['port/run/gprolog-native.sh', Arg],
       [],
       "") :-
    (   Speedup == verify
    ->  Arg = verify
    ;   Arg is 1.0/Speedup
    ).
system(yap,
       'YAP',
       path(yap),
       Speedup,
       ['-l', 'run.pl', '-g', Goal],
       [],
       "") :-
    csv_goal(Speedup, Run),
    format(string(Goal), '~q', [(Run,halt)]).
system(sicstus,
       'SICStus Prolog',
       path(sicstus),
       Speedup,
       ['-l', 'run.pl'],
       [],
       Script
      ) :-
    csv_goal(Speedup, Run),
    format(string(Goal), '~q', [Run]),
    Script = {|string(Goal)||
              | {Goal}.
              | halt.
              |}.
system(scryer,
       'Scryer Prolog',
       path('scryer-prolog'),
       Speedup,
       ['port/run/scryer.pl', '-g', Goal, '-g', halt],
       [],
       ""
      ) :-
    run_goal(Speedup, Run),
    format(string(Goal), '~q', [Run]).
system(xsb,
       'XSB',
       path('xsb'),
       Speedup,
       ['--nobanner', '--quietload', '--noprompt'],
       [],
       Script
      ) :-
    run_goal(Speedup, Run),
    format(string(Goal), '~q', [Run]),
    Script = {|string(Goal)||
              | add_lib_dir('port/programs/xsb').
              | compile('port/run/xsb').
              | ['port/run/xsb'].
              | {Goal}.
              |}.
system(trealla,
       'Trealla Prolog',
       path(tpl),
       Speedup,
       [ '-g', Goal, '-l', 'include_all.pl' ],
       [ cwd('port/programs/trealla') ],
       "") :-
    run_goal(Speedup, Run),
    format(string(Goal), '~q', [(Run,halt)]).
system(ciao,
       'Ciao Prolog',
       path(ciaosh),
       Speedup,
       [ '-q' ],
       [ ],
       Script) :-
    run_goal(Speedup, Run),
    format(string(Goal), '~q', [Run]),
    Script = {|string(Goal)||
              | ['port/run/ciao.pl'].
              | {Goal}.
              |}.

system(eclipse,
       'ECLiPSe',
       path(eclipse),
       Speedup,
       [ '-L', iso, '-e', Goal ],
       [],
       "") :-
    run_goal(Speedup, Run),
    format(string(Goal), '~q',
           [(compile('port/run/eclipse.pl'), Run, halt)]).
