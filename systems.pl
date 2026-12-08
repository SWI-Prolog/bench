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

%!  system(+Id, -Label, -Exe, +Speedup, -Argv, -Options, -Script) is det.
%
%   Specify a system for running the benchmark.
%
%   @arg Id	is the system name as used in `swipl compare.pl id`
%   @arg Label	is the label used when generating the chart
%   @arg Exe	is the executable to run.  Typically a file name or
%               path(Prog) to find the executable in `$PATH`.
%   @arg Speedup is the desired speedup (reduction of the iteration count)
%   @arg Argv	are the command line arguments to pass to Exe
%   @arg Options are options to pass to process_create/3
%   @arg Script is a string that is send to the standard input of the
%               process.

system('swipl-stable',
       'SWI-Prolog (-O,stable)',
       '/home/jan/src/swipl/build/src/swipl',
       Speedup,
       ['-O', 'run.pl', '--csv', '--speedup', Speedup],
       [],
       "").
system('swipl-pgo',
       'SWI-Prolog (-O,PGO)',
       '../build.pgo/src/swipl',
       Speedup,
       ['-O', 'run.pl', '--csv', '--speedup', Speedup],
       [],
       "").
system('swipl',
       'SWI-Prolog (-O,no PGO)',
       '../build/src/swipl',
       Speedup,
       ['-O', 'run.pl', '--csv', '--speedup', Speedup],
       [],
       "").
system('swipl-clang',
       'SWI-Prolog (-O,Clang-21)',
       '../build.clang/src/swipl',
       Speedup,
       ['-O', 'run.pl', '--csv', '--speedup', Speedup],
       [],
       "").
system('swipl-no-O',
       'SWI-Prolog (PGO)',
       path(swipl),
       Speedup,
       ['run.pl', '--csv', '--speedup', Speedup],
       [],
       "").
system('swipl-st',
       'SWI-Prolog (no threads,-O)',
       '../build.single/src/swipl',
       Speedup,
       ['-O', 'run.pl', '--csv', '--speedup', Speedup],
       [],
       "").
system('swipl-wasm',
       'SWI-Prolog (WASM,-O)',
       path(node),
       Speedup,
       ['../build.wasm/src/swipl.js',
        '-O', 'run.pl', '--csv', '--speedup', Speedup],
       [],
       "").
system('swipl-win64',
       'SWI-Prolog (Win64,-O,PGO)',
       '../build.win64/src/swipl.exe',
       Speedup,
       [ '-O', 'run.pl', '--csv', '--speedup', Speedup],
       [],
       "").
system(gprolog,
       'GNU-Prolog',
       path(gprolog),
       Speedup,
       ['--quiet', '--consult-file', 'port/run/gprolog.pl',
        '--entry-goal', Goal, '--entry-goal', halt],
       [],
       "") :-
    Factor is 1.0/Speedup,
    format(string(Goal), '~q', [run(Factor)]).
system('gprolog-native',
       'GNU-Prolog (native)',
       path(sh),
       Speedup,
       ['port/run/gprolog-native.sh', Factor],
       [],
       "") :-
    Factor is 1.0/Speedup.
system(yap,
       'YAP',
       path(yap),
       Speedup,
       ['-l', 'run.pl', '-g', Goal],
       [],
       "") :-
    Factor is 1.0/Speedup,
    format(string(Goal), '~q', [(run(Factor,csv),halt)]).
system(sicstus,
       'SICStus Prolog',
       path(sicstus),
       Speedup,
       ['-l', 'run.pl'],
       [],
       Script
      ) :-
    Factor is 1.0/Speedup,
    Script = {|string(Factor)||
              | run({Factor},csv).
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
    Factor is 1.0/Speedup,
    format(string(Goal), '~q', [run(Factor)]).
system(xsb,
       'XSB',
       path('xsb'),
       Speedup,
       ['--nobanner', '--quietload', '--noprompt'],
       [],
       Script
      ) :-
    Factor is 1.0/Speedup,
    Script = {|string(Factor)||
              | add_lib_dir('port/programs/xsb').
              | compile('port/run/xsb').
              | ['port/run/xsb'].
              | run({Factor}).
              |}.
system(trealla,
       'Trealla Prolog',
       path(tpl),
       Speedup,
       [ '-g', Goal, '-l', 'include_all.pl' ],
       [ cwd('port/programs/trealla') ],
       "") :-
    Factor is 1.0/Speedup,
    format(string(Goal), '~q', [(run(Factor),halt)]).
system(ciao,
       'Ciao Prolog',
       path(ciaosh),
       Speedup,
       [ '-q' ],
       [ ],
       Script) :-
    Factor is 1.0/Speedup,
    Script = {|string(Factor)||
              | ['port/run/ciao.pl'].
              | run({Factor}).
              |}.

system(eclipse,
       'ECLiPSe',
       path(eclipse),
       Speedup,
       [ '-L', iso, '-e', Goal ],
       [],
       "") :-
    Factor is 1.0/Speedup,
    format(string(Goal), '~q',
           [(compile('port/run/eclipse.pl'), run(Factor), halt)]).
