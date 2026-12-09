/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2023-2026, SWI-Prolog Solutions b.v.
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

:- module(compare, []).
:- use_module(library(strings)).
:- use_module(library(apply)).
:- use_module(library(main)).
:- use_module(library(option)).
:- use_module(library(process)).
:- use_module(library(csv)).
:- use_module(library(lists)).
:- use_module(library(pairs)).
:- use_module(library(solution_sequences)).
:- use_module(library(dcg/basics)).
:- use_module(library(error)).
:- use_module(library(ansi_term)).
:- use_module(library(filesex)).
:- use_module(library(readutil)).
:- use_module(library(statistics)).
:- use_module(library(exceptions)).
:- use_module(library(aggregate)).
:- use_module(library(sgml)).

:- meta_predicate
    progress(0, +, +, +).
:- multifile
    system/7,
    system_lacks/2,                     % ?System, ?Feature
    system_excludes/3,                  % ?System, ?Program, ?Reason
    system_port/2.                      % ?System, ?PortDir
:- dynamic
    system_lacks/2,
    system_excludes/3,
    system_port/2.

/** <module> Compare multiple Prolog systems

This must be run as

    swipl compare.pl [option ...] system ...

Use swipl compare.pl --help for supported options
*/

:- initialization(main, main).

main(Argv) :-
    argv_options(Argv, Systems, Options),
    bench(Systems, Options).

bench(_Systems, Options) :-
    option(list(true), Options),
    !,
    list_systems.
bench([], Options) :-
    option(all(true), Options),
    findall(S, known_system(S), Systems),
    progress('Benchmarking ~w', [Systems], Options),
    bench(Systems, Options).
bench([], _Options) :-
    !,
    argv_usage(debug).
bench(Args, Options) :-
    option(verify(true), Options),
    !,
    args_systems(Args, Options, Systems),
    maplist(prepare_system_(Options), Systems),
    verify(Systems, Options).
bench(Args, Options) :-
    option(prepare(true), Options),
    !,
    args_systems(Args, Options, Systems),
    maplist(prepare_system_(Options), Systems).
bench(Args, Options) :-
    maplist(system_spec(Options), Args, Specs),
    maplist(known_system(Options), Specs),
    maplist(plan_job(Options), Specs, Jobs),
    maplist(prepare_system(Options), Jobs),
    bench_systems(Jobs, Options),
    data_file('all.csv', CSVOut, Options),
    csv_join(CSVOut, Jobs, Options),
    (   Jobs = [_,_|_]
    ->  option(output(OutFile), Options, 'bench.svg'),
        plot(CSVOut, OutFile, Options)
    ;   Jobs = [job(_,_,CSVFile,_)],
        print_message(informational, bench_no_chart(CSVFile))
    ).

%!  args_systems(+Args, +Options, -Systems) is det.
%
%   Systems are the systems named by Args, ignoring `@Speedup`.

args_systems(Args, Options, Systems) :-
    maplist(system_spec(Options), Args, Specs),
    maplist(spec_system, Specs, Systems),
    maplist(defined_system, Systems).

spec_system(spec(System, _, _), System).

defined_system(System) :-
    system(System),
    !.
defined_system(System) :-
    existence_error(system, System).

%!  system_spec(+Options, +Arg, -Spec) is det.
%
%   Spec is spec(System, Speedup, Explicit).  Arg is either a system or
%   `System@Speedup`.  Without `@Speedup`, use the `speedup` option.
%   Explicit is `true` if either of these is given.

system_spec(_Options, Arg, spec(System, Speedup, true)) :-
    sub_atom(Arg, B, _, A, @),
    !,
    sub_atom(Arg, 0, B, _, System),
    sub_atom(Arg, _, A, 0, SpeedupA),
    (   atom_number(SpeedupA, Speedup),
        Speedup > 0
    ->  true
    ;   type_error(speedup, SpeedupA)
    ).
system_spec(Options, System, spec(System, Speedup, true)) :-
    option(speedup(Speedup), Options),
    !.
system_spec(_Options, System, spec(System, 1, false)).

%!  plan_job(+Options, +Spec, -Job) is det.
%
%   Decide how to get the results for System.  Job is
%   job(System, Speedup, CSVFile, Cached).  If we may use the cache and
%   there are results, use those with the smallest speedup, i.e., the
%   most accurate ones.  If a speedup was given explicitly, use the
%   results for this speedup or else the most accurate ones if these
%   are at least as accurate as requested.  Otherwise run the system at
%   the requested speedup.

plan_job(Options, spec(System, Speedup, true),
         job(System, Speedup, CSVFile, true)) :-
    use_cache(Options),
    csv_file(System, Speedup, CSVFile, Options),
    exists_file(CSVFile),
    !.
plan_job(Options, spec(System, Requested, Explicit),
         job(System, Speedup, CSVFile, true)) :-
    use_cache(Options),
    cached_results(System, Speedup, CSVFile, Options),
    (   Explicit == true
    ->  Speedup =< Requested
    ;   true
    ),
    !.
plan_job(Options, spec(System, Speedup, _),
         job(System, Speedup, CSVFile, false)) :-
    csv_file(System, Speedup, CSVFile, Options).

cached_results(System, Speedup, CSVFile, Options) :-
    option(data_dir(Dir), Options, data),
    exists_directory(Dir),
    directory_files(Dir, Files),
    aggregate_all(min(S, F),
                  ( member(F, Files),
                    file_name_extension(Base, csv, F),
                    file_base_system(Base, System, S)
                  ),
                  min(Speedup, File)),
    directory_file_path(Dir, File, CSVFile).

opt_type(speedup,          speedup,          number).
opt_type(s,                speedup,          number).
opt_type(renew,            renew,            boolean).
opt_type(all,              all,              boolean).
opt_type(verbose,          verbose,          boolean).
opt_type(v,                verbose,          boolean).
opt_type(min,              min,              number).
opt_type(max,              max,              number).
opt_type(sort,             sort,             oneof([suite,ratio])).
opt_type(quiet,            quiet,            boolean).
opt_type(q,                quiet,            boolean).
opt_type(list,             list,             boolean).
opt_type(l,                list,             boolean).
opt_type(output,           output,           file(write)).
opt_type(o,                output,           file(write)).
opt_type(tmp,              data_dir,         directory).
opt_type(prepare,          prepare,          boolean).
opt_type(verify,           verify,           boolean).
opt_type(bestof,           bestof,           nonneg).
opt_type(n,                bestof,           nonneg).
opt_type(cpu,              cpu,              nonneg).

opt_help(speedup,          "Run benchmarks N times faster.  Use \c
                            system@N for a single system").
opt_help(renew,            "Rerun systems for which there are cached results").
opt_help(all,              "Benchmark all known systems").
opt_help(min,              "Smallest ratio shown (default 0.25)").
opt_help(max,              "Largest ratio shown (default 8)").
opt_help(sort,             "Order of the programs (default `suite`)").
opt_help(verbose,          "Make stderr of process visible").
opt_help(quiet,            "No progress messages").
opt_help(list,             "List supported Prolog systems").
opt_help(output,           "File for (SVG) final chart (default `bench.svg`)").
opt_help(data_dir,         "Directory for intermediate files (default `data`)").
opt_help(prepare,          "Rebuild the prepared programs and stop, \c
                            or verify with --verify").
opt_help(verify,           "Check the answers of the programs instead of \c
                            running the benchmarks").
opt_help(bestof,           "Run N rounds and use the fastest time of \c
                            each program (default 5)").
opt_help(cpu,              "Pin the benchmark processes to CPU (Linux, \c
                            uses taskset)").
opt_help(help(usage),      " [option ...] [system[@speedup] ...]").
opt_help(help(footer),
         "The chart shows the time of each system relative to the first \c
          system on a log scale.  Results obtained with different \c
          speedups are scaled to speedup 1 using the iteration counts \c
          from programs.pl").

opt_meta(speedup, 'SPEEDUP').
opt_meta(min, 'RATIO').
opt_meta(max, 'RATIO').
opt_meta(bestof, 'N').
opt_meta(cpu, 'CPU').

known_system(_Options, spec(System, _, _)) :-
    system(System),
    !.
known_system(Options, spec(System, _, _)) :-
    use_cache(Options),
    cached_results(System, _, _, Options),
    !.
known_system(_, spec(System, _, _)) :-
    existence_error(system, System).

:- if(exists_source(local_systems)).
:- use_module(local_systems).
:- else.
:- use_module(systems).
:- endif.

system(Sys) :-
    system(Sys, _Label, _Exe).

system(Sys, Label, Exe) :-
    clause(system(Sys, Label, Exe, _Speedup, _Argv, _Opts, _Input), Body),
    (   \+ ground([Sys,Label,Exe])
    ->  clause(Body, _)
    ;   true
    ).

known_system(Sys) :-
    system(Sys),
    catch(prolog_version(Sys, _),
          error(existence_error(source_sink, _),_),
          fail).

system_property(Sys, exe(Exe)) =>
    system(Sys, _Label, Exe).
system_property(Sys, label(Label)) =>
    system(Sys, Label, _Exe).
system_property(Sys, version(Version)) =>
    prolog_version(Sys, Version).
system_property(Sys, vlabel(Label)) =>
    system_property(Sys, label(Label0)),
    prolog_version(Sys, Version),
    format(string(Label), '~w ~w', [Label0, Version]).

%!  bench_systems(+Systems, -CSVFiles, +Options) is det.
%
%   Run the benchmarks for all Systems,   creating a CSV file for each
%   system.  Using `bestof(N)`, the  systems   are  run N times.  The
%   rounds are interleaved over the systems   to  reduce the impact of
%   changing machine conditions.  The  final  CSV   file  holds  for each
%   program the run with the lowest time+gc.

bench_systems(Jobs, Options) :-
    forall(member(job(System, Speedup, CSVFile, true), Jobs),
           progress("Using cached results from ~w for \"~w\" (speedup ~w)",
                    [CSVFile, System, Speedup], Options)),
    exclude(cached_job, Jobs, ToRun),
    option(bestof(N0), Options, 5),
    N is max(1, N0),
    forall(between(1, N, Round),
           forall(member(Job, ToRun),
                  bench_round(Options, Job, Round, N))),
    (   N > 1
    ->  forall(member(job(_,_,CSVOut,_), ToRun),
               best_of(CSVOut, N))
    ;   true
    ).

cached_job(job(_System, _Speedup, _CSVFile, Cached)) :-
    Cached == true.

%!  use_cache(+Options) is semidet.
%
%   True when we may use the CSV file of an earlier run.  This is the
%   default, unless `--renew` is given.

use_cache(Options) :-
    \+ option(renew(true), Options).

bench_round(Options, job(System, Speedup, CSVOut, _), _, 1) :-
    !,
    progress(bench_system_(Options, System, Speedup, CSVOut),
             "Running benchmarks for \"~w\" (speedup ~w)",
             [System, Speedup],
             Options).
bench_round(Options, job(System, Speedup, CSVOut, _), Round, N) :-
    round_file(CSVOut, Round, RoundFile),
    progress(bench_system_(Options, System, Speedup, RoundFile),
             "Running benchmarks for \"~w\" (speedup ~w, round ~w of ~w)",
             [System, Speedup, Round, N],
             Options).

round_file(CSVOut, Round, RoundFile) :-
    file_name_extension(Base, Ext, CSVOut),
    format(atom(RoundFile), '~w-round~w.~w', [Base, Round, Ext]).

%!  best_of(+CSVOut, +N) is det.
%
%   Combine the N round files into   CSVOut,  using the fastest run of
%   each program.  Programs keep the order of the first round.

best_of(CSVOut, N) :-
    numlist(1, N, Rounds),
    maplist(round_file(CSVOut), Rounds, RoundFiles),
    maplist(read_round, RoundFiles, [[Hdr|Rows1]|RoundRows]),
    maplist(best_row(RoundRows), Rows1, Best),
    csv_write_file(CSVOut, [Hdr|Best]),
    maplist(delete_file, RoundFiles).

read_round(File, Rows) :-
    csv_read_file(File, Rows, [convert(true)]).

best_row(RoundRows, Row0, Best) :-
    Row0 = row(Program, _, _),
    findall(Row,
            ( member(Rows, RoundRows),
              memberchk(row(Program, T, GC), Rows),
              Row = row(Program, T, GC)
            ),
            Rows),
    foldl(faster, Rows, Row0, Best).

faster(Row, Best0, Best) :-
    Row = row(_, T, GC),
    Best0 = row(_, T0, GC0),
    (   T+GC < T0+GC0
    ->  Best = Row
    ;   Best = Best0
    ).

bench_system_(Options, System, Speedup, CSVOut) :-
    run_system(Options, System, Speedup, to_file(System, CSVOut)).

%!  run_system(+Options, +System, +Speedup, :Handler) is semidet.
%
%   Run System with Speedup, which is a number or `verify`.  The
%   standard output of the process is processed by call(Handler,
%   Stream) in a separate thread.  Fails after printing a message if
%   the process does not exit with status 0.

run_system(Options, System, Speedup, Handler) :-
    system(System, _Label, Exe0, Speedup, Argv0, CreateOpts, Script),
    pin_cpu(Exe0, Argv0, Exe, Argv, Options),
    (   Script == ""
    ->  Stdin = std
    ;   Stdin = pipe(In)
    ),
    (   option(verbose(true), Options)
    ->  Stderr = std
    ;   Stderr = pipe(Error)
    ),
    process_create(Exe, Argv,
                   [ stdin(Stdin),
                     stdout(pipe(Out)),
                     stderr(Stderr),
                     process(PID)
                   | CreateOpts
                   ]),
    (   var(In)
    ->  true
    ;   thread_create(call_cleanup(write(In, Script), close(In)), TID1)
    ),
    thread_create(call(Handler, Out), TID2),
    (   nonvar(Error)
    ->  call_cleanup(
            read_string(Error, _, ErrorString),
            close(Error))
    ;   ErrorString = ""
    ),
    process_wait(PID, Status),
    (   nonvar(TID1)
    ->  thread_join(TID1)
    ;   true
    ),
    thread_join(TID2),
    report_failure(Status, System, ErrorString).

%!  pin_cpu(+Exe0, +Argv0, -Exe, -Argv, +Options) is det.
%
%   If the option cpu(CPU) is given, run Exe0 using `taskset -c CPU`.

pin_cpu(Exe0, Argv0, path(taskset), ['-c', CPU, Exe|Argv0], Options) :-
    option(cpu(CPU), Options),
    !,
    absolute_file_name(Exe0, Exe, [access(execute)]).
pin_cpu(Exe, Argv, Exe, Argv, _).

%!  to_file(+System, +File, +Stream) is det.
%
%   Copy the CSV output of System from Stream   to File.  Other output,
%   such as error messages or XSB's `yes`, is printed as a warning,
%   such that File only holds valid result rows.

to_file(System, File, Stream) :-
    call_cleanup(
        setup_call_cleanup(
            open(File, write, Out),
            copy_lines(System, Stream, Out),
            close(Out)),
        close(Stream)).

copy_lines(System, In, Out) :-
    read_line_to_string(In, Line),
    (   Line == end_of_file
    ->  true
    ;   (   csv_line(Line)
        ->  format(Out, '~s~n', [Line])
        ;   Line == "yes"               % XSB cannot suppress this
        ->  true
        ;   print_message(warning, bench_output(System, Line))
        ),
        copy_lines(System, In, Out)
    ).

csv_line("program,time,gc") :-
    !.
csv_line(Line) :-
    split_string(Line, ",", "", [Program, Time, GC]),
    Program \== "",
    number_string(_, Time),
    number_string(_, GC).

report_failure(exit(0), _, _) :-
    !.
report_failure(Status, System, ErrorString) :-
    print_message(error, bench_failed(System, Status, ErrorString)),
    fail.

csv_file(System, Speedup, File, Options) :-
    format(atom(CSVFile), '~w-~w.csv', [System, Speedup]),
    data_file(CSVFile, File, Options).

data_file(Name, File, Options) :-
    option(data_dir(Dir), Options, 'data'),
    ensure_directory(Dir),
    directory_file_path(Dir, Name, File).


		 /*******************************
		 *            VERSION		*
		 *******************************/

list_systems :-
    format('~`\u2015t~*|~n', [50]),
    ansi_format(bold, '~w~t~15|~w~n', ['Identifier', 'Description']),
    format('~`\u2015t~*|~n', [50]),
    (   system(System),
        list(System),
        fail
    ;   true
    ).

list(System) :-
    catch(system_property(System, version(Version)),
          process_error, Ball,
          (version_failed(System, Ball), fail)),
    system_property(System, label(Label)),
    format('~w~t~15|~w~t~w~50|~n', [System, Label, Version]).

version_failed(System, Ball) :-
    message_to_string(Ball, Msg),
    ansi_format(warning, '~w~t~15|~s~n', [System,Msg]).

:- exception_type(process_error,
                  error(existence_error(source_sink, _File),_)).
:- exception_type(process_error,
                  error(process_error(_Exe, exit(_Status)),_)).


%!  prolog_version(+System, -Version) is semidet.
%
%   Try to get the version of the system by running it with `--version`.
%   May need specialized implementations for new Prolog systems

prolog_version(System, Version) :-
    system(System, _Label, Exe, 1, _Argv, _Opts, _Script),
    system_version_argv(System, VersionArgv),
    process_create(Exe, VersionArgv,
                   [ stdin(null),
                     stdout(pipe(Out)),
                     stderr(pipe(Err))
                   ]),
    read_string(Out, _, Stdout),
    close(Out),
    read_string(Err, _, Stderr),
    close(Err),
    (   member(String, [Stdout, Stderr]),
        string_codes(String, Codes),
        phrase(version(Version), Codes, _)
    ->  true
    ).

system_version_argv('swipl-wasm',
                    ['../build.wasm/src/swipl.js', '--version']) :- !.
system_version_argv('gprolog-native',
                    ['-c', 'gplc --version']) :- !.
system_version_argv(eclipse,
                    ['-e', 'get_flag(version_as_list,L), writeln(L)']) :- !.
system_version_argv(_,
                    ['--version']).

version(Version) -->                    % ECLiPSe
    "[", integer(Major), ", ", integer(Minor), ", ", integer(Patch), "]",
    !,
    { atomic_list_concat([Major,Minor,Patch], '.', Version) }.
version(Version) -->
    string(_),
    integer(Major), ".", integer(Minor), ".", integer(Patch),
    !,
    { atomic_list_concat([Major,Minor,Patch], '.', Version) }.
version(Version) -->
    string(_),
    integer(Major), ".", integer(Minor),
    !,
    { atomic_list_concat([Major,Minor], '.', Version) }.




		 /*******************************
		 *            VERIFY		*
		 *******************************/

:- dynamic
    verify_result/3,                    % System, Program, Result
    verify_run_failed/1.                % System

%!  verify(+Systems, +Options) is det.
%
%   Run verify/0 of all programs on Systems and print a table with the
%   results.  Halts with status 1 if some program does not pass on some
%   system or the process of some system failed.

verify(Systems, Options) :-
    retractall(verify_result(_,_,_)),
    retractall(verify_run_failed(_)),
    maplist(verify_system(Options), Systems),
    verify_table(Systems, Failed),
    findall(S, verify_run_failed(S), RunFailed),
    (   RunFailed == []
    ->  true
    ;   atomic_list_concat(RunFailed, ', ', RunFailedText),
        format('Failed to run: ~w~n', [RunFailedText])
    ),
    (   Failed == 0,
        RunFailed == []
    ->  true
    ;   halt(1)
    ).

verify_system(Options, System) :-
    (   progress(run_system(Options, System, verify,
                            verify_lines(System)),
                 "Verifying \"~w\"", [System], Options)
    ->  true
    ;   assertz(verify_run_failed(System))  % reported, programs show no result
    ).

verify_lines(System, In) :-
    call_cleanup(verify_lines_(System, In), close(In)).

verify_lines_(System, In) :-
    read_line_to_string(In, Line),
    (   Line == end_of_file
    ->  true
    ;   (   verify_line(Line, Program, Result)
        ->  assertz(verify_result(System, Program, Result))
        ;   memberchk(Line, ["program,result", "yes"])
        ->  true
        ;   print_message(warning, bench_output(System, Line))
        ),
        verify_lines_(System, In)
    ).

verify_line(Line, Program, Result) :-
    split_string(Line, ",", "", [ProgramS, ResultS]),
    atom_string(Result, ResultS),
    memberchk(Result, [passed, failed, error]),
    atom_string(Program, ProgramS).

%!  verify_table(+Systems, -Failed) is det.
%
%   Print the verification results as a table with a row for each
%   program and a column for each system.  Failed is the number of
%   results that are not `passed`, including programs that should have
%   run but have no result.  If a system did not run a program because
%   it lacks a feature or the program failed the port test, the reason
%   is printed below the table.

verify_table(Systems, Failed) :-
    programs_terms(Terms),
    findall(P, member(program(P, _), Terms), Programs),
    maplist(system_column_width, Systems, Widths),
    format('~n~w~t~18|', ['Program']),
    maplist(verify_cell_header, Systems, Widths),
    nl,
    sum_list(Widths, W0),
    W is W0+18,
    format('~`\u2015t~*|~n', [W]),
    foldl(verify_row(Systems, Widths), Programs, 0-[], Failed-RevNotes),
    reverse(RevNotes, Notes),
    (   Notes == []
    ->  true
    ;   format('~nNot verified:~n'),
        forall(distinct(S-R, member(note(S, _, R), Notes)),
               ( findall(P, member(note(S, P, R), Notes), Ps),
                 atomic_list_concat(Ps, ', ', PText),
                 format('  ~w (~w): ~w~n', [S, R, PText])
               ))
    ),
    (   Failed == 0
    ->  format('~nAll verified programs passed~n')
    ;   format('~n~D results did not pass~n', [Failed])
    ).

system_column_width(System, Width) :-
    atom_length(System, Len),
    Width is max(Len, 7) + 2.

verify_cell_header(System, Width) :-
    cell(System, Width, []).

%   cell(+Text, +Width, +Attributes) prints Text right aligned.

cell(Text, Width, Attributes) :-
    atom_length(Text, Len),
    Pad is Width-Len,
    format('~*c', [Pad, 0' ]),
    ansi_format(Attributes, '~w', [Text]).

verify_row(Systems, Widths, Program, F0-N0, F-N) :-
    format('~w~t~18|', [Program]),
    foldl(verify_cell(Program), Systems, Widths, F0-N0, F-N),
    nl.

verify_cell(Program, System, Width, F0-N0, F-N) :-
    (   system_excludes(System, Program, Reason)
    ->  F = F0,                         % known problem, see systems.pl
        N = [note(System, Program, Reason)|N0],
        cell(-, Width, [])
    ;   verify_result(System, Program, Result)
    ->  N = N0,
        (   Result == passed
        ->  F = F0,
            cell(passed, Width, [])
        ;   F is F0+1,
            upcase_atom(Result, Text),
            cell(Text, Width, [bold, fg(red)])
        )
    ;   missing_reason(System, Program, Reason),
        Reason \== 'failed during run'
    ->  F = F0,
        N = [note(System, Program, Reason)|N0],
        cell(-, Width, [])
    ;   F is F0+1,                      % should have run, but no result
        N = N0,
        cell('MISSING', Width, [bold, fg(red)])
    ).


		 /*******************************
		 *            PREPARE		*
		 *******************************/

prepare_system(_Options, job(_System, _Speedup, _CSVFile, true)) :-
    !.                                  % using cached results
prepare_system(Options, job(System, _Speedup, _CSVFile, false)) :-
    prepare_system_(Options, System).

prepare_system_(Options, System) :-
    directory_file_path('port/programs', System, Dir),
    directory_file_path(Dir, 'include_all.pl', InclFile),
    exists_file(InclFile),
    (   option(prepare(true), Options)
    ->  delete_directory_contents(Dir),
        fail
    ;   \+ prepared_up_to_date(System, InclFile)
    ->  progress("Prepared files for \"~w\" are out of date", System, Options),
        delete_directory_contents(Dir),
        fail
    ;   progress("Using existing prepared files for \"~w\"", System, Options),
        !
    ).
prepare_system_(Options, System) :-
    exists_source(port/prepare/System),
    !,
    use_module(port/prepare/System, []),
    progress(System:prepare(Options),
             "Preparing scripts for \"~w\"", System, Options).
prepare_system_(_, _).

%!  prepared_up_to_date(+System, +InclFile) is semidet.
%
%   True when the prepared files of System, represented by InclFile,
%   are newer than the programs and the port scripts.

prepared_up_to_date(System, InclFile) :-
    time_file(InclFile, Prepared),
    format(atom(PrepareScript), 'port/prepare/~w.pl', [System]),
    expand_file_name('programs/*.pl', Programs),
    expand_file_name('port/run/*.pl', Drivers),
    append([ [ 'programs.pl', PrepareScript, 'port/tools/modularize.pl' ],
             Programs, Drivers
           ], Sources),
    \+ ( member(Source, Sources),
         exists_file(Source),
         time_file(Source, Modified),
         Modified > Prepared
       ).



		 /*******************************
		 *            JOIN CSV		*
		 *******************************/

csv_join(Out, Jobs, Options) :-
    progress(csv_join(Out, Jobs),
             "Joining CSV data into file \"~w\"", [Out],
             Options).

%!  csv_join(+Out, +Jobs) is det.
%
%   Join the results of Jobs into Out.  Times are scaled to speedup 1,
%   such that results obtained with different speedups can be combined.

csv_join(Out, Jobs) :-
    maplist(job_times, Jobs, Data),
    findall(P, distinct(P, (member(D, Data), member(P-_, D))), Programs),
    maplist(make_row(Jobs, Data), Programs, Rows),
    maplist(job_label, Jobs, Labels),
    add_average(Rows, AvgRow),
    Hdr =.. [row, program | Labels],
    append([[Hdr], Rows, [AvgRow]], AllRows),
    csv_write_file(Out, AllRows, [separator(0'|)]).

%!  job_times(+Job, -Times:list(pair)) is det.
%
%   Times is a list Program-Time,  where  Time   is  the  time + GC time,
%   scaled to speedup 1.

job_times(job(_System, Speedup, CSVFile, _), Times) :-
    csv_read_file(CSVFile, Rows, [convert(true), match_arity(false)]),
    findall(P-T,
            ( member(row(P, UTime, GC), Rows),
              P \== average,               % written by some drivers
              number(UTime),
              iteration_scale(P, Speedup, Scale),
              T is (UTime+GC)*Scale
            ),
            Times).

%!  iteration_scale(+Program, +Speedup, -Scale) is det.
%
%   Running at Speedup, the drivers run Program max(1,round(N0/Speedup))
%   times, where N0 is the iteration count from programs.pl.  Scale
%   converts the time to that of N0 iterations.

iteration_scale(_, Speedup, Scale), Speedup =:= 1 =>
    Scale = 1.
iteration_scale(Program, Speedup, Scale), program_iterations(Program, N0) =>
    N is max(1, round(N0*(1.0/Speedup))),
    Scale is N0/N.
iteration_scale(_, Speedup, Scale) =>
    Scale = Speedup.

program_iterations(Program, N0) :-
    programs_terms(Terms),
    memberchk(program(Program, N0), Terms).

program_condition(Program, Condition) :-
    programs_terms(Terms),
    member(program_condition(Program, Condition), Terms).

:- table programs_terms/1.

programs_terms(Terms) :-
    bench_file('programs.pl', File),
    read_file_to_terms(File, Terms, []).

%!  bench_file(+Spec, -File) is det.
%
%   File is the absolute file for Spec relative to this directory.

bench_file(Spec, File) :-
    module_property(compare, file(Me)),
    file_directory_name(Me, Dir),
    phrase(segments(Spec), Segments),
    atomic_list_concat([Dir|Segments], /, File).

segments(A/B) --> !, segments(A), segments(B).
segments(A)   --> [A].

%!  file_base_system(+Base, ?System, -Speedup) is semidet.
%
%   True when Base is the base name of the CSV file of System, i.e.,
%   `System-Speedup`.

file_base_system(Base, System, Speedup) :-
    sub_atom(Base, B, _, A, -),
    sub_atom(Base, _, A, 0, Suffix),
    atom_number(Suffix, Speedup),
    !,
    sub_atom(Base, 0, B, _, System).

job_label(job(System, Speedup, _, _), Label) :-
    system_label(System, Label0),
    (   Speedup =:= 1
    ->  Label = Label0
    ;   format(atom(Label), '~w (speedup ~w)', [Label0, Speedup])
    ).

system_label(System, Label) :-
    system_property(System, vlabel(Label)),
    !.
system_label(System, System).

make_row(Jobs, Data, Program, Row) :-
    maplist(program_time(Program), Jobs, Data, Times),
    Row =.. [row, Program | Times].

%!  program_time(+Program, +Job, +Times, -Cell) is det.
%
%   Cell is the time of Program or, if there is no result, an atom
%   that explains why.

program_time(Program, job(System, _, _, _), Times, Cell) :-
    (   memberchk(Program-Time, Times)
    ->  Cell = Time
    ;   missing_reason(System, Program, Cell)
    ).

%!  missing_reason(+System, +Program, -Reason) is det.
%
%   Explain why System has no result for Program, using system_lacks/2
%   and system_excludes/3 from systems.pl and program_condition/2 from
%   programs.pl.

missing_reason(System, Program, Reason) :-
    system_excludes(System, Program, Reason0),
    !,
    Reason = Reason0.
missing_reason(System, Program, Reason) :-
    findall(Text,
            ( program_condition(Program, Feature),
              system_lacks(System, Feature),
              feature_text(Feature, Text)
            ),
            Texts),
    Texts \== [],
    !,
    atomic_list_concat(Texts, ', ', Reason).
missing_reason(System, Program, 'failed port test') :-
    port_rejected(System, Program),
    !.
missing_reason(_, _, 'failed during run').

feature_text(tabling,            'no tabling').
feature_text(answer_subsumption, 'no answer subsumption').
feature_text(unbounded,          'no unbounded integers').
feature_text(int64,              'no 64-bit integers').
feature_text(clpfd,              'no clpfd').
feature_text(ssu,                'no SSU rules').

%!  port_rejected(+System, +Program) is semidet.
%
%   True when System is ported (see port/prepare) and the port does
%   not include Program, i.e., the program failed the port's test.

port_rejected(System, Program) :-
    (   system_port(System, Port)
    ->  true
    ;   Port = System
    ),
    bench_file(port/programs/Port/'include_all.pl', File),
    exists_file(File),
    read_file_to_codes(File, Codes, []),
    phrase(words(Words), Codes),
    atom_codes(Program, PCodes),
    \+ member(PCodes, Words),
    append(`bench_`, PCodes, XSBCodes),     % XSB prefixes the files
    \+ member(XSBCodes, Words).

words([W|Ws]) -->
    string_without(`abcdefghijklmnopqrstuvwxyz0123456789_`, _),
    word(W),
    { W \== [] },
    !,
    words(Ws).
words([]) -->
    remainder(_).

word([C|Cs]) -->
    [C],
    { code_type(C, csym) },
    !,
    word(Cs).
word([]) -->
    [].

add_average(Rows, AvgRow) :-
    Rows = [R1|_],
    functor(R1, _, Arity),
    avg(2, Arity, Rows, Avg),
    AvgRow =.. [row, 'AVERAGE' | Avg].

avg(I, Arity, Rows, [Avg|T]) :-
    I =< Arity,
    !,
    maplist(arg(I), Rows, Col0),
    include(number, Col0, Col),
    sum_list(Col, Sum),
    length(Col, Len),
    (   Len > 0
    ->  Avg is Sum/float(Len)
    ;   Avg = (-)
    ),
    I2 is I+1,
    avg(I2, Arity, Rows, T).
avg(_, _, _, []).



		 /*******************************
		 *             PLOT		*
		 *******************************/

%!  plot(+CSVFile, +SVGFile, +Options) is det.
%
%   Write an SVG chart that shows,  for each benchmark program, the time
%   of each system relative to the first  system (the baseline) on a log2
%   scale.  Ratios outside the range  are   clipped  and  labelled with
%   their value.  The last row is the geometric mean of the ratios.  The
%   SVG only uses `<rect>`, `<line>`, `<text>` and `<title>` such that it passes
%   the sanitizers of e.g., Discourse.

plot(Input, Output, Options) :-
    progress(plot_(Input, Output, Options),
             ['Generating chart (', url(Output), ')'], -,
             Options).

plot_(Input, Output, Options) :-
    csv_read_file(Input, [Hdr|Rows0],
                  [separator(0'|), convert(true), match_arity(false)]),
    Hdr =.. [_, _, BaseLabel | Labels],
    (   Labels == []
    ->  domain_error(compare_systems, [BaseLabel])
    ;   true
    ),
    colors(Colors),
    length(Labels, NSys),
    length(Colors, NColors),
    (   NSys > NColors
    ->  domain_error(max_compared_systems(NColors), NSys)
    ;   true
    ),
    exclude(average_row, Rows0, Rows1),
    maplist(ratio_row(Labels), Rows1, RowsR),
    (   option(sort(ratio), Options)
    ->  map_list_to_pairs(row_gmean, RowsR, Keyed),
        keysort(Keyed, Sorted),
        pairs_values(Sorted, RowsS)
    ;   RowsS = RowsR
    ),
    numlist(1, NSys, Cols),
    maplist(col_gmean(RowsS), Cols, GMeans),
    scale(Options, Scale),
    setup_call_cleanup(
        open(Output, write, Out, [encoding(utf8)]),
        svg(Out, Scale, BaseLabel, Labels, RowsS, GMeans),
        close(Out)).

average_row(Row) :-
    arg(1, Row, Name),
    downcase_atom(Name, average).

%!  ratio_row(+Labels, +CSVRow, -Row) is det.
%
%   Row is row(Program, BaseTime, Cells), where each cell is one of
%   r(Ratio,Time) or na(Reason) if there is no (plausible) data.  Times over a
%   day are considered measurement errors.

ratio_row(Labels, CSVRow, row(Program, Base, Cells)) :-
    CSVRow =.. [_, Program, Base | Times],
    maplist(ratio_cell(Program, Base), Labels, Times, Cells).

ratio_cell(Program, Base, Label, Time, Cell) :-
    (   number(Base), Base > 0,
        number(Time), Time > 0
    ->  (   Time < 86400
        ->  Ratio is Time/Base,
            Cell = r(Ratio, Time)
        ;   print_message(warning, bench_implausible(Program, Label, Time)),
            Cell = na('implausible time')
        )
    ;   number(Time)
    ->  Cell = na('no result for the first system')
    ;   no_result_reason(Time, Reason),
        Cell = na(Reason)
    ).

no_result_reason(-, Reason) =>                % older CSV files
    Reason = 'n/a'.
no_result_reason(Reason0, Reason) =>
    Reason = Reason0.

row_gmean(row(_, _, Cells), GMean) :-
    cells_gmean(Cells, GMean).

col_gmean(Rows, Col, GMean) :-
    findall(Cell, (member(row(_,_,Cells), Rows), nth1(Col, Cells, Cell)),
            ColCells),
    cells_gmean(ColCells, GMean).

cells_gmean(Cells, GMean) :-
    findall(L, (member(r(R,_), Cells), L is log(R)), Logs),
    (   Logs == []
    ->  GMean = (-)
    ;   sum_list(Logs, Sum),
        length(Logs, N),
        GMean is exp(Sum/N)
    ).

%!  scale(+Options, -Scale) is det.
%
%   Scale is scale(Lo, Hi), the plot range in log2 units.  Options
%   `min` and `max` are ratios, rounded outward to powers of two.

scale(Options, scale(Lo, Hi)) :-
    option(min(Min), Options, 0.25),
    option(max(Max), Options, 8),
    must_be(ratio, Min),
    must_be(ratio, Max),
    Lo is min(-1, floor(log(Min)/log(2)+1.0e-9)),
    Hi is max(1, ceiling(log(Max)/log(2)-1.0e-9)).

:- multifile error:has_type/2.
error:has_type(ratio, X) :-
    number(X),
    X > 0.

colors([ '#257de0', '#f47230', '#00b894', '#f2a600',
         '#ee7fac', '#008a17', '#6a4ce2', '#ec4647'
       ]).

%   Geometry.  Text width is estimated as 6.5px per character for the
%   11px sans-serif font.

char_width(6.5).
plot_width(520).
gutter(44).                     % space for clipped value labels

layout(Scale, Rows, NSys, layout(Scale, X0, Bar, RowH)) :-
    char_width(CW),
    gutter(G),
    aggregate_all(max(L),
                  ( member(row(P,_,_), Rows), atom_length(P, L) ),
                  MaxL0),
    MaxL is max(MaxL0, 9),                      % "geo. mean"
    X0 is round(MaxL*CW) + 10 + G,
    Bar is max(3, min(6, 36 // NSys)),
    RowH is NSys*(Bar+1) + 6.

x(layout(scale(Lo,Hi), X0, _, _), L2, X) :-
    plot_width(W),
    C is max(Lo, min(Hi, L2)),
    X is X0 + (C-Lo)/(Hi-Lo)*W.

svg(Out, Scale, BaseLabel, Labels, Rows, GMeans) :-
    length(Labels, NSys),
    layout(Scale, Rows, NSys, Layout),
    Layout = layout(_, X0, _, RowH),
    plot_width(PW),
    gutter(G),
    Width is X0 + PW + G + 10,
    legend_lines(Labels, Width, LegendLines),
    length(LegendLines, NLegend),
    LegendY is 58,
    AxisY is LegendY + NLegend*16 + 12,
    Top is AxisY + 10,
    length(Rows, NRows),
    MeanY is Top + NRows*RowH + 12,
    Height is MeanY + RowH + 30,
    format(Out, '<svg xmlns="http://www.w3.org/2000/svg" \c
                 width="~w" height="~w" viewBox="0 0 ~w ~w" \c
                 font-family="sans-serif" font-size="11" fill="#191919">~n',
           [Width, Height, Width, Height]),
    format(Out, '<rect width="~w" height="~w" fill="#ffffff"/>~n',
           [Width, Height]),
    xml_text(BaseLabel, BaseText),
    format(Out, '<text x="10" y="20" font-size="14" font-weight="bold">\c
                 Time relative to ~w</text>~n', [BaseText]),
    format(Out, '<text x="10" y="38" fill="#666666">\c
                 Log scale; left of 1× is faster.  \c
                 Programs from https://github.com/SWI-Prolog/bench.git\c
                 </text>~n', []),
    legend(Out, LegendLines, LegendY),
    Bottom is MeanY + RowH,
    grid(Out, Layout, AxisY, Bottom),
    foldl(program_row(Out, Layout, BaseLabel-Labels), Rows, Top, _),
    SepY is MeanY - 6,
    XEnd is X0 + PW,
    format(Out, '<line x1="10" x2="~w" y1="~w" y2="~w" stroke="#999999"/>~n',
           [XEnd, SepY, SepY]),
    gmean_cells(GMeans, GCells),
    program_row(Out, Layout, BaseLabel-Labels,
                row('geo. mean', -, GCells), MeanY, _),
    format(Out, '</svg>~n', []).

gmean_cells([], []).
gmean_cells([-|T0], [na('n/a')|T]) :- !, gmean_cells(T0, T).
gmean_cells([G|T0], [r(G,-)|T]) :- gmean_cells(T0, T).

%!  legend_lines(+Labels, +Width, -Lines) is det.
%
%   Distribute the legend entries over lines   that  fit Width.  Each
%   line is a list I-Label, where I is the color index.

legend_lines(Labels, Width, Lines) :-
    findall(I-L, nth1(I, Labels, L), Entries),
    Max is Width - 20,
    fill_lines(Entries, Max, Lines).

fill_lines([], _, []) :- !.
fill_lines(Entries, Max, [Line|Lines]) :-
    fill_line(Entries, 0, Max, Line, Rest),
    fill_lines(Rest, Max, Lines).

fill_line([E|Es], X, Max, [E|Line], Rest) :-
    entry_width(E, W),
    X1 is X+W,
    (   X1 =< Max
    ;   X =:= 0
    ),
    !,
    fill_line(Es, X1, Max, Line, Rest).
fill_line(Rest, _, _, [], Rest).

entry_width(_-Label, W) :-
    char_width(CW),
    atom_length(Label, Len),
    W is round(Len*CW) + 30.

legend(Out, Lines, Y0) :-
    colors(Colors),
    forall(nth0(LineNo, Lines, Line),
           ( Y is Y0 + LineNo*16,
             foldl(legend_entry(Out, Colors, Y), Line, 10, _)
           )).

legend_entry(Out, Colors, Y, I-Label, X, X1) :-
    nth1(I, Colors, Color),
    entry_width(I-Label, W),
    X1 is X+W,
    RY is Y-9,
    TX is X+14,
    xml_text(Label, Text),
    format(Out, '<rect x="~w" y="~w" width="10" height="10" rx="2" \c
                 fill="~w"/><text x="~w" y="~w">~w</text>~n',
           [X, RY, Color, TX, Y, Text]).

grid(Out, Layout, AxisY, Bottom) :-
    Layout = layout(scale(Lo,Hi), _, _, _),
    LY0 is AxisY + 4,
    forall(between(Lo, Hi, L2),
           ( x(Layout, L2, X),
             (   L2 =:= 0
             ->  Color = '#444444'
             ;   Color = '#dddddd'
             ),
             tick_label(L2, Text),
             format(Out, '<line x1="~1f" x2="~1f" y1="~w" y2="~w" \c
                          stroke="~w"/>~n',
                    [X, X, LY0, Bottom, Color]),
             format(Out, '<text x="~1f" y="~w" text-anchor="middle" \c
                          fill="#666666">~w</text>~n',
                    [X, AxisY, Text])
           )).

tick_label(L2, Text) :-
    L2 >= 0,
    !,
    V is 2**L2,
    format(atom(Text), '~w×', [V]).
tick_label(L2, Text) :-
    V is 2**(-L2),
    format(atom(Text), '1/~w', [V]).

program_row(Out, Layout, BaseLabel-Labels, row(Program, Base, Cells),
            Y, Y1) :-
    Layout = layout(_, X0, _, RowH),
    gutter(G),
    Y1 is Y+RowH,
    NX is X0-G-6,
    NY is Y + RowH/2,
    xml_text(Program, PText),
    format(Out, '<text x="~w" y="~1f" text-anchor="end" \c
                 dominant-baseline="middle">~w</text>~n',
           [NX, NY, PText]),
    colors(Colors),
    length(Labels, NSys),
    numlist(1, NSys, Is),
    maplist(cluster_title(Program, BaseLabel-Base, Labels, Cells),
            Is, Titles),
    foldl(bar(Out, Layout, Colors, NSys, Y), Cells, Titles, 1, _).

bar(Out, Layout, Colors, NSys, Y, Cell, Title, I, I1) :-
    I1 is I+1,
    Layout = layout(scale(Lo,Hi), _, Bar, _),
    BY is Y + (I-1)*(Bar+1),
    TY is BY + Bar/2,
    FontSize is Bar+3,
    x(Layout, 0, X1),
    (   Cell = r(Ratio, _Time)
    ->  nth1(I, Colors, Color),
        L2 is log(Ratio)/log(2),
        x(Layout, L2, X2),
        XA is min(X1, X2),
        W is max(1, abs(X2-X1)),
        ratio_text(Ratio, RText),
        format(Out, '<rect x="~1f" y="~w" width="~1f" height="~w" \c
                     fill="~w"/>~n',
               [XA, BY, W, Bar, Color]),
        (   L2 > Hi
        ->  LX is X2+3,
            format(Out, '<text x="~1f" y="~1f" font-size="~w" \c
                         dominant-baseline="middle">~w</text>~n',
                   [LX, TY, FontSize, RText])
        ;   L2 < Lo
        ->  LX is X2-3,
            format(Out, '<text x="~1f" y="~1f" font-size="~w" \c
                         text-anchor="end" dominant-baseline="middle">\c
                         ~w</text>~n',
                   [LX, TY, FontSize, RText])
        ;   true
        )
    ;   Cell = na(Reason),
        LX is X1+3,
        NAFontSize is max(Bar, 6),          % must fit the bar slot
        xml_text(Reason, RText),
        format(Out, '<text x="~1f" y="~1f" font-size="~w" fill="#999999" \c
                     dominant-baseline="central">~w</text>~n',
               [LX, TY, NAFontSize, RText])
    ),
    (   I == NSys
    ->  Layout = layout(_, _, _, RowH),
        BottomY is Y+RowH
    ;   BottomY is BY+Bar+1
    ),
    hover_slot(Out, Layout, BY, BottomY, Title).

%!  hover_slot(+Out, +Layout, +Y, +BottomY, +Title) is det.
%
%   Emit an invisible rectangle that carries the tooltip.  It covers
%   the slot of a bar from the program name to the right gutter, as
%   thin bars are otherwise hard to hover.  The slot of the last system
%   of a row also covers the space between the rows.

hover_slot(Out, Layout, Y, BottomY, Title) :-
    Layout = layout(_, X0, _, _),
    gutter(G),
    plot_width(PW),
    X = 10,
    W is X0+PW+G-X,
    H is BottomY-Y,
    format(Out, '<rect x="~w" y="~w" width="~w" height="~w" \c
                 fill="#ffffff" fill-opacity="0"><title>~w</title></rect>~n',
           [X, Y, W, H, Title]).

ratio_text(Ratio, Text) :-
    (   Ratio >= 10
    ->  format(atom(Text), '~1f×', [Ratio])
    ;   format(atom(Text), '~2f×', [Ratio])
    ).

%!  cluster_title(+Program, +BaseLabel-BaseTime, +Labels, +Cells, +I,
%!                -Title) is det.
%
%   Tooltip text for the I-th bar of a  program: the program, the time
%   of the baseline system and the result   of  all other systems
%   relative to the baseline.  The   I-th  system is marked.
%   BaseTime and the times in Cells are `-` for the geometric mean row.

cluster_title(Program, BaseLabel-Base, Labels, Cells, I, Title) :-
    with_output_to(
        string(Title0),
        ( format('~w~n   ~w: ', [Program, BaseLabel]),
          (   number(Base)
          ->  format('~3f sec (base)', [Base])
          ;   Base == (-)
          ->  format('base', [])
          ;   format('~w (base)', [Base])
          ),
          forall(nth1(J, Labels, Label),
                 ( nth1(J, Cells, Cell),
                   (   J == I
                   ->  Mark = '▶ '
                   ;   Mark = '   '
                   ),
                   cell_text(Cell, Text),
                   format('~n~w~w: ~w', [Mark, Label, Text])
                 ))
        )),
    xml_text(Title0, Title).

cell_text(r(Ratio, Time), Text) =>
    speed_text(Ratio, Speed),
    (   number(Time)
    ->  format(atom(Text), '~w (~3f sec)', [Speed, Time])
    ;   Text = Speed
    ).
cell_text(na(Reason), Text) =>
    Text = Reason.

speed_text(Ratio, Text) :-
    (   Ratio =:= 1
    ->  Text = 'as fast'
    ;   Ratio > 1
    ->  ratio_text(Ratio, RText),
        format(atom(Text), '~w slower', [RText])
    ;   Inv is 1/Ratio,
        ratio_text(Inv, RText),
        format(atom(Text), '~w faster', [RText])
    ).

xml_text(Atom, Text) :-
    xml_quote_cdata(Atom, Text, utf8).


		 /*******************************
		 *            PROGRESS		*
		 *******************************/

progress(Fmt, Args, Options) :-
    option(quiet(false), Options, false),
    !,
    print_message(informational, format(Fmt, Args)).
progress(_,_,_).

progress(Goal, Fmt, Args, Options) :-
    option(quiet(false), Options, false),
    !,
    print_message(informational, progress_start(Fmt, Args)),
    (   catch(call_time(Goal, Time), Error, true)
    ->  (   var(Error)
        ->  print_message(informational, progress_end(true(Time)))
        ;   print_message(error, progress_end(Error)),
            throw(Error)
        )
    ;   print_message(error, progress_end(false)),
        fail
    ).
progress(Goal, _Fmt, _Args, _Options) :-
    call(Goal).

		 /*******************************
		 *            MESSAGES		*
		 *******************************/

:- multifile prolog:message//1.

prolog:message(bench_failed(System, Status, ErrorString)) -->
    [ 'Benchmark run for "~w" failed with ~p:'-[System, Status], nl,
      '~w'-[ErrorString]
    ].
prolog:message(bench_output(System, Line)) -->
    [ '~w: ~s'-[System, Line] ].
prolog:message(bench_no_chart(CSVFile)) -->
    [ 'No chart: comparing needs at least two systems.  Results are \c
       in ~w'-[CSVFile] ].
prolog:message(bench_implausible(Program, System, Time)) -->
    [ 'Ignoring implausible time ~w sec for ~w on ~w'-[Time, Program, System] ].
prolog:message(progress_start(List, -)) -->
    !,
    list(List), [ ' ...', flush ].
prolog:message(progress_start(Fmt, Args)) -->
    [ Fmt-Args, ' ...', flush ].
prolog:message(progress_end(true(Time))) -->
    [ at_same_line, ' done (~1f sec)'-Time.wall ].
prolog:message(progress_end(false)) -->
    [ at_same_line, ' FAILED' ].
prolog:message(progress_end(Error)) -->
    [ at_same_line, ' ERROR:', nl ],
    prolog:translate_message(Error).

list([]) --> [].
list([H|T]) --> [H], list(T).
