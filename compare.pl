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
    system/7.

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
bench(Systems, Options) :-
    maplist(known_system(Options), Systems),
    maplist(prepare_system(Options), Systems),
    maplist(bench_system(Options), Systems, CSVFiles),
    csv_file(all, CSVOut, Options),
    csv_join(CSVOut, CSVFiles, Options),
    option(output(OutFile), Options, 'bench.svg'),
    plot(CSVOut, Systems, OutFile, Options).

opt_type(speedup,          speedup,          number).
opt_type(s,                speedup,          number).
opt_type(cached,           cached,           boolean).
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

opt_help(speedup,          "Run benchmarks N times faster").
opt_help(cached,           "Use cached CSV file if it exists").
opt_help(all,              "Benchmark all known systems").
opt_help(min,              "Smallest ratio shown (default 0.25)").
opt_help(max,              "Largest ratio shown (default 8)").
opt_help(sort,             "Order of the programs (default `suite`)").
opt_help(verbose,          "Make stderr of process visible").
opt_help(quiet,            "No progress messages").
opt_help(list,             "List supported Prolog systems").
opt_help(output,           "File for (SVG) final chart (default `bench.svg`)").
opt_help(data_dir,         "Directory for intermediate files (default `data`)").
opt_help(prepare,          "Force rebuilding prepared programs").
opt_help(help(usage),      " [option ...] [system ...]").
opt_help(help(footer),
         "The chart shows the time of each system relative to the first \c
          system on a log scale").

opt_meta(speedup, 'SPEEDUP').
opt_meta(min, 'RATIO').
opt_meta(max, 'RATIO').

known_system(_Options, System) :-
    system(System),
    !.
known_system(Options, System) :-
    option(cached(true), Options),
    csv_file(System, CSVOut, Options),
    exists_file(CSVOut),
    !.
known_system(_, System) :-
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

bench_system(Options, System, CSVOut) :-
    option(cached(true), Options),
    csv_file(System, CSVOut, Options),
    exists_file(CSVOut),
    !,
    progress("Using cached results from ~w for \"~w\"",
             [CSVOut, System], Options).
bench_system(Options, System, CSVOut) :-
    csv_file(System, CSVOut, Options),
    progress(bench_system_(Options, System, CSVOut),
             "Running benchmarks for \"~w\"", [System],
             Options).

bench_system_(Options, System, CSVOut) :-
    option(speedup(Speedup), Options, 1),
    system(System, _Label, Exe, Speedup, Argv, CreateOpts, Script),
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
    thread_create(to_file(CSVOut, Out), TID2),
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

to_file(File, Stream) :-
    call_cleanup(
        setup_call_cleanup(
            open(File, write, Out),
            copy_lines(Stream, Out),
            close(Out)),
        close(Stream)).

copy_lines(In, Out) :-
    read_line_to_string(In, Line),
    (   Line == end_of_file
    ->  true
    ;   mask_line(Line)
    ->  copy_lines(In, Out)
    ;   format(Out, '~s~n', [Line]),
        copy_lines(In, Out)
    ).

mask_line("yes").                       % XSB cannot suppress this

report_failure(exit(0), _, _) :-
    !.
report_failure(Status, System, ErrorString) :-
    print_message(error, bench_failed(System, Status, ErrorString)),
    fail.

csv_file(System, File, Options) :-
    option(data_dir(Dir), Options, 'data'),
    ensure_directory(Dir),
    option(speedup(Speedup), Options, 1),
    format(atom(CSVFile), '~w-~w.csv', [System, Speedup]),
    directory_file_path(Dir, CSVFile, File).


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
		 *            PREPARE		*
		 *******************************/

prepare_system(Options, System) :-
    option(cached(true), Options),
    csv_file(System, CSVOut, Options),
    exists_file(CSVOut),
    !.
prepare_system(Options, System) :-
    directory_file_path('port/programs', System, Dir),
    directory_file_path(Dir, 'include_all.pl', InclFile),
    exists_file(InclFile),
    (   option(prepare(true), Options)
    ->  delete_directory_contents(Dir),
        fail
    ;   progress("Using existing prepared files for \"~w\"", System, Options),
        !
    ).
prepare_system(Options, System) :-
    exists_source(port/prepare/System),
    !,
    use_module(port/prepare/System, []),
    progress(System:prepare(Options),
             "Preparing scripts for \"~w\"", System, Options).
prepare_system(_, _).



		 /*******************************
		 *            JOIN CSV		*
		 *******************************/

csv_join(Out, Files, Options) :-
    progress(csv_join(Out, Files),
             "Joining CSV data into file \"~w\"", [Out],
             Options).

csv_join(Out, Files) :-
    maplist(system, Files, Systems),
    maplist(csv_read_file, Files, Data),
    pairs_keys_values(Pairs, Systems, Data),
    findall(P, distinct(P, program(Data, P)), Programs),
    maplist(make_row(Systems, Pairs), Programs, Rows),
    maplist(system_label, Systems, Labels),
    add_average(Rows, AvgRow),
    Hdr =.. [row, program | Labels],
    append([[Hdr], Rows, [AvgRow]], AllRows),
    csv_write_file(Out, AllRows, [separator(0'|)]).


system(File, System) :-
    file_base_name(File, Plain),
    file_name_extension(Base, _, Plain),
    file_base_system(Base, System).

%!  file_base_system(+Base, -System) is det.
%
%   Remove possible `-<speedup>` from Base to get the system.

file_base_system(Base, System) :-
    sub_atom(Base, B, _, A, -),
    sub_atom(Base, _, A, 0, Suffix),
    atom_number(Suffix, _),
    !,
    sub_atom(Base, 0, B, _, System).
file_base_system(System, System).


program(Data, P) :-
    member(System, Data),
    member(row(P, _, _), System),
    P \== program.

system_label(System, Label) :-
    system_property(System, vlabel(Label)),
    !.
system_label(System, System).

make_row(Systems, Pairs, Program, Row) :-
    maplist(system_time(Program, Pairs), Systems, SysTimes),
    Row =.. [row, Program | SysTimes].

system_time(Program, Pairs, System, Time) :-
    memberchk(System-Data, Pairs),
    (   memberchk(row(Program, UTime, GC), Data)
    ->  Time is UTime+GC
    ;   Time = (-)
    ).

add_average(Rows, AvgRow) :-
    Rows = [R1|_],
    functor(R1, _, Arity),
    avg(2, Arity, Rows, Avg),
    AvgRow =.. [row, 'AVERAGE' | Avg].

avg(I, Arity, Rows, [Avg|T]) :-
    I =< Arity,
    !,
    maplist(arg(I), Rows, Col0),
    exclude(=(-), Col0, Col),
    sum_list(Col, Sum),
    length(Col, Len),
    Avg is Sum/float(Len),
    I2 is I+1,
    avg(I2, Arity, Rows, T).
avg(_, _, _, []).



		 /*******************************
		 *             PLOT		*
		 *******************************/

%!  plot(+CSVFile, +Systems, +SVGFile, +Options) is det.
%
%   Write an SVG chart that shows,  for each benchmark program, the time
%   of each system relative to the first  system (the baseline) on a log2
%   scale.  Ratios outside the range  are   clipped  and  labelled with
%   their value.  The last row is the geometric mean of the ratios.  The
%   SVG only uses `<rect>`, `<line>`, `<text>` and `<title>` such that it passes
%   the sanitizers of e.g., Discourse.

plot(Input, Systems, Output, Options) :-
    progress(plot_(Input, Systems, Output, Options),
             ['Generating chart (', url(Output), ')'], -,
             Options).

plot_(Input, _Systems, Output, Options) :-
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
%   r(Ratio,Time) or `-` if there is no (plausible) data.  Times over a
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
            Cell = (-)
        )
    ;   Cell = (-)
    ).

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
    foldl(program_row(Out, Layout), Rows, Top, _),
    SepY is MeanY - 6,
    XEnd is X0 + PW,
    format(Out, '<line x1="10" x2="~w" y1="~w" y2="~w" stroke="#999999"/>~n',
           [XEnd, SepY, SepY]),
    gmean_cells(GMeans, GCells),
    program_row(Out, Layout, row('geo. mean', -, GCells), MeanY, _),
    format(Out, '</svg>~n', []).

gmean_cells([], []).
gmean_cells([-|T0], [-|T]) :- !, gmean_cells(T0, T).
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

program_row(Out, Layout, row(Program, Base, Cells), Y, Y1) :-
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
    foldl(bar(Out, Layout, Program, Base, Colors, Y), Cells, 1, _).

bar(Out, Layout, Program, Base, Colors, Y, Cell, I, I1) :-
    I1 is I+1,
    Layout = layout(scale(Lo,Hi), _, Bar, _),
    BY is Y + (I-1)*(Bar+1),
    TY is BY + Bar/2,
    FontSize is Bar+3,
    x(Layout, 0, X1),
    (   Cell = r(Ratio, Time)
    ->  nth1(I, Colors, Color),
        L2 is log(Ratio)/log(2),
        x(Layout, L2, X2),
        XA is min(X1, X2),
        W is max(1, abs(X2-X1)),
        ratio_text(Ratio, RText),
        bar_title(Program, RText, Time, Base, Title),
        format(Out, '<rect x="~1f" y="~w" width="~1f" height="~w" \c
                     fill="~w"><title>~w</title></rect>~n',
               [XA, BY, W, Bar, Color, Title]),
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
    ;   LX is X1+3,
        format(Out, '<text x="~1f" y="~1f" font-size="~w" fill="#999999" \c
                     dominant-baseline="middle">n/a</text>~n',
               [LX, TY, FontSize])
    ).

ratio_text(Ratio, Text) :-
    (   Ratio >= 10
    ->  format(atom(Text), '~0f×', [Ratio])
    ;   Ratio >= 1
    ->  format(atom(Text), '~1f×', [Ratio])
    ;   format(atom(Text), '~2f×', [Ratio])
    ).

bar_title(Program, RText, Time, Base, Title) :-
    (   number(Time)
    ->  format(atom(Title), '~w: ~w (~3f sec vs ~3f sec)',
               [Program, RText, Time, Base])
    ;   format(atom(Title), '~w: ~w', [Program, RText])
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
