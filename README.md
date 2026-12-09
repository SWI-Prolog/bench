# SWI-Prolog benchmark suite

This set of benchmarks started as the   `van Roy' benchmarks for Prolog.
They are designed to cover a large   number of aspects, both small-scale
and large(r) scale programs. All benchmarks are pure Prolog; i.e., there
are no constraints, etc. Another problem  with   this  data  is that the
programs are rather old, generally not  using modern libraries and often
avoiding GC because some old implementations   did  not provide it. Also
many todays application manage a lot of text, often using atoms. None of
the benchmarks is concerned with that.

Each test is a non-modular program  that   provides  a  predicate top/0
that runs the benchmark and verify/0  that   checks  its answer. The
driver run.pl loads all programs in  their   own  module. I modified
most of the driver. The toplevel  is run(+Factor). Each test is
callibrated to be run approximately  the   same  time. Factor scales the
number of iterations. Factor=1 is callibrated for 1 second per benchmark
on  an  AMD3950X,  SWI-Prolog  8.5.2,  GCC-11  using  CMake  build  type
`RelWithDebInfo`

In addition to the `van Roy'   benchmarks,  various benchmarks have been
added to extend the coverage of  this   benchmark  set. Good coverage is
important to maximize the benefits of Program Guided Optimization (PGO).
See CMAKE.md, CMAKE_BUILD_TYPE=PGO

## Running

To run  the benchmark  suite with SWI-Prolog,  simply run  the command
below.  The benchmarks  are calibrated to take about 1  second each on
SWI-Prolog 8.5.2.   You can  speedup the run  using `--speedup=Times`,
e.g.

    swipl run.pl --speedup=10

Each program defines verify/0, which runs the benchmark once and checks
its answer.  To check all answers rather than timing the programs, run

    swipl run.pl --verify

On other systems that load `run.pl`, call verify_all/0.  To verify
other systems, use `compare.pl` (see below), e.g.

    swipl compare.pl --verify swipl xsb scryer

This prints a table with  the  result   of  each  program on each system,
followed by the reasons why some  programs   were  not run on some
systems.  It exits with status 1 if a program fails or raises an error.
The scripts that prepare the other  ports   (see  _Porting_)  run
verify/0 as well, so a program that computes a wrong answer on such a
system is reported as "failed port test".

To create a chart comparing multiple systems run e.g.

    swipl compare.pl --speedup=10 swi gprolog

Any number of systems may be  specified.  Use `swipl compare.pl -l` to
see the available  systems and the _Porting_ section  below for adding
systems.  The  results are  saved into  `bench.svg`.  This chart shows
for each program  the time of each system  relative to the first system
on a log scale, followed by the  geometric mean of these ratios.  Ratios
outside the range set by `--min` and `--max` (default 1/4 ... 8) are
clipped and labelled with their value.  The  SVG is self-contained and
can be uploaded to e.g. Discourse.  Hovering over a program shows the
time of the first system and the speed of all other systems relative
to it, marking the system under the mouse.  Use the command below for
other options.

    swipl compare.pl --help

The results of each system are cached  in `data/<system>-<speedup>.csv`.
A system with cached results is not run again, so you can add a system
to an existing comparison cheaply.  Use `--renew` to run all given
systems again, or delete the CSV file of a system to rerun only that
one.

The ported systems (see _Porting_) use prepared copies of the programs.
These are prepared again if they are older than the programs or the
port scripts.  Use `--prepare` to prepare them again regardless; this
only prepares the given systems and does not run the benchmarks, e.g.

    swipl compare.pl --prepare xsb scryer

Slow systems may be run with a  higher   speedup  using `system@speedup`,
e.g.

    swipl compare.pl --renew scryer@5

Results obtained with different speedups  can   be  combined:  when
joining, times are scaled to  speedup  1   using  the  iteration counts
from `programs.pl`.  The chart labels systems that were not run at
speedup 1.  Without an explicit speedup (`@N` or `--speedup`),
`compare.pl` uses the cached results  with   the  smallest speedup, i.e.,
the most accurate ones.  With an explicit speedup, it uses cached
results only if they are at least as accurate and runs the system
otherwise.  The joined results are in `data/all.csv`.

If a system has no result for a program, the chart and `data/all.csv`
show why:

  - A missing feature, such as "no tabling".  Programs declare the
    features they need using program_condition/2 in `programs.pl`.
    `systems.pl` lists the features each system lacks
    (system_lacks/2) and gives reasons for individual programs, such as
    a known bug (system_excludes/3).
  - "failed port test" if the program is not in the system's
    `port/programs/<system>` because it failed the test while preparing.
  - "failed during run" otherwise: the program failed or raised an
    error while benchmarking.

### Getting reliable timings

By default, `compare.pl` runs  the  suite   5  times  for each system and
uses, for each program, the fastest  run   (time  +  GC).  The runs are
interleaved: each round runs all  systems  once,   such  that a change in
machine conditions affects all systems  alike.   Use  `--bestof=N` to
change the number of rounds; `--bestof=1` runs each system once.

On Linux, `--cpu=CPU` pins the benchmark  processes   to  the given CPU
using `taskset`.  This avoids migration   between cores, but does not
keep other processes off that core.  The   script `isolated.sh` does the
latter without rebooting:

    ./isolated.sh [option ...] [system ...]
    CPU=5 NOTURBO=1 ./isolated.sh --bestof=3 swipl swipl-stable

The script re-executes itself as root using `sudo`, so it asks for
your password only at the start and long (overnight) runs can restore
the settings without asking again.  It

  - Restricts `system.slice`, `user.slice` and `init.scope` to all CPUs
    except `CPU` (default 7) and its SMT siblings.
  - Sets the cpufreq governor of all CPUs to `performance`.
  - With `NOTURBO=1`, disables CPU boost.
  - Runs `swipl compare.pl --cpu=CPU` with the given arguments as the
    calling user, in a separate slice that may only use the reserved
    CPUs.
  - Restores all settings when done, also after an error or Ctrl-C.

The original settings are saved in `/run/isolated-bench.state` before
anything is changed.  If the script is killed or restoring fails, the
file remains: the next run then restores the saved settings rather
than the current ones, and `./isolated.sh --restore` only restores
them.

This requires systemd with cgroup v2.  Kernel threads and interrupts
may still use the reserved core.  For full isolation, boot with
`isolcpus`, `nohz_full` and `rcu_nocbs` for these CPUs.

### Adding systems ad-hoc

You may want to add versions of your systems for analysis.  In that
case, create a file `extra.pl`, adding e.g. the content below.  Next
run as

    swipl extra.pl compare.pl [option...] [system...]

```
:- multifile
    compare:system/7.

compare:system('swipl-here',
       'SWI-Prolog (../build.pgo/src/swipl, -O)',
       '../build.pgo/src/swipl',
       Speedup,
       ['-O', 'run.pl' | Args],
       [],
       "") :-
    (   Speedup == verify               % swipl compare.pl --verify
    ->  Args = ['--verify', '--csv']
    ;   Args = ['--csv', '--speedup', Speedup]
    ).
```


## Porting

The  current version  runs on  SWI-Prolog, YAP,  SICStus Prolog,  Ciao
lang, Scryer Prolog, GNU-Prolog, XSB, Trealla Prolog and ECLiPSe.  To get
the actual  list, run this command  to get the system  identifiers and
their version.

    swipl compare.pl -l

GNU-Prolog is available as `gprolog`, which consults the programs, and
`gprolog-native`, which compiles them to native code using `gplc`.
The executable is (re)compiled by `port/run/gprolog-native.sh` when
the programs or the driver change.

There are two routes for running the benchmarks.

  - For  systems with a  Quintus-derived module systems,  `run.pl` can
    usually  deal with  loading and  configuring the  benchmark suite.
    Currently this supports SWI-Prolog, YAP and SICStus Prolog.

  - For  other  systems we  use `tools/modularize.pl`  to qualify  all
    local predicates with  their file (base name), such  that they can
    be   loaded    into   the   same   Prolog    instance.    We   add
    `ports/prepare/<system>.pl` to call the modularization, test which
    benchmarks can  be loaded  and executed on  the target  system and
    finally generate  a file  that includes all  tests and  provides a
    predicate has_program/1 that provides  all programs that have been
    loaded.      The     prepared     system     is     created     in
    `port/programs/<system>`

	Next, we  provide `port/run/<system>.pl` that loads  the above and
	provides `run(Factor)`  which runs  all benchmarks and  writes the
	CSV output.

When using the second route, proceeds as follows.  First, run

    swipl port/tools/modularize.pl --dir=port/programs/<system> \
		  --include-all=include_all.pl programs/*.pl

Next, you should  have `port/programs/<system>/include_all.pl`.  Tweak
to  get  this running  on  the  target  system  such that  e.g.,  this
benchmark runs:

    ?- 'qsort:top'.

After loading the file, has_program/1  should succeed for every Prolog
that can  be loaded.  Once you  know how to  do that, copy one  of the
`port/prepare/<system>.pl` files.  Most contain code that

  - Call modularize.pl correctly to get the proper programs
  - Evaluate whether a benchmark can be loaded.
  - Generate `include_all.pl` to only include the benchmarks we
    can run.

Now,  copy   and  edit   `port/run/<system>.pl`  and   finally  extend
`systems.pl` to include the new system.  The driver provides `run(Factor)`
and, by including `port/run/verify.pl` and defining run_verify/1, also
verify_all/0 for `compare.pl --verify`.


## Programs modelled after real code

The programs below were added in 2026.  Unlike the classic programs,
they are modelled after patterns found in a survey of real Prolog code
(see `doc/vm/guards.md` in swipl-devel): clause selection on head
arguments followed by type tests and a cut, wide fact tables, many small
dispatch predicates and enough data to keep the garbage collector busy.
They are larger than the classic programs, use only ISO built-ins and
embed their input as facts.  Each program checks its result against a
checksum and raises an exception if the result is wrong.

  - `reader.pl` tokenises and parses about 3,900 lines of Prolog source
    (SWI-Prolog and DEC-10 library files, embedded as text_line/2) using
    an operator precedence parser with its own operator table.
  - `xref.pl` cross-references 3,750 clauses of 30 SWI-Prolog library
    files (embedded as src/2): directives, DCG translation, body walking
    through control structures and meta-predicates, AVL trees, call
    resolution and dead code detection.
  - `nlp.pl` tokenises 50 English sentences, analyses the words using a
    lexicon and suffix rules, parses them with a left-corner parser using
    a unification grammar with open feature structures, ranks the parses
    with a feature model and evaluates their logical forms against a
    database of about 2,500 facts.
  - `writer.pl` writes the same 3,750 clauses as text in the style of
    portray_clause/1: variable naming, operators and parentheses,
    quoting, spacing between tokens and layout of control structures.
  - `rules.pl` is a forward chaining reasoner in the style of EYE: it
    computes the RDFS/OWL-like closure of a family database using
    semi-naive evaluation over persistent AVL indexes, with built-ins,
    negation and blank nodes, and serialises the result as N-Triples.
  - `meta.pl` is a meta-interpreter in the style of s(CASP): ancestor
    based loop checking, negation as failure and proof trees, running
    graph search, naive reverse, n-queens, a type checker and a planner.
  - `chrlike.pl` contains the leq, primes and gcd CHR programs, compiled
    by hand to Prolog in the style of the CHR compiler output.
  - `json.pl` parses a JSON document of 300 orders, computes a report,
    normalises the document and writes both as indented JSON.
  - `compiler.pl` compiles programs in a small Pascal-like language
    (tokenizer, recursive descent parser, checker, code generation,
    peephole optimiser, assembler) and runs them on a stack machine.
  - `symbolic.pl` differentiates and simplifies expressions and does
    sparse polynomial arithmetic, evaluated modulo a prime.
  - `datastruct.pl` runs Dijkstra, Kruskal, BFS and a topological sort
    on red-black trees, pairing heaps, union-find and ordered sets in
    the style of the SWI-Prolog libraries.

The embedded data is generated by the scripts in `gen/`:

    swipl gen/gen_text.pl -- text.pl File ...	% reader input
    swipl gen/gen_src.pl -- src.pl Lib ...	% xref input
    swipl gen/gen_nlp.pl -- db.pl		% nlp lexicon, database, model
    swipl gen/gen_rules.pl -- db.pl		% rules base triples
    swipl gen/gen_json.pl -- doc.pl		% json document
    swipl gen/gen_bigpas.pl -- gen/minipas/big.pas	% compiler input
    swipl gen/gen_compiler.pl -- progs.pl gen/minipas	% compiler programs

`writer.pl` uses the data of `xref.pl`.  In both, the one 64-bit
integer of the original source is replaced by 2147483647 because XSB
and GNU Prolog cannot represent it.  Fractions are written as q(N,D)
rather than N/D because SWI-Prolog may read 1/3 as a rational number.

Except for `fib`, `perfect` and `symbolic`, the programs keep integers
below 2^60, the limit of GNU Prolog.  The random generators compute
`(S*1103515245+12345) mod 2^31` in two parts for this reason.

YAP 6.5 crashes on several of these programs while expanding its stacks.
Start it with a large initial stack (`yap -s 1000000`).  With that,
only `writer` still fails on YAP.

The data is written such that any Prolog system can read it, regardless
of the operators it defines.  `port/tools/modularize.pl` writes facts the
same way and uses only ISO operators otherwise.

## Legal status

Most of these benchmarks have been written  and shared within the Prolog
community for a very long  time.  Unfortunately   many  of  them have no
official claim that they can  be   redistributed  under established open
source conditions. Note that these files  are   not  part  of any binary
distribution and are only  used  for   drive  PGO  optimization.  Binary
distributions are thus __not__ legally affected by these files.


### Non-free

The following programs  lack  explicit   clear  conditions  that  allows
redistribution.

Source packages that wish to be sure   to  only distribute material that
complies with open source standards  may   remove  these files using the
command below.

    rm $(grep '^\s*- [a-z0-9_]*\.pl' README.md | awk '{print $2}')

  - boyer.pl
  - browse.pl
  - crypt.pl
  - fast_mu.pl
  - flatten.pl
  - fib.pl
  - meta_qsort.pl
  - mu.pl
  - nand.pl
  - perfect.pl
  - pingpong.pl
  - poly_10.pl
  - prover.pl
  - queens_8.pl
  - queens_clpfd.pl
  - reducer.pl
  - sendmore.pl
  - simple_analyzer.pl
  - tak.pl
  - unify.pl
  - zebra.pl
