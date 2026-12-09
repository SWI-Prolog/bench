/*  GNU Prolog driver for native code, compiled by gplc.  See
    gprolog-native.sh.  The speedup factor is the first argument.
*/

:- include(gprolog).

:- initialization(main).

main :-
    argument_value(1, A),
    (   A == verify
    ->  verify_all
    ;   number_atom(F, A),
        run(F)
    ).

% eval.pl has a development helper that calls time/1.  It is not used,
% but gplc needs all called predicates to exist.

time(Goal) :-
    call(Goal).
