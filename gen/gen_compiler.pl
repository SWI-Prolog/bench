% swipl gen_compiler.pl -- Out Dir: embed the programs of Dir as program_line/3
:- initialization(main, main).
main :-
    current_prolog_flag(argv, [Out, Dir]),
    Progs = [big, sieve, fib, sort, queens, collatz, matrix],
    setup_call_cleanup(open(Out, write, S),
        ( format(S, "~n% Programs~n", []),
          forall(member(P, Progs),
                 ( format(S, "~n", []),
                   format(atom(F), "~w/~w.pas", [Dir, P]),
                   read_file_to_string(F, Str, []),
                   split_string(Str, "\n", "", Lines0),
                   ( append(Lines, [""], Lines0) -> true ; Lines = Lines0 ),
                   forall(nth1(I, Lines, L), (atom_string(A, L), format(S, "program_line(~q, ~d, ~q).~n", [P, I, A]))) )) ),
        close(S)).
