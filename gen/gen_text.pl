% swipl gen_text.pl Out File ...   -- emit text_line(N, 'Line'). facts
:- initialization(main, main).
main :-
    current_prolog_flag(argv, [Out|Files]),
    setup_call_cleanup(open(Out, write, S),
                       ( format(S, "~n% Source text: ~w~n~n", [Files]),
                         foldl(emit(S), Files, 1, _) ),
                       close(S)).
emit(S, File, N0, N) :-
    read_file_to_codes(File, Codes, []),
    split_string(Codes, "\n", "", Lines0),
    ( append(Lines, [""], Lines0) -> true ; Lines = Lines0 ),
    foldl(line(S), Lines, N0, N).
line(S, L, N0, N) :-
    atom_string(A, L),
    format(S, "text_line(~d, ~q).~n", [N0, A]),
    N is N0+1.
