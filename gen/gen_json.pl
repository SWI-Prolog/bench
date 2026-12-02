% swipl gen_json.pl -- Out [Orders]: generate the JSON document for json.pl
:- initialization(main, main).
main :-
    current_prolog_flag(argv, [Out|More]),
    ( More = [NA] -> atom_number(NA, N) ; N = 400 ),
    nb_setval(seed, 1234),
    findall(L, (doc_line(N, L0), split_line(L0, L)), Lines),
    setup_call_cleanup(open(Out, write, S),
        ( format(S, "~n% JSON document~n~n", []),
          forall(nth1(I, Lines, L), format(S, "json_line(~d, ~q).~n", [I, L])) ),
        close(S)).
doc_line(N, L) :-
    (   L = '['
    ;   between(1, N, I), order(I, Codes), ( I < N -> Sep = "," ; Sep = "" ),
        format(atom(L), "  ~s~s", [Codes, Sep])
    ;   L = ']'
    ).
order(I, Codes) :-
    rnd(3, P), ( P > 0 -> Paid = "true" ; Paid = "false" ),
    rnd(6, NI0), NI is NI0+1,
    findall(It, (between(1, NI, _), item(It)), Items), atomic_list_concat(Items, ', ', ItemsA),
    rnd(4, NT), findall(T, (between(1, NT, _), tag(T)), Tags0), sort(Tags0, Tags),
    findall(Q, (member(T, Tags), format(atom(Q), "\"~w\"", [T])), TQ), atomic_list_concat(TQ, ', ', TagsA),
    name_str(Name), country(C), rnd(5, D),
    ( D =:= 0 -> Disc = ", \"discount\": 10" ; D =:= 1 -> Disc = ", \"discount\": 2.5" ; Disc = "" ),
    ( rnd(4, 0) -> Note = "null" ; note(Note) ),
    rnd(90000, Zip0), Zip is Zip0+10000,
    format(codes(Codes),
           "{\"id\": ~d, \"paid\": ~s, \"customer\": {\"name\": \"~s\", \"address\": {\"street\": \"~s\", \"zip\": \"~d\", \"country\": \"~w\"}}, \"items\": [~w], \"tags\": [~w], \"note\": ~s~s}",
           [I, Paid, Name, Name, Zip, C, ItemsA, TagsA, Note, Disc]).
item(It) :-
    rnd(40, S), rnd(9, Q0), Q is Q0+1, rnd(20000, P0), P1 is P0+99,
    IP is P1 // 100, FP is P1 mod 100,
    ( rnd(3, 0) -> format(atom(Price), "~d", [IP]) ; format(atom(Price), "~d.~|~`0t~d~2+", [IP, FP]) ),
    format(atom(It), "{\"sku\": \"SKU-~|~`0t~d~3+\", \"qty\": ~d, \"price\": ~w}", [S, Q, Price]).
tag(T) :- rnd(10, I), nth0(I, [gift, express, fragile, bulk, promo, repeat, vip, b2b, eu, "x\\\"y"], T).
country(C) :- rnd(8, I), nth0(I, ['NL','DE','FR','BE','UK','ES','IT','SE'], C).
name_str(Name) :-
    Syl = [ka,ri,mo,an,el,to,su,na,vi,lo,de,ba,ji,ro,te,ly], rnd(2, N0), N is N0+2,
    findall(X, (between(1, N, _), rnd(16, J), nth0(J, Syl, X)), Xs), atomic_list_concat(Xs, A),
    atom_codes(A, [C0|Cs]), C1 is C0-32, ( rnd(6, 0) -> Extra = "\\u00e9" ; Extra = "" ),
    format(codes(Name), "~s~s", [[C1|Cs], Extra]).
note(Note) :- rnd(4, I), nth0(I, ["\"leave at door\"", "\"call first\\nthen ring\"", "\"fragile \\/ glass\"", "\"\\u2603 winter\""], Note).
rnd(Max, R) :-
    nb_getval(seed, S0), S is (S0*1103515245+12345) mod 2147483648, nb_setval(seed, S),
    R is (S >> 8) mod Max.
split_line(L0, L) :-
    atomic_list_concat(Parts, '"items": ', L0),
    (   Parts = [A, B]
    ->  (   L = A
        ;   atom_concat('    "items": ', B, L)
        )
    ;   L = L0
    ).
