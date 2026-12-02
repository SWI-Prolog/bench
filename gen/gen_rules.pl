% swipl gen_rules.pl -- Out [People]: generate the base triples for rules.pl
:- initialization(main, main).
main :-
    current_prolog_flag(argv, [Out|More]),
    ( More = [NA] -> atom_number(NA, N) ; N = 364 ),
    nb_setval(seed, 4711),
    setup_call_cleanup(open(Out, write, S), gen(S, N), close(S)).
syll([ka,ri,mo,an,el,to,su,na,vi,lo,de,ba,ji,ro,te,ly]).
gen(S, N) :-
    format(S, "~n% Base triples~n~n", []),
    forall(schema(Sub, P, O), fact(S, Sub, P, O)),
    forall(between(0, N, I), person(S, I)),
    forall(between(0, 11, I), org(S, I)).
schema('ex:Man', 'rdfs:subClassOf', 'ex:Person').
schema('ex:Woman', 'rdfs:subClassOf', 'ex:Person').
schema('ex:Person', 'rdfs:subClassOf', 'ex:Agent').
schema('ex:Agent', 'rdfs:subClassOf', 'owl:Thing').
schema('ex:Adult', 'rdfs:subClassOf', 'ex:Person').
schema('ex:Senior', 'rdfs:subClassOf', 'ex:Adult').
schema('ex:Organisation', 'rdfs:subClassOf', 'ex:Agent').
schema('ex:City', 'rdfs:subClassOf', 'ex:Place').
schema('ex:Country', 'rdfs:subClassOf', 'ex:Place').
schema('ex:hasFather', 'rdfs:subPropertyOf', 'ex:hasParent').
schema('ex:hasMother', 'rdfs:subPropertyOf', 'ex:hasParent').
schema('ex:hasParent', 'rdfs:subPropertyOf', 'ex:hasAncestor').
schema('ex:hasAncestor', 'rdf:type', 'owl:TransitiveProperty').
schema('ex:locatedIn', 'rdf:type', 'owl:TransitiveProperty').
schema('ex:hasSibling', 'rdf:type', 'owl:SymmetricProperty').
schema('ex:hasParent', 'owl:inverseOf', 'ex:hasChild').
schema('ex:hasParent', 'rdfs:domain', 'ex:Person').
schema('ex:hasParent', 'rdfs:range', 'ex:Person').
schema('ex:worksFor', 'rdfs:domain', 'ex:Person').
schema('ex:worksFor', 'rdfs:range', 'ex:Organisation').
schema('ex:locatedIn', 'rdfs:range', 'ex:Place').
schema('ex:age', 'rdfs:domain', 'ex:Person').
person(S, I) :-
    pname(I, P),
    ( I mod 2 =:= 0 -> C = 'ex:Man' ; C = 'ex:Woman' ),
    fact(S, P, 'rdf:type', C),
    depth(I, D), rnd(15, R), Age is 95 - D*18 + R,
    ( Age > 0 -> fact(S, P, 'ex:age', Age) ; true ),
    name_lit(G), fact(S, P, 'ex:givenName', G),
    (   I > 0
    ->  Parent is (I-1)//3, pname(Parent, PP),
        ( Parent mod 2 =:= 0 -> Rel = 'ex:hasFather' ; Rel = 'ex:hasMother' ),
        fact(S, P, Rel, PP)
    ;   true
    ),
    ( I < 4 -> name_lit(F), fact(S, P, 'ex:familyName', F) ; true ),
    ( Age >= 20, Age < 70, rnd(3, W), W > 0 -> rnd(12, O), oname(O, ON), fact(S, P, 'ex:worksFor', ON) ; true ).
org(S, I) :-
    oname(I, O), fact(S, O, 'rdf:type', 'ex:Organisation'),
    C is I mod 4, atom_concat('ex:city', C, CN), fact(S, O, 'ex:locatedIn', CN),
    K is C mod 2, atom_concat('ex:region', K, RN), fact(S, CN, 'ex:locatedIn', RN),
    fact(S, RN, 'ex:locatedIn', 'ex:country').
depth(0, 0) :- !.
depth(I, D) :- P is (I-1)//3, depth(P, D0), D is D0+1.
pname(I, P) :- atom_concat('ex:p', I, P).
oname(I, P) :- atom_concat('ex:org', I, P).
name_lit(lit(Codes)) :-
    syll(Ss), length(Ss, L), rnd(3, N0), N is N0+2,
    findall(X, (between(1, N, _), rnd(L, J), nth0(J, Ss, X)), Xs),
    atomic_list_concat(Xs, A), atom_codes(A, [C0|Cs]), C1 is C0-32, Codes0 = [C1|Cs],
    ( rnd(10, 0) -> append(Codes0, [0'", 0'x], Codes) ; Codes = Codes0 ).
fact(S, Sub, P, O) :- format(S, "fact(~q, ~q, ~q).~n", [Sub, P, O]).
rnd(Max, R) :-
    nb_getval(seed, S0), S is (S0*1103515245+12345) mod 2147483648, nb_setval(seed, S),
    R is (S >> 8) mod Max.
