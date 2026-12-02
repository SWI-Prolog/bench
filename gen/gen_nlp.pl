% swipl gen_nlp.pl -- Out : generate the nlp lexicon roots and database
:- initialization(main, main).
nouns([man,woman,boy,girl,dog,cat,bird,horse,cow,telescope,park,garden,house,book,ball,bone,
       table,chair,tree,river,city,car,box,letter,key,apple,cake,student,teacher,farmer,
       hill,field,shop,bag,hat,picture,friend,child]).
names([john,mary,sue,bill,peter,anna,tom,lisa,max,emma]).
adjs([old,young,big,small,red,green,happy,sad,tall,short,fast,slow,quiet,loud,new]).
verbs([see-trans,like-trans,chase-trans,own-trans,read-trans,eat-trans,find-trans,
       buy-trans,carry-trans,watch-trans,love-trans,hate-trans,visit-trans,
       sleep-intrans,run-intrans,walk-intrans,laugh-intrans,cry-intrans,bark-intrans,
       give-ditrans,send-ditrans,show-ditrans]).
irregular([saw-see,ate-eat,found-find,bought-buy,gave-give,sent-send,ran-run,slept-sleep,
           read-read]).
main :-
    current_prolog_flag(argv, [Out]),
    setup_call_cleanup(open(Out, write, S), gen(S), close(S)).
gen(S) :-
    nouns(Ns), names(PNs), adjs(As), verbs(Vs), irregular(Is),
    format(S, "~n% Lexicon roots~n~n", []),
    forall(member(N, Ns), format(S, "noun(~q).~n", [N])),
    forall(member(A, As), format(S, "adjective(~q).~n", [A])),
    forall(member(V-C, Vs), format(S, "verb(~q, ~q).~n", [V, C])),
    forall(member(F-R, Is), format(S, "irregular(~q, ~q, v, [vform=past|_]).~n", [F, R])),
    forall(member(F-R, [children-child, men-man, women-woman]), format(S, "irregular(~q, ~q, n, [num=pl|_]).~n", [F, R])),
    forall(member(P, PNs), format(S, "pn(~q, person).~n", [P])),
    % entities
    nb_setval(seed, 12345),
    findall(E-T, ( member(T, Ns), between(1, 4, I), atomic_list_concat([T, I], '_', E) ), Ents0),
    findall(P-man, member(P, PNs), PEnts),
    append(PEnts, Ents0, Ents),
    length(Ents, NE),
    format(S, "~n% Database: ~d entities~n~n", [NE]),
    forall(member(E-T, Ents), format(S, "isa(~q, ~q).~n", [E, T])),
    forall(( member(E-_, Ents), member(A, As), rnd(100, R), R < 25 ),
           format(S, "prop(~q, ~q).~n", [E, A])),
    include(agent, Ents, Agents),
    forall(( member(V-trans, Vs), between(1, 150, _), pick(Agents, X-_), pick_obj(Agents, Ents, Y) ),
           format(S, "rel(~q, ~q, ~q).~n", [V, X, Y])),
    forall(( member(V-intrans, Vs), member(X-_, Agents), rnd(100, R), R < 40 ),
           format(S, "rel(~q, ~q, none).~n", [V, X])),
    forall(( member(V-ditrans, Vs), between(1, 100, _), pick(Agents, X-_), pick(Agents, Y-_), pick(Ents, Z-_) ),
           format(S, "rel(~q, ~q, ~q, ~q).~n", [V, X, Y, Z])),
    forall(( member(P, [with,in,on,near,under,behind,from,to,of,at]), between(1, 80, _),
             pick(Ents, X-_), pick(Ents, Y-_) ),
           format(S, "loc(~q, ~q, ~q).~n", [X, P, Y])),
    gen_weights(S).
rnd(Max, R) :-
    nb_getval(seed, S0), S is (S0*1103515245+12345) mod 2147483648, nb_setval(seed, S),
    R is (S >> 8) mod Max.
pick(L, X) :- length(L, N), rnd(N, I), nth0(I, L, X).

agent(_-T) :- memberchk(T, [man,woman,boy,girl,student,teacher,farmer,friend,child,dog,cat,bird,horse,cow]).
pick_obj(Agents, Ents, Y) :- rnd(2, R), ( R =:= 0 -> pick(Agents, Y-_) ; pick(Ents, Y-_) ).
gen_weights(S) :-
    format(S, "~n% Disambiguation model~n~n", []),
    forall(member(R-W, [top-[s,punct]-2, top-[s]-(-1), np-[det,nbar]-3, np-[nbar]-(-2), np-[np,relcl]-1,
                       nbar-[nbar,pp]-(-1), nbar-[ap,nbar]-1, vp-[vp,pp]-2, vp-[v,np]-3, vp-[v,np,np]-1,
                       vp-[aux,vp]-1, vp-[aux,ap]-1, vp-[aux,np]-(-1), vp-[aux,pp]-1, s-[np,vp]-4, s-[s,conj,s]-(-2)]),
           ( R = M-Ds, format(S, "rule_weight(~q, ~q, ~q).~n", [M, Ds, W]) )),
    forall(member(T-W, [np-(-1), nbar-(-2), vp-(-1), pp-(-1), s-(-3)]),
           format(S, "depth_weight(~q, ~q).~n", [T, W])),
    nouns(Ns), verbs(Vs),
    Preps = [with,in,on,near,under,behind,from,to,of,at],
    forall(( member(V-_, Vs), member(P, Preps), rnd(100, R), R < 40, rnd(9, W0), W is W0-4 ),
           format(S, "dep_weight(vp, ~q, ~q, ~q).~n", [V, P, W])),
    forall(( member(N, Ns), member(P, Preps), rnd(100, R), R < 40, rnd(9, W0), W is W0-4 ),
           format(S, "dep_weight(nbar, ~q, ~q, ~q).~n", [N, P, W])),
    forall(( member(P, Preps), member(N, Ns), rnd(100, R), R < 30, rnd(5, W0), W is W0-2 ),
           format(S, "dep_weight(pp, ~q, ~q, ~q).~n", [P, N, W])),
    forall(( member(N, Ns), rnd(100, R), R < 50, rnd(5, W0), W is W0-2 ),
           format(S, "lex_weight(~q, n, ~q).~n", [N, W])).
