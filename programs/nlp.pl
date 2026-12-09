/*  nlp: parse and answer English sentences.

    Benchmark for the SWI-Prolog benchmark suite.  Copyright (c) 2026,
    SWI-Prolog Solutions b.v.  BSD-2-Clause license.

    A small natural language system in the style of Alpino, chat80 and
    APE.  It tokenises sentences, analyses words using a lexicon and
    suffix rules, and parses the words with a left-corner parser using a
    unification grammar with open feature structures and a link table.
    Every parse produces a logical form, which is evaluated against a
    database of facts.  The program counts the parses and answers of all
    sentences and checks a checksum over them.

    The code uses the typical patterns of such systems: wide lexicon
    tables with several entries per word, feature structure unification
    by type tests (var/1, atomic/1, compound/1) and cuts, lexical lookup
    that fails on the second argument, and query evaluation using
    findall/3 over the database.  Only ISO builtins are used.
*/

top :-
    sentences(Ss),
    process_sentences(Ss, 0, Sum),
    expected(Sum0),
    (   Sum =:= Sum0
    ->  true
    ;   throw(error(checksum(nlp, Sum), _))
    ).

%   top/0 checks the answer of the benchmark.

verify :- top.

process_sentences([], Sum, Sum).
process_sentences([S|Ss], Sum0, Sum) :-
    process_sentence(S, Parses, Answers),
    Sum1 is (Sum0*31 + Parses*101 + Answers) mod 1000000007,
    process_sentences(Ss, Sum1, Sum).

sentences(Ss) :-
    findall(S, sentence(S), Ss).

%   process_sentence(+Atom, -Parses, -Answers)

process_sentence(Sentence, NParses, NAnswers) :-
    tokenise(Sentence, Words),
    lookup_words(Words, Lattice),
    findall(LF-Tree, parse_sentence(Lattice, LF, Tree), Parses),
    length_of(Parses, NParses),
    rank_parses(Parses, Ranked),
    answers(Ranked, 0, NAnswers).

answers([], N, N).
answers([Score-LF|LFs], N0, N) :-
    simplify(LF, LF1),
    findall(A, answer(LF1, A), As),
    length_of(As, NA),
    N1 is N0 + NA + abs(Score) mod 7,
    answers(LFs, N1, N).

length_of(List, Len) :-
    length_of(List, 0, Len).

length_of([], N, N).
length_of([_|T], N0, N) :-
    N1 is N0+1,
    length_of(T, N1, N).

		 /*******************************
		 *           TOKENISER		*
		 *******************************/

%   tokenise(+Atom, -Words)
%
%   Split a sentence into words: lower case atoms, numbers and the
%   punctuation marks '?' and '.'.

tokenise(Atom, Words) :-
    atom_codes(Atom, Codes),
    words(Codes, Words).

words([], []).
words([C|Cs], Words) :-
    word_char_type(C, Type),
    words(Type, C, Cs, Words).

words(space, _, Cs, Words) :-
    words(Cs, Words).
words(alpha, C, Cs, [W|Words]) :-
    alpha_chars(Cs, Chars, Rest),
    lower(C, L),
    atom_codes(W, [L|Chars]),
    words(Rest, Words).
words(digit, C, Cs, [N|Words]) :-
    digit_chars(Cs, Ds, Rest),
    number_codes(N, [C|Ds]),
    words(Rest, Words).
words(punct, C, Cs, [P|Words]) :-
    atom_codes(P, [C]),
    words(Cs, Words).

word_char_type(C, space) :- C =< 32, !.
word_char_type(C, alpha) :- C >= 0'a, C =< 0'z, !.
word_char_type(C, alpha) :- C >= 0'A, C =< 0'Z, !.
word_char_type(0'\', alpha) :- !.
word_char_type(C, digit) :- C >= 0'0, C =< 0'9, !.
word_char_type(_, punct).

alpha_chars([C|Cs], [L|Ls], Rest) :-
    (   C >= 0'a, C =< 0'z
    ;   C >= 0'A, C =< 0'Z
    ;   C =:= 0'-
    ),
    !,
    lower(C, L),
    alpha_chars(Cs, Ls, Rest).
alpha_chars(Rest, [], Rest).

digit_chars([C|Cs], [C|Ds], Rest) :-
    C >= 0'0, C =< 0'9,
    !,
    digit_chars(Cs, Ds, Rest).
digit_chars(Rest, [], Rest).

lower(C, L) :-
    C >= 0'A, C =< 0'Z,
    !,
    L is C + 0'a - 0'A.
lower(C, C).

		 /*******************************
		 *          MORPHOLOGY		*
		 *******************************/

%   lookup_words(+Words, -Lattice)
%
%   Lattice is a list w(Word, Cats) holding all categories of each word.

lookup_words([], []).
lookup_words([W|Ws], [w(W, Cats)|Lattice]) :-
    findall(Cat, word(W, Cat), Cats),
    (   Cats == []
    ->  throw(error(unknown_word(W), _))
    ;   true
    ),
    lookup_words(Ws, Lattice).

%   word(+Word, -Cat)
%
%   Cat is a category for Word: cat(Type, FS, Sem).  Words are closed
%   class words, uninflected roots, irregular forms or are derived from
%   a root by a suffix rule.

word(W, Cat) :-
    number(W),
    !,
    Cat = cat(num, [num=pl|_], W).
word(W, cat(Type, FS, Sem)) :-
    lex(W, Type, FS, Sem).
word(W, cat(Type, FS, Sem)) :-
    root(W, Type, FS, Sem),
    bare_form(Type, FS).
word(W, cat(Type, FS, Sem)) :-
    irregular(W, Root, Type, Feats),
    root(Root, Type, FS, Sem),
    unify_fs(FS, Feats).
word(W, cat(Type, FS, Sem)) :-
    atom(W),
    atom_codes(W, Codes),
    suffix_rule(SuffixA, AddA, Type, Feats),
    atom_codes(SuffixA, Suffix),
    split_suffix(Codes, Suffix, StemCodes),
    atom_codes(AddA, Add),
    append_codes(StemCodes, Add, RootCodes),
    atom_codes(Root, RootCodes),
    root(Root, Type, FS, Sem),
    unify_fs(FS, Feats).

bare_form(n, FS) :-
    unify_fs(FS, [num=sg|_]).
bare_form(adj, FS) :-
    unify_fs(FS, [degree=pos|_]).
bare_form(v, FS) :-
    bare_verb(Feats),
    unify_fs(FS, Feats).

bare_verb([vform=inf|_]).
bare_verb([vform=fin, num=pl|_]).
bare_verb([vform=fin, num=sg, per=1|_]).
bare_verb([vform=fin, num=sg, per=2|_]).

split_suffix(Codes, Suffix, Stem) :-
    append_codes(Stem, Suffix, Codes),
    Stem = [_,_|_].

append_codes([], L, L).
append_codes([H|T], L, [H|R]) :-
    append_codes(T, L, R).

%   suffix_rule(?Suffix, ?Add, ?Type, ?Features)

suffix_rule(ies, y, n,  [num=pl|_]).
suffix_rule(es,  '',  n,  [num=pl|_]).
suffix_rule(s,   '',  n,  [num=pl|_]).
suffix_rule(ies, y, v,  [vform=fin, num=sg, per=3|_]).
suffix_rule(es,  '',  v,  [vform=fin, num=sg, per=3|_]).
suffix_rule(s,   '',  v,  [vform=fin, num=sg, per=3|_]).
suffix_rule(ied, y, v,  [vform=past|_]).
suffix_rule(ed,  e, v,  [vform=past|_]).
suffix_rule(ed,  '',  v,  [vform=past|_]).
suffix_rule(ing, e, v,  [vform=ing|_]).
suffix_rule(ing, '',  v,  [vform=ing|_]).
suffix_rule(er,  '',  adj, [degree=comp|_]).
suffix_rule(est, '',  adj, [degree=sup|_]).

		 /*******************************
		 *       FEATURE STRUCTURES	*
		 *******************************/

%   Feature structures are open lists of Attr=Value.  Values are atoms,
%   numbers, variables or feature structures.

%   unify_fs(?FS1, ?FS2)

unify_fs(FS1, FS2) :-
    var(FS1),
    !,
    FS1 = FS2.
unify_fs(FS1, FS2) :-
    var(FS2),
    !,
    FS2 = FS1.
unify_fs([A=V|T], FS2) :-
    !,
    get_feature(FS2, A, V2, Rest2),
    unify_value(V, V2),
    unify_fs(T, Rest2).
unify_fs([], []).

unify_value(V1, V2) :-
    var(V1),
    !,
    V1 = V2.
unify_value(V1, V2) :-
    var(V2),
    !,
    V2 = V1.
unify_value(V1, V2) :-
    atomic(V1),
    !,
    V1 == V2.
unify_value(V1, V2) :-
    compound(V1),
    unify_fs(V1, V2).

%   get_feature(?FS, +Attr, -Value, -Rest)
%
%   Get the value of Attr in FS.  If FS is open and does not have Attr,
%   add it.  Rest is FS without Attr.

get_feature(FS, A, V, Rest) :-
    var(FS),
    !,
    FS = [A=V|Rest].
get_feature([A0=V0|T], A, V, Rest) :-
    (   A0 == A
    ->  V = V0,
        Rest = T
    ;   Rest = [A0=V0|Rest1],
        get_feature(T, A, V, Rest1)
    ).

%   path(?FS, +Path, ?Value)
%
%   Value is the value at Path in FS.

path(FS, [], V) :-
    !,
    unify_value(FS, V).
path(FS, [A|As], V) :-
    !,
    feature(FS, A, V0),
    path(V0, As, V).
path(FS, A, V) :-
    feature(FS, A, V0),
    unify_value(V0, V).

feature(FS, A, V) :-
    var(FS),
    !,
    FS = [A=V|_].
feature([A0=V0|T], A, V) :-
    (   A0 == A
    ->  V = V0
    ;   feature(T, A, V)
    ).

		 /*******************************
		 *         LEFT CORNER PARSER	*
		 *******************************/

%   parse_sentence(+Words, -LF)

parse_sentence(Words, LF, Tree) :-
    parse(cat(top, _, LF), Tree, Words, []).

%   parse(?Goal, -Tree, +Words0, -Words)
%
%   Left-corner parser.  Find a word, then project it bottom-up to
%   Goal.  Rules are rule(Mother, [LeftCorner|Daughters], Constraints).
%   Tree is the parse tree: w(Word, Type), gap or t(Type, Daughters).

parse(Goal, Tree, [w(W, Cats)|Ws0], Ws) :-
    member_(Cat, Cats),
    Cat = cat(Type, _, _),
    Goal = cat(GoalType, _, _),
    link(Type, GoalType),
    left_corner(Cat, w(W, Type), Goal, Tree, Ws0, Ws).
parse(Goal, gap, Ws, Ws) :-		% empty categories (gaps)
    Goal = cat(GoalType, _, _),
    empty(GoalType, Cat),
    unify_cat(Cat, Goal).

left_corner(Cat, Tree, Goal, Tree, Ws, Ws) :-
    unify_cat(Cat, Goal).
left_corner(Cat, CatTree, Goal, Tree, Ws0, Ws) :-
    Cat = cat(Type, _, _),
    Goal = cat(GoalType, _, _),
    rule(Mother, [cat(Type, FS, Sem)|Daughters], Constraints),
    Mother = cat(MType, _, _),
    link(MType, GoalType),
    unify_cat(Cat, cat(Type, FS, Sem)),
    parse_daughters(Daughters, Trees, Ws0, Ws1),
    constraints(Constraints),
    left_corner(Mother, t(MType, [CatTree|Trees]), Goal, Tree, Ws1, Ws).

%   constraints(+Goal)
%
%   Run the constraints of a grammar rule.

constraints(true) :- !.
constraints((A,B)) :-
    !,
    constraints(A),
    constraints(B).
constraints((C->T;E)) :-
    !,
    (   constraints(C)
    ->  constraints(T)
    ;   constraints(E)
    ).
constraints(path(FS, Path, V)) :-
    !,
    path(FS, Path, V).
constraints(apply_np(NP, VP, LF)) :-
    !,
    apply_np(NP, VP, LF).
constraints(vp_agr(VFS, VPFS)) :-
    !,
    vp_agr(VFS, VPFS).
constraints(X == Y) :-
    !,
    X == Y.
constraints(X = Y) :-
    X = Y.

parse_daughters([], [], Ws, Ws).
parse_daughters([D|Ds], [T|Ts], Ws0, Ws) :-
    parse(D, T, Ws0, Ws1),
    parse_daughters(Ds, Ts, Ws1, Ws).

unify_cat(cat(T, FS1, S1), cat(T, FS2, S2)) :-
    unify_fs(FS1, FS2),
    S1 = S2.

%   link(?Type, ?GoalType)
%
%   Type can be the left corner of GoalType.  This is the reflexive and
%   transitive closure of the first daughters of the rules.

link(T, T) :- !.
link(T, G) :-
    link_(T, G).

link_(det,   np).
link_(det,   s).
link_(det,   top).
link_(num,   np).
link_(num,   s).
link_(num,   top).
link_(pn,    np).
link_(pn,    s).
link_(pn,    top).
link_(pron,  np).
link_(pron,  s).
link_(pron,  top).
link_(np,    s).
link_(np,    top).
link_(s,     top).
link_(q,     top).
link_(wh,    q).
link_(wh,    top).
link_(aux,   q).
link_(aux,   top).
link_(aux,   vp).
link_(n,     nbar).
link_(n,     np).
link_(n,     s).
link_(n,     top).
link_(nbar,  np).
link_(nbar,  s).
link_(nbar,  top).
link_(ap,    nbar).
link_(ap,    np).
link_(ap,    s).
link_(ap,    top).
link_(adj,   ap).
link_(adj,   nbar).
link_(adj,   np).
link_(adj,   s).
link_(adj,   top).
link_(adv,   ap).
link_(adv,   nbar).
link_(adv,   np).
link_(adv,   s).
link_(adv,   top).
link_(rel,   relcl).
link_(v,     vp).
link_(p,     pp).

%   empty(?Type, -Cat)
%
%   Empty categories: the gap of a relative clause or question.

empty(np, cat(np, [gap=yes, agr=_|_], gap(_))).

		 /*******************************
		 *            GRAMMAR		*
		 *******************************/

%   rule(?Mother, ?Daughters, -Constraints)

% top level
rule(cat(top, _, assert(LF)), [cat(s, FS, LF), cat(punct, _, '.')],
     (path(FS, vform, fin), path(FS, gap, no))).
rule(cat(top, _, assert(LF)), [cat(s, FS, LF)],
     (path(FS, vform, fin), path(FS, gap, no))).
rule(cat(top, _, ask(LF)), [cat(q, _, LF), cat(punct, _, ?)], true).

% sentences
rule(cat(s, SFS, LF),
     [cat(np, NPFS, NPSem), cat(vp, VPFS, VPSem)],
     ( path(NPFS, agr, Agr), path(VPFS, agr, Agr),
       path(NPFS, case, nom),
       path(NPFS, gap, no),
       path(VPFS, vform, VForm), path(SFS, vform, VForm),
       path(VPFS, gap, Gap), path(SFS, gap, Gap),
       apply_np(NPSem, VPSem, LF)
     )).
rule(cat(s, SFS, and(LF1, LF2)),
     [cat(s, FS1, LF1), cat(conj, _, and), cat(s, FS2, LF2)],
     ( path(FS1, vform, fin), path(FS2, vform, fin),
       path(FS1, gap, no), path(FS2, gap, no),
       path(SFS, vform, fin), path(SFS, gap, no)
     )).

% questions
rule(cat(q, _, which(X, Restr, Body)),
     [cat(wh, WFS, X), cat(nbar, NFS, lam(X, Restr)), cat(vp, VPFS, lam(X, Body))],
     ( path(WFS, kind, det),
       path(NFS, agr, Agr), path(VPFS, agr, Agr),
       path(VPFS, vform, fin), path(VPFS, gap, no)
     )).
rule(cat(q, _, which(X, true, Body)),
     [cat(wh, WFS, X), cat(vp, VPFS, lam(X, Body))],
     ( path(WFS, kind, pron),
       path(VPFS, vform, fin), path(VPFS, gap, no)
     )).
rule(cat(q, _, which(X, Restr, Body)),		% which dog did john see
     [cat(wh, WFS, X), cat(nbar, _, lam(X, Restr)), cat(aux, AFS, _),
      cat(np, NPFS, NPSem), cat(vp, VPFS, VPSem)],
     ( path(WFS, kind, det),
       path(AFS, aux, do),
       path(NPFS, case, nom), path(NPFS, gap, no),
       path(NPFS, agr, Agr), path(AFS, agr, Agr),
       path(VPFS, vform, inf), path(VPFS, gap, yes),
       path(VPFS, gapsem, X),
       apply_np(NPSem, VPSem, Body)
     )).
rule(cat(q, _, which(X, true, Body)),		% what did john see
     [cat(wh, WFS, X), cat(aux, AFS, _), cat(np, NPFS, NPSem),
      cat(vp, VPFS, VPSem)],
     ( path(WFS, kind, pron),
       path(AFS, aux, do),
       path(NPFS, case, nom), path(NPFS, gap, no),
       path(NPFS, agr, Agr), path(AFS, agr, Agr),
       path(VPFS, vform, inf), path(VPFS, gap, yes),
       path(VPFS, gapsem, X),
       apply_np(NPSem, VPSem, Body)
     )).
rule(cat(q, _, yn(LF)),
     [cat(aux, AFS, _), cat(np, NPFS, NPSem), cat(vp, VPFS, VPSem)],
     ( path(AFS, aux, do),
       path(NPFS, case, nom), path(NPFS, gap, no),
       path(NPFS, agr, Agr), path(AFS, agr, Agr),
       path(VPFS, vform, inf), path(VPFS, gap, no),
       apply_np(NPSem, VPSem, LF)
     )).
rule(cat(q, _, yn(LF)),
     [cat(aux, AFS, _), cat(np, NPFS, NPSem), cat(ap, _, lam(X, P))],
     ( path(AFS, aux, be),
       path(NPFS, case, nom), path(NPFS, gap, no),
       path(NPFS, agr, Agr), path(AFS, agr, Agr),
       apply_np(NPSem, lam(X, P), LF)
     )).

% noun phrases
rule(cat(np, NPFS, q(Det, X, Restr)),
     [cat(det, DFS, Det), cat(nbar, NFS, lam(X, Restr))],
     ( path(DFS, agr, Agr), path(NFS, agr, Agr),
       path(NPFS, agr, Agr), path(NPFS, gap, no),
       path(NPFS, per, 3)
     )).
rule(cat(np, NPFS, q(count(N), X, Restr)),
     [cat(num, _, N), cat(nbar, NFS, lam(X, Restr))],
     ( path(NFS, [agr, num], pl),
       path(NFS, agr, Agr), path(NPFS, agr, Agr),
       path(NPFS, gap, no)
     )).
rule(cat(np, NPFS, q(some, X, Restr)),		% bare plurals and mass nouns
     [cat(nbar, NFS, lam(X, Restr))],
     ( path(NFS, agr, Agr), path(NPFS, agr, Agr),
       path(NPFS, [agr, per], 3),
       path(NPFS, gap, no)
     )).
rule(cat(np, NPFS, name(Name)),
     [cat(pn, PFS, Name)],
     ( path(PFS, agr, Agr), path(NPFS, agr, Agr),
       path(NPFS, gap, no)
     )).
rule(cat(np, NPFS, Sem),
     [cat(pron, PFS, Sem)],
     ( path(PFS, agr, Agr), path(NPFS, agr, Agr),
       path(PFS, case, Case), path(NPFS, case, Case),
       path(NPFS, gap, no)
     )).
rule(cat(np, NPFS, q(Det, X, (R1, R2))),
     [cat(np, NP0FS, q(Det, X, R1)), cat(relcl, RFS, lam(X, R2))],
     ( path(NP0FS, agr, Agr), path(RFS, agr, Agr),
       path(NPFS, agr, Agr), path(NP0FS, gap, no),
       path(NPFS, gap, no)
     )).

% nbar
rule(cat(nbar, NFS, lam(X, Sem)),
     [cat(n, FS, lam(X, Sem))],
     ( path(FS, num, Num), path(NFS, [agr, num], Num) )).
rule(cat(nbar, NFS, lam(X, (A, N))),
     [cat(ap, _, lam(X, A)), cat(nbar, NFS, lam(X, N))],
     true).
rule(cat(nbar, NFS, lam(X, (N, P))),
     [cat(nbar, NFS, lam(X, N)), cat(pp, _, lam(X, P))],
     true).

% adjective phrases
rule(cat(ap, FS, lam(X, Sem)),
     [cat(adj, FS, lam(X, Sem))],
     true).
rule(cat(ap, FS, lam(X, very(Sem))),
     [cat(adv, _, very), cat(adj, FS, lam(X, Sem))],
     true).

% relative clauses
rule(cat(relcl, RFS, lam(X, Body)),
     [cat(rel, _, _), cat(vp, VPFS, lam(X, Body))],
     ( path(VPFS, agr, Agr), path(RFS, agr, Agr),
       path(VPFS, vform, fin), path(VPFS, gap, no)
     )).
rule(cat(relcl, _, lam(X, Body)),
     [cat(rel, _, _), cat(np, NPFS, NPSem), cat(vp, VPFS, VPSem)],
     ( path(NPFS, case, nom), path(NPFS, gap, no),
       path(NPFS, agr, Agr), path(VPFS, agr, Agr),
       path(VPFS, vform, fin), path(VPFS, gap, yes),
       path(VPFS, gapsem, X),
       apply_np(NPSem, VPSem, Body)
     )).

% verb phrases
rule(cat(vp, VPFS, lam(X, Sem)),
     [cat(v, VFS, lam(X, Sem))],
     ( path(VFS, subcat, intrans),
       vp_agr(VFS, VPFS), path(VPFS, gap, no)
     )).
rule(cat(vp, VPFS, lam(X, LF)),
     [cat(v, VFS, lam(X, lam(Y, Sem))), cat(np, NPFS, NPSem)],
     ( path(VFS, subcat, trans),
       vp_agr(VFS, VPFS),
       path(NPFS, case, acc),
       path(NPFS, gap, Gap), path(VPFS, gap, Gap),
       (   Gap == yes
       ->  path(VPFS, gapsem, Y), NPSem = gap(Y), LF = Sem
       ;   apply_np(NPSem, lam(Y, Sem), LF)
       )
     )).
rule(cat(vp, VPFS, lam(X, LF)),
     [cat(v, VFS, lam(X, lam(Y, lam(Z, Sem)))), cat(np, NP1FS, NP1Sem),
      cat(np, NP2FS, NP2Sem)],
     ( path(VFS, subcat, ditrans),
       vp_agr(VFS, VPFS),
       path(NP1FS, case, acc), path(NP2FS, case, acc),
       path(NP1FS, gap, no), path(NP2FS, gap, no),
       path(VPFS, gap, no),
       apply_np(NP2Sem, lam(Z, Sem), LF1),
       apply_np(NP1Sem, lam(Y, LF1), LF)
     )).
rule(cat(vp, VPFS, lam(X, (Sem, P))),
     [cat(vp, VPFS, lam(X, Sem)), cat(pp, _, lam(E, P))],
     ( path(VPFS, gap, no), E = X )).
rule(cat(vp, VPFS, lam(X, Sem)),
     [cat(aux, AFS, _), cat(vp, VP0FS, lam(X, Sem))],
     ( path(AFS, aux, do), path(VP0FS, vform, inf),
       path(AFS, agr, Agr), path(VPFS, agr, Agr),
       path(VPFS, vform, fin),
       path(VP0FS, gap, Gap), path(VPFS, gap, Gap),
       path(VP0FS, gapsem, GS), path(VPFS, gapsem, GS)
     )).
rule(cat(vp, VPFS, lam(X, Sem)),
     [cat(aux, AFS, _), cat(vp, VP0FS, lam(X, Sem))],
     ( path(AFS, aux, be), path(VP0FS, vform, ing),
       path(AFS, agr, Agr), path(VPFS, agr, Agr),
       path(VPFS, vform, fin),
       path(VP0FS, gap, Gap), path(VPFS, gap, Gap),
       path(VP0FS, gapsem, GS), path(VPFS, gapsem, GS)
     )).
rule(cat(vp, VPFS, lam(X, Sem)),
     [cat(aux, AFS, _), cat(ap, _, lam(X, Sem))],
     ( path(AFS, aux, be),
       path(AFS, agr, Agr), path(VPFS, agr, Agr),
       path(VPFS, vform, fin), path(VPFS, gap, no)
     )).
rule(cat(vp, VPFS, lam(X, LF)),
     [cat(aux, AFS, _), cat(np, NPFS, NPSem)],
     ( path(AFS, aux, be),
       path(AFS, agr, Agr), path(VPFS, agr, Agr),
       path(NPFS, gap, no),
       path(VPFS, vform, fin), path(VPFS, gap, no),
       apply_np(NPSem, lam(Y, X = Y), LF)
     )).
rule(cat(vp, VPFS, lam(X, P)),
     [cat(aux, AFS, _), cat(pp, _, lam(X, P))],
     ( path(AFS, aux, be),
       path(AFS, agr, Agr), path(VPFS, agr, Agr),
       path(VPFS, vform, fin), path(VPFS, gap, no)
     )).

% prepositional phrases
rule(cat(pp, PPFS, lam(X, LF)),
     [cat(p, PFS, lam(X, lam(Y, Sem))), cat(np, NPFS, NPSem)],
     ( path(PFS, prep, Prep), path(PPFS, prep, Prep),
       path(NPFS, case, acc), path(NPFS, gap, no),
       apply_np(NPSem, lam(Y, Sem), LF)
     )).

%   vp_agr(+VerbFS, ?VPFS)
%
%   Copy agreement and verb form from the verb to the VP.

vp_agr(VFS, VPFS) :-
    path(VFS, vform, VForm),
    verb_agr(VForm, VFS, VPFS).

verb_agr(fin, VFS, VPFS) :-
    !,
    path(VPFS, vform, fin),
    path(VFS, num, Num),
    path(VPFS, [agr, num], Num),
    path(VFS, per, Per),
    path(VPFS, [agr, per], Per).
verb_agr(past, _, VPFS) :-
    !,
    path(VPFS, vform, fin).
verb_agr(VForm, _, VPFS) :-
    path(VPFS, vform, VForm).

%   apply_np(+NPSem, +lam(X, Scope), -LF)

apply_np(q(Det, X, Restr), lam(X, Scope), q(Det, X, Restr, Scope)) :- !.
apply_np(name(N), lam(X, Scope), LF) :-
    !,
    X = N,
    LF = Scope.
apply_np(gap(Y), lam(X, Scope), LF) :-
    !,
    X = Y,
    LF = Scope.
apply_np(pron(P), lam(X, Scope), LF) :-
    !,
    X = P,
    LF = Scope.
apply_np(var(V), lam(V, Scope), Scope).

		 /*******************************
		 *         DISAMBIGUATION	*
		 *******************************/

%   rank_parses(+Parses, -Ranked)
%
%   Score each parse (LF-Tree) using a feature model and sort them on
%   descending score.  Ranked is a list Score-LF.  Features are local
%   trees (rule/2), attachment of words to their heads (dep/3) and
%   the depth of phrases (depth/2).

rank_parses(Parses, Ranked) :-
    score_parses(Parses, Scored),
    keysort(Scored, Ranked).

score_parses([], []).
score_parses([LF-Tree|T], [Key-LF|ST]) :-
    tree_features(Tree, 0, _Head, Features, []),
    feature_counts(Features, Counts),
    score(Counts, 0, Score),
    Key is -Score,
    score_parses(T, ST).

%   tree_features(+Tree, +Depth, -Head, -Features, ?Tail)

tree_features(w(W, Type), _, W, [lex(W, Type)|Fs], Fs).
tree_features(gap, _, gap, [gap|Fs], Fs).
tree_features(t(Type, Ds), Depth, Head, [rule(Type, DTypes), depth(Type, Depth)|Fs0], Fs) :-
    daughter_types(Ds, DTypes),
    D1 is Depth+1,
    daughters_features(Ds, D1, Heads, Fs0, Fs1),
    head_daughter(Type, DTypes, Heads, Head),
    dependencies(Heads, Head, Type, Fs1, Fs).

daughter_types([], []).
daughter_types([D|Ds], [T|Ts]) :-
    tree_type(D, T),
    daughter_types(Ds, Ts).

tree_type(w(_, T), T).
tree_type(gap, gap).
tree_type(t(T, _), T).

daughters_features([], _, [], Fs, Fs).
daughters_features([D|Ds], Depth, [H|Hs], Fs0, Fs) :-
    tree_features(D, Depth, H, Fs0, Fs1),
    daughters_features(Ds, Depth, Hs, Fs1, Fs).

head_daughter(Type, DTypes, Heads, Head) :-
    head_type(Type, HType),
    nth_type(DTypes, HType, 1, I),
    !,
    nth_elem(I, Heads, Head).
head_daughter(_, _, [Head|_], Head).

nth_type([T|Ts], HType, I0, I) :-
    (   T == HType
    ->  I = I0
    ;   I1 is I0+1,
        nth_type(Ts, HType, I1, I)
    ).

nth_elem(1, [X|_], X) :- !.
nth_elem(I, [_|T], X) :-
    I1 is I-1,
    nth_elem(I1, T, X).

dependencies([], _, _, Fs, Fs).
dependencies([H|Hs], Head, Type, Fs0, Fs) :-
    (   H == Head
    ->  Fs0 = Fs1
    ;   Fs0 = [dep(Type, Head, H)|Fs1]
    ),
    dependencies(Hs, Head, Type, Fs1, Fs).

head_type(top,   s).
head_type(top,   q).
head_type(s,     vp).
head_type(s,     s).
head_type(q,     vp).
head_type(q,     aux).
head_type(vp,    v).
head_type(vp,    vp).
head_type(vp,    aux).
head_type(np,    nbar).
head_type(np,    np).
head_type(np,    pn).
head_type(np,    pron).
head_type(nbar,  n).
head_type(nbar,  nbar).
head_type(pp,    p).
head_type(ap,    adj).
head_type(relcl, vp).

%   feature_counts(+Features, -Counts)
%
%   Count the occurrences of each feature.  Counts is a list F-N.

feature_counts(Features, Counts) :-
    pair_ones(Features, Pairs),
    keysort(Pairs, Sorted),
    count_runs(Sorted, Counts).

pair_ones([], []).
pair_ones([F|Fs], [F-1|Ps]) :-
    pair_ones(Fs, Ps).

count_runs([], []).
count_runs([F-N0|T0], Counts) :-
    same_key(T0, F, N0, N, T1),
    Counts = [F-N|Counts1],
    count_runs(T1, Counts1).

same_key([F1-N1|T0], F, N0, N, T) :-
    F1 == F,
    !,
    N2 is N0+N1,
    same_key(T0, F, N2, N, T).
same_key(T, _, N, N, T).

%   score(+Counts, +Score0, -Score)

score([], S, S).
score([F-N|T], S0, S) :-
    feature_weight(F, W),
    S1 is S0 + W*N,
    score(T, S1, S).

feature_weight(rule(M, Ds), W) :-
    rule_weight(M, Ds, W0),
    !,
    W = W0.
feature_weight(dep(Type, H, D), W) :-
    dep_weight(Type, H, D, W0),
    !,
    W = W0.
feature_weight(depth(Type, D), W) :-
    integer(D),
    D > 4,
    depth_weight(Type, W0),
    !,
    W is W0*(D-4).
feature_weight(lex(W, Type), Weight) :-
    lex_weight(W, Type, W0),
    !,
    Weight = W0.
feature_weight(_, 0).

		 /*******************************
		 *           SEMANTICS		*
		 *******************************/

%   simplify(+LF0, -LF)
%
%   Remove `true` conjuncts and flatten nested conjunctions.

simplify(V, V) :-
    var(V),
    !.
simplify((A0, B0), LF) :-
    !,
    simplify(A0, A),
    simplify(B0, B),
    conj(A, B, LF).
simplify(q(D, X, R0, S0), q(D, X, R, S)) :-
    !,
    simplify(R0, R),
    simplify(S0, S).
simplify(which(X, R0, S0), which(X, R, S)) :-
    !,
    simplify(R0, R),
    simplify(S0, S).
simplify(assert(A0), assert(A)) :-
    !,
    simplify(A0, A).
simplify(ask(A0), ask(A)) :-
    !,
    simplify(A0, A).
simplify(yn(A0), yn(A)) :-
    !,
    simplify(A0, A).
simplify(and(A0, B0), and(A, B)) :-
    !,
    simplify(A0, A),
    simplify(B0, B).
simplify(very(A0), very(A)) :-
    !,
    simplify(A0, A).
simplify(LF, LF).

conj(true, B, B) :- !.
conj(A, true, A) :- !.
conj(A, B, (A, B)).

%   answer(+LF, -Answer)
%
%   Evaluate LF against the database.  Statements yield `true` or
%   `false`, yes/no questions yes or no and wh-questions the entities.

answer(assert(LF), A) :-
    (   holds(LF)
    ->  A = true
    ;   A = false
    ).
answer(ask(yn(LF)), A) :-
    (   holds(LF)
    ->  A = yes
    ;   A = no
    ).
answer(ask(which(X, Restr, Body)), A) :-
    findall(X, wh_answer(X, Restr, Body), Xs0),
    sort(Xs0, Xs),
    member_(A, Xs).

wh_answer(X, Restr, Body) :-
    isa(X, _),
    holds(Restr),
    holds(Body).

member_(X, [X|_]).
member_(X, [_|T]) :-
    member_(X, T).

%   holds(+LF)

holds(true) :- !.
holds((A, B)) :-
    !,
    holds(A),
    holds(B).
holds(and(A, B)) :-
    !,
    holds(A),
    holds(B).
holds(q(Det, X, Restr, Scope)) :-
    !,
    findall(X, holds(Restr), Xs0),
    sort(Xs0, Xs),
    findall(X, in_scope(X, Xs, Scope), Ys0),
    sort(Ys0, Ys),
    quantify(Det, Xs, Ys).
holds(X = Y) :-
    !,
    X = Y.
holds(very(G)) :-
    !,
    holds(G).
holds(not(G)) :-
    !,
    \+ holds(G).
holds(gap(_)) :- !.
holds(G) :-
    fact(G).

in_scope(X, Xs, Scope) :-
    member_(X, Xs),
    holds(Scope).

%   quantify(+Det, +Restr, +Scope)

quantify(the, [_|_], [_|_]).
quantify(a, _, [_|_]).
quantify(some, _, [_|_]).
quantify(every, Xs, Ys) :-
    same_length(Xs, Ys).
quantify(all, Xs, Ys) :-
    same_length(Xs, Ys).
quantify(no, _, []).
quantify(most, Xs, Ys) :-
    length_of(Xs, NX),
    length_of(Ys, NY),
    NY*2 > NX.
quantify(count(N), _, Ys) :-
    length_of(Ys, N).
quantify(several, _, [_,_,_|_]).

same_length([], []).
same_length([_|T1], [_|T2]) :-
    same_length(T1, T2).

%   fact(+Goal)
%
%   Goals that are evaluated against the database.  Predicates of the
%   logical form are pred(Name, Args...) terms.

fact(isa(X, Type)) :-
    isa(X, Type).
fact(prop(X, Prop)) :-
    prop(X, Prop).
fact(rel(R, X, Y)) :-
    rel(R, X, Y).
fact(rel(R, X, Y, Z)) :-
    rel(R, X, Y, Z).
fact(loc(X, Rel, Y)) :-
    loc(X, Rel, Y).

		 /*******************************
		 *             LEXICON		*
		 *******************************/

%   lex(?Word, ?Type, ?FS, ?Sem)

lex(W, det, [agr=[num=Num, per=3|_]|_], Det) :-
    det(W, Num, Det).
lex(W, pn, [agr=[num=sg, per=3|_]|_], W) :-
    pn(W, _).
lex(W, pron, [agr=[num=Num, per=Per|_], case=Case|_], pron(Ref)) :-
    pron(W, Num, Per, Case, Ref).
lex(W, p, [prep=W|_], lam(X, lam(Y, loc(X, W, Y)))) :-
    prep(W).
lex(W, aux, [aux=Aux, agr=[num=Num, per=Per|_]|_], Aux) :-
    aux(W, Aux, Num, Per).
lex(W, wh, [kind=Kind|_], _) :-
    wh(W, Kind).
lex(that, rel, _, _).
lex(who, rel, _, _).
lex(which, rel, _, _).
lex(and, conj, _, and).
lex(very, adv, _, very).
lex('.', punct, _, '.').
lex(?, punct, _, ?).

%   root(?Word, ?Type, ?FS, ?Sem)
%
%   Roots of open class words, without inflection features.

root(W, n, _, lam(X, isa(X, W))) :-
    noun(W).
root(W, adj, _, lam(X, prop(X, W))) :-
    adjective(W).
root(W, v, FS, Sem) :-
    verb(W, Subcat),
    verb_fs(Subcat, W, FS, Sem).

verb_fs(intrans, Rel, [subcat=intrans|_], lam(X, rel(Rel, X, none))).
verb_fs(trans, Rel, [subcat=trans|_], lam(X, lam(Y, rel(Rel, X, Y)))).
verb_fs(ditrans, Rel, [subcat=ditrans|_],
        lam(X, lam(Y, lam(Z, rel(Rel, X, Z, Y))))).

det(the,   _,  the).
det(a,     sg, a).
det(an,    sg, a).
det(some,  _,  some).
det(every, sg, every).
det(each,  sg, every).
det(all,   pl, all).
det(no,    _,  no).
det(most,  pl, most).
det(two,   pl, count(2)).
det(three, pl, count(3)).
det(four,  pl, count(4)).
det(several, pl, several).

pron(he,   sg, 3, nom, pron(he)).
pron(she,  sg, 3, nom, pron(she)).
pron(it,   sg, 3, _,   pron(it)).
pron(him,  sg, 3, acc, pron(he)).
pron(her,  sg, 3, acc, pron(she)).
pron(they, pl, 3, nom, pron(they)).
pron(them, pl, 3, acc, pron(they)).
pron(i,    sg, 1, nom, pron(i)).
pron(me,   sg, 1, acc, pron(i)).
pron(you,  _,  2, _,   pron(you)).
pron(we,   pl, 1, nom, pron(we)).
pron(us,   pl, 1, acc, pron(we)).

aux(does, do, sg, 3).
aux(do,   do, pl, _).
aux(do,   do, sg, 1).
aux(do,   do, sg, 2).
aux(did,  do, _,  _).
aux(is,   be, sg, 3).
aux(are,  be, pl, _).
aux(are,  be, sg, 2).
aux(am,   be, sg, 1).
aux(was,  be, sg, _).
aux(were, be, pl, _).

wh(which, det).
wh(what,  det).
wh(what,  pron).
wh(who,   pron).

prep(with).
prep(in).
prep(on).
prep(near).
prep(under).
prep(behind).
prep(from).
prep(to).
prep(of).
prep(at).

expected(726904294).

% Lexicon roots

noun(man).
noun(woman).
noun(boy).
noun(girl).
noun(dog).
noun(cat).
noun(bird).
noun(horse).
noun(cow).
noun(telescope).
noun(park).
noun(garden).
noun(house).
noun(book).
noun(ball).
noun(bone).
noun(table).
noun(chair).
noun(tree).
noun(river).
noun(city).
noun(car).
noun(box).
noun(letter).
noun(key).
noun(apple).
noun(cake).
noun(student).
noun(teacher).
noun(farmer).
noun(hill).
noun(field).
noun(shop).
noun(bag).
noun(hat).
noun(picture).
noun(friend).
noun(child).
adjective(old).
adjective(young).
adjective(big).
adjective(small).
adjective(red).
adjective(green).
adjective(happy).
adjective(sad).
adjective(tall).
adjective(short).
adjective(fast).
adjective(slow).
adjective(quiet).
adjective(loud).
adjective(new).
verb(see, trans).
verb(like, trans).
verb(chase, trans).
verb(own, trans).
verb(read, trans).
verb(eat, trans).
verb(find, trans).
verb(buy, trans).
verb(carry, trans).
verb(watch, trans).
verb(love, trans).
verb(hate, trans).
verb(visit, trans).
verb(sleep, intrans).
verb(run, intrans).
verb(walk, intrans).
verb(laugh, intrans).
verb(cry, intrans).
verb(bark, intrans).
verb(give, ditrans).
verb(send, ditrans).
verb(show, ditrans).
irregular(saw, see, v, [vform=past|_]).
irregular(ate, eat, v, [vform=past|_]).
irregular(found, find, v, [vform=past|_]).
irregular(bought, buy, v, [vform=past|_]).
irregular(gave, give, v, [vform=past|_]).
irregular(sent, send, v, [vform=past|_]).
irregular(ran, run, v, [vform=past|_]).
irregular(slept, sleep, v, [vform=past|_]).
irregular(read, read, v, [vform=past|_]).
irregular(children, child, n, [num=pl|_]).
irregular(men, man, n, [num=pl|_]).
irregular(women, woman, n, [num=pl|_]).
pn(john, person).
pn(mary, person).
pn(sue, person).
pn(bill, person).
pn(peter, person).
pn(anna, person).
pn(tom, person).
pn(lisa, person).
pn(max, person).
pn(emma, person).

% Database: 162 entities

isa(john, man).
isa(mary, man).
isa(sue, man).
isa(bill, man).
isa(peter, man).
isa(anna, man).
isa(tom, man).
isa(lisa, man).
isa(max, man).
isa(emma, man).
isa(man_1, man).
isa(man_2, man).
isa(man_3, man).
isa(man_4, man).
isa(woman_1, woman).
isa(woman_2, woman).
isa(woman_3, woman).
isa(woman_4, woman).
isa(boy_1, boy).
isa(boy_2, boy).
isa(boy_3, boy).
isa(boy_4, boy).
isa(girl_1, girl).
isa(girl_2, girl).
isa(girl_3, girl).
isa(girl_4, girl).
isa(dog_1, dog).
isa(dog_2, dog).
isa(dog_3, dog).
isa(dog_4, dog).
isa(cat_1, cat).
isa(cat_2, cat).
isa(cat_3, cat).
isa(cat_4, cat).
isa(bird_1, bird).
isa(bird_2, bird).
isa(bird_3, bird).
isa(bird_4, bird).
isa(horse_1, horse).
isa(horse_2, horse).
isa(horse_3, horse).
isa(horse_4, horse).
isa(cow_1, cow).
isa(cow_2, cow).
isa(cow_3, cow).
isa(cow_4, cow).
isa(telescope_1, telescope).
isa(telescope_2, telescope).
isa(telescope_3, telescope).
isa(telescope_4, telescope).
isa(park_1, park).
isa(park_2, park).
isa(park_3, park).
isa(park_4, park).
isa(garden_1, garden).
isa(garden_2, garden).
isa(garden_3, garden).
isa(garden_4, garden).
isa(house_1, house).
isa(house_2, house).
isa(house_3, house).
isa(house_4, house).
isa(book_1, book).
isa(book_2, book).
isa(book_3, book).
isa(book_4, book).
isa(ball_1, ball).
isa(ball_2, ball).
isa(ball_3, ball).
isa(ball_4, ball).
isa(bone_1, bone).
isa(bone_2, bone).
isa(bone_3, bone).
isa(bone_4, bone).
isa(table_1, table).
isa(table_2, table).
isa(table_3, table).
isa(table_4, table).
isa(chair_1, chair).
isa(chair_2, chair).
isa(chair_3, chair).
isa(chair_4, chair).
isa(tree_1, tree).
isa(tree_2, tree).
isa(tree_3, tree).
isa(tree_4, tree).
isa(river_1, river).
isa(river_2, river).
isa(river_3, river).
isa(river_4, river).
isa(city_1, city).
isa(city_2, city).
isa(city_3, city).
isa(city_4, city).
isa(car_1, car).
isa(car_2, car).
isa(car_3, car).
isa(car_4, car).
isa(box_1, box).
isa(box_2, box).
isa(box_3, box).
isa(box_4, box).
isa(letter_1, letter).
isa(letter_2, letter).
isa(letter_3, letter).
isa(letter_4, letter).
isa(key_1, key).
isa(key_2, key).
isa(key_3, key).
isa(key_4, key).
isa(apple_1, apple).
isa(apple_2, apple).
isa(apple_3, apple).
isa(apple_4, apple).
isa(cake_1, cake).
isa(cake_2, cake).
isa(cake_3, cake).
isa(cake_4, cake).
isa(student_1, student).
isa(student_2, student).
isa(student_3, student).
isa(student_4, student).
isa(teacher_1, teacher).
isa(teacher_2, teacher).
isa(teacher_3, teacher).
isa(teacher_4, teacher).
isa(farmer_1, farmer).
isa(farmer_2, farmer).
isa(farmer_3, farmer).
isa(farmer_4, farmer).
isa(hill_1, hill).
isa(hill_2, hill).
isa(hill_3, hill).
isa(hill_4, hill).
isa(field_1, field).
isa(field_2, field).
isa(field_3, field).
isa(field_4, field).
isa(shop_1, shop).
isa(shop_2, shop).
isa(shop_3, shop).
isa(shop_4, shop).
isa(bag_1, bag).
isa(bag_2, bag).
isa(bag_3, bag).
isa(bag_4, bag).
isa(hat_1, hat).
isa(hat_2, hat).
isa(hat_3, hat).
isa(hat_4, hat).
isa(picture_1, picture).
isa(picture_2, picture).
isa(picture_3, picture).
isa(picture_4, picture).
isa(friend_1, friend).
isa(friend_2, friend).
isa(friend_3, friend).
isa(friend_4, friend).
isa(child_1, child).
isa(child_2, child).
isa(child_3, child).
isa(child_4, child).
prop(john, green).
prop(john, happy).
prop(john, sad).
prop(john, fast).
prop(john, new).
prop(mary, red).
prop(mary, sad).
prop(mary, slow).
prop(sue, short).
prop(sue, new).
prop(bill, old).
prop(bill, young).
prop(bill, green).
prop(bill, tall).
prop(peter, young).
prop(peter, fast).
prop(peter, loud).
prop(anna, young).
prop(anna, big).
prop(anna, small).
prop(anna, happy).
prop(anna, sad).
prop(anna, loud).
prop(tom, young).
prop(tom, small).
prop(tom, short).
prop(tom, fast).
prop(tom, new).
prop(lisa, happy).
prop(lisa, sad).
prop(max, small).
prop(max, green).
prop(emma, small).
prop(emma, tall).
prop(emma, short).
prop(emma, new).
prop(man_1, green).
prop(man_1, happy).
prop(man_1, short).
prop(man_1, fast).
prop(man_1, quiet).
prop(man_2, green).
prop(man_2, happy).
prop(man_2, loud).
prop(man_2, new).
prop(man_3, old).
prop(man_3, happy).
prop(man_3, sad).
prop(man_3, tall).
prop(man_3, short).
prop(man_3, fast).
prop(man_3, loud).
prop(man_4, small).
prop(man_4, green).
prop(man_4, quiet).
prop(woman_1, big).
prop(woman_1, small).
prop(woman_1, happy).
prop(woman_1, fast).
prop(woman_1, loud).
prop(woman_2, old).
prop(woman_2, small).
prop(woman_2, short).
prop(woman_3, red).
prop(woman_3, fast).
prop(woman_4, short).
prop(woman_4, loud).
prop(woman_4, new).
prop(boy_1, old).
prop(boy_1, happy).
prop(boy_1, quiet).
prop(boy_2, old).
prop(boy_2, small).
prop(boy_2, tall).
prop(boy_2, slow).
prop(boy_2, new).
prop(boy_3, old).
prop(boy_3, red).
prop(boy_3, green).
prop(boy_3, short).
prop(boy_4, small).
prop(boy_4, green).
prop(boy_4, happy).
prop(boy_4, sad).
prop(boy_4, short).
prop(boy_4, loud).
prop(girl_1, happy).
prop(girl_1, short).
prop(girl_1, new).
prop(girl_2, green).
prop(girl_2, happy).
prop(girl_4, small).
prop(girl_4, tall).
prop(dog_1, small).
prop(dog_1, fast).
prop(dog_2, big).
prop(dog_2, slow).
prop(dog_2, quiet).
prop(dog_3, green).
prop(dog_3, sad).
prop(dog_3, quiet).
prop(dog_4, happy).
prop(dog_4, tall).
prop(dog_4, short).
prop(dog_4, loud).
prop(cat_1, big).
prop(cat_1, small).
prop(cat_1, fast).
prop(cat_2, young).
prop(cat_3, tall).
prop(cat_3, fast).
prop(cat_4, old).
prop(cat_4, happy).
prop(cat_4, tall).
prop(cat_4, slow).
prop(cat_4, loud).
prop(bird_1, big).
prop(bird_1, loud).
prop(bird_2, old).
prop(bird_2, red).
prop(bird_2, green).
prop(bird_2, sad).
prop(bird_2, loud).
prop(bird_3, red).
prop(bird_3, green).
prop(bird_3, fast).
prop(bird_3, slow).
prop(bird_3, quiet).
prop(bird_3, loud).
prop(bird_4, big).
prop(bird_4, small).
prop(bird_4, quiet).
prop(bird_4, loud).
prop(bird_4, new).
prop(horse_1, new).
prop(horse_2, big).
prop(horse_2, new).
prop(horse_3, happy).
prop(horse_3, tall).
prop(horse_3, new).
prop(horse_4, fast).
prop(horse_4, loud).
prop(horse_4, new).
prop(cow_1, big).
prop(cow_1, red).
prop(cow_1, loud).
prop(cow_2, old).
prop(cow_2, happy).
prop(cow_2, tall).
prop(cow_2, quiet).
prop(cow_3, red).
prop(cow_3, green).
prop(cow_3, quiet).
prop(cow_3, new).
prop(cow_4, tall).
prop(cow_4, slow).
prop(telescope_1, red).
prop(telescope_1, green).
prop(telescope_1, short).
prop(telescope_1, quiet).
prop(telescope_2, small).
prop(telescope_2, sad).
prop(telescope_2, slow).
prop(telescope_3, old).
prop(telescope_3, young).
prop(telescope_3, big).
prop(telescope_3, red).
prop(telescope_3, sad).
prop(telescope_3, new).
prop(telescope_4, big).
prop(telescope_4, red).
prop(telescope_4, tall).
prop(park_1, small).
prop(park_1, tall).
prop(park_1, slow).
prop(park_2, big).
prop(park_2, sad).
prop(park_2, slow).
prop(park_2, quiet).
prop(park_2, new).
prop(park_3, young).
prop(park_3, big).
prop(park_3, small).
prop(park_3, tall).
prop(park_3, slow).
prop(park_3, quiet).
prop(park_3, loud).
prop(park_4, young).
prop(park_4, red).
prop(garden_1, young).
prop(garden_1, loud).
prop(garden_2, big).
prop(garden_2, red).
prop(garden_2, loud).
prop(garden_3, old).
prop(garden_3, small).
prop(garden_3, tall).
prop(garden_3, short).
prop(garden_3, fast).
prop(garden_3, slow).
prop(garden_3, new).
prop(garden_4, old).
prop(garden_4, green).
prop(garden_4, sad).
prop(garden_4, fast).
prop(garden_4, slow).
prop(house_1, short).
prop(house_2, happy).
prop(house_2, tall).
prop(house_2, short).
prop(house_2, fast).
prop(house_2, slow).
prop(house_2, new).
prop(house_3, old).
prop(house_3, sad).
prop(house_3, tall).
prop(house_4, red).
prop(house_4, sad).
prop(house_4, tall).
prop(house_4, quiet).
prop(house_4, new).
prop(book_1, young).
prop(book_1, big).
prop(book_1, small).
prop(book_1, sad).
prop(book_1, tall).
prop(book_1, short).
prop(book_2, old).
prop(book_2, young).
prop(book_2, small).
prop(book_2, new).
prop(book_3, big).
prop(book_3, happy).
prop(book_3, sad).
prop(book_3, fast).
prop(book_4, old).
prop(book_4, green).
prop(book_4, happy).
prop(book_4, slow).
prop(book_4, loud).
prop(book_4, new).
prop(ball_1, old).
prop(ball_1, big).
prop(ball_1, small).
prop(ball_1, red).
prop(ball_1, happy).
prop(ball_1, loud).
prop(ball_2, small).
prop(ball_2, red).
prop(ball_2, loud).
prop(ball_3, tall).
prop(ball_3, short).
prop(ball_4, old).
prop(ball_4, red).
prop(bone_1, young).
prop(bone_1, slow).
prop(bone_1, loud).
prop(bone_1, new).
prop(bone_2, old).
prop(bone_2, young).
prop(bone_2, tall).
prop(bone_2, fast).
prop(bone_2, quiet).
prop(bone_2, new).
prop(bone_3, young).
prop(bone_3, red).
prop(bone_3, tall).
prop(bone_3, fast).
prop(bone_3, slow).
prop(bone_3, quiet).
prop(bone_4, red).
prop(bone_4, short).
prop(bone_4, fast).
prop(table_1, old).
prop(table_1, small).
prop(table_1, tall).
prop(table_1, slow).
prop(table_2, old).
prop(table_2, young).
prop(table_2, sad).
prop(table_2, slow).
prop(table_2, quiet).
prop(table_3, young).
prop(table_3, slow).
prop(table_4, young).
prop(table_4, slow).
prop(table_4, new).
prop(chair_1, red).
prop(chair_2, big).
prop(chair_2, green).
prop(chair_2, sad).
prop(chair_2, loud).
prop(chair_3, sad).
prop(chair_3, tall).
prop(chair_3, short).
prop(chair_4, old).
prop(chair_4, small).
prop(chair_4, green).
prop(chair_4, happy).
prop(chair_4, sad).
prop(chair_4, loud).
prop(tree_1, old).
prop(tree_1, big).
prop(tree_1, tall).
prop(tree_1, new).
prop(tree_2, green).
prop(tree_2, happy).
prop(tree_2, short).
prop(tree_3, old).
prop(tree_3, young).
prop(tree_3, green).
prop(tree_3, fast).
prop(tree_4, old).
prop(tree_4, young).
prop(tree_4, sad).
prop(tree_4, short).
prop(river_1, green).
prop(river_1, sad).
prop(river_1, tall).
prop(river_2, old).
prop(river_2, green).
prop(river_2, short).
prop(river_2, slow).
prop(river_2, quiet).
prop(river_2, loud).
prop(river_2, new).
prop(river_3, red).
prop(river_3, fast).
prop(river_3, slow).
prop(river_4, small).
prop(river_4, red).
prop(river_4, short).
prop(city_1, big).
prop(city_1, green).
prop(city_1, tall).
prop(city_1, new).
prop(city_2, big).
prop(city_2, red).
prop(city_2, sad).
prop(city_3, sad).
prop(city_3, tall).
prop(city_4, happy).
prop(city_4, sad).
prop(city_4, slow).
prop(city_4, quiet).
prop(city_4, loud).
prop(car_1, old).
prop(car_1, tall).
prop(car_2, tall).
prop(car_2, quiet).
prop(car_2, loud).
prop(car_3, young).
prop(car_3, big).
prop(car_3, happy).
prop(car_3, new).
prop(car_4, small).
prop(car_4, new).
prop(box_1, old).
prop(box_1, small).
prop(box_1, green).
prop(box_1, slow).
prop(box_1, loud).
prop(box_2, big).
prop(box_2, red).
prop(box_2, sad).
prop(box_2, tall).
prop(box_2, short).
prop(box_3, big).
prop(box_3, small).
prop(box_3, red).
prop(box_3, sad).
prop(box_3, tall).
prop(box_4, green).
prop(box_4, happy).
prop(box_4, sad).
prop(box_4, new).
prop(letter_1, young).
prop(letter_2, old).
prop(letter_2, slow).
prop(letter_2, loud).
prop(letter_3, young).
prop(letter_3, big).
prop(letter_3, sad).
prop(letter_4, happy).
prop(letter_4, tall).
prop(letter_4, slow).
prop(letter_4, quiet).
prop(key_1, small).
prop(key_1, green).
prop(key_1, short).
prop(key_1, fast).
prop(key_2, young).
prop(key_2, red).
prop(key_2, happy).
prop(key_2, sad).
prop(key_2, fast).
prop(key_2, quiet).
prop(key_2, loud).
prop(key_3, big).
prop(key_3, quiet).
prop(key_4, small).
prop(apple_1, old).
prop(apple_1, big).
prop(apple_1, small).
prop(apple_1, green).
prop(apple_1, quiet).
prop(apple_2, green).
prop(apple_2, short).
prop(apple_2, quiet).
prop(apple_2, loud).
prop(apple_2, new).
prop(apple_3, short).
prop(apple_3, fast).
prop(apple_4, old).
prop(apple_4, green).
prop(apple_4, sad).
prop(apple_4, quiet).
prop(apple_4, loud).
prop(apple_4, new).
prop(cake_1, old).
prop(cake_1, big).
prop(cake_1, small).
prop(cake_1, short).
prop(cake_1, slow).
prop(cake_2, young).
prop(cake_2, quiet).
prop(cake_3, big).
prop(cake_3, short).
prop(cake_3, slow).
prop(cake_4, small).
prop(cake_4, green).
prop(cake_4, slow).
prop(student_1, big).
prop(student_1, sad).
prop(student_1, short).
prop(student_2, big).
prop(student_2, happy).
prop(student_2, sad).
prop(student_2, short).
prop(student_2, slow).
prop(student_2, quiet).
prop(student_3, small).
prop(student_3, new).
prop(student_4, young).
prop(student_4, green).
prop(student_4, short).
prop(student_4, slow).
prop(teacher_1, fast).
prop(teacher_1, loud).
prop(teacher_2, old).
prop(teacher_2, red).
prop(teacher_2, happy).
prop(teacher_2, tall).
prop(teacher_2, short).
prop(teacher_2, fast).
prop(teacher_2, slow).
prop(teacher_3, small).
prop(teacher_3, green).
prop(teacher_3, tall).
prop(teacher_4, young).
prop(teacher_4, tall).
prop(farmer_1, old).
prop(farmer_1, sad).
prop(farmer_1, fast).
prop(farmer_1, quiet).
prop(farmer_1, loud).
prop(farmer_1, new).
prop(farmer_2, new).
prop(farmer_3, old).
prop(farmer_3, young).
prop(farmer_3, big).
prop(farmer_3, small).
prop(farmer_3, sad).
prop(farmer_4, old).
prop(farmer_4, young).
prop(farmer_4, sad).
prop(farmer_4, quiet).
prop(hill_1, big).
prop(hill_1, green).
prop(hill_1, new).
prop(hill_3, small).
prop(hill_3, happy).
prop(hill_3, tall).
prop(hill_3, short).
prop(hill_4, small).
prop(hill_4, loud).
prop(field_1, green).
prop(field_1, tall).
prop(field_1, short).
prop(field_1, quiet).
prop(field_2, small).
prop(field_2, sad).
prop(field_2, slow).
prop(field_3, red).
prop(field_3, green).
prop(field_3, tall).
prop(field_3, slow).
prop(field_3, loud).
prop(field_4, big).
prop(field_4, red).
prop(field_4, slow).
prop(field_4, loud).
prop(shop_1, quiet).
prop(shop_2, big).
prop(shop_2, sad).
prop(shop_2, tall).
prop(shop_2, new).
prop(shop_3, old).
prop(shop_3, small).
prop(shop_3, green).
prop(shop_3, happy).
prop(shop_3, loud).
prop(shop_3, new).
prop(shop_4, young).
prop(shop_4, big).
prop(shop_4, sad).
prop(shop_4, tall).
prop(bag_1, big).
prop(bag_1, happy).
prop(bag_1, short).
prop(bag_1, fast).
prop(bag_1, slow).
prop(bag_2, young).
prop(bag_2, small).
prop(bag_2, short).
prop(bag_2, new).
prop(bag_3, sad).
prop(bag_3, tall).
prop(bag_3, fast).
prop(bag_3, slow).
prop(bag_4, young).
prop(bag_4, big).
prop(bag_4, slow).
prop(hat_1, happy).
prop(hat_2, quiet).
prop(hat_2, new).
prop(hat_3, red).
prop(hat_3, happy).
prop(hat_4, young).
prop(hat_4, big).
prop(hat_4, fast).
prop(picture_1, new).
prop(picture_2, young).
prop(picture_2, red).
prop(picture_2, happy).
prop(picture_2, slow).
prop(picture_3, young).
prop(picture_3, tall).
prop(picture_3, slow).
prop(picture_3, quiet).
prop(picture_3, loud).
prop(picture_4, old).
prop(picture_4, young).
prop(picture_4, big).
prop(picture_4, happy).
prop(picture_4, quiet).
prop(friend_1, young).
prop(friend_1, red).
prop(friend_1, green).
prop(friend_1, short).
prop(friend_1, fast).
prop(friend_1, quiet).
prop(friend_2, big).
prop(friend_2, new).
prop(friend_3, old).
prop(friend_3, young).
prop(friend_3, green).
prop(friend_3, new).
prop(friend_4, red).
prop(friend_4, tall).
prop(friend_4, slow).
prop(child_1, red).
prop(child_1, loud).
prop(child_2, old).
prop(child_2, happy).
prop(child_2, tall).
prop(child_3, old).
prop(child_3, big).
prop(child_3, small).
prop(child_3, happy).
prop(child_3, sad).
prop(child_3, tall).
prop(child_3, loud).
prop(child_4, red).
prop(child_4, green).
prop(child_4, tall).
prop(child_4, quiet).
prop(child_4, new).
rel(see, girl_1, student_3).
rel(see, horse_3, woman_2).
rel(see, woman_4, bone_2).
rel(see, friend_4, river_1).
rel(see, dog_2, woman_4).
rel(see, tom, horse_1).
rel(see, student_4, woman_3).
rel(see, bill, farmer_2).
rel(see, teacher_3, book_1).
rel(see, dog_4, hill_3).
rel(see, dog_2, bird_1).
rel(see, child_2, boy_1).
rel(see, cow_2, tom).
rel(see, teacher_4, dog_3).
rel(see, friend_2, student_2).
rel(see, woman_4, cat_1).
rel(see, bird_3, field_4).
rel(see, cat_2, friend_3).
rel(see, cow_3, cat_2).
rel(see, farmer_1, key_2).
rel(see, child_2, cake_3).
rel(see, friend_1, ball_1).
rel(see, girl_2, woman_2).
rel(see, bird_2, anna).
rel(see, man_3, max).
rel(see, student_1, man_2).
rel(see, woman_3, cat_3).
rel(see, friend_2, horse_4).
rel(see, boy_4, box_2).
rel(see, mary, friend_4).
rel(see, cat_4, cake_3).
rel(see, boy_1, chair_1).
rel(see, woman_4, cow_4).
rel(see, boy_4, boy_1).
rel(see, girl_4, river_1).
rel(see, peter, table_4).
rel(see, friend_3, farmer_2).
rel(see, farmer_1, student_1).
rel(see, cat_2, student_2).
rel(see, horse_3, bill).
rel(see, bird_4, horse_3).
rel(see, boy_3, woman_2).
rel(see, dog_2, dog_3).
rel(see, bird_3, child_4).
rel(see, bird_1, dog_3).
rel(see, girl_1, apple_2).
rel(see, farmer_2, horse_1).
rel(see, bird_4, dog_3).
rel(see, girl_2, woman_4).
rel(see, cow_1, cow_2).
rel(see, cow_1, farmer_1).
rel(see, dog_1, horse_3).
rel(see, teacher_3, man_3).
rel(see, sue, boy_4).
rel(see, woman_4, tree_1).
rel(see, woman_2, cake_3).
rel(see, cow_4, woman_1).
rel(see, cat_2, garden_3).
rel(see, friend_1, bird_4).
rel(see, boy_3, boy_3).
rel(see, boy_3, dog_2).
rel(see, dog_1, cat_2).
rel(see, bill, woman_2).
rel(see, child_1, cow_3).
rel(see, man_3, teacher_2).
rel(see, friend_4, bird_3).
rel(see, cow_2, farmer_2).
rel(see, bill, woman_2).
rel(see, student_2, table_2).
rel(see, man_1, house_2).
rel(see, dog_2, teacher_2).
rel(see, woman_4, dog_3).
rel(see, horse_4, man_1).
rel(see, dog_1, boy_4).
rel(see, horse_2, friend_4).
rel(see, cow_1, woman_4).
rel(see, cow_2, table_1).
rel(see, boy_1, farmer_3).
rel(see, horse_2, city_4).
rel(see, child_1, park_3).
rel(see, woman_3, cow_2).
rel(see, cat_1, girl_3).
rel(see, student_3, cat_2).
rel(see, girl_4, child_3).
rel(see, child_1, farmer_1).
rel(see, cow_3, book_4).
rel(see, farmer_2, letter_2).
rel(see, cat_3, cow_1).
rel(see, girl_1, girl_1).
rel(see, mary, cow_4).
rel(see, farmer_3, cake_3).
rel(see, lisa, cow_1).
rel(see, farmer_4, cat_2).
rel(see, bird_1, man_3).
rel(see, cat_4, child_3).
rel(see, dog_4, friend_2).
rel(see, friend_2, girl_4).
rel(see, farmer_2, woman_4).
rel(see, teacher_2, cow_3).
rel(see, boy_4, man_2).
rel(see, child_1, bill).
rel(see, child_2, shop_1).
rel(see, boy_1, boy_3).
rel(see, anna, city_1).
rel(see, tom, man_1).
rel(see, horse_3, man_1).
rel(see, bird_4, ball_1).
rel(see, bird_2, friend_4).
rel(see, student_1, child_1).
rel(see, boy_3, horse_1).
rel(see, dog_2, woman_4).
rel(see, child_3, table_2).
rel(see, dog_2, cat_2).
rel(see, child_3, bird_3).
rel(see, child_3, teacher_3).
rel(see, max, dog_3).
rel(see, teacher_4, child_3).
rel(see, boy_4, cat_1).
rel(see, dog_3, cat_3).
rel(see, dog_4, boy_3).
rel(see, woman_4, box_3).
rel(see, dog_3, boy_4).
rel(see, friend_3, student_2).
rel(see, teacher_2, student_2).
rel(see, friend_1, ball_2).
rel(see, bird_3, anna).
rel(see, cow_4, cat_2).
rel(see, woman_3, mary).
rel(see, child_4, field_2).
rel(see, cat_3, teacher_4).
rel(see, girl_4, letter_3).
rel(see, bird_3, cat_1).
rel(see, dog_4, mary).
rel(see, student_2, child_1).
rel(see, max, picture_2).
rel(see, boy_3, girl_2).
rel(see, bird_4, telescope_4).
rel(see, cat_4, girl_4).
rel(see, lisa, field_2).
rel(see, friend_3, horse_3).
rel(see, emma, cat_1).
rel(see, bird_4, boy_4).
rel(see, teacher_4, girl_1).
rel(see, man_2, park_4).
rel(see, student_1, lisa).
rel(see, woman_4, bill).
rel(see, student_3, city_4).
rel(see, boy_1, anna).
rel(see, dog_3, cake_1).
rel(see, friend_2, cow_1).
rel(like, tom, bird_2).
rel(like, girl_2, man_4).
rel(like, cat_3, teacher_4).
rel(like, woman_3, child_3).
rel(like, boy_1, hat_3).
rel(like, john, anna).
rel(like, woman_1, bird_2).
rel(like, girl_2, man_4).
rel(like, man_2, friend_1).
rel(like, boy_3, cat_4).
rel(like, bird_3, ball_4).
rel(like, bird_1, dog_3).
rel(like, friend_4, telescope_4).
rel(like, man_2, student_1).
rel(like, dog_3, car_3).
rel(like, student_2, garden_2).
rel(like, farmer_1, book_1).
rel(like, emma, city_4).
rel(like, boy_1, teacher_4).
rel(like, child_2, chair_4).
rel(like, woman_2, picture_3).
rel(like, dog_1, horse_3).
rel(like, farmer_1, man_4).
rel(like, man_4, chair_2).
rel(like, teacher_4, bill).
rel(like, cat_3, car_3).
rel(like, cat_4, cow_4).
rel(like, woman_2, dog_4).
rel(like, child_1, chair_3).
rel(like, horse_2, girl_2).
rel(like, dog_4, teacher_4).
rel(like, cat_1, man_2).
rel(like, girl_1, mary).
rel(like, cow_1, farmer_2).
rel(like, student_2, cow_4).
rel(like, teacher_1, field_4).
rel(like, farmer_3, cat_1).
rel(like, cat_4, student_4).
rel(like, friend_4, farmer_3).
rel(like, dog_4, farmer_3).
rel(like, friend_4, cow_4).
rel(like, girl_4, teacher_3).
rel(like, woman_4, woman_2).
rel(like, cow_3, shop_4).
rel(like, anna, farmer_1).
rel(like, bill, farmer_3).
rel(like, farmer_3, dog_3).
rel(like, cat_1, bill).
rel(like, farmer_3, bird_2).
rel(like, friend_2, cake_2).
rel(like, emma, friend_2).
rel(like, man_4, student_3).
rel(like, student_4, mary).
rel(like, farmer_2, house_4).
rel(like, dog_4, cow_2).
rel(like, cow_2, child_3).
rel(like, bird_4, horse_3).
rel(like, teacher_1, bag_1).
rel(like, teacher_1, boy_2).
rel(like, cat_3, child_3).
rel(like, girl_3, city_4).
rel(like, child_3, bird_1).
rel(like, tom, cat_2).
rel(like, farmer_3, horse_1).
rel(like, dog_1, cake_1).
rel(like, cow_3, teacher_1).
rel(like, child_2, woman_4).
rel(like, cow_2, woman_4).
rel(like, girl_3, woman_2).
rel(like, bill, girl_1).
rel(like, tom, ball_3).
rel(like, child_3, cat_3).
rel(like, cat_1, boy_3).
rel(like, bird_3, woman_1).
rel(like, horse_1, farmer_2).
rel(like, farmer_2, farmer_2).
rel(like, boy_4, dog_2).
rel(like, boy_1, teacher_2).
rel(like, lisa, boy_1).
rel(like, horse_1, farmer_3).
rel(like, woman_1, woman_3).
rel(like, dog_3, farmer_3).
rel(like, student_3, city_2).
rel(like, woman_3, farmer_3).
rel(like, bill, dog_1).
rel(like, anna, book_4).
rel(like, man_3, cat_2).
rel(like, tom, anna).
rel(like, dog_1, cake_2).
rel(like, woman_2, hill_3).
rel(like, boy_4, cow_4).
rel(like, girl_3, bird_2).
rel(like, girl_1, child_2).
rel(like, woman_3, man_3).
rel(like, lisa, bird_4).
rel(like, cat_1, bag_3).
rel(like, boy_1, man_2).
rel(like, lisa, friend_3).
rel(like, tom, anna).
rel(like, cow_4, tom).
rel(like, mary, student_1).
rel(like, friend_1, bird_1).
rel(like, woman_4, cow_1).
rel(like, cow_1, tree_4).
rel(like, girl_1, girl_3).
rel(like, friend_1, cow_1).
rel(like, girl_4, key_2).
rel(like, child_4, student_3).
rel(like, child_3, child_3).
rel(like, horse_1, bird_2).
rel(like, student_3, field_1).
rel(like, farmer_4, cat_2).
rel(like, teacher_3, teacher_4).
rel(like, sue, car_1).
rel(like, bill, cow_2).
rel(like, dog_3, cow_2).
rel(like, woman_3, farmer_2).
rel(like, girl_1, cake_2).
rel(like, student_3, child_4).
rel(like, boy_3, woman_4).
rel(like, girl_1, bone_1).
rel(like, tom, bag_4).
rel(like, girl_2, friend_3).
rel(like, boy_3, student_4).
rel(like, teacher_2, bird_3).
rel(like, cat_2, child_1).
rel(like, boy_3, horse_4).
rel(like, cat_4, boy_4).
rel(like, cat_3, apple_1).
rel(like, farmer_1, man_1).
rel(like, horse_2, anna).
rel(like, horse_2, cat_3).
rel(like, bird_2, man_4).
rel(like, friend_1, girl_3).
rel(like, cat_1, max).
rel(like, cow_3, girl_3).
rel(like, woman_1, dog_4).
rel(like, student_4, dog_2).
rel(like, girl_1, john).
rel(like, man_3, friend_2).
rel(like, bird_1, farmer_4).
rel(like, dog_2, dog_1).
rel(like, woman_2, peter).
rel(like, woman_4, house_2).
rel(like, horse_3, bag_1).
rel(like, friend_4, cow_3).
rel(like, john, ball_2).
rel(like, bill, dog_1).
rel(like, farmer_3, woman_4).
rel(like, farmer_2, shop_1).
rel(chase, teacher_4, box_2).
rel(chase, student_4, farmer_1).
rel(chase, girl_1, cat_4).
rel(chase, bird_3, key_2).
rel(chase, teacher_1, farmer_1).
rel(chase, emma, friend_3).
rel(chase, emma, city_4).
rel(chase, anna, cat_2).
rel(chase, cat_4, house_4).
rel(chase, girl_2, key_1).
rel(chase, peter, emma).
rel(chase, dog_3, bird_4).
rel(chase, cat_1, student_2).
rel(chase, boy_1, cat_4).
rel(chase, cat_4, ball_1).
rel(chase, dog_2, table_2).
rel(chase, bird_4, field_1).
rel(chase, woman_4, friend_1).
rel(chase, student_3, garden_1).
rel(chase, bird_4, cat_4).
rel(chase, cow_2, woman_1).
rel(chase, farmer_1, friend_2).
rel(chase, bird_3, friend_3).
rel(chase, friend_1, cat_3).
rel(chase, tom, john).
rel(chase, horse_4, student_1).
rel(chase, child_1, key_3).
rel(chase, cow_3, anna).
rel(chase, farmer_1, bag_4).
rel(chase, student_4, dog_3).
rel(chase, max, cow_1).
rel(chase, horse_4, key_3).
rel(chase, boy_3, boy_4).
rel(chase, woman_4, lisa).
rel(chase, cat_3, girl_1).
rel(chase, man_4, horse_4).
rel(chase, man_2, bone_3).
rel(chase, cow_2, teacher_2).
rel(chase, student_4, picture_3).
rel(chase, woman_3, field_2).
rel(chase, horse_4, shop_4).
rel(chase, friend_2, child_1).
rel(chase, friend_3, farmer_3).
rel(chase, man_4, ball_4).
rel(chase, horse_2, bag_2).
rel(chase, peter, shop_1).
rel(chase, child_2, anna).
rel(chase, child_3, field_2).
rel(chase, child_1, child_3).
rel(chase, student_4, friend_4).
rel(chase, sue, cat_4).
rel(chase, student_1, apple_3).
rel(chase, woman_1, garden_1).
rel(chase, man_1, tom).
rel(chase, child_3, horse_4).
rel(chase, dog_1, ball_3).
rel(chase, dog_2, park_3).
rel(chase, boy_1, boy_4).
rel(chase, lisa, chair_2).
rel(chase, bird_3, woman_4).
rel(chase, student_2, man_4).
rel(chase, emma, bone_2).
rel(chase, max, dog_2).
rel(chase, cat_1, key_1).
rel(chase, child_2, girl_2).
rel(chase, farmer_4, bird_4).
rel(chase, friend_1, child_1).
rel(chase, horse_2, man_3).
rel(chase, student_3, cat_3).
rel(chase, student_4, letter_2).
rel(chase, woman_2, apple_4).
rel(chase, bird_2, chair_4).
rel(chase, friend_3, cat_2).
rel(chase, bird_1, bird_2).
rel(chase, woman_2, park_2).
rel(chase, john, child_2).
rel(chase, woman_1, farmer_4).
rel(chase, mary, teacher_3).
rel(chase, cat_4, girl_1).
rel(chase, friend_1, man_1).
rel(chase, bird_4, max).
rel(chase, student_4, house_3).
rel(chase, sue, man_3).
rel(chase, farmer_2, garden_1).
rel(chase, cat_1, farmer_1).
rel(chase, student_2, dog_3).
rel(chase, boy_1, farmer_2).
rel(chase, horse_2, hill_4).
rel(chase, john, car_3).
rel(chase, dog_3, bag_2).
rel(chase, girl_4, child_1).
rel(chase, cow_2, teacher_3).
rel(chase, woman_3, child_1).
rel(chase, friend_1, horse_3).
rel(chase, max, max).
rel(chase, horse_4, car_2).
rel(chase, woman_1, cake_4).
rel(chase, bird_3, box_1).
rel(chase, woman_3, teacher_4).
rel(chase, girl_1, bird_3).
rel(chase, woman_4, woman_1).
rel(chase, cat_1, woman_3).
rel(chase, boy_2, student_1).
rel(chase, dog_4, apple_3).
rel(chase, cat_4, horse_2).
rel(chase, tom, cat_4).
rel(chase, bill, park_3).
rel(chase, man_3, woman_3).
rel(chase, man_4, tom).
rel(chase, dog_2, park_2).
rel(chase, cow_4, man_4).
rel(chase, teacher_4, farmer_1).
rel(chase, woman_4, park_1).
rel(chase, student_3, chair_1).
rel(chase, friend_3, farmer_4).
rel(chase, friend_2, boy_1).
rel(chase, bird_4, cat_1).
rel(chase, lisa, hat_4).
rel(chase, friend_1, boy_3).
rel(chase, john, child_4).
rel(chase, bill, boy_2).
rel(chase, girl_1, sue).
rel(chase, cat_2, boy_4).
rel(chase, boy_1, girl_3).
rel(chase, horse_4, teacher_3).
rel(chase, peter, bird_1).
rel(chase, horse_1, friend_2).
rel(chase, child_2, garden_2).
rel(chase, mary, dog_3).
rel(chase, bird_3, boy_1).
rel(chase, horse_1, bird_1).
rel(chase, girl_2, dog_4).
rel(chase, max, hat_3).
rel(chase, friend_3, friend_3).
rel(chase, student_2, horse_2).
rel(chase, farmer_1, man_3).
rel(chase, john, picture_1).
rel(chase, cow_2, child_3).
rel(chase, man_4, cat_3).
rel(chase, mary, bird_3).
rel(chase, tom, bone_1).
rel(chase, farmer_4, farmer_3).
rel(chase, woman_4, car_2).
rel(chase, bird_3, teacher_1).
rel(chase, peter, picture_2).
rel(chase, dog_3, child_2).
rel(chase, farmer_3, farmer_3).
rel(chase, horse_3, box_2).
rel(chase, man_3, tree_3).
rel(chase, man_2, sue).
rel(own, bird_3, emma).
rel(own, cat_1, cake_4).
rel(own, cat_2, bird_4).
rel(own, horse_2, box_3).
rel(own, anna, horse_3).
rel(own, farmer_1, boy_1).
rel(own, student_3, bird_1).
rel(own, cow_1, dog_2).
rel(own, sue, shop_1).
rel(own, boy_1, student_3).
rel(own, friend_3, child_3).
rel(own, friend_3, man_4).
rel(own, teacher_1, lisa).
rel(own, bird_4, farmer_4).
rel(own, girl_2, key_3).
rel(own, bird_4, mary).
rel(own, woman_2, man_1).
rel(own, dog_2, chair_4).
rel(own, cat_4, boy_3).
rel(own, woman_4, man_4).
rel(own, teacher_2, farmer_2).
rel(own, man_4, hill_2).
rel(own, girl_3, woman_1).
rel(own, teacher_3, cat_1).
rel(own, friend_4, city_1).
rel(own, child_3, boy_4).
rel(own, emma, anna).
rel(own, student_2, man_2).
rel(own, bird_4, river_4).
rel(own, mary, telescope_2).
rel(own, student_4, teacher_3).
rel(own, bird_1, picture_3).
rel(own, farmer_3, table_3).
rel(own, friend_2, ball_1).
rel(own, friend_1, key_2).
rel(own, teacher_4, emma).
rel(own, bill, woman_4).
rel(own, farmer_4, cow_2).
rel(own, woman_2, teacher_1).
rel(own, student_2, student_4).
rel(own, child_3, bag_4).
rel(own, bird_1, cow_3).
rel(own, man_2, bone_3).
rel(own, girl_4, farmer_1).
rel(own, bird_4, horse_3).
rel(own, peter, horse_4).
rel(own, teacher_1, girl_3).
rel(own, farmer_2, boy_3).
rel(own, woman_4, teacher_3).
rel(own, woman_4, emma).
rel(own, peter, teacher_3).
rel(own, emma, friend_4).
rel(own, horse_4, girl_3).
rel(own, max, horse_4).
rel(own, cat_4, bird_1).
rel(own, man_1, student_2).
rel(own, farmer_3, cow_4).
rel(own, bill, bill).
rel(own, teacher_1, car_2).
rel(own, horse_4, sue).
rel(own, woman_2, farmer_2).
rel(own, dog_2, woman_2).
rel(own, woman_1, boy_3).
rel(own, cat_1, child_2).
rel(own, farmer_2, teacher_4).
rel(own, girl_4, student_3).
rel(own, dog_2, cow_4).
rel(own, farmer_3, teacher_3).
rel(own, woman_2, field_3).
rel(own, man_2, teacher_2).
rel(own, tom, house_3).
rel(own, student_2, car_3).
rel(own, girl_2, woman_1).
rel(own, student_4, child_1).
rel(own, bird_4, man_1).
rel(own, woman_2, cat_3).
rel(own, horse_4, farmer_2).
rel(own, mary, child_3).
rel(own, cat_3, field_2).
rel(own, woman_4, chair_1).
rel(own, student_1, child_2).
rel(own, dog_1, friend_2).
rel(own, lisa, key_1).
rel(own, cat_3, city_1).
rel(own, girl_2, anna).
rel(own, horse_4, hat_2).
rel(own, boy_3, woman_3).
rel(own, bird_3, lisa).
rel(own, child_3, woman_3).
rel(own, farmer_4, emma).
rel(own, boy_2, cat_2).
rel(own, lisa, mary).
rel(own, farmer_2, boy_1).
rel(own, friend_1, picture_3).
rel(own, woman_2, man_2).
rel(own, friend_2, max).
rel(own, boy_4, man_3).
rel(own, tom, boy_4).
rel(own, friend_3, dog_2).
rel(own, bird_1, child_1).
rel(own, student_4, mary).
rel(own, boy_3, man_4).
rel(own, anna, tom).
rel(own, teacher_3, horse_2).
rel(own, mary, student_3).
rel(own, man_1, mary).
rel(own, cow_3, cow_1).
rel(own, girl_3, ball_2).
rel(own, lisa, picture_3).
rel(own, student_2, boy_3).
rel(own, dog_2, man_4).
rel(own, dog_1, emma).
rel(own, tom, friend_1).
rel(own, tom, boy_3).
rel(own, cow_3, bird_3).
rel(own, friend_1, farmer_4).
rel(own, child_2, bird_3).
rel(own, bird_2, tom).
rel(own, cat_4, cat_1).
rel(own, anna, friend_3).
rel(own, horse_3, lisa).
rel(own, friend_1, cat_1).
rel(own, cat_1, friend_4).
rel(own, horse_1, horse_2).
rel(own, farmer_4, student_2).
rel(own, farmer_1, girl_3).
rel(own, farmer_3, hill_2).
rel(own, man_4, cat_1).
rel(own, horse_4, friend_4).
rel(own, lisa, farmer_2).
rel(own, farmer_2, child_2).
rel(own, teacher_1, city_2).
rel(own, student_2, anna).
rel(own, dog_2, horse_1).
rel(own, student_4, dog_1).
rel(own, cow_3, hat_4).
rel(own, child_2, student_4).
rel(own, john, bird_4).
rel(own, cat_2, hat_3).
rel(own, girl_3, woman_3).
rel(own, anna, box_2).
rel(own, farmer_3, house_1).
rel(own, woman_3, farmer_4).
rel(own, max, bone_1).
rel(own, cat_3, lisa).
rel(own, student_4, cat_3).
rel(own, teacher_1, dog_3).
rel(own, child_1, river_4).
rel(own, dog_4, garden_2).
rel(own, farmer_3, girl_1).
rel(read, tom, child_3).
rel(read, cow_4, boy_2).
rel(read, friend_1, boy_3).
rel(read, man_4, man_3).
rel(read, horse_2, man_2).
rel(read, girl_1, chair_3).
rel(read, bird_4, cow_1).
rel(read, friend_4, man_4).
rel(read, man_2, girl_4).
rel(read, student_2, horse_2).
rel(read, horse_4, student_1).
rel(read, bill, mary).
rel(read, woman_3, cow_2).
rel(read, farmer_4, bag_3).
rel(read, cow_3, man_3).
rel(read, cat_4, book_1).
rel(read, sue, student_3).
rel(read, child_1, child_3).
rel(read, man_4, garden_3).
rel(read, teacher_2, cat_2).
rel(read, teacher_3, man_3).
rel(read, woman_1, man_3).
rel(read, horse_2, hat_2).
rel(read, student_1, hill_4).
rel(read, lisa, girl_4).
rel(read, dog_3, max).
rel(read, farmer_3, dog_1).
rel(read, cow_1, woman_1).
rel(read, cat_2, shop_1).
rel(read, emma, horse_1).
rel(read, child_3, student_1).
rel(read, cow_2, farmer_1).
rel(read, emma, shop_1).
rel(read, teacher_1, hill_2).
rel(read, cat_3, table_2).
rel(read, horse_2, farmer_2).
rel(read, teacher_1, dog_4).
rel(read, farmer_3, child_4).
rel(read, bird_4, girl_4).
rel(read, horse_3, man_4).
rel(read, horse_2, box_4).
rel(read, farmer_1, cake_2).
rel(read, emma, tree_3).
rel(read, dog_1, tom).
rel(read, teacher_4, student_4).
rel(read, friend_2, child_1).
rel(read, student_3, horse_2).
rel(read, teacher_1, car_4).
rel(read, cat_2, hill_4).
rel(read, girl_2, man_4).
rel(read, girl_2, picture_4).
rel(read, child_3, boy_3).
rel(read, teacher_4, cat_1).
rel(read, child_4, cow_2).
rel(read, woman_2, man_1).
rel(read, man_4, park_4).
rel(read, teacher_3, farmer_2).
rel(read, boy_4, friend_2).
rel(read, cat_3, teacher_2).
rel(read, horse_3, cow_2).
rel(read, friend_3, cat_3).
rel(read, dog_4, book_1).
rel(read, bird_3, man_2).
rel(read, woman_4, bill).
rel(read, farmer_3, friend_4).
rel(read, bird_3, girl_1).
rel(read, farmer_1, cow_3).
rel(read, cat_1, bird_2).
rel(read, cow_1, boy_2).
rel(read, cow_4, boy_4).
rel(read, girl_4, woman_1).
rel(read, teacher_1, teacher_4).
rel(read, man_1, apple_4).
rel(read, girl_1, farmer_3).
rel(read, boy_4, park_4).
rel(read, friend_2, cat_3).
rel(read, teacher_3, book_1).
rel(read, bird_4, teacher_4).
rel(read, farmer_1, ball_1).
rel(read, boy_4, bone_2).
rel(read, cat_3, friend_2).
rel(read, farmer_2, field_2).
rel(read, girl_2, girl_3).
rel(read, dog_1, boy_3).
rel(read, cow_3, garden_2).
rel(read, teacher_2, cake_2).
rel(read, man_4, woman_4).
rel(read, max, park_3).
rel(read, student_4, student_2).
rel(read, mary, girl_4).
rel(read, cow_1, letter_1).
rel(read, woman_2, bill).
rel(read, cow_2, horse_4).
rel(read, farmer_3, woman_2).
rel(read, child_3, student_4).
rel(read, sue, student_2).
rel(read, horse_4, friend_2).
rel(read, bird_1, letter_4).
rel(read, farmer_3, cat_3).
rel(read, bird_4, student_4).
rel(read, horse_2, cat_3).
rel(read, cow_2, farmer_3).
rel(read, man_2, apple_4).
rel(read, boy_4, dog_1).
rel(read, horse_2, cat_2).
rel(read, farmer_1, hat_2).
rel(read, mary, letter_1).
rel(read, lisa, woman_1).
rel(read, woman_1, teacher_3).
rel(read, child_1, bird_2).
rel(read, girl_3, key_4).
rel(read, teacher_4, child_4).
rel(read, teacher_4, car_4).
rel(read, dog_4, cat_1).
rel(read, man_4, bird_4).
rel(read, farmer_2, bag_4).
rel(read, teacher_2, student_2).
rel(read, anna, boy_3).
rel(read, cat_2, key_1).
rel(read, girl_3, key_1).
rel(read, farmer_3, girl_4).
rel(read, farmer_1, picture_3).
rel(read, teacher_1, friend_2).
rel(read, girl_1, student_3).
rel(read, max, field_2).
rel(read, dog_1, horse_1).
rel(read, boy_3, river_3).
rel(read, dog_1, dog_3).
rel(read, cow_2, ball_2).
rel(read, boy_2, horse_2).
rel(read, max, student_2).
rel(read, child_4, hat_3).
rel(read, dog_1, telescope_3).
rel(read, cat_3, student_3).
rel(read, girl_3, bird_1).
rel(read, boy_3, girl_3).
rel(read, boy_3, river_2).
rel(read, woman_2, cat_4).
rel(read, cow_2, farmer_4).
rel(read, peter, anna).
rel(read, bird_2, bird_3).
rel(read, tom, key_1).
rel(read, dog_3, farmer_3).
rel(read, cow_1, student_3).
rel(read, peter, chair_2).
rel(read, girl_3, bone_3).
rel(read, woman_2, tom).
rel(read, man_4, man_2).
rel(read, cat_3, farmer_2).
rel(read, john, field_4).
rel(eat, bird_3, cow_2).
rel(eat, lisa, cat_3).
rel(eat, mary, bag_4).
rel(eat, max, mary).
rel(eat, woman_3, boy_4).
rel(eat, child_1, girl_3).
rel(eat, child_4, bone_4).
rel(eat, man_1, house_3).
rel(eat, horse_3, chair_2).
rel(eat, child_2, child_1).
rel(eat, friend_1, cat_2).
rel(eat, bird_4, girl_3).
rel(eat, friend_2, girl_1).
rel(eat, bird_3, telescope_1).
rel(eat, bird_2, dog_3).
rel(eat, boy_3, child_4).
rel(eat, girl_3, horse_3).
rel(eat, student_3, boy_1).
rel(eat, girl_2, bag_2).
rel(eat, horse_2, teacher_3).
rel(eat, cat_3, horse_1).
rel(eat, teacher_3, boy_4).
rel(eat, tom, key_1).
rel(eat, girl_4, bird_4).
rel(eat, horse_1, boy_4).
rel(eat, bird_3, bird_1).
rel(eat, dog_4, boy_4).
rel(eat, teacher_1, student_4).
rel(eat, girl_3, bone_2).
rel(eat, bird_1, boy_4).
rel(eat, cow_3, house_2).
rel(eat, dog_1, mary).
rel(eat, boy_1, hill_1).
rel(eat, girl_3, cow_2).
rel(eat, girl_2, teacher_3).
rel(eat, bird_3, student_2).
rel(eat, anna, child_1).
rel(eat, bill, cat_3).
rel(eat, friend_1, student_2).
rel(eat, cow_2, dog_4).
rel(eat, girl_1, chair_1).
rel(eat, bird_1, boy_3).
rel(eat, student_2, boy_4).
rel(eat, emma, garden_3).
rel(eat, farmer_2, hat_4).
rel(eat, dog_3, garden_1).
rel(eat, girl_1, boy_3).
rel(eat, sue, friend_3).
rel(eat, max, student_4).
rel(eat, mary, friend_2).
rel(eat, girl_1, girl_3).
rel(eat, sue, anna).
rel(eat, man_3, teacher_4).
rel(eat, bird_4, sue).
rel(eat, horse_2, teacher_1).
rel(eat, bill, letter_2).
rel(eat, boy_1, hat_1).
rel(eat, dog_4, bag_3).
rel(eat, bird_3, tree_4).
rel(eat, child_4, student_1).
rel(eat, boy_3, city_2).
rel(eat, anna, child_3).
rel(eat, student_4, tree_4).
rel(eat, cow_2, child_1).
rel(eat, bird_3, man_2).
rel(eat, cow_1, lisa).
rel(eat, farmer_1, peter).
rel(eat, student_4, garden_1).
rel(eat, teacher_2, bone_4).
rel(eat, emma, man_2).
rel(eat, teacher_4, picture_4).
rel(eat, man_4, boy_1).
rel(eat, cat_1, cat_2).
rel(eat, teacher_1, dog_2).
rel(eat, woman_1, horse_2).
rel(eat, tom, cow_4).
rel(eat, horse_2, cat_1).
rel(eat, friend_4, cow_4).
rel(eat, girl_4, bone_3).
rel(eat, man_2, letter_1).
rel(eat, tom, apple_3).
rel(eat, dog_2, mary).
rel(eat, boy_2, friend_1).
rel(eat, cow_1, park_4).
rel(eat, man_1, boy_1).
rel(eat, dog_3, friend_3).
rel(eat, cat_1, friend_3).
rel(eat, friend_2, bird_1).
rel(eat, girl_3, apple_1).
rel(eat, peter, boy_2).
rel(eat, teacher_3, friend_4).
rel(eat, student_4, tom).
rel(eat, girl_3, student_3).
rel(eat, lisa, cat_1).
rel(eat, teacher_3, friend_4).
rel(eat, teacher_4, horse_2).
rel(eat, teacher_1, girl_1).
rel(eat, girl_2, cat_2).
rel(eat, lisa, bird_3).
rel(eat, dog_4, woman_2).
rel(eat, horse_2, table_3).
rel(eat, girl_1, bill).
rel(eat, horse_4, student_2).
rel(eat, girl_4, dog_3).
rel(eat, child_1, cat_1).
rel(eat, friend_2, child_2).
rel(eat, lisa, key_4).
rel(eat, girl_1, key_3).
rel(eat, emma, horse_2).
rel(eat, girl_3, city_2).
rel(eat, girl_1, key_1).
rel(eat, student_4, anna).
rel(eat, cat_3, lisa).
rel(eat, horse_1, cat_1).
rel(eat, boy_1, table_3).
rel(eat, child_3, teacher_1).
rel(eat, girl_3, bill).
rel(eat, child_3, child_1).
rel(eat, farmer_2, key_1).
rel(eat, peter, lisa).
rel(eat, horse_2, house_4).
rel(eat, bird_1, woman_2).
rel(eat, boy_4, student_4).
rel(eat, student_2, tree_2).
rel(eat, dog_3, horse_4).
rel(eat, peter, tree_3).
rel(eat, horse_2, letter_2).
rel(eat, bird_4, emma).
rel(eat, farmer_1, boy_1).
rel(eat, child_4, tom).
rel(eat, man_3, woman_3).
rel(eat, student_2, picture_4).
rel(eat, lisa, garden_4).
rel(eat, emma, cow_2).
rel(eat, cow_1, man_4).
rel(eat, friend_1, box_4).
rel(eat, man_2, telescope_4).
rel(eat, child_3, letter_2).
rel(eat, cow_3, teacher_2).
rel(eat, woman_2, friend_3).
rel(eat, woman_4, friend_3).
rel(eat, woman_3, hill_3).
rel(eat, child_4, cow_1).
rel(eat, bird_4, river_1).
rel(eat, sue, student_3).
rel(eat, mary, tree_3).
rel(eat, cow_3, cat_3).
rel(eat, girl_4, horse_3).
rel(eat, cat_3, cat_2).
rel(eat, teacher_2, tree_4).
rel(find, girl_3, dog_1).
rel(find, child_1, garden_4).
rel(find, friend_4, friend_1).
rel(find, child_2, girl_3).
rel(find, teacher_1, boy_3).
rel(find, girl_3, child_1).
rel(find, peter, peter).
rel(find, bird_2, book_4).
rel(find, boy_3, farmer_2).
rel(find, tom, horse_3).
rel(find, boy_1, woman_2).
rel(find, cat_1, bird_3).
rel(find, friend_4, cow_1).
rel(find, dog_3, woman_1).
rel(find, child_2, horse_1).
rel(find, lisa, chair_1).
rel(find, friend_4, man_4).
rel(find, cow_1, cat_2).
rel(find, child_4, horse_3).
rel(find, boy_1, chair_1).
rel(find, child_2, dog_1).
rel(find, child_4, child_2).
rel(find, boy_4, student_2).
rel(find, boy_2, park_1).
rel(find, lisa, key_1).
rel(find, friend_3, book_3).
rel(find, woman_1, girl_2).
rel(find, horse_2, picture_1).
rel(find, student_2, student_1).
rel(find, bird_2, horse_4).
rel(find, cow_1, woman_3).
rel(find, boy_3, bone_2).
rel(find, boy_2, woman_2).
rel(find, farmer_3, friend_3).
rel(find, girl_4, cow_4).
rel(find, student_3, dog_1).
rel(find, woman_4, chair_3).
rel(find, child_3, boy_3).
rel(find, man_3, boy_2).
rel(find, boy_2, man_2).
rel(find, man_2, child_3).
rel(find, horse_1, horse_3).
rel(find, dog_3, letter_1).
rel(find, girl_4, farmer_4).
rel(find, teacher_1, friend_3).
rel(find, john, woman_3).
rel(find, lisa, horse_4).
rel(find, man_1, letter_1).
rel(find, sue, tree_3).
rel(find, cat_4, shop_1).
rel(find, bill, woman_3).
rel(find, mary, student_1).
rel(find, cat_1, girl_1).
rel(find, boy_2, max).
rel(find, emma, ball_4).
rel(find, max, friend_1).
rel(find, friend_3, bone_2).
rel(find, farmer_1, teacher_2).
rel(find, sue, girl_3).
rel(find, woman_1, teacher_2).
rel(find, friend_1, horse_1).
rel(find, boy_4, cow_3).
rel(find, cow_1, student_4).
rel(find, cat_1, student_2).
rel(find, horse_2, man_4).
rel(find, man_4, student_1).
rel(find, woman_2, teacher_3).
rel(find, boy_3, boy_3).
rel(find, teacher_1, dog_3).
rel(find, boy_3, friend_4).
rel(find, friend_1, letter_1).
rel(find, child_3, cow_3).
rel(find, bird_3, bone_3).
rel(find, woman_3, friend_4).
rel(find, woman_1, man_4).
rel(find, farmer_4, student_4).
rel(find, teacher_2, bird_1).
rel(find, horse_2, cow_2).
rel(find, woman_2, cow_3).
rel(find, child_2, cow_2).
rel(find, woman_2, farmer_3).
rel(find, cat_2, chair_2).
rel(find, student_4, student_4).
rel(find, student_2, river_2).
rel(find, cat_1, max).
rel(find, cat_3, horse_1).
rel(find, cat_2, telescope_1).
rel(find, cow_3, child_4).
rel(find, girl_4, bird_2).
rel(find, farmer_4, hill_2).
rel(find, woman_4, child_4).
rel(find, student_4, horse_2).
rel(find, friend_2, cow_1).
rel(find, dog_3, park_1).
rel(find, woman_3, garden_3).
rel(find, lisa, boy_1).
rel(find, child_1, man_2).
rel(find, teacher_2, woman_2).
rel(find, student_4, tree_2).
rel(find, man_4, boy_2).
rel(find, farmer_4, dog_1).
rel(find, bird_2, mary).
rel(find, girl_1, park_4).
rel(find, horse_1, teacher_1).
rel(find, cow_2, student_1).
rel(find, bird_2, tom).
rel(find, farmer_4, teacher_3).
rel(find, child_1, man_2).
rel(find, horse_3, child_1).
rel(find, cow_4, peter).
rel(find, teacher_4, book_1).
rel(find, cat_4, telescope_4).
rel(find, dog_1, boy_1).
rel(find, child_2, lisa).
rel(find, farmer_4, man_1).
rel(find, man_3, boy_4).
rel(find, horse_4, box_1).
rel(find, cat_3, girl_2).
rel(find, dog_3, bone_2).
rel(find, child_2, boy_4).
rel(find, tom, hill_4).
rel(find, woman_4, farmer_3).
rel(find, mary, box_2).
rel(find, bird_2, river_4).
rel(find, dog_3, man_3).
rel(find, farmer_3, man_4).
rel(find, boy_4, garden_4).
rel(find, girl_4, peter).
rel(find, boy_2, farmer_4).
rel(find, man_1, chair_3).
rel(find, girl_2, garden_1).
rel(find, child_4, teacher_4).
rel(find, cat_3, peter).
rel(find, emma, student_3).
rel(find, cow_4, cat_1).
rel(find, woman_2, woman_1).
rel(find, bird_4, dog_1).
rel(find, mary, sue).
rel(find, cow_4, boy_2).
rel(find, student_2, cat_1).
rel(find, horse_1, friend_4).
rel(find, farmer_4, max).
rel(find, dog_3, friend_2).
rel(find, john, key_2).
rel(find, emma, house_1).
rel(find, woman_1, book_1).
rel(find, child_2, child_4).
rel(find, farmer_2, city_2).
rel(find, cat_1, box_1).
rel(find, child_1, girl_2).
rel(buy, teacher_1, cat_3).
rel(buy, mary, teacher_2).
rel(buy, child_4, table_2).
rel(buy, friend_2, park_2).
rel(buy, girl_2, girl_1).
rel(buy, student_3, park_1).
rel(buy, man_2, shop_2).
rel(buy, teacher_4, hill_3).
rel(buy, student_4, apple_1).
rel(buy, boy_1, car_2).
rel(buy, teacher_3, boy_4).
rel(buy, dog_3, cat_3).
rel(buy, horse_2, cat_4).
rel(buy, cow_3, girl_2).
rel(buy, cow_4, friend_3).
rel(buy, woman_1, cow_4).
rel(buy, cat_2, girl_1).
rel(buy, peter, dog_4).
rel(buy, bird_3, farmer_3).
rel(buy, boy_3, ball_4).
rel(buy, dog_2, bone_3).
rel(buy, cow_2, student_1).
rel(buy, cat_4, field_4).
rel(buy, teacher_1, dog_2).
rel(buy, child_1, max).
rel(buy, bird_3, max).
rel(buy, boy_3, man_1).
rel(buy, bird_1, anna).
rel(buy, anna, student_3).
rel(buy, teacher_4, shop_3).
rel(buy, woman_2, friend_1).
rel(buy, friend_2, dog_1).
rel(buy, tom, friend_2).
rel(buy, woman_3, bird_1).
rel(buy, tom, woman_2).
rel(buy, woman_3, horse_2).
rel(buy, cow_4, bill).
rel(buy, teacher_3, key_3).
rel(buy, girl_3, bone_2).
rel(buy, horse_2, student_1).
rel(buy, friend_2, emma).
rel(buy, boy_2, child_2).
rel(buy, cat_2, picture_2).
rel(buy, cat_3, bag_2).
rel(buy, dog_2, boy_4).
rel(buy, child_2, dog_1).
rel(buy, horse_2, cow_3).
rel(buy, bird_3, mary).
rel(buy, lisa, cat_4).
rel(buy, bird_1, man_2).
rel(buy, teacher_2, student_1).
rel(buy, man_1, john).
rel(buy, man_2, farmer_4).
rel(buy, man_1, cat_3).
rel(buy, sue, cat_4).
rel(buy, peter, bird_3).
rel(buy, cat_1, teacher_4).
rel(buy, cat_2, sue).
rel(buy, child_3, tom).
rel(buy, cow_3, telescope_4).
rel(buy, bill, cat_2).
rel(buy, sue, sue).
rel(buy, dog_1, horse_3).
rel(buy, cat_2, cow_2).
rel(buy, cat_3, chair_3).
rel(buy, friend_4, bird_3).
rel(buy, cow_4, cat_2).
rel(buy, dog_3, boy_1).
rel(buy, man_4, friend_3).
rel(buy, woman_2, woman_4).
rel(buy, bill, cow_2).
rel(buy, girl_4, farmer_4).
rel(buy, student_2, horse_3).
rel(buy, horse_4, boy_2).
rel(buy, student_1, woman_2).
rel(buy, bird_4, sue).
rel(buy, boy_1, cow_1).
rel(buy, friend_4, river_3).
rel(buy, girl_1, house_1).
rel(buy, teacher_3, child_3).
rel(buy, boy_4, boy_3).
rel(buy, friend_2, farmer_4).
rel(buy, friend_1, student_1).
rel(buy, horse_3, key_1).
rel(buy, man_4, student_2).
rel(buy, friend_3, dog_4).
rel(buy, woman_2, teacher_2).
rel(buy, child_1, man_3).
rel(buy, cow_1, horse_1).
rel(buy, girl_3, student_1).
rel(buy, man_2, telescope_1).
rel(buy, man_4, child_1).
rel(buy, girl_1, cat_3).
rel(buy, dog_2, john).
rel(buy, dog_4, hill_3).
rel(buy, friend_1, table_2).
rel(buy, cat_1, friend_4).
rel(buy, cow_2, boy_4).
rel(buy, teacher_1, hat_2).
rel(buy, tom, girl_2).
rel(buy, farmer_2, farmer_2).
rel(buy, bird_1, friend_4).
rel(buy, dog_4, apple_2).
rel(buy, student_3, house_2).
rel(buy, student_2, peter).
rel(buy, child_1, student_1).
rel(buy, anna, woman_4).
rel(buy, teacher_2, dog_3).
rel(buy, girl_3, girl_4).
rel(buy, child_1, boy_2).
rel(buy, horse_4, book_2).
rel(buy, cat_4, bird_4).
rel(buy, teacher_2, horse_2).
rel(buy, teacher_1, teacher_1).
rel(buy, girl_2, bird_3).
rel(buy, cow_4, teacher_4).
rel(buy, friend_2, girl_1).
rel(buy, dog_4, emma).
rel(buy, peter, boy_2).
rel(buy, girl_2, shop_2).
rel(buy, tom, tree_2).
rel(buy, teacher_1, horse_2).
rel(buy, man_3, field_3).
rel(buy, mary, tom).
rel(buy, teacher_1, emma).
rel(buy, dog_4, girl_2).
rel(buy, man_1, dog_4).
rel(buy, dog_3, sue).
rel(buy, horse_1, bird_3).
rel(buy, friend_1, emma).
rel(buy, peter, man_2).
rel(buy, student_4, horse_4).
rel(buy, teacher_4, teacher_3).
rel(buy, student_3, dog_4).
rel(buy, teacher_1, hill_4).
rel(buy, dog_1, cow_3).
rel(buy, woman_2, shop_2).
rel(buy, teacher_4, sue).
rel(buy, child_1, ball_1).
rel(buy, cow_2, cow_4).
rel(buy, bird_3, bone_3).
rel(buy, man_4, city_2).
rel(buy, horse_1, cat_2).
rel(buy, cow_4, bag_2).
rel(buy, horse_2, ball_3).
rel(buy, farmer_3, bird_3).
rel(buy, sue, bird_4).
rel(buy, dog_2, car_4).
rel(buy, cow_2, horse_2).
rel(buy, horse_1, child_1).
rel(carry, teacher_4, cat_4).
rel(carry, dog_4, woman_4).
rel(carry, teacher_1, apple_1).
rel(carry, boy_2, teacher_2).
rel(carry, cow_2, horse_2).
rel(carry, child_1, farmer_4).
rel(carry, peter, boy_4).
rel(carry, dog_3, farmer_2).
rel(carry, girl_2, boy_4).
rel(carry, cow_1, bag_2).
rel(carry, teacher_1, cow_3).
rel(carry, bird_4, farmer_2).
rel(carry, teacher_2, farmer_1).
rel(carry, woman_4, ball_1).
rel(carry, man_4, mary).
rel(carry, cat_4, john).
rel(carry, cow_4, boy_4).
rel(carry, john, boy_2).
rel(carry, boy_2, cow_3).
rel(carry, anna, john).
rel(carry, max, cake_1).
rel(carry, horse_1, child_2).
rel(carry, man_3, friend_2).
rel(carry, mary, student_2).
rel(carry, woman_2, child_2).
rel(carry, dog_4, bird_3).
rel(carry, cat_2, boy_4).
rel(carry, mary, park_2).
rel(carry, horse_4, girl_4).
rel(carry, woman_2, sue).
rel(carry, woman_4, boy_3).
rel(carry, bird_1, woman_1).
rel(carry, cow_1, man_2).
rel(carry, horse_1, park_1).
rel(carry, dog_1, river_2).
rel(carry, child_3, friend_1).
rel(carry, horse_1, house_4).
rel(carry, boy_3, max).
rel(carry, cat_3, book_1).
rel(carry, farmer_3, john).
rel(carry, bill, cake_4).
rel(carry, child_2, farmer_2).
rel(carry, cat_3, lisa).
rel(carry, cat_2, table_1).
rel(carry, farmer_3, ball_1).
rel(carry, boy_3, horse_3).
rel(carry, friend_1, girl_3).
rel(carry, sue, man_3).
rel(carry, cow_3, field_2).
rel(carry, dog_4, emma).
rel(carry, emma, lisa).
rel(carry, horse_3, student_2).
rel(carry, woman_4, student_1).
rel(carry, boy_3, child_3).
rel(carry, bird_1, child_1).
rel(carry, john, bag_1).
rel(carry, friend_3, cat_4).
rel(carry, friend_3, bird_1).
rel(carry, teacher_4, bird_1).
rel(carry, woman_2, field_2).
rel(carry, man_3, horse_4).
rel(carry, dog_3, horse_4).
rel(carry, man_1, apple_4).
rel(carry, emma, chair_3).
rel(carry, bill, park_2).
rel(carry, tom, dog_4).
rel(carry, woman_1, dog_2).
rel(carry, cow_1, man_1).
rel(carry, friend_4, girl_4).
rel(carry, max, garden_1).
rel(carry, friend_3, horse_4).
rel(carry, emma, teacher_3).
rel(carry, max, cat_2).
rel(carry, woman_4, woman_1).
rel(carry, anna, cow_1).
rel(carry, horse_3, park_3).
rel(carry, farmer_2, dog_3).
rel(carry, farmer_1, river_2).
rel(carry, farmer_1, girl_3).
rel(carry, boy_1, cat_3).
rel(carry, student_2, bird_4).
rel(carry, teacher_4, ball_3).
rel(carry, child_3, student_3).
rel(carry, cat_3, lisa).
rel(carry, cow_1, child_3).
rel(carry, cat_4, bill).
rel(carry, man_3, man_4).
rel(carry, child_1, telescope_1).
rel(carry, child_4, bird_4).
rel(carry, boy_3, teacher_2).
rel(carry, farmer_1, key_2).
rel(carry, girl_1, bone_2).
rel(carry, cow_1, woman_4).
rel(carry, teacher_3, girl_4).
rel(carry, cat_3, picture_1).
rel(carry, cow_1, bird_2).
rel(carry, bird_4, cow_1).
rel(carry, cow_3, friend_4).
rel(carry, woman_4, farmer_1).
rel(carry, horse_2, dog_3).
rel(carry, boy_1, dog_2).
rel(carry, student_4, bird_4).
rel(carry, farmer_3, child_1).
rel(carry, boy_1, child_1).
rel(carry, bill, woman_2).
rel(carry, boy_2, hill_3).
rel(carry, woman_4, farmer_4).
rel(carry, tom, bird_1).
rel(carry, john, bird_1).
rel(carry, man_1, bird_3).
rel(carry, man_1, boy_4).
rel(carry, horse_2, horse_4).
rel(carry, woman_3, teacher_3).
rel(carry, sue, bird_4).
rel(carry, bird_1, man_2).
rel(carry, friend_4, cat_1).
rel(carry, teacher_2, tom).
rel(carry, woman_2, telescope_4).
rel(carry, cat_1, farmer_3).
rel(carry, dog_4, box_3).
rel(carry, john, letter_4).
rel(carry, friend_4, garden_1).
rel(carry, friend_3, table_2).
rel(carry, teacher_4, bird_1).
rel(carry, horse_2, hat_4).
rel(carry, cow_2, bird_1).
rel(carry, farmer_3, student_4).
rel(carry, cat_1, student_2).
rel(carry, farmer_3, woman_1).
rel(carry, friend_2, chair_1).
rel(carry, child_4, woman_2).
rel(carry, teacher_2, field_4).
rel(carry, teacher_4, apple_2).
rel(carry, cow_2, child_1).
rel(carry, girl_1, cow_4).
rel(carry, max, bird_2).
rel(carry, farmer_1, man_4).
rel(carry, peter, farmer_2).
rel(carry, horse_4, telescope_1).
rel(carry, boy_2, tree_2).
rel(carry, farmer_4, letter_1).
rel(carry, girl_4, field_3).
rel(carry, boy_1, park_3).
rel(carry, dog_2, dog_4).
rel(carry, student_2, boy_3).
rel(carry, dog_1, horse_4).
rel(carry, woman_3, bone_1).
rel(carry, sue, chair_3).
rel(carry, dog_1, man_1).
rel(carry, woman_2, boy_3).
rel(watch, woman_3, hat_1).
rel(watch, cow_3, lisa).
rel(watch, bird_3, woman_4).
rel(watch, bird_2, sue).
rel(watch, cat_1, chair_1).
rel(watch, cow_4, tree_3).
rel(watch, farmer_1, bill).
rel(watch, child_4, bone_4).
rel(watch, farmer_1, john).
rel(watch, child_2, teacher_4).
rel(watch, cow_2, girl_1).
rel(watch, bird_4, woman_4).
rel(watch, horse_2, car_1).
rel(watch, student_3, telescope_4).
rel(watch, anna, hill_4).
rel(watch, woman_4, girl_3).
rel(watch, boy_1, farmer_1).
rel(watch, cat_2, river_2).
rel(watch, woman_2, field_4).
rel(watch, cow_3, cow_1).
rel(watch, anna, man_2).
rel(watch, girl_1, friend_4).
rel(watch, sue, picture_3).
rel(watch, child_2, cow_2).
rel(watch, cat_1, bone_2).
rel(watch, girl_1, hill_3).
rel(watch, friend_1, john).
rel(watch, dog_1, table_1).
rel(watch, child_1, telescope_4).
rel(watch, girl_1, friend_3).
rel(watch, cat_2, teacher_3).
rel(watch, student_1, horse_2).
rel(watch, lisa, hill_4).
rel(watch, dog_3, horse_2).
rel(watch, cat_2, man_4).
rel(watch, horse_4, box_2).
rel(watch, dog_1, student_2).
rel(watch, student_3, shop_3).
rel(watch, dog_2, field_2).
rel(watch, teacher_4, farmer_4).
rel(watch, woman_3, sue).
rel(watch, teacher_4, man_1).
rel(watch, john, horse_3).
rel(watch, teacher_4, chair_2).
rel(watch, child_2, table_2).
rel(watch, teacher_2, farmer_4).
rel(watch, horse_1, student_4).
rel(watch, bird_3, house_2).
rel(watch, child_4, bill).
rel(watch, bird_3, chair_2).
rel(watch, horse_3, dog_4).
rel(watch, boy_2, horse_1).
rel(watch, horse_2, boy_3).
rel(watch, sue, hat_3).
rel(watch, cat_2, boy_1).
rel(watch, woman_4, girl_3).
rel(watch, cat_3, student_1).
rel(watch, teacher_4, tom).
rel(watch, man_3, boy_3).
rel(watch, bird_4, cow_1).
rel(watch, cat_1, cow_4).
rel(watch, cat_2, shop_2).
rel(watch, student_1, woman_1).
rel(watch, tom, letter_2).
rel(watch, dog_4, woman_1).
rel(watch, man_2, woman_3).
rel(watch, horse_1, dog_1).
rel(watch, tom, woman_3).
rel(watch, max, cow_1).
rel(watch, woman_2, friend_2).
rel(watch, cat_1, boy_4).
rel(watch, child_3, house_1).
rel(watch, horse_3, chair_2).
rel(watch, horse_3, cat_3).
rel(watch, farmer_2, man_3).
rel(watch, dog_3, woman_1).
rel(watch, dog_2, child_3).
rel(watch, cow_2, teacher_3).
rel(watch, man_4, dog_4).
rel(watch, man_1, cat_2).
rel(watch, cat_4, farmer_1).
rel(watch, horse_1, cow_1).
rel(watch, child_2, house_1).
rel(watch, man_4, hill_4).
rel(watch, woman_2, cow_4).
rel(watch, teacher_4, hat_3).
rel(watch, friend_2, park_1).
rel(watch, teacher_1, cow_1).
rel(watch, cow_3, mary).
rel(watch, horse_4, garden_1).
rel(watch, teacher_4, friend_3).
rel(watch, woman_4, city_2).
rel(watch, farmer_3, cow_1).
rel(watch, farmer_3, horse_2).
rel(watch, woman_4, horse_2).
rel(watch, cow_3, child_1).
rel(watch, farmer_2, anna).
rel(watch, child_1, boy_1).
rel(watch, child_2, woman_1).
rel(watch, cow_3, cow_3).
rel(watch, child_3, anna).
rel(watch, friend_2, cat_4).
rel(watch, friend_2, girl_3).
rel(watch, student_3, bird_3).
rel(watch, dog_1, john).
rel(watch, boy_2, friend_2).
rel(watch, dog_1, ball_3).
rel(watch, teacher_3, book_3).
rel(watch, child_4, bill).
rel(watch, tom, ball_1).
rel(watch, teacher_3, girl_1).
rel(watch, child_4, child_1).
rel(watch, dog_2, ball_3).
rel(watch, farmer_2, field_1).
rel(watch, student_1, chair_3).
rel(watch, mary, dog_1).
rel(watch, lisa, friend_4).
rel(watch, cat_1, john).
rel(watch, cat_1, house_2).
rel(watch, bird_3, bird_4).
rel(watch, man_3, farmer_1).
rel(watch, friend_1, bird_4).
rel(watch, dog_1, girl_3).
rel(watch, dog_4, horse_3).
rel(watch, max, boy_4).
rel(watch, dog_3, field_2).
rel(watch, boy_4, anna).
rel(watch, friend_2, car_1).
rel(watch, student_4, teacher_1).
rel(watch, man_1, child_3).
rel(watch, horse_3, cat_1).
rel(watch, bird_3, apple_2).
rel(watch, cat_3, max).
rel(watch, cow_3, teacher_1).
rel(watch, bird_1, bag_1).
rel(watch, girl_3, cat_2).
rel(watch, woman_3, child_4).
rel(watch, teacher_2, mary).
rel(watch, child_2, cow_3).
rel(watch, child_4, mary).
rel(watch, bird_2, woman_1).
rel(watch, farmer_2, tree_2).
rel(watch, dog_4, dog_3).
rel(watch, woman_2, boy_2).
rel(watch, bill, dog_4).
rel(watch, mary, boy_2).
rel(watch, peter, max).
rel(watch, boy_1, bone_3).
rel(watch, cow_4, man_1).
rel(watch, farmer_3, dog_4).
rel(love, anna, bird_4).
rel(love, emma, ball_4).
rel(love, horse_4, hat_2).
rel(love, girl_4, cake_2).
rel(love, cat_4, child_3).
rel(love, child_3, max).
rel(love, student_3, key_1).
rel(love, mary, dog_1).
rel(love, woman_3, woman_4).
rel(love, cat_4, bill).
rel(love, girl_4, park_4).
rel(love, horse_4, girl_2).
rel(love, child_2, farmer_3).
rel(love, farmer_2, dog_4).
rel(love, boy_1, student_4).
rel(love, cat_3, friend_3).
rel(love, cat_2, city_3).
rel(love, woman_4, boy_3).
rel(love, teacher_4, cow_3).
rel(love, sue, friend_2).
rel(love, child_3, farmer_3).
rel(love, cow_4, man_1).
rel(love, woman_2, house_3).
rel(love, friend_4, bird_4).
rel(love, child_3, horse_3).
rel(love, lisa, girl_4).
rel(love, emma, girl_3).
rel(love, cow_1, emma).
rel(love, mary, bag_1).
rel(love, horse_1, dog_4).
rel(love, girl_3, tree_4).
rel(love, anna, friend_4).
rel(love, bird_1, letter_2).
rel(love, teacher_4, tom).
rel(love, man_2, cake_4).
rel(love, dog_2, cake_4).
rel(love, farmer_3, woman_3).
rel(love, teacher_3, boy_4).
rel(love, student_2, dog_4).
rel(love, teacher_4, shop_1).
rel(love, boy_2, cow_4).
rel(love, max, bag_3).
rel(love, girl_2, boy_1).
rel(love, student_4, bill).
rel(love, woman_1, bag_1).
rel(love, student_2, student_1).
rel(love, boy_2, woman_3).
rel(love, dog_2, girl_1).
rel(love, bird_2, horse_1).
rel(love, bill, box_3).
rel(love, child_2, anna).
rel(love, cat_2, cow_3).
rel(love, farmer_1, park_2).
rel(love, dog_2, student_1).
rel(love, child_3, boy_2).
rel(love, dog_1, teacher_4).
rel(love, bill, house_1).
rel(love, farmer_1, bag_3).
rel(love, boy_2, man_4).
rel(love, boy_2, child_4).
rel(love, friend_1, city_3).
rel(love, friend_1, friend_2).
rel(love, farmer_3, woman_1).
rel(love, woman_2, cow_2).
rel(love, cow_2, friend_2).
rel(love, girl_4, ball_4).
rel(love, friend_4, farmer_3).
rel(love, peter, key_1).
rel(love, man_4, boy_2).
rel(love, friend_4, bag_1).
rel(love, friend_2, ball_1).
rel(love, farmer_3, farmer_2).
rel(love, boy_3, cow_4).
rel(love, teacher_3, girl_1).
rel(love, mary, bill).
rel(love, cat_1, woman_4).
rel(love, emma, peter).
rel(love, student_1, woman_4).
rel(love, mary, girl_3).
rel(love, bird_1, cat_4).
rel(love, man_1, farmer_1).
rel(love, boy_1, cake_4).
rel(love, horse_4, telescope_1).
rel(love, girl_4, student_3).
rel(love, cat_4, book_4).
rel(love, student_3, cat_2).
rel(love, boy_3, cow_3).
rel(love, bird_1, man_3).
rel(love, horse_1, john).
rel(love, farmer_1, farmer_2).
rel(love, student_4, river_1).
rel(love, bill, key_3).
rel(love, student_4, student_3).
rel(love, bill, bag_1).
rel(love, horse_1, teacher_4).
rel(love, dog_1, girl_3).
rel(love, girl_1, man_4).
rel(love, boy_1, cat_2).
rel(love, girl_4, girl_2).
rel(love, farmer_3, bag_3).
rel(love, student_3, letter_4).
rel(love, farmer_4, sue).
rel(love, horse_2, cat_2).
rel(love, girl_2, horse_2).
rel(love, student_4, field_4).
rel(love, girl_1, park_4).
rel(love, girl_4, woman_4).
rel(love, teacher_2, teacher_1).
rel(love, man_2, woman_1).
rel(love, man_1, shop_2).
rel(love, bill, boy_4).
rel(love, man_3, child_2).
rel(love, bird_4, hat_1).
rel(love, friend_1, john).
rel(love, lisa, key_2).
rel(love, tom, park_1).
rel(love, girl_3, teacher_4).
rel(love, dog_1, max).
rel(love, cow_1, dog_4).
rel(love, bird_4, girl_3).
rel(love, horse_1, farmer_1).
rel(love, farmer_3, key_2).
rel(love, mary, boy_4).
rel(love, teacher_3, farmer_3).
rel(love, girl_3, max).
rel(love, girl_4, teacher_2).
rel(love, cow_3, teacher_3).
rel(love, man_2, cat_3).
rel(love, mary, woman_4).
rel(love, cow_3, child_3).
rel(love, bird_2, teacher_3).
rel(love, girl_2, child_2).
rel(love, dog_2, bird_4).
rel(love, student_2, anna).
rel(love, teacher_4, bird_1).
rel(love, teacher_4, student_4).
rel(love, bird_3, teacher_2).
rel(love, man_2, teacher_1).
rel(love, farmer_3, cow_3).
rel(love, cat_2, tree_1).
rel(love, woman_3, bone_3).
rel(love, friend_3, sue).
rel(love, bill, cow_3).
rel(love, friend_2, cat_2).
rel(love, girl_1, horse_3).
rel(love, horse_3, bone_3).
rel(love, girl_2, emma).
rel(love, woman_3, man_2).
rel(love, friend_2, dog_2).
rel(love, cow_1, cat_3).
rel(hate, cat_1, student_1).
rel(hate, peter, friend_1).
rel(hate, emma, hill_3).
rel(hate, girl_4, dog_3).
rel(hate, cow_1, horse_3).
rel(hate, student_2, child_3).
rel(hate, bill, tree_1).
rel(hate, teacher_3, woman_2).
rel(hate, child_1, horse_4).
rel(hate, child_2, man_2).
rel(hate, teacher_1, car_4).
rel(hate, boy_1, bill).
rel(hate, girl_4, box_2).
rel(hate, woman_1, anna).
rel(hate, bird_2, chair_2).
rel(hate, woman_1, student_2).
rel(hate, lisa, letter_1).
rel(hate, farmer_1, bird_1).
rel(hate, cat_4, boy_4).
rel(hate, woman_2, bird_1).
rel(hate, cow_3, student_2).
rel(hate, child_3, dog_2).
rel(hate, mary, mary).
rel(hate, student_2, car_4).
rel(hate, cat_4, farmer_2).
rel(hate, boy_1, farmer_3).
rel(hate, friend_2, student_3).
rel(hate, cow_2, cow_2).
rel(hate, friend_4, teacher_1).
rel(hate, bird_2, tree_2).
rel(hate, bird_1, child_2).
rel(hate, woman_2, cake_4).
rel(hate, dog_3, field_2).
rel(hate, student_3, mary).
rel(hate, cat_3, dog_1).
rel(hate, cat_4, teacher_1).
rel(hate, student_3, boy_4).
rel(hate, friend_2, girl_2).
rel(hate, cow_1, cat_2).
rel(hate, friend_1, child_1).
rel(hate, bird_3, house_1).
rel(hate, dog_1, friend_2).
rel(hate, max, friend_4).
rel(hate, bird_2, child_4).
rel(hate, boy_4, table_1).
rel(hate, child_3, boy_2).
rel(hate, girl_3, park_4).
rel(hate, student_1, john).
rel(hate, friend_2, field_2).
rel(hate, mary, cat_1).
rel(hate, friend_1, girl_1).
rel(hate, woman_2, farmer_4).
rel(hate, teacher_1, friend_3).
rel(hate, bird_2, picture_4).
rel(hate, teacher_3, dog_2).
rel(hate, cat_4, car_2).
rel(hate, student_2, teacher_1).
rel(hate, teacher_1, girl_1).
rel(hate, boy_1, student_4).
rel(hate, lisa, woman_2).
rel(hate, bill, friend_4).
rel(hate, farmer_3, woman_1).
rel(hate, friend_4, man_2).
rel(hate, girl_4, child_2).
rel(hate, dog_3, letter_3).
rel(hate, mary, teacher_2).
rel(hate, man_4, child_2).
rel(hate, farmer_3, boy_4).
rel(hate, horse_3, farmer_4).
rel(hate, farmer_1, boy_4).
rel(hate, friend_2, anna).
rel(hate, john, river_4).
rel(hate, horse_1, john).
rel(hate, woman_4, book_2).
rel(hate, cat_2, farmer_3).
rel(hate, woman_4, dog_3).
rel(hate, woman_4, girl_2).
rel(hate, teacher_4, horse_3).
rel(hate, cow_2, friend_2).
rel(hate, woman_1, chair_4).
rel(hate, friend_2, horse_1).
rel(hate, child_2, horse_1).
rel(hate, horse_1, picture_1).
rel(hate, girl_3, dog_4).
rel(hate, dog_3, river_2).
rel(hate, bird_2, table_2).
rel(hate, dog_2, city_4).
rel(hate, anna, friend_1).
rel(hate, dog_4, bill).
rel(hate, girl_4, dog_2).
rel(hate, farmer_4, cow_2).
rel(hate, woman_2, friend_3).
rel(hate, cow_4, boy_3).
rel(hate, tom, cake_1).
rel(hate, max, dog_2).
rel(hate, cow_1, tom).
rel(hate, boy_1, field_4).
rel(hate, john, farmer_3).
rel(hate, girl_1, teacher_2).
rel(hate, student_1, child_3).
rel(hate, farmer_1, bird_3).
rel(hate, friend_3, student_3).
rel(hate, mary, city_2).
rel(hate, teacher_2, student_4).
rel(hate, horse_1, boy_2).
rel(hate, cat_4, horse_1).
rel(hate, student_1, telescope_1).
rel(hate, man_3, max).
rel(hate, john, farmer_3).
rel(hate, cat_3, teacher_3).
rel(hate, cow_3, key_4).
rel(hate, cat_2, student_4).
rel(hate, cow_2, woman_4).
rel(hate, friend_3, cow_4).
rel(hate, boy_2, farmer_3).
rel(hate, cat_1, farmer_3).
rel(hate, farmer_3, teacher_1).
rel(hate, dog_1, student_1).
rel(hate, boy_1, horse_2).
rel(hate, friend_1, woman_1).
rel(hate, mary, teacher_3).
rel(hate, bill, bird_4).
rel(hate, sue, student_2).
rel(hate, cat_3, horse_4).
rel(hate, girl_1, mary).
rel(hate, dog_4, letter_3).
rel(hate, cow_2, boy_4).
rel(hate, man_1, cat_4).
rel(hate, max, woman_2).
rel(hate, horse_1, cow_3).
rel(hate, bill, hill_2).
rel(hate, woman_3, horse_3).
rel(hate, peter, house_2).
rel(hate, friend_2, girl_1).
rel(hate, student_1, boy_4).
rel(hate, teacher_2, book_1).
rel(hate, cow_4, horse_3).
rel(hate, child_1, book_1).
rel(hate, boy_2, cow_1).
rel(hate, dog_3, girl_4).
rel(hate, student_1, dog_1).
rel(hate, dog_1, boy_1).
rel(hate, girl_2, bird_4).
rel(hate, girl_4, letter_3).
rel(hate, man_3, bird_3).
rel(hate, cow_3, mary).
rel(hate, max, telescope_3).
rel(hate, girl_2, man_2).
rel(hate, horse_3, boy_4).
rel(hate, tom, cow_3).
rel(visit, teacher_4, girl_4).
rel(visit, child_1, cat_4).
rel(visit, cat_3, child_2).
rel(visit, friend_3, city_4).
rel(visit, cow_1, cow_4).
rel(visit, girl_3, cat_2).
rel(visit, farmer_3, student_3).
rel(visit, friend_3, student_4).
rel(visit, farmer_4, horse_1).
rel(visit, bird_3, emma).
rel(visit, anna, man_3).
rel(visit, farmer_4, teacher_1).
rel(visit, student_3, horse_2).
rel(visit, teacher_2, bird_4).
rel(visit, sue, letter_1).
rel(visit, girl_1, peter).
rel(visit, cat_2, dog_4).
rel(visit, bill, box_1).
rel(visit, friend_4, dog_4).
rel(visit, teacher_1, farmer_1).
rel(visit, cat_1, cow_1).
rel(visit, friend_3, dog_1).
rel(visit, boy_3, friend_4).
rel(visit, horse_2, student_2).
rel(visit, dog_3, man_1).
rel(visit, boy_3, horse_2).
rel(visit, dog_1, child_2).
rel(visit, cat_4, cow_3).
rel(visit, teacher_2, picture_3).
rel(visit, cow_4, house_2).
rel(visit, man_1, sue).
rel(visit, man_2, child_3).
rel(visit, horse_3, horse_4).
rel(visit, farmer_4, tom).
rel(visit, bird_3, hill_2).
rel(visit, friend_2, tree_3).
rel(visit, child_4, park_4).
rel(visit, student_4, bird_3).
rel(visit, woman_3, cat_2).
rel(visit, john, cow_2).
rel(visit, farmer_3, man_1).
rel(visit, student_2, table_3).
rel(visit, cow_2, chair_4).
rel(visit, child_4, table_2).
rel(visit, girl_4, man_2).
rel(visit, student_2, cake_3).
rel(visit, student_1, friend_2).
rel(visit, boy_1, friend_4).
rel(visit, boy_1, cat_2).
rel(visit, dog_3, child_2).
rel(visit, cat_2, horse_1).
rel(visit, woman_4, apple_4).
rel(visit, friend_2, shop_1).
rel(visit, emma, max).
rel(visit, dog_1, apple_3).
rel(visit, cow_4, friend_2).
rel(visit, bill, cat_3).
rel(visit, woman_1, student_2).
rel(visit, horse_1, table_1).
rel(visit, horse_1, student_1).
rel(visit, friend_3, cat_3).
rel(visit, horse_4, man_3).
rel(visit, girl_1, hill_1).
rel(visit, horse_3, hill_2).
rel(visit, child_3, house_2).
rel(visit, child_4, cat_3).
rel(visit, boy_1, sue).
rel(visit, cat_2, girl_1).
rel(visit, dog_1, friend_4).
rel(visit, bill, girl_2).
rel(visit, bird_3, horse_1).
rel(visit, emma, cat_4).
rel(visit, friend_4, cat_1).
rel(visit, emma, farmer_4).
rel(visit, farmer_4, garden_1).
rel(visit, dog_3, apple_2).
rel(visit, farmer_4, key_2).
rel(visit, teacher_2, teacher_1).
rel(visit, teacher_3, farmer_1).
rel(visit, bird_4, anna).
rel(visit, anna, picture_2).
rel(visit, peter, letter_1).
rel(visit, cow_2, bird_4).
rel(visit, friend_1, tree_4).
rel(visit, man_1, house_3).
rel(visit, woman_4, mary).
rel(visit, peter, bone_4).
rel(visit, child_3, boy_1).
rel(visit, sue, table_1).
rel(visit, cow_3, girl_3).
rel(visit, student_1, letter_2).
rel(visit, cat_3, hat_3).
rel(visit, dog_4, key_1).
rel(visit, man_3, mary).
rel(visit, teacher_2, telescope_2).
rel(visit, bird_1, girl_2).
rel(visit, man_2, dog_4).
rel(visit, lisa, student_2).
rel(visit, teacher_3, bird_4).
rel(visit, woman_1, bird_3).
rel(visit, dog_2, cat_4).
rel(visit, horse_2, girl_4).
rel(visit, man_1, girl_1).
rel(visit, teacher_4, woman_3).
rel(visit, boy_3, boy_1).
rel(visit, mary, cow_2).
rel(visit, teacher_2, anna).
rel(visit, cow_4, apple_2).
rel(visit, horse_3, child_4).
rel(visit, dog_1, bone_2).
rel(visit, teacher_4, table_2).
rel(visit, cat_3, mary).
rel(visit, friend_3, farmer_4).
rel(visit, anna, cow_3).
rel(visit, emma, boy_1).
rel(visit, john, house_1).
rel(visit, mary, boy_1).
rel(visit, farmer_2, bird_3).
rel(visit, boy_1, child_3).
rel(visit, man_4, friend_1).
rel(visit, john, dog_1).
rel(visit, emma, dog_1).
rel(visit, boy_3, horse_2).
rel(visit, bird_4, bag_2).
rel(visit, john, hat_1).
rel(visit, friend_1, student_2).
rel(visit, cow_4, farmer_1).
rel(visit, man_2, man_3).
rel(visit, horse_1, child_3).
rel(visit, child_1, bird_1).
rel(visit, bird_3, student_3).
rel(visit, cat_2, cake_4).
rel(visit, dog_3, teacher_2).
rel(visit, peter, bag_1).
rel(visit, woman_3, chair_2).
rel(visit, teacher_3, girl_3).
rel(visit, farmer_4, farmer_3).
rel(visit, woman_1, girl_3).
rel(visit, bird_2, teacher_1).
rel(visit, anna, box_1).
rel(visit, dog_4, anna).
rel(visit, bird_1, girl_4).
rel(visit, student_2, park_3).
rel(visit, child_3, bone_1).
rel(visit, child_2, dog_1).
rel(visit, friend_4, house_2).
rel(visit, man_2, child_4).
rel(visit, girl_2, car_3).
rel(visit, cat_4, cow_3).
rel(visit, dog_1, sue).
rel(sleep, john, none).
rel(sleep, mary, none).
rel(sleep, peter, none).
rel(sleep, anna, none).
rel(sleep, tom, none).
rel(sleep, man_1, none).
rel(sleep, boy_1, none).
rel(sleep, girl_1, none).
rel(sleep, girl_2, none).
rel(sleep, girl_4, none).
rel(sleep, dog_1, none).
rel(sleep, dog_2, none).
rel(sleep, cat_3, none).
rel(sleep, cat_4, none).
rel(sleep, bird_1, none).
rel(sleep, bird_4, none).
rel(sleep, horse_1, none).
rel(sleep, horse_2, none).
rel(sleep, horse_4, none).
rel(sleep, cow_3, none).
rel(sleep, student_1, none).
rel(sleep, student_2, none).
rel(sleep, student_3, none).
rel(sleep, farmer_2, none).
rel(sleep, farmer_4, none).
rel(sleep, friend_4, none).
rel(sleep, child_1, none).
rel(sleep, child_3, none).
rel(sleep, child_4, none).
rel(run, mary, none).
rel(run, sue, none).
rel(run, peter, none).
rel(run, emma, none).
rel(run, man_1, none).
rel(run, woman_1, none).
rel(run, woman_2, none).
rel(run, woman_4, none).
rel(run, boy_1, none).
rel(run, girl_1, none).
rel(run, girl_2, none).
rel(run, cat_4, none).
rel(run, bird_4, none).
rel(run, horse_1, none).
rel(run, horse_2, none).
rel(run, cow_2, none).
rel(run, cow_4, none).
rel(run, student_1, none).
rel(run, teacher_2, none).
rel(run, farmer_3, none).
rel(run, friend_2, none).
rel(run, friend_3, none).
rel(run, child_2, none).
rel(run, child_3, none).
rel(walk, bill, none).
rel(walk, anna, none).
rel(walk, tom, none).
rel(walk, lisa, none).
rel(walk, max, none).
rel(walk, man_2, none).
rel(walk, man_4, none).
rel(walk, woman_1, none).
rel(walk, woman_4, none).
rel(walk, boy_4, none).
rel(walk, girl_1, none).
rel(walk, girl_3, none).
rel(walk, dog_1, none).
rel(walk, dog_2, none).
rel(walk, dog_4, none).
rel(walk, cat_3, none).
rel(walk, bird_2, none).
rel(walk, bird_4, none).
rel(walk, horse_2, none).
rel(walk, horse_3, none).
rel(walk, cow_3, none).
rel(walk, student_1, none).
rel(walk, student_2, none).
rel(walk, teacher_1, none).
rel(walk, teacher_3, none).
rel(walk, teacher_4, none).
rel(walk, farmer_2, none).
rel(walk, farmer_3, none).
rel(walk, farmer_4, none).
rel(walk, friend_1, none).
rel(walk, friend_2, none).
rel(laugh, mary, none).
rel(laugh, anna, none).
rel(laugh, lisa, none).
rel(laugh, emma, none).
rel(laugh, boy_1, none).
rel(laugh, girl_1, none).
rel(laugh, girl_2, none).
rel(laugh, girl_4, none).
rel(laugh, dog_3, none).
rel(laugh, cat_1, none).
rel(laugh, cat_2, none).
rel(laugh, bird_2, none).
rel(laugh, bird_4, none).
rel(laugh, horse_4, none).
rel(laugh, student_1, none).
rel(laugh, student_3, none).
rel(laugh, teacher_2, none).
rel(laugh, teacher_3, none).
rel(laugh, teacher_4, none).
rel(laugh, farmer_1, none).
rel(laugh, farmer_2, none).
rel(laugh, farmer_4, none).
rel(laugh, friend_1, none).
rel(laugh, child_2, none).
rel(laugh, child_3, none).
rel(cry, john, none).
rel(cry, mary, none).
rel(cry, sue, none).
rel(cry, bill, none).
rel(cry, man_2, none).
rel(cry, man_4, none).
rel(cry, woman_2, none).
rel(cry, woman_3, none).
rel(cry, boy_2, none).
rel(cry, boy_3, none).
rel(cry, boy_4, none).
rel(cry, girl_3, none).
rel(cry, girl_4, none).
rel(cry, cat_1, none).
rel(cry, cat_3, none).
rel(cry, horse_1, none).
rel(cry, horse_2, none).
rel(cry, horse_3, none).
rel(cry, horse_4, none).
rel(cry, cow_2, none).
rel(cry, student_1, none).
rel(cry, teacher_1, none).
rel(cry, teacher_4, none).
rel(cry, farmer_3, none).
rel(cry, friend_3, none).
rel(cry, child_4, none).
rel(bark, john, none).
rel(bark, bill, none).
rel(bark, max, none).
rel(bark, man_1, none).
rel(bark, man_2, none).
rel(bark, man_4, none).
rel(bark, woman_3, none).
rel(bark, boy_1, none).
rel(bark, boy_2, none).
rel(bark, boy_3, none).
rel(bark, girl_1, none).
rel(bark, girl_3, none).
rel(bark, girl_4, none).
rel(bark, dog_1, none).
rel(bark, dog_2, none).
rel(bark, bird_3, none).
rel(bark, horse_3, none).
rel(bark, horse_4, none).
rel(bark, cow_1, none).
rel(bark, cow_2, none).
rel(bark, student_1, none).
rel(bark, student_2, none).
rel(bark, teacher_4, none).
rel(bark, farmer_1, none).
rel(bark, farmer_3, none).
rel(bark, farmer_4, none).
rel(bark, friend_2, none).
rel(bark, friend_3, none).
rel(bark, child_2, none).
rel(give, bird_2, anna, student_1).
rel(give, cat_1, woman_4, horse_4).
rel(give, student_1, cow_3, hat_2).
rel(give, girl_3, girl_1, ball_3).
rel(give, emma, teacher_3, cat_2).
rel(give, friend_3, boy_1, child_4).
rel(give, cow_4, student_1, box_1).
rel(give, john, girl_3, shop_2).
rel(give, cow_2, friend_1, cow_3).
rel(give, dog_1, boy_3, cow_4).
rel(give, cat_3, friend_3, car_3).
rel(give, dog_1, dog_4, teacher_4).
rel(give, child_4, friend_2, table_1).
rel(give, teacher_2, student_1, horse_1).
rel(give, dog_2, friend_2, bird_2).
rel(give, boy_3, boy_1, river_4).
rel(give, man_3, max, picture_3).
rel(give, john, girl_1, cow_3).
rel(give, cat_3, woman_3, cow_3).
rel(give, friend_3, cat_3, farmer_2).
rel(give, student_2, student_2, man_1).
rel(give, woman_4, emma, child_1).
rel(give, man_2, friend_3, hat_1).
rel(give, cow_2, anna, letter_3).
rel(give, child_1, boy_1, chair_4).
rel(give, cat_1, friend_1, woman_1).
rel(give, man_3, friend_1, horse_2).
rel(give, cow_3, dog_3, cow_2).
rel(give, farmer_2, girl_1, garden_4).
rel(give, max, child_4, teacher_1).
rel(give, child_1, boy_2, bone_2).
rel(give, emma, boy_3, boy_3).
rel(give, horse_2, tom, bag_4).
rel(give, dog_2, john, table_2).
rel(give, dog_2, man_4, key_2).
rel(give, boy_3, bill, ball_4).
rel(give, horse_4, dog_1, apple_2).
rel(give, farmer_4, cow_1, shop_1).
rel(give, horse_2, woman_3, girl_1).
rel(give, cat_3, girl_4, mary).
rel(give, teacher_2, john, girl_4).
rel(give, max, woman_1, man_4).
rel(give, farmer_2, girl_2, house_3).
rel(give, boy_3, john, max).
rel(give, teacher_2, boy_4, key_4).
rel(give, dog_3, cow_4, apple_3).
rel(give, cat_3, child_1, bone_4).
rel(give, woman_3, horse_4, hat_3).
rel(give, sue, cat_3, letter_4).
rel(give, mary, friend_3, cow_1).
rel(give, horse_1, cow_3, peter).
rel(give, cat_3, dog_4, box_4).
rel(give, lisa, farmer_4, apple_2).
rel(give, girl_3, cow_3, bone_1).
rel(give, friend_1, student_1, table_1).
rel(give, boy_2, child_1, letter_2).
rel(give, cow_3, bird_4, john).
rel(give, bill, horse_3, letter_1).
rel(give, farmer_2, student_1, letter_4).
rel(give, peter, boy_4, car_3).
rel(give, bird_4, dog_3, apple_1).
rel(give, bird_2, woman_1, city_4).
rel(give, girl_4, boy_1, chair_2).
rel(give, farmer_2, friend_3, horse_2).
rel(give, mary, horse_3, key_3).
rel(give, farmer_2, woman_1, hat_4).
rel(give, bird_3, dog_3, hat_4).
rel(give, bird_4, cow_2, car_1).
rel(give, bird_1, woman_1, shop_1).
rel(give, emma, child_4, hill_1).
rel(give, cow_1, bird_2, table_3).
rel(give, cow_3, farmer_3, house_3).
rel(give, woman_4, friend_2, farmer_3).
rel(give, friend_2, max, telescope_4).
rel(give, sue, farmer_3, hill_3).
rel(give, tom, cow_2, hat_3).
rel(give, bill, mary, book_4).
rel(give, farmer_1, horse_2, ball_4).
rel(give, farmer_4, dog_3, tree_4).
rel(give, dog_1, boy_3, garden_3).
rel(give, man_3, sue, table_1).
rel(give, child_3, farmer_1, book_3).
rel(give, woman_4, friend_2, hat_3).
rel(give, friend_4, child_1, book_3).
rel(give, john, man_3, box_1).
rel(give, boy_4, student_1, chair_3).
rel(give, child_2, bird_2, table_1).
rel(give, horse_3, dog_2, apple_4).
rel(give, farmer_1, emma, field_4).
rel(give, horse_4, girl_1, friend_4).
rel(give, friend_1, bird_4, farmer_2).
rel(give, boy_1, bird_3, park_4).
rel(give, dog_4, dog_4, woman_4).
rel(give, cat_1, friend_1, picture_4).
rel(give, lisa, girl_4, woman_2).
rel(give, sue, man_4, garden_4).
rel(give, dog_4, emma, book_3).
rel(give, boy_1, bird_3, park_1).
rel(give, farmer_2, student_3, anna).
rel(give, girl_4, john, chair_3).
rel(send, friend_1, friend_2, bone_4).
rel(send, child_3, student_2, student_4).
rel(send, cow_2, teacher_4, girl_2).
rel(send, woman_2, emma, cat_2).
rel(send, cow_2, child_4, tree_2).
rel(send, dog_1, girl_3, tom).
rel(send, dog_4, girl_1, tree_3).
rel(send, friend_2, student_1, bone_4).
rel(send, man_4, boy_3, key_1).
rel(send, student_2, farmer_2, dog_2).
rel(send, man_1, cow_2, hat_2).
rel(send, child_2, friend_2, bill).
rel(send, girl_3, friend_2, cat_2).
rel(send, bird_1, cow_1, bone_2).
rel(send, student_1, dog_2, dog_1).
rel(send, friend_2, mary, john).
rel(send, woman_1, john, hat_2).
rel(send, cat_4, bird_1, car_2).
rel(send, boy_3, farmer_1, teacher_2).
rel(send, friend_3, friend_3, telescope_3).
rel(send, horse_3, man_2, woman_1).
rel(send, john, boy_1, emma).
rel(send, man_3, girl_1, ball_2).
rel(send, friend_4, teacher_1, man_2).
rel(send, friend_4, anna, apple_3).
rel(send, student_3, boy_3, farmer_4).
rel(send, woman_1, man_4, apple_2).
rel(send, girl_3, john, chair_1).
rel(send, anna, student_2, farmer_2).
rel(send, dog_2, dog_1, man_3).
rel(send, cat_3, cow_2, woman_3).
rel(send, bill, cow_2, park_4).
rel(send, cat_1, boy_2, friend_3).
rel(send, bird_4, man_4, car_2).
rel(send, friend_1, boy_3, horse_4).
rel(send, man_2, farmer_4, mary).
rel(send, anna, farmer_4, girl_3).
rel(send, max, boy_3, man_3).
rel(send, sue, cow_2, house_2).
rel(send, student_4, horse_4, farmer_2).
rel(send, cat_4, child_3, key_2).
rel(send, child_1, horse_4, key_1).
rel(send, child_4, peter, letter_4).
rel(send, anna, farmer_1, house_4).
rel(send, bird_1, horse_2, table_1).
rel(send, dog_2, cat_1, chair_4).
rel(send, dog_2, teacher_1, cow_4).
rel(send, cat_1, farmer_3, friend_2).
rel(send, horse_3, bird_1, picture_4).
rel(send, tom, woman_1, river_2).
rel(send, cat_4, teacher_3, boy_4).
rel(send, student_3, cat_2, boy_2).
rel(send, boy_3, bird_3, apple_1).
rel(send, friend_2, teacher_4, city_2).
rel(send, friend_4, max, river_1).
rel(send, bird_2, student_4, city_1).
rel(send, lisa, mary, dog_2).
rel(send, woman_2, woman_3, city_3).
rel(send, girl_4, man_3, garden_2).
rel(send, girl_1, lisa, tree_4).
rel(send, farmer_2, bill, tree_3).
rel(send, child_4, cow_3, book_1).
rel(send, horse_1, cow_4, friend_3).
rel(send, boy_3, farmer_1, book_4).
rel(send, farmer_3, girl_2, table_4).
rel(send, girl_2, emma, dog_4).
rel(send, woman_2, bird_2, house_4).
rel(send, cat_2, cat_1, cow_1).
rel(send, woman_2, woman_1, telescope_4).
rel(send, bill, cow_4, hat_4).
rel(send, horse_4, tom, friend_4).
rel(send, child_2, peter, key_1).
rel(send, child_4, cat_4, cat_1).
rel(send, woman_1, cat_4, bone_3).
rel(send, man_3, friend_3, horse_4).
rel(send, john, woman_2, cake_3).
rel(send, boy_1, boy_4, ball_2).
rel(send, dog_3, max, telescope_1).
rel(send, cow_1, cow_4, tree_2).
rel(send, student_1, student_1, teacher_3).
rel(send, boy_3, boy_4, man_1).
rel(send, farmer_1, cat_1, cake_3).
rel(send, cow_4, mary, picture_2).
rel(send, cat_4, farmer_3, student_2).
rel(send, boy_1, teacher_3, child_4).
rel(send, anna, emma, park_1).
rel(send, child_1, anna, book_3).
rel(send, woman_3, max, tom).
rel(send, student_3, farmer_3, child_3).
rel(send, sue, dog_1, woman_3).
rel(send, peter, cow_4, emma).
rel(send, anna, friend_3, key_4).
rel(send, man_4, man_3, emma).
rel(send, child_3, sue, river_4).
rel(send, cat_4, horse_3, house_1).
rel(send, bird_3, girl_4, man_1).
rel(send, man_3, peter, student_3).
rel(send, child_1, friend_4, teacher_3).
rel(send, man_1, man_2, boy_4).
rel(send, boy_1, farmer_4, box_1).
rel(show, student_4, farmer_3, man_3).
rel(show, friend_2, girl_2, horse_4).
rel(show, sue, farmer_1, cake_4).
rel(show, child_1, horse_2, field_4).
rel(show, child_3, child_4, cat_2).
rel(show, mary, farmer_2, dog_3).
rel(show, horse_2, friend_4, student_4).
rel(show, boy_3, cow_2, box_2).
rel(show, tom, child_3, picture_4).
rel(show, cow_1, john, student_1).
rel(show, girl_2, cow_4, bag_2).
rel(show, cow_1, cow_4, letter_3).
rel(show, boy_3, anna, hill_4).
rel(show, child_4, girl_3, field_3).
rel(show, horse_3, woman_1, lisa).
rel(show, lisa, boy_2, tom).
rel(show, farmer_2, woman_1, student_1).
rel(show, bird_3, man_2, ball_1).
rel(show, friend_2, dog_3, tom).
rel(show, teacher_1, dog_2, field_4).
rel(show, friend_1, horse_3, dog_1).
rel(show, woman_1, teacher_3, cake_3).
rel(show, woman_4, horse_2, bag_2).
rel(show, bird_4, boy_2, friend_3).
rel(show, girl_3, dog_3, garden_3).
rel(show, girl_1, teacher_3, boy_2).
rel(show, bird_3, bill, boy_1).
rel(show, cow_4, bird_1, apple_4).
rel(show, farmer_3, horse_3, boy_2).
rel(show, john, cow_2, letter_3).
rel(show, friend_2, friend_1, car_2).
rel(show, teacher_3, teacher_1, key_4).
rel(show, cat_3, student_4, shop_4).
rel(show, john, farmer_2, man_2).
rel(show, dog_3, man_2, hill_4).
rel(show, girl_3, man_3, farmer_4).
rel(show, horse_3, lisa, park_1).
rel(show, man_3, teacher_4, book_2).
rel(show, cat_4, tom, bird_1).
rel(show, dog_3, dog_3, tree_4).
rel(show, cow_2, woman_1, table_3).
rel(show, lisa, woman_1, peter).
rel(show, friend_1, friend_3, bird_2).
rel(show, farmer_4, bird_1, bird_4).
rel(show, friend_1, boy_4, child_1).
rel(show, student_1, friend_1, dog_3).
rel(show, child_4, man_1, farmer_4).
rel(show, boy_2, teacher_2, cake_3).
rel(show, student_2, lisa, man_2).
rel(show, bird_3, dog_2, city_3).
rel(show, farmer_1, bird_1, horse_1).
rel(show, dog_3, man_3, friend_1).
rel(show, horse_1, dog_3, hill_2).
rel(show, mary, boy_1, cat_2).
rel(show, bird_1, bird_3, book_3).
rel(show, student_3, child_3, horse_2).
rel(show, child_1, john, letter_4).
rel(show, boy_2, cow_1, garden_3).
rel(show, horse_2, woman_2, picture_1).
rel(show, bird_2, dog_4, garden_4).
rel(show, cat_3, girl_4, letter_1).
rel(show, girl_4, lisa, john).
rel(show, max, horse_2, book_4).
rel(show, bird_4, dog_2, farmer_1).
rel(show, tom, mary, man_2).
rel(show, cat_2, cow_2, book_1).
rel(show, man_2, cow_2, apple_2).
rel(show, teacher_4, cow_1, bone_1).
rel(show, cat_3, woman_1, horse_2).
rel(show, boy_1, cow_4, city_4).
rel(show, student_1, child_3, bird_3).
rel(show, anna, bird_2, teacher_3).
rel(show, teacher_2, student_4, girl_2).
rel(show, friend_2, dog_2, child_2).
rel(show, cow_2, woman_2, city_2).
rel(show, horse_4, teacher_4, shop_3).
rel(show, dog_3, woman_1, telescope_2).
rel(show, cat_1, bird_1, field_2).
rel(show, student_1, student_2, woman_4).
rel(show, peter, student_3, field_4).
rel(show, girl_4, cat_4, tom).
rel(show, man_4, cow_2, teacher_4).
rel(show, horse_2, woman_2, car_1).
rel(show, man_4, man_2, farmer_3).
rel(show, girl_1, woman_2, cow_3).
rel(show, child_4, man_1, bird_4).
rel(show, bill, bird_3, cat_3).
rel(show, tom, bill, cake_2).
rel(show, boy_1, girl_2, cat_1).
rel(show, man_3, bill, cat_3).
rel(show, friend_1, peter, cow_1).
rel(show, anna, friend_3, box_3).
rel(show, teacher_1, student_4, bone_3).
rel(show, john, dog_2, picture_4).
rel(show, man_3, bill, student_4).
rel(show, lisa, student_1, key_1).
rel(show, child_1, student_2, hill_1).
rel(show, cat_2, girl_2, tom).
rel(show, boy_1, farmer_3, bill).
rel(show, child_4, lisa, park_2).
loc(city_1, with, shop_3).
loc(bag_3, with, box_2).
loc(city_1, with, apple_4).
loc(park_4, with, apple_4).
loc(field_3, with, river_2).
loc(chair_3, with, shop_2).
loc(garden_4, with, student_4).
loc(cat_3, with, city_3).
loc(student_2, with, dog_2).
loc(boy_2, with, apple_4).
loc(cake_4, with, box_2).
loc(boy_3, with, ball_3).
loc(letter_3, with, horse_3).
loc(park_3, with, hat_4).
loc(friend_2, with, child_4).
loc(child_2, with, apple_4).
loc(book_4, with, horse_3).
loc(cat_4, with, horse_3).
loc(teacher_4, with, student_3).
loc(anna, with, bone_3).
loc(car_2, with, apple_4).
loc(max, with, table_4).
loc(ball_3, with, hat_2).
loc(max, with, mary).
loc(table_3, with, picture_2).
loc(bill, with, max).
loc(ball_2, with, sue).
loc(cow_1, with, lisa).
loc(field_3, with, girl_1).
loc(mary, with, bag_3).
loc(farmer_3, with, girl_4).
loc(chair_2, with, farmer_3).
loc(apple_2, with, field_1).
loc(park_4, with, car_2).
loc(park_3, with, cow_1).
loc(car_3, with, boy_4).
loc(letter_2, with, boy_2).
loc(park_2, with, table_3).
loc(picture_1, with, woman_4).
loc(picture_2, with, picture_3).
loc(cake_4, with, apple_2).
loc(bird_2, with, hill_4).
loc(tom, with, peter).
loc(farmer_2, with, picture_1).
loc(child_4, with, car_3).
loc(boy_4, with, man_2).
loc(student_4, with, friend_2).
loc(chair_3, with, river_2).
loc(garden_1, with, man_1).
loc(telescope_3, with, girl_2).
loc(key_3, with, letter_3).
loc(girl_1, with, house_4).
loc(apple_3, with, bone_2).
loc(anna, with, hill_2).
loc(woman_4, with, telescope_2).
loc(emma, with, telescope_2).
loc(girl_2, with, garden_2).
loc(letter_1, with, car_3).
loc(park_2, with, dog_3).
loc(cow_2, with, house_4).
loc(teacher_4, with, table_4).
loc(woman_4, with, park_3).
loc(woman_4, with, cat_2).
loc(box_1, with, horse_3).
loc(city_4, with, house_4).
loc(friend_3, with, dog_1).
loc(teacher_4, with, city_1).
loc(garden_3, with, boy_3).
loc(apple_4, with, bird_1).
loc(key_4, with, cat_1).
loc(farmer_3, with, girl_4).
loc(hat_2, with, bird_3).
loc(max, with, park_1).
loc(boy_3, with, boy_4).
loc(friend_2, with, student_1).
loc(chair_3, with, table_3).
loc(bone_3, with, woman_4).
loc(key_1, with, city_3).
loc(letter_3, with, shop_1).
loc(car_2, with, tree_4).
loc(book_2, in, man_2).
loc(dog_1, in, garden_2).
loc(man_3, in, ball_1).
loc(woman_4, in, letter_4).
loc(picture_4, in, child_1).
loc(student_3, in, teacher_2).
loc(bird_1, in, river_1).
loc(car_1, in, farmer_1).
loc(man_3, in, picture_3).
loc(ball_3, in, girl_1).
loc(letter_3, in, boy_1).
loc(bone_1, in, letter_2).
loc(dog_4, in, bird_4).
loc(bone_3, in, cow_4).
loc(girl_2, in, dog_1).
loc(park_2, in, garden_1).
loc(city_1, in, tree_2).
loc(city_2, in, tom).
loc(man_1, in, teacher_1).
loc(garden_4, in, river_1).
loc(book_3, in, cake_1).
loc(woman_1, in, garden_3).
loc(bird_2, in, friend_1).
loc(bird_3, in, house_4).
loc(woman_4, in, table_3).
loc(girl_2, in, city_1).
loc(dog_4, in, river_3).
loc(girl_1, in, cat_2).
loc(bag_4, in, lisa).
loc(table_3, in, peter).
loc(bone_2, in, john).
loc(hill_4, in, table_2).
loc(tom, in, ball_2).
loc(cake_4, in, box_2).
loc(farmer_2, in, field_1).
loc(horse_2, in, cake_2).
loc(park_2, in, garden_3).
loc(bag_4, in, teacher_2).
loc(man_3, in, cat_3).
loc(student_2, in, cat_1).
loc(student_3, in, key_1).
loc(park_4, in, teacher_2).
loc(telescope_4, in, shop_3).
loc(cow_2, in, dog_3).
loc(key_1, in, cake_4).
loc(apple_2, in, child_2).
loc(garden_1, in, john).
loc(hill_1, in, river_1).
loc(dog_4, in, tree_2).
loc(car_2, in, river_3).
loc(horse_2, in, girl_1).
loc(man_1, in, chair_1).
loc(farmer_2, in, telescope_3).
loc(telescope_2, in, john).
loc(apple_3, in, student_3).
loc(car_4, in, cat_4).
loc(table_1, in, apple_3).
loc(garden_3, in, hill_3).
loc(farmer_1, in, cat_1).
loc(cat_2, in, river_4).
loc(table_4, in, garden_4).
loc(shop_4, in, park_3).
loc(dog_3, in, picture_3).
loc(river_3, in, bone_3).
loc(child_1, in, table_2).
loc(man_1, in, bone_2).
loc(picture_1, in, shop_2).
loc(apple_3, in, field_4).
loc(city_1, in, book_3).
loc(farmer_2, in, john).
loc(garden_4, in, cat_3).
loc(bone_4, in, park_3).
loc(picture_2, in, apple_3).
loc(tree_1, in, farmer_4).
loc(bone_3, in, bird_4).
loc(hat_2, in, river_1).
loc(table_4, in, emma).
loc(cow_1, in, book_4).
loc(park_4, in, book_3).
loc(river_3, in, bill).
loc(telescope_3, on, ball_4).
loc(hill_3, on, hat_1).
loc(picture_2, on, garden_2).
loc(teacher_2, on, telescope_1).
loc(teacher_1, on, table_1).
loc(park_3, on, friend_2).
loc(picture_4, on, tree_3).
loc(man_1, on, cake_4).
loc(city_1, on, hill_1).
loc(child_1, on, hat_1).
loc(lisa, on, river_2).
loc(river_3, on, bird_2).
loc(letter_1, on, garden_2).
loc(friend_3, on, car_1).
loc(dog_3, on, tom).
loc(field_4, on, hill_3).
loc(girl_4, on, ball_2).
loc(chair_4, on, key_1).
loc(garden_2, on, cake_2).
loc(bag_2, on, tree_1).
loc(letter_2, on, apple_1).
loc(girl_1, on, table_1).
loc(shop_1, on, apple_1).
loc(book_1, on, bag_3).
loc(car_3, on, peter).
loc(bag_2, on, shop_2).
loc(bone_3, on, horse_4).
loc(garden_3, on, table_3).
loc(dog_1, on, girl_3).
loc(ball_3, on, hill_2).
loc(box_1, on, cow_3).
loc(cow_2, on, teacher_2).
loc(table_1, on, table_3).
loc(dog_4, on, chair_4).
loc(key_3, on, cake_4).
loc(ball_4, on, car_4).
loc(house_1, on, teacher_2).
loc(bone_3, on, cow_4).
loc(table_2, on, tree_3).
loc(picture_1, on, key_2).
loc(tree_2, on, book_2).
loc(letter_4, on, child_3).
loc(child_1, on, cow_2).
loc(horse_4, on, city_4).
loc(bill, on, friend_1).
loc(city_2, on, girl_4).
loc(chair_2, on, teacher_4).
loc(boy_3, on, girl_1).
loc(cow_3, on, woman_3).
loc(cake_2, on, telescope_1).
loc(city_2, on, shop_4).
loc(house_1, on, table_1).
loc(telescope_3, on, hat_4).
loc(field_2, on, cow_1).
loc(bird_2, on, chair_2).
loc(picture_2, on, apple_4).
loc(city_2, on, shop_2).
loc(box_2, on, student_2).
loc(child_4, on, cat_4).
loc(horse_4, on, max).
loc(child_3, on, car_1).
loc(box_2, on, cake_1).
loc(telescope_1, on, house_4).
loc(bone_3, on, child_4).
loc(child_4, on, cake_1).
loc(bone_3, on, bone_4).
loc(boy_4, on, shop_2).
loc(field_1, on, cow_4).
loc(anna, on, student_4).
loc(cake_2, on, teacher_4).
loc(tree_3, on, farmer_4).
loc(bird_4, on, tom).
loc(cake_3, on, hill_4).
loc(man_3, on, man_2).
loc(shop_3, on, park_2).
loc(river_4, on, field_1).
loc(man_3, on, hat_3).
loc(horse_2, on, dog_4).
loc(bone_3, on, emma).
loc(ball_1, on, bird_1).
loc(cow_2, near, cat_3).
loc(peter, near, city_3).
loc(child_1, near, man_2).
loc(river_3, near, box_3).
loc(child_1, near, cow_4).
loc(table_3, near, field_3).
loc(park_2, near, farmer_2).
loc(cow_3, near, table_2).
loc(farmer_2, near, boy_2).
loc(dog_1, near, city_3).
loc(table_3, near, car_2).
loc(river_3, near, woman_2).
loc(bill, near, student_3).
loc(peter, near, park_1).
loc(shop_2, near, car_2).
loc(farmer_4, near, man_4).
loc(child_3, near, ball_1).
loc(man_3, near, cat_4).
loc(farmer_1, near, woman_2).
loc(picture_4, near, book_2).
loc(field_1, near, tree_4).
loc(park_3, near, bill).
loc(car_4, near, man_2).
loc(bird_3, near, boy_3).
loc(farmer_4, near, box_4).
loc(book_2, near, book_2).
loc(cat_2, near, cow_4).
loc(woman_3, near, house_3).
loc(picture_1, near, teacher_3).
loc(house_1, near, mary).
loc(river_4, near, bag_4).
loc(city_4, near, key_2).
loc(telescope_4, near, box_1).
loc(emma, near, car_1).
loc(dog_4, near, cow_1).
loc(car_2, near, cow_3).
loc(friend_2, near, table_4).
loc(table_1, near, hat_4).
loc(hill_1, near, ball_2).
loc(hill_1, near, tree_4).
loc(max, near, man_2).
loc(apple_2, near, apple_3).
loc(chair_2, near, cow_1).
loc(bag_3, near, man_4).
loc(man_1, near, cat_3).
loc(box_4, near, cat_1).
loc(child_1, near, letter_4).
loc(farmer_4, near, farmer_3).
loc(bird_4, near, city_3).
loc(park_2, near, hat_4).
loc(field_1, near, river_1).
loc(car_3, near, field_2).
loc(city_4, near, anna).
loc(field_4, near, telescope_3).
loc(bone_1, near, park_4).
loc(picture_2, near, picture_3).
loc(box_2, near, apple_2).
loc(field_2, near, garden_4).
loc(farmer_1, near, letter_1).
loc(key_2, near, ball_1).
loc(bill, near, bird_3).
loc(chair_2, near, hill_4).
loc(key_2, near, key_2).
loc(cake_3, near, horse_2).
loc(book_3, near, table_1).
loc(key_1, near, city_2).
loc(friend_1, near, key_1).
loc(farmer_3, near, shop_4).
loc(girl_3, near, man_2).
loc(picture_2, near, picture_4).
loc(chair_2, near, tree_4).
loc(dog_4, near, emma).
loc(field_2, near, girl_4).
loc(car_1, near, cake_3).
loc(bill, near, bird_1).
loc(cow_4, near, house_2).
loc(letter_2, near, shop_4).
loc(car_4, near, sue).
loc(car_2, near, chair_2).
loc(letter_3, near, city_1).
loc(farmer_4, under, table_2).
loc(dog_1, under, picture_1).
loc(student_4, under, river_1).
loc(apple_3, under, girl_3).
loc(hat_4, under, bone_1).
loc(bill, under, cat_3).
loc(tree_1, under, book_4).
loc(key_4, under, cow_3).
loc(garden_1, under, man_1).
loc(chair_3, under, cake_4).
loc(girl_4, under, tree_1).
loc(field_1, under, farmer_3).
loc(chair_1, under, bird_4).
loc(bone_3, under, hat_3).
loc(telescope_3, under, house_1).
loc(dog_2, under, woman_4).
loc(dog_4, under, dog_4).
loc(bone_1, under, river_2).
loc(ball_3, under, cow_3).
loc(garden_4, under, dog_4).
loc(garden_4, under, hat_1).
loc(park_1, under, lisa).
loc(sue, under, chair_3).
loc(hill_1, under, book_3).
loc(bone_3, under, max).
loc(man_1, under, bone_1).
loc(dog_1, under, horse_1).
loc(hat_3, under, picture_4).
loc(bill, under, hill_2).
loc(picture_1, under, telescope_2).
loc(garden_2, under, cow_1).
loc(garden_2, under, woman_1).
loc(city_1, under, girl_4).
loc(field_4, under, table_1).
loc(teacher_1, under, cat_3).
loc(river_2, under, farmer_1).
loc(cake_1, under, bird_1).
loc(bag_3, under, john).
loc(city_2, under, apple_3).
loc(chair_1, under, river_4).
loc(hill_4, under, car_3).
loc(girl_2, under, bone_1).
loc(river_4, under, farmer_3).
loc(house_1, under, horse_4).
loc(hill_2, under, city_4).
loc(hill_1, under, friend_1).
loc(farmer_2, under, field_3).
loc(bill, under, tree_4).
loc(key_1, under, book_2).
loc(horse_4, under, garden_2).
loc(bone_2, under, park_1).
loc(woman_4, under, letter_4).
loc(table_4, under, sue).
loc(cake_2, under, dog_4).
loc(horse_3, under, chair_1).
loc(field_4, under, student_1).
loc(house_1, under, bird_1).
loc(mary, under, hat_4).
loc(hill_4, under, house_3).
loc(letter_4, under, letter_3).
loc(student_3, under, picture_2).
loc(cow_2, under, telescope_4).
loc(cat_3, under, friend_3).
loc(man_3, under, hill_1).
loc(tree_4, under, shop_2).
loc(field_2, under, hat_1).
loc(teacher_4, under, garden_3).
loc(boy_1, under, cow_1).
loc(tree_2, under, table_3).
loc(cat_2, under, telescope_1).
loc(girl_3, under, tom).
loc(box_2, under, letter_2).
loc(horse_1, under, shop_3).
loc(park_3, under, cat_3).
loc(tree_1, under, cat_3).
loc(book_2, under, cat_2).
loc(man_2, under, cow_2).
loc(book_2, under, hill_3).
loc(dog_1, under, dog_3).
loc(box_3, under, car_3).
loc(table_1, behind, child_2).
loc(student_1, behind, bone_4).
loc(river_3, behind, cake_4).
loc(cat_3, behind, chair_4).
loc(hill_1, behind, cat_1).
loc(river_4, behind, river_3).
loc(park_2, behind, hill_1).
loc(cake_2, behind, book_3).
loc(house_2, behind, hat_1).
loc(letter_1, behind, woman_4).
loc(girl_3, behind, bag_2).
loc(student_4, behind, table_3).
loc(girl_2, behind, garden_2).
loc(boy_1, behind, bill).
loc(hill_2, behind, teacher_1).
loc(shop_1, behind, ball_2).
loc(peter, behind, box_4).
loc(hat_1, behind, bag_3).
loc(river_4, behind, box_2).
loc(apple_4, behind, chair_3).
loc(cake_1, behind, bird_1).
loc(friend_3, behind, park_4).
loc(picture_2, behind, hat_1).
loc(box_3, behind, chair_2).
loc(bone_1, behind, dog_3).
loc(garden_1, behind, sue).
loc(park_2, behind, box_2).
loc(apple_1, behind, cow_4).
loc(horse_1, behind, chair_2).
loc(park_1, behind, woman_3).
loc(teacher_1, behind, key_3).
loc(car_2, behind, boy_3).
loc(man_2, behind, woman_2).
loc(horse_2, behind, letter_3).
loc(woman_4, behind, farmer_2).
loc(child_4, behind, horse_3).
loc(teacher_4, behind, tree_1).
loc(bone_1, behind, car_1).
loc(woman_1, behind, key_3).
loc(tree_3, behind, woman_3).
loc(picture_3, behind, tom).
loc(park_4, behind, mary).
loc(car_1, behind, garden_4).
loc(girl_1, behind, farmer_1).
loc(student_3, behind, bag_3).
loc(cat_1, behind, cake_2).
loc(key_1, behind, woman_1).
loc(garden_2, behind, ball_2).
loc(key_3, behind, cat_3).
loc(child_2, behind, hill_2).
loc(peter, behind, hill_4).
loc(student_4, behind, man_4).
loc(book_3, behind, river_2).
loc(picture_3, behind, horse_4).
loc(table_2, behind, car_1).
loc(teacher_1, behind, house_2).
loc(emma, behind, dog_2).
loc(cow_2, behind, boy_1).
loc(tree_1, behind, apple_4).
loc(telescope_2, behind, friend_2).
loc(bone_2, behind, horse_3).
loc(house_4, behind, girl_4).
loc(box_2, behind, book_2).
loc(cow_1, behind, student_3).
loc(cat_1, behind, girl_3).
loc(shop_4, behind, table_3).
loc(cat_2, behind, hat_4).
loc(letter_1, behind, boy_3).
loc(key_1, behind, bird_4).
loc(teacher_4, behind, friend_1).
loc(key_4, behind, shop_2).
loc(student_2, behind, dog_4).
loc(shop_2, behind, hill_4).
loc(farmer_2, behind, table_4).
loc(bird_2, behind, lisa).
loc(friend_2, behind, city_3).
loc(hill_3, behind, apple_3).
loc(shop_4, behind, garden_3).
loc(shop_1, behind, letter_4).
loc(man_3, behind, bone_4).
loc(horse_4, from, boy_1).
loc(house_3, from, house_2).
loc(picture_4, from, man_4).
loc(peter, from, garden_2).
loc(ball_4, from, book_4).
loc(dog_2, from, hill_2).
loc(friend_1, from, mary).
loc(car_2, from, telescope_1).
loc(peter, from, box_4).
loc(house_1, from, house_2).
loc(park_1, from, shop_4).
loc(city_4, from, park_1).
loc(letter_3, from, hill_1).
loc(letter_2, from, dog_4).
loc(river_1, from, key_2).
loc(cat_3, from, cat_1).
loc(student_4, from, teacher_3).
loc(chair_1, from, cake_1).
loc(key_1, from, book_2).
loc(table_3, from, car_1).
loc(bag_3, from, hat_4).
loc(bird_3, from, woman_1).
loc(picture_4, from, car_4).
loc(john, from, teacher_2).
loc(car_4, from, cake_2).
loc(ball_1, from, boy_3).
loc(friend_3, from, table_2).
loc(cake_3, from, key_2).
loc(ball_4, from, girl_1).
loc(friend_1, from, bird_1).
loc(house_2, from, hat_2).
loc(cake_2, from, table_4).
loc(garden_1, from, dog_3).
loc(john, from, ball_2).
loc(teacher_3, from, cat_4).
loc(city_4, from, picture_2).
loc(hat_3, from, anna).
loc(hat_3, from, city_4).
loc(ball_2, from, chair_2).
loc(house_3, from, tree_3).
loc(hat_2, from, key_2).
loc(bird_2, from, box_2).
loc(farmer_4, from, farmer_2).
loc(man_3, from, shop_1).
loc(bone_3, from, dog_1).
loc(child_1, from, child_4).
loc(man_4, from, river_4).
loc(cow_4, from, box_2).
loc(bone_4, from, house_3).
loc(apple_2, from, house_1).
loc(woman_2, from, box_3).
loc(key_2, from, house_3).
loc(apple_4, from, bag_4).
loc(key_3, from, dog_4).
loc(peter, from, student_2).
loc(cat_1, from, teacher_4).
loc(friend_1, from, bone_2).
loc(ball_2, from, telescope_1).
loc(chair_4, from, picture_3).
loc(city_1, from, man_2).
loc(park_3, from, farmer_3).
loc(park_4, from, student_3).
loc(hat_1, from, bill).
loc(horse_4, from, student_1).
loc(teacher_2, from, field_3).
loc(boy_2, from, boy_2).
loc(letter_3, from, house_1).
loc(box_3, from, dog_2).
loc(apple_2, from, teacher_4).
loc(bird_2, from, bag_3).
loc(max, from, river_4).
loc(key_2, from, woman_1).
loc(box_4, from, city_4).
loc(man_4, from, cake_4).
loc(student_1, from, park_3).
loc(box_2, from, student_1).
loc(garden_4, from, tree_1).
loc(bone_2, from, cake_4).
loc(emma, from, house_2).
loc(car_3, from, telescope_4).
loc(horse_3, to, city_3).
loc(shop_3, to, student_2).
loc(garden_3, to, bag_1).
loc(tom, to, picture_4).
loc(car_1, to, horse_2).
loc(cake_2, to, key_4).
loc(horse_4, to, bag_2).
loc(mary, to, park_4).
loc(bone_4, to, child_2).
loc(key_3, to, tom).
loc(key_4, to, child_3).
loc(picture_2, to, box_2).
loc(man_4, to, city_4).
loc(cake_4, to, student_3).
loc(garden_4, to, bone_2).
loc(bone_1, to, boy_1).
loc(man_4, to, bone_4).
loc(horse_3, to, book_3).
loc(woman_4, to, house_3).
loc(girl_1, to, dog_3).
loc(shop_2, to, shop_1).
loc(cow_4, to, teacher_1).
loc(ball_1, to, house_2).
loc(cake_2, to, horse_3).
loc(telescope_1, to, chair_1).
loc(tree_1, to, table_2).
loc(woman_4, to, bird_1).
loc(horse_3, to, park_3).
loc(bone_1, to, field_4).
loc(house_3, to, horse_3).
loc(tree_1, to, cake_1).
loc(table_4, to, hill_4).
loc(field_2, to, farmer_2).
loc(woman_3, to, shop_2).
loc(friend_1, to, boy_3).
loc(cow_2, to, car_4).
loc(cow_4, to, apple_1).
loc(telescope_3, to, teacher_2).
loc(cow_3, to, ball_3).
loc(hill_1, to, field_1).
loc(telescope_1, to, chair_1).
loc(shop_1, to, horse_1).
loc(cake_1, to, ball_1).
loc(tree_3, to, telescope_2).
loc(child_2, to, man_2).
loc(car_1, to, dog_4).
loc(bag_4, to, shop_1).
loc(cat_2, to, shop_3).
loc(dog_1, to, picture_4).
loc(city_2, to, ball_3).
loc(field_3, to, telescope_1).
loc(bag_4, to, hill_1).
loc(hill_1, to, dog_1).
loc(girl_3, to, tree_1).
loc(apple_4, to, tree_3).
loc(city_1, to, chair_2).
loc(hill_2, to, bird_3).
loc(park_4, to, teacher_3).
loc(bird_2, to, hill_1).
loc(hill_1, to, telescope_4).
loc(letter_4, to, bone_2).
loc(garden_3, to, dog_3).
loc(teacher_2, to, field_1).
loc(river_4, to, anna).
loc(girl_3, to, dog_2).
loc(horse_4, to, chair_4).
loc(telescope_2, to, woman_1).
loc(dog_4, to, horse_4).
loc(bird_4, to, park_1).
loc(river_4, to, shop_4).
loc(friend_1, to, child_1).
loc(hill_2, to, picture_1).
loc(tree_3, to, table_1).
loc(bone_2, to, friend_2).
loc(bone_2, to, horse_1).
loc(teacher_2, to, table_1).
loc(woman_1, to, boy_4).
loc(box_4, to, garden_2).
loc(chair_3, to, student_1).
loc(horse_3, to, picture_3).
loc(bill, of, key_2).
loc(car_2, of, max).
loc(telescope_4, of, tom).
loc(ball_1, of, key_1).
loc(woman_4, of, picture_1).
loc(box_4, of, student_1).
loc(ball_1, of, student_1).
loc(tree_2, of, box_2).
loc(field_1, of, shop_1).
loc(woman_1, of, bag_1).
loc(box_1, of, telescope_1).
loc(telescope_2, of, key_2).
loc(key_2, of, teacher_2).
loc(cat_2, of, hat_3).
loc(book_1, of, shop_3).
loc(woman_3, of, chair_3).
loc(house_1, of, box_2).
loc(table_3, of, key_4).
loc(bone_1, of, cake_4).
loc(table_1, of, key_2).
loc(cat_1, of, hat_3).
loc(garden_4, of, key_3).
loc(ball_2, of, table_1).
loc(house_2, of, friend_3).
loc(ball_2, of, car_1).
loc(max, of, man_2).
loc(city_1, of, student_2).
loc(shop_2, of, boy_3).
loc(girl_2, of, book_2).
loc(telescope_1, of, key_2).
loc(farmer_4, of, teacher_1).
loc(man_3, of, tree_2).
loc(tree_1, of, boy_2).
loc(city_3, of, child_1).
loc(cake_2, of, girl_2).
loc(ball_4, of, woman_3).
loc(car_3, of, city_1).
loc(apple_1, of, bird_4).
loc(park_4, of, tree_3).
loc(box_1, of, woman_4).
loc(cat_3, of, cat_3).
loc(city_1, of, cow_1).
loc(anna, of, man_2).
loc(car_3, of, table_4).
loc(hat_3, of, emma).
loc(sue, of, river_1).
loc(boy_1, of, car_3).
loc(cow_4, of, peter).
loc(table_4, of, horse_4).
loc(man_2, of, girl_3).
loc(bird_2, of, telescope_4).
loc(table_2, of, cow_3).
loc(letter_4, of, car_1).
loc(field_3, of, car_3).
loc(river_1, of, chair_1).
loc(key_1, of, boy_1).
loc(hat_3, of, telescope_3).
loc(girl_2, of, letter_4).
loc(bone_1, of, friend_2).
loc(student_3, of, boy_1).
loc(cat_3, of, cake_1).
loc(telescope_1, of, picture_4).
loc(teacher_1, of, park_3).
loc(picture_2, of, bill).
loc(dog_3, of, river_1).
loc(friend_4, of, emma).
loc(river_1, of, chair_2).
loc(picture_2, of, cow_2).
loc(hat_3, of, apple_2).
loc(car_1, of, mary).
loc(bag_2, of, boy_3).
loc(woman_1, of, teacher_2).
loc(city_2, of, house_4).
loc(telescope_2, of, woman_1).
loc(peter, of, hill_4).
loc(horse_2, of, cake_4).
loc(mary, of, hill_1).
loc(city_2, of, bone_2).
loc(emma, of, man_4).
loc(ball_3, of, cake_3).
loc(key_3, at, table_1).
loc(cat_2, at, sue).
loc(horse_2, at, cake_4).
loc(hill_1, at, book_1).
loc(telescope_3, at, city_2).
loc(ball_4, at, field_3).
loc(bag_2, at, ball_4).
loc(man_4, at, cake_2).
loc(shop_2, at, shop_4).
loc(shop_4, at, bill).
loc(bird_4, at, apple_4).
loc(box_2, at, ball_3).
loc(man_1, at, cat_1).
loc(car_4, at, letter_1).
loc(sue, at, dog_4).
loc(horse_1, at, apple_4).
loc(garden_4, at, friend_3).
loc(peter, at, child_4).
loc(bone_4, at, dog_4).
loc(apple_3, at, picture_4).
loc(house_4, at, farmer_4).
loc(house_4, at, table_2).
loc(bag_1, at, man_2).
loc(child_4, at, river_1).
loc(park_1, at, apple_4).
loc(boy_3, at, bag_2).
loc(garden_3, at, ball_4).
loc(emma, at, river_3).
loc(hat_1, at, cow_1).
loc(mary, at, horse_2).
loc(river_3, at, dog_4).
loc(woman_1, at, house_3).
loc(shop_4, at, bone_1).
loc(dog_3, at, tree_1).
loc(field_1, at, teacher_4).
loc(field_3, at, bone_3).
loc(woman_3, at, friend_2).
loc(horse_1, at, field_3).
loc(shop_4, at, hat_4).
loc(hill_3, at, table_4).
loc(cake_4, at, apple_4).
loc(dog_3, at, farmer_3).
loc(park_3, at, child_4).
loc(book_1, at, shop_4).
loc(farmer_4, at, bird_3).
loc(house_1, at, river_1).
loc(man_2, at, cow_2).
loc(bird_4, at, friend_4).
loc(boy_3, at, dog_1).
loc(cat_3, at, letter_4).
loc(table_1, at, city_2).
loc(apple_2, at, farmer_4).
loc(letter_1, at, emma).
loc(hill_1, at, emma).
loc(cow_2, at, man_2).
loc(letter_3, at, bird_3).
loc(car_4, at, student_4).
loc(river_2, at, field_2).
loc(river_2, at, man_2).
loc(car_1, at, book_3).
loc(cow_1, at, hat_1).
loc(boy_1, at, garden_4).
loc(man_4, at, bag_4).
loc(girl_4, at, man_4).
loc(farmer_2, at, sue).
loc(box_4, at, letter_3).
loc(city_4, at, bag_1).
loc(horse_4, at, apple_1).
loc(shop_4, at, river_4).
loc(apple_1, at, farmer_2).
loc(woman_1, at, garden_2).
loc(cow_1, at, student_4).
loc(horse_1, at, lisa).
loc(key_4, at, telescope_3).
loc(book_2, at, car_1).
loc(cow_1, at, mary).
loc(girl_3, at, hat_3).
loc(car_2, at, woman_1).
loc(tom, at, student_2).
loc(book_2, at, man_3).

% Disambiguation model

rule_weight(top, [s,punct], 2).
rule_weight(top, [s], -1).
rule_weight(np, [det,nbar], 3).
rule_weight(np, [nbar], -2).
rule_weight(np, [np,relcl], 1).
rule_weight(nbar, [nbar,pp], -1).
rule_weight(nbar, [ap,nbar], 1).
rule_weight(vp, [vp,pp], 2).
rule_weight(vp, [v,np], 3).
rule_weight(vp, [v,np,np], 1).
rule_weight(vp, [aux,vp], 1).
rule_weight(vp, [aux,ap], 1).
rule_weight(vp, [aux,np], -1).
rule_weight(vp, [aux,pp], 1).
rule_weight(s, [np,vp], 4).
rule_weight(s, [s,conj,s], -2).
depth_weight(np, -1).
depth_weight(nbar, -2).
depth_weight(vp, -1).
depth_weight(pp, -1).
depth_weight(s, -3).
dep_weight(vp, see, with, -3).
dep_weight(vp, see, in, 3).
dep_weight(vp, see, under, 4).
dep_weight(vp, see, behind, -3).
dep_weight(vp, see, from, -1).
dep_weight(vp, see, to, -2).
dep_weight(vp, see, of, -1).
dep_weight(vp, like, with, -3).
dep_weight(vp, like, under, -4).
dep_weight(vp, like, to, -4).
dep_weight(vp, chase, behind, -2).
dep_weight(vp, own, on, 3).
dep_weight(vp, own, under, -4).
dep_weight(vp, own, behind, 3).
dep_weight(vp, own, to, -3).
dep_weight(vp, own, of, -4).
dep_weight(vp, own, at, -4).
dep_weight(vp, read, on, -2).
dep_weight(vp, read, near, 0).
dep_weight(vp, read, under, -2).
dep_weight(vp, eat, on, -1).
dep_weight(vp, eat, under, 4).
dep_weight(vp, eat, from, -2).
dep_weight(vp, eat, to, 3).
dep_weight(vp, eat, of, -1).
dep_weight(vp, find, in, -4).
dep_weight(vp, find, near, 4).
dep_weight(vp, find, to, 2).
dep_weight(vp, buy, in, 4).
dep_weight(vp, buy, near, 3).
dep_weight(vp, buy, under, 0).
dep_weight(vp, buy, behind, 4).
dep_weight(vp, buy, from, 4).
dep_weight(vp, buy, of, -2).
dep_weight(vp, buy, at, -1).
dep_weight(vp, carry, with, 0).
dep_weight(vp, carry, in, 1).
dep_weight(vp, carry, behind, -3).
dep_weight(vp, carry, at, -2).
dep_weight(vp, watch, in, 1).
dep_weight(vp, watch, on, -1).
dep_weight(vp, watch, near, 4).
dep_weight(vp, watch, behind, -3).
dep_weight(vp, watch, at, 0).
dep_weight(vp, love, in, 2).
dep_weight(vp, love, on, -1).
dep_weight(vp, love, near, -1).
dep_weight(vp, love, under, 1).
dep_weight(vp, love, behind, 4).
dep_weight(vp, love, of, 4).
dep_weight(vp, hate, under, -4).
dep_weight(vp, hate, at, 0).
dep_weight(vp, visit, with, 3).
dep_weight(vp, visit, in, -4).
dep_weight(vp, visit, on, -4).
dep_weight(vp, visit, near, 2).
dep_weight(vp, visit, at, 2).
dep_weight(vp, sleep, with, 0).
dep_weight(vp, sleep, in, 2).
dep_weight(vp, sleep, on, -4).
dep_weight(vp, sleep, near, 3).
dep_weight(vp, sleep, behind, -2).
dep_weight(vp, sleep, at, -4).
dep_weight(vp, run, in, 2).
dep_weight(vp, run, near, -2).
dep_weight(vp, run, under, 1).
dep_weight(vp, run, from, 0).
dep_weight(vp, run, to, 1).
dep_weight(vp, run, at, 1).
dep_weight(vp, walk, in, -2).
dep_weight(vp, walk, on, -2).
dep_weight(vp, walk, under, 1).
dep_weight(vp, walk, to, -4).
dep_weight(vp, walk, of, -2).
dep_weight(vp, laugh, with, -3).
dep_weight(vp, laugh, in, 4).
dep_weight(vp, laugh, on, -1).
dep_weight(vp, laugh, under, 4).
dep_weight(vp, laugh, behind, 4).
dep_weight(vp, laugh, to, -1).
dep_weight(vp, cry, in, 2).
dep_weight(vp, cry, to, 0).
dep_weight(vp, bark, on, 4).
dep_weight(vp, bark, of, 3).
dep_weight(vp, give, in, -4).
dep_weight(vp, give, to, -1).
dep_weight(vp, give, of, -3).
dep_weight(vp, give, at, -1).
dep_weight(vp, send, with, -4).
dep_weight(vp, send, in, 2).
dep_weight(vp, send, on, -2).
dep_weight(vp, send, under, 2).
dep_weight(vp, send, from, 4).
dep_weight(vp, send, at, -3).
dep_weight(vp, show, in, 0).
dep_weight(vp, show, on, -4).
dep_weight(vp, show, under, -1).
dep_weight(vp, show, at, -3).
dep_weight(nbar, man, with, 0).
dep_weight(nbar, man, in, 0).
dep_weight(nbar, man, of, 3).
dep_weight(nbar, man, at, -2).
dep_weight(nbar, woman, with, 3).
dep_weight(nbar, woman, in, 2).
dep_weight(nbar, woman, of, 3).
dep_weight(nbar, boy, on, -1).
dep_weight(nbar, boy, near, -1).
dep_weight(nbar, boy, behind, -4).
dep_weight(nbar, boy, from, 0).
dep_weight(nbar, boy, at, -1).
dep_weight(nbar, girl, behind, 0).
dep_weight(nbar, girl, from, 2).
dep_weight(nbar, dog, in, 3).
dep_weight(nbar, dog, under, -2).
dep_weight(nbar, dog, to, -2).
dep_weight(nbar, cat, with, 3).
dep_weight(nbar, cat, on, 4).
dep_weight(nbar, cat, near, -3).
dep_weight(nbar, cat, under, -2).
dep_weight(nbar, cat, from, 4).
dep_weight(nbar, cat, to, 2).
dep_weight(nbar, bird, on, -4).
dep_weight(nbar, horse, with, 0).
dep_weight(nbar, horse, in, 3).
dep_weight(nbar, horse, behind, 3).
dep_weight(nbar, cow, with, -3).
dep_weight(nbar, cow, in, -3).
dep_weight(nbar, cow, on, 4).
dep_weight(nbar, telescope, with, 0).
dep_weight(nbar, telescope, in, 1).
dep_weight(nbar, telescope, on, -4).
dep_weight(nbar, telescope, under, -1).
dep_weight(nbar, telescope, behind, 4).
dep_weight(nbar, telescope, of, -4).
dep_weight(nbar, park, with, -2).
dep_weight(nbar, park, to, -2).
dep_weight(nbar, park, of, 4).
dep_weight(nbar, garden, with, 0).
dep_weight(nbar, garden, near, -3).
dep_weight(nbar, garden, at, -2).
dep_weight(nbar, house, with, -3).
dep_weight(nbar, house, in, -2).
dep_weight(nbar, house, on, 2).
dep_weight(nbar, book, on, 2).
dep_weight(nbar, book, from, -1).
dep_weight(nbar, book, of, -2).
dep_weight(nbar, book, at, -1).
dep_weight(nbar, ball, in, 0).
dep_weight(nbar, ball, near, 2).
dep_weight(nbar, ball, under, 2).
dep_weight(nbar, ball, behind, 1).
dep_weight(nbar, ball, of, 3).
dep_weight(nbar, bone, on, -4).
dep_weight(nbar, bone, near, -2).
dep_weight(nbar, bone, to, 1).
dep_weight(nbar, bone, of, 3).
dep_weight(nbar, table, with, -2).
dep_weight(nbar, table, on, -4).
dep_weight(nbar, table, under, 3).
dep_weight(nbar, table, behind, -1).
dep_weight(nbar, table, from, -1).
dep_weight(nbar, table, to, 1).
dep_weight(nbar, table, of, 4).
dep_weight(nbar, chair, behind, 3).
dep_weight(nbar, tree, behind, 0).
dep_weight(nbar, tree, from, 3).
dep_weight(nbar, tree, to, 2).
dep_weight(nbar, tree, at, -4).
dep_weight(nbar, river, with, 0).
dep_weight(nbar, river, on, 4).
dep_weight(nbar, river, under, 3).
dep_weight(nbar, river, from, -1).
dep_weight(nbar, river, of, 2).
dep_weight(nbar, river, at, 0).
dep_weight(nbar, city, with, 0).
dep_weight(nbar, city, in, -3).
dep_weight(nbar, city, on, 4).
dep_weight(nbar, city, near, -4).
dep_weight(nbar, city, under, -1).
dep_weight(nbar, city, from, 3).
dep_weight(nbar, city, to, -4).
dep_weight(nbar, city, of, 3).
dep_weight(nbar, car, with, 4).
dep_weight(nbar, car, in, -2).
dep_weight(nbar, car, from, 1).
dep_weight(nbar, car, at, -2).
dep_weight(nbar, box, with, 3).
dep_weight(nbar, box, to, 3).
dep_weight(nbar, box, at, -4).
dep_weight(nbar, letter, with, 0).
dep_weight(nbar, letter, in, 0).
dep_weight(nbar, letter, under, 4).
dep_weight(nbar, letter, behind, -1).
dep_weight(nbar, letter, at, -2).
dep_weight(nbar, key, on, -4).
dep_weight(nbar, key, from, -2).
dep_weight(nbar, key, to, -3).
dep_weight(nbar, apple, near, 4).
dep_weight(nbar, apple, under, 1).
dep_weight(nbar, cake, under, 2).
dep_weight(nbar, cake, to, 4).
dep_weight(nbar, cake, of, -3).
dep_weight(nbar, cake, at, -4).
dep_weight(nbar, student, in, -4).
dep_weight(nbar, student, near, -4).
dep_weight(nbar, student, under, -1).
dep_weight(nbar, student, of, -2).
dep_weight(nbar, student, at, 1).
dep_weight(nbar, teacher, near, 0).
dep_weight(nbar, teacher, from, 2).
dep_weight(nbar, farmer, with, 4).
dep_weight(nbar, farmer, in, 1).
dep_weight(nbar, farmer, on, -3).
dep_weight(nbar, farmer, under, 4).
dep_weight(nbar, farmer, from, -2).
dep_weight(nbar, farmer, to, 2).
dep_weight(nbar, farmer, of, -3).
dep_weight(nbar, hill, with, 0).
dep_weight(nbar, hill, on, -1).
dep_weight(nbar, hill, under, -3).
dep_weight(nbar, hill, at, -4).
dep_weight(nbar, field, in, 2).
dep_weight(nbar, field, on, 4).
dep_weight(nbar, field, behind, -1).
dep_weight(nbar, field, from, 1).
dep_weight(nbar, field, at, 1).
dep_weight(nbar, shop, with, -4).
dep_weight(nbar, shop, near, 2).
dep_weight(nbar, shop, behind, 2).
dep_weight(nbar, shop, at, -1).
dep_weight(nbar, bag, on, -1).
dep_weight(nbar, bag, under, 1).
dep_weight(nbar, bag, from, -2).
dep_weight(nbar, bag, of, 4).
dep_weight(nbar, hat, in, -1).
dep_weight(nbar, hat, near, 3).
dep_weight(nbar, hat, under, -3).
dep_weight(nbar, hat, behind, 1).
dep_weight(nbar, hat, from, 1).
dep_weight(nbar, hat, at, 0).
dep_weight(nbar, picture, with, -3).
dep_weight(nbar, picture, on, 0).
dep_weight(nbar, picture, near, -1).
dep_weight(nbar, picture, under, -4).
dep_weight(nbar, picture, at, 3).
dep_weight(nbar, friend, with, 1).
dep_weight(nbar, friend, in, 3).
dep_weight(nbar, friend, near, 2).
dep_weight(nbar, friend, under, 3).
dep_weight(nbar, friend, behind, -3).
dep_weight(nbar, friend, from, 2).
dep_weight(nbar, child, on, 4).
dep_weight(nbar, child, behind, -2).
dep_weight(nbar, child, from, 2).
dep_weight(nbar, child, to, -3).
dep_weight(pp, with, girl, -1).
dep_weight(pp, with, bird, 0).
dep_weight(pp, with, cow, -2).
dep_weight(pp, with, telescope, 0).
dep_weight(pp, with, box, 0).
dep_weight(pp, with, cake, -2).
dep_weight(pp, with, student, -2).
dep_weight(pp, with, farmer, -1).
dep_weight(pp, with, hill, 1).
dep_weight(pp, with, field, 0).
dep_weight(pp, with, picture, 2).
dep_weight(pp, in, girl, 0).
dep_weight(pp, in, cat, -2).
dep_weight(pp, in, chair, -2).
dep_weight(pp, in, city, 1).
dep_weight(pp, in, key, 1).
dep_weight(pp, in, hat, -1).
dep_weight(pp, in, child, 2).
dep_weight(pp, on, cat, 0).
dep_weight(pp, on, bird, -2).
dep_weight(pp, on, park, 1).
dep_weight(pp, on, house, -1).
dep_weight(pp, on, bone, -1).
dep_weight(pp, on, table, 0).
dep_weight(pp, on, city, -1).
dep_weight(pp, on, letter, 0).
dep_weight(pp, on, student, 0).
dep_weight(pp, on, field, 1).
dep_weight(pp, on, hat, -2).
dep_weight(pp, on, picture, -2).
dep_weight(pp, near, man, -1).
dep_weight(pp, near, girl, 0).
dep_weight(pp, near, horse, -1).
dep_weight(pp, near, cow, 0).
dep_weight(pp, near, garden, 1).
dep_weight(pp, near, chair, -2).
dep_weight(pp, near, apple, -2).
dep_weight(pp, near, farmer, -2).
dep_weight(pp, near, shop, 1).
dep_weight(pp, near, picture, 1).
dep_weight(pp, under, man, 0).
dep_weight(pp, under, woman, 1).
dep_weight(pp, under, bird, 2).
dep_weight(pp, under, horse, 0).
dep_weight(pp, under, park, 1).
dep_weight(pp, under, ball, -2).
dep_weight(pp, under, bone, -1).
dep_weight(pp, under, cake, -1).
dep_weight(pp, under, teacher, -1).
dep_weight(pp, behind, house, 2).
dep_weight(pp, behind, book, 0).
dep_weight(pp, behind, ball, 1).
dep_weight(pp, behind, river, -1).
dep_weight(pp, behind, city, 2).
dep_weight(pp, behind, car, -1).
dep_weight(pp, behind, letter, 1).
dep_weight(pp, behind, teacher, 2).
dep_weight(pp, behind, farmer, -1).
dep_weight(pp, behind, shop, -1).
dep_weight(pp, behind, bag, 0).
dep_weight(pp, behind, picture, -2).
dep_weight(pp, from, man, -1).
dep_weight(pp, from, house, 1).
dep_weight(pp, from, ball, 0).
dep_weight(pp, from, chair, 2).
dep_weight(pp, from, river, 2).
dep_weight(pp, from, car, 0).
dep_weight(pp, from, letter, 2).
dep_weight(pp, from, key, 2).
dep_weight(pp, from, apple, 2).
dep_weight(pp, to, woman, 1).
dep_weight(pp, to, boy, 0).
dep_weight(pp, to, cow, 2).
dep_weight(pp, to, garden, -2).
dep_weight(pp, to, ball, 0).
dep_weight(pp, to, table, 2).
dep_weight(pp, to, chair, 2).
dep_weight(pp, to, key, 1).
dep_weight(pp, to, teacher, 0).
dep_weight(pp, to, farmer, -2).
dep_weight(pp, to, hat, 2).
dep_weight(pp, of, boy, 2).
dep_weight(pp, of, cat, 2).
dep_weight(pp, of, table, 1).
dep_weight(pp, of, hill, -1).
dep_weight(pp, of, shop, 2).
dep_weight(pp, of, friend, -1).
dep_weight(pp, at, girl, -1).
dep_weight(pp, at, dog, 2).
dep_weight(pp, at, cat, -1).
dep_weight(pp, at, bird, -2).
dep_weight(pp, at, park, 0).
dep_weight(pp, at, garden, 1).
dep_weight(pp, at, table, 0).
dep_weight(pp, at, chair, 2).
dep_weight(pp, at, car, 1).
dep_weight(pp, at, box, -2).
dep_weight(pp, at, letter, 1).
dep_weight(pp, at, student, 2).
dep_weight(pp, at, field, 0).
dep_weight(pp, at, shop, 1).
dep_weight(pp, at, hat, -1).
dep_weight(pp, at, picture, -1).
dep_weight(pp, at, child, 1).
lex_weight(bird, n, 0).
lex_weight(cow, n, -1).
lex_weight(park, n, -2).
lex_weight(garden, n, -1).
lex_weight(book, n, 2).
lex_weight(ball, n, -2).
lex_weight(bone, n, 2).
lex_weight(table, n, 2).
lex_weight(river, n, -1).
lex_weight(city, n, 0).
lex_weight(box, n, -2).
lex_weight(letter, n, -1).
lex_weight(key, n, -2).
lex_weight(apple, n, 0).
lex_weight(student, n, -1).
lex_weight(hill, n, -1).
lex_weight(field, n, 0).
lex_weight(bag, n, -2).
lex_weight(friend, n, -2).

% Sentences

sentence('John saw the dog.').
sentence('Mary likes every cat.').
sentence('The old man saw a dog with a telescope.').
sentence('The dog in the park chased a cat near the river.').
sentence('A big dog chased the small cat in the garden with the red ball.').
sentence('Every student reads a book.').
sentence('Most dogs bark.').
sentence('Several girls laughed.').
sentence('John gave Mary a book.').
sentence('The farmer sent the teacher a letter from the city.').
sentence('Who saw the dog?').
sentence('Which dog chased the cat?').
sentence('Which cat did John see?').
sentence('What did Mary buy?').
sentence('Does John like Mary?').
sentence('Do the dogs like the cats?').
sentence('Is the dog happy?').
sentence('Is the old man very happy?').
sentence('The dog that chased the cat sleeps.').
sentence('The cat that the dog chased ran.').
sentence('The boy who owns the dog likes the girl who owns the cat.').
sentence('The dog is in the house.').
sentence('The big red ball is under the table in the garden.').
sentence('Tom is the teacher.').
sentence('Two dogs chased three cats.').
sentence('No horse eats cake.').
sentence('All cows eat apples.').
sentence('The children are watching the birds.').
sentence('John is reading a book in the park.').
sentence('Lisa visited a friend in the city and Peter walked to the river.').
sentence('The teacher showed the students a picture of a horse.').
sentence('A girl with a hat found a key in the bag on the chair near the table.').
sentence('The man saw the boy with the telescope in the park near the river.').
sentence('Which friend of the teacher sent Mary the letter?').
sentence('Who owns the house on the hill near the field?').
sentence('Does every girl love a horse?').
sentence('The small quiet boy carried the box to the shop.').
sentence('Emma hates the loud dogs and the dogs hate Emma.').
sentence('Which dogs did the farmer chase?').
sentence('Bill bought a car.').
sentence('Sue slept.').
sentence('The cat ate the cake on the table in the house with the green chair.').
sentence('Who did Anna watch?').
sentence('Max carries the bag.').
sentence('The tall woman who watched the children walks in the park.').
sentence('Are the boys happy?').
sentence('Several students found the keys.').
sentence('A dog chases every cat that eats a bird.').
sentence('John saw a man with a dog near a tree in a field on a hill.').
sentence('Peter showed every child a picture of the river near the city.').
