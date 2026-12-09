/*  datastruct: graph algorithms on persistent data structures.

    Benchmark for the SWI-Prolog benchmark suite.  Copyright (c) 2026,
    SWI-Prolog Solutions b.v.  BSD-2-Clause license.

    Code in the style of library(rbtrees), library(heaps),
    library(ordsets), library(pairs) and library(ugraphs), used by
    typical graph algorithms:

      - red-black trees (insertion, lookup, update, in-order listing);
      - pairing heaps as priority queues;
      - Dijkstra's shortest paths from several sources;
      - Kruskal's minimum spanning tree with a union-find structure
        kept in a red-black tree;
      - breadth-first search with a difference-list queue;
      - topological sorting of a DAG and ordered set operations.

    The graphs are generated from a fixed seed.  The result is checked
    using a checksum.  Only ISO builtins are used.
*/

top :-
    graph(400, 1600, 7, Edges),
    sum_dijkstra([0, 57, 133, 250], Edges, 0, S1),
    kruskal(Edges, 400, MST, Weight),
    length_(MST, 0, NM),
    bfs_levels(Edges, 0, Levels),
    dag(300, 1100, 11, DAG),
    top_sort(DAG, 300, Order, NO),
    order_sum(Order, 0, 0, S2),
    ordset_test(23, S3),
    Sum is (S1*31 + Weight*7 + NM*3 + Levels*11 + S2*5 + NO + S3) mod 1000000007,
    expected(Expected),
    (   Sum =:= Expected
    ->  true
    ;   throw(error(checksum(datastruct, Sum), _))
    ).

%   top/0 checks the answer of the benchmark.

verify :- top.

random(Max, S0, S, R) :-
    % (S0*1103515245 + 12345) /\ 2147483647, keeping intermediate
    % results below 2^47 for systems with 60-bit integers
    S is ((((S0*16838) /\ 32767) << 16) + S0*20077 + 12345) /\ 2147483647,
    R is (S >> 8) mod Max.

length_([], N, N).
length_([_|T], N0, N) :-
    N1 is N0+1,
    length_(T, N1, N).

		 /*******************************
		 *            GRAPHS		*
		 *******************************/

%   graph(+NVertices, +NEdges, +Seed, -Edges)
%
%   Edges is a list of e(Weight, From, To), undirected.  Vertices
%   0..N-1 are connected by a ring plus random edges.

graph(N, M, Seed, Edges) :-
    ring_edges(0, N, Seed, S1, Edges, Edges1),
    R is M-N,
    random_edges(R, N, S1, _, Edges1).

ring_edges(I, N, S0, S, Es, Tail) :-
    (   I >= N
    ->  S = S0,
        Es = Tail
    ;   J is (I+1) mod N,
        random(100, S0, S1, W0),
        W is W0+50,
        Es = [e(W, I, J)|Es1],
        I1 is I+1,
        ring_edges(I1, N, S1, S, Es1, Tail)
    ).

random_edges(0, _, S, S, []) :- !.
random_edges(K, N, S0, S, [e(W, A, B)|Es]) :-
    random(N, S0, S1, A),
    random(N, S1, S2, B),
    random(100, S2, S3, W0),
    W is W0+1,
    K1 is K-1,
    random_edges(K1, N, S3, S, Es).

%   adjacency(+Edges, -Adj)
%
%   Adj is a red-black tree mapping a vertex to a list of W-To.

adjacency(Edges, Adj) :-
    adj_add(Edges, t, Adj).

adj_add([], A, A).
adj_add([e(W, X, Y)|Es], A0, A) :-
    adj_push(X, W-Y, A0, A1),
    adj_push(Y, W-X, A1, A2),
    adj_add(Es, A2, A).

adj_push(K, V, A0, A) :-
    (   rb_lookup(K, Vs, A0)
    ->  rb_update(A0, K, [V|Vs], A)
    ;   rb_insert(A0, K, [V], A)
    ).

		 /*******************************
		 *           DIJKSTRA		*
		 *******************************/

sum_dijkstra([], _, S, S).
sum_dijkstra([Src|Srcs], Edges, S0, S) :-
    adjacency(Edges, Adj),
    dijkstra(Src, Adj, Dist),
    rb_values(Dist, Ds),
    sum_mod(Ds, 0, SD),
    max_list_(Ds, 0, Max),
    S1 is (S0*31 + SD + Max) mod 1000000007,
    sum_dijkstra(Srcs, Edges, S1, S).

dijkstra(Src, Adj, Dist) :-
    heap_insert(0, Src, nil, H),
    dijkstra_loop(H, Adj, t, Dist).

dijkstra_loop(H0, Adj, Dist0, Dist) :-
    (   heap_pop(H0, D, V, H1)
    ->  (   rb_lookup(V, _, Dist0)
        ->  dijkstra_loop(H1, Adj, Dist0, Dist)
        ;   rb_insert(Dist0, V, D, Dist1),
            rb_lookup(V, Ns, Adj),
            relax(Ns, D, Dist1, H1, H2),
            dijkstra_loop(H2, Adj, Dist1, Dist)
        )
    ;   Dist = Dist0
    ).

relax([], _, _, H, H).
relax([W-N|Ns], D, Dist, H0, H) :-
    (   rb_lookup(N, _, Dist)
    ->  H1 = H0
    ;   D1 is D+W,
        heap_insert(D1, N, H0, H1)
    ),
    relax(Ns, D, Dist, H1, H).

sum_mod([], S, S).
sum_mod([X|Xs], S0, S) :-
    S1 is (S0*7 + X) mod 1000000007,
    sum_mod(Xs, S1, S).

max_list_([], M, M).
max_list_([X|Xs], M0, M) :-
    (   X > M0
    ->  max_list_(Xs, X, M)
    ;   max_list_(Xs, M0, M)
    ).

		 /*******************************
		 *         PAIRING HEAP		*
		 *******************************/

%   A heap is nil or h(Priority, Key, SubHeaps)

heap_insert(P, K, H0, H) :-
    heap_meld(h(P, K, []), H0, H).

heap_meld(nil, H, H) :- !.
heap_meld(H, nil, H) :- !.
heap_meld(h(P1, K1, S1), h(P2, K2, S2), H) :-
    (   P1 =< P2
    ->  H = h(P1, K1, [h(P2, K2, S2)|S1])
    ;   H = h(P2, K2, [h(P1, K1, S1)|S2])
    ).

heap_pop(h(P, K, Subs), P, K, H) :-
    meld_pairs(Subs, H).

meld_pairs([], nil).
meld_pairs([H], H) :- !.
meld_pairs([A, B|T], H) :-
    heap_meld(A, B, AB),
    meld_pairs(T, H0),
    heap_meld(AB, H0, H).

		 /*******************************
		 *           KRUSKAL		*
		 *******************************/

%   kruskal(+Edges, +N, -MST, -Weight)

kruskal(Edges, N, MST, Weight) :-
    msort_edges(Edges, Sorted),
    uf_new(N, UF),
    kruskal(Sorted, UF, MST, 0, Weight).

kruskal([], _, [], W, W).
kruskal([e(W, A, B)|Es], UF0, MST, W0, Weight) :-
    uf_find(A, UF0, RA, UF1),
    uf_find(B, UF1, RB, UF2),
    (   RA == RB
    ->  MST = MST1,
        W1 = W0,
        UF3 = UF2
    ;   MST = [e(W, A, B)|MST1],
        W1 is W0+W,
        uf_union(RA, RB, UF2, UF3)
    ),
    kruskal(Es, UF3, MST1, W1, Weight).

msort_edges(Edges, Sorted) :-
    key_edges(Edges, Keyed),
    keysort(Keyed, SortedKeyed),
    unkey(SortedKeyed, Sorted).

key_edges([], []).
key_edges([e(W, A, B)|Es], [W-e(W, A, B)|Ks]) :-
    key_edges(Es, Ks).

unkey([], []).
unkey([_-V|T], [V|Vs]) :-
    unkey(T, Vs).

%   Union-find: a red-black tree mapping each element to parent(P) or
%   root(Rank).

uf_new(N, UF) :-
    uf_new(0, N, t, UF).

uf_new(I, N, UF0, UF) :-
    (   I >= N
    ->  UF = UF0
    ;   rb_insert(UF0, I, root(0), UF1),
        I1 is I+1,
        uf_new(I1, N, UF1, UF)
    ).

uf_find(X, UF0, R, UF) :-
    rb_lookup(X, V, UF0),
    uf_find(V, X, UF0, R, UF).

uf_find(root(_), X, UF, X, UF).
uf_find(parent(P), X, UF0, R, UF) :-
    uf_find(P, UF0, R, UF1),
    (   P == R
    ->  UF = UF1
    ;   rb_update(UF1, X, parent(R), UF)
    ).

uf_union(A, B, UF0, UF) :-
    rb_lookup(A, root(RA), UF0),
    rb_lookup(B, root(RB), UF0),
    (   RA < RB
    ->  rb_update(UF0, A, parent(B), UF)
    ;   RA > RB
    ->  rb_update(UF0, B, parent(A), UF)
    ;   rb_update(UF0, B, parent(A), UF1),
        R1 is RA+1,
        rb_update(UF1, A, root(R1), UF)
    ).

		 /*******************************
		 *              BFS		*
		 *******************************/

%   bfs_levels(+Edges, +Start, -Sum)
%
%   Sum of the BFS levels of all vertices.  The queue is a difference
%   list.

bfs_levels(Edges, Start, Sum) :-
    adjacency(Edges, Adj),
    rb_insert(t, Start, 0, Seen),
    bfs([Start-0|Q], Q, Adj, Seen, 0, Sum).

bfs(Q0, Q, Adj, Seen0, S0, S) :-
    (   Q0 == Q
    ->  S = S0
    ;   Q0 = [V-L|Q1],
        rb_lookup(V, Ns, Adj),
        L1 is L+1,
        bfs_push(Ns, L1, Seen0, Seen, Q, Q2),
        S1 is S0+L,
        bfs(Q1, Q2, Adj, Seen, S1, S)
    ).

bfs_push([], _, Seen, Seen, Q, Q).
bfs_push([_-N|Ns], L, Seen0, Seen, Q0, Q) :-
    (   rb_lookup(N, _, Seen0)
    ->  Seen1 = Seen0,
        Q1 = Q0
    ;   rb_insert(Seen0, N, L, Seen1),
        Q0 = [N-L|Q1]
    ),
    bfs_push(Ns, L, Seen1, Seen, Q1, Q).

		 /*******************************
		 *          TOP SORT		*
		 *******************************/

%   dag(+N, +M, +Seed, -Edges)
%
%   A random DAG of N vertices with M edges From-To where From < To.

dag(N, M, Seed, Edges) :-
    dag_edges(M, N, Seed, Edges0),
    sort(Edges0, Edges).

dag_edges(0, _, _, []) :- !.
dag_edges(K, N, S0, [E|Es]) :-
    random(N, S0, S1, A),
    random(N, S1, S2, B),
    (   A < B
    ->  E = A-B
    ;   A > B
    ->  E = B-A
    ;   B1 is (B+1) mod N,
        dag_order(A, B1, E)
    ),
    K1 is K-1,
    dag_edges(K1, N, S2, Es).

dag_order(A, B, E) :-
    (   A < B
    ->  E = A-B
    ;   E = B-A
    ).

%   top_sort(+Edges, +N, -Order, -Count)
%
%   Kahn's algorithm using in-degree counts in a red-black tree and an
%   ordered set as the agenda: smallest vertex first.

top_sort(Edges, N, Order, Count) :-
    succ_table(Edges, Succ),
    indegrees(Edges, N, InDeg),
    zero_indegree(0, N, InDeg, Zero),
    kahn(Zero, Succ, InDeg, Order, 0, Count).

succ_table(Edges, Succ) :-
    pairs_group(Edges, Groups),
    rb_from_pairs(Groups, t, Succ).

pairs_group([], []).
pairs_group([K-V|T], [K-[V|Vs]|Gs]) :-
    same_key(T, K, Vs, T1),
    pairs_group(T1, Gs).

same_key([K1-V|T], K, [V|Vs], Rest) :-
    K1 == K,
    !,
    same_key(T, K, Vs, Rest).
same_key(Rest, _, [], Rest).

rb_from_pairs([], T, T).
rb_from_pairs([K-V|Ps], T0, T) :-
    rb_insert(T0, K, V, T1),
    rb_from_pairs(Ps, T1, T).

indegrees(Edges, N, InDeg) :-
    uf_zeros(0, N, t, InDeg0),
    count_in(Edges, InDeg0, InDeg).

uf_zeros(I, N, T0, T) :-
    (   I >= N
    ->  T = T0
    ;   rb_insert(T0, I, 0, T1),
        I1 is I+1,
        uf_zeros(I1, N, T1, T)
    ).

count_in([], T, T).
count_in([_-B|Es], T0, T) :-
    rb_lookup(B, D0, T0),
    D is D0+1,
    rb_update(T0, B, D, T1),
    count_in(Es, T1, T).

zero_indegree(I, N, InDeg, Zero) :-
    (   I >= N
    ->  Zero = []
    ;   I1 is I+1,
        (   rb_lookup(I, 0, InDeg)
        ->  Zero = [I|Zero1]
        ;   Zero = Zero1
        ),
        zero_indegree(I1, N, InDeg, Zero1)
    ).

kahn([], _, _, [], C, C).
kahn([V|Agenda0], Succ, InDeg0, [V|Order], C0, C) :-
    (   rb_lookup(V, Ss, Succ)
    ->  true
    ;   Ss = []
    ),
    decrement(Ss, InDeg0, InDeg, [], Ready0),
    sort(Ready0, Ready),
    ord_union(Agenda0, Ready, Agenda),
    C1 is C0+1,
    kahn(Agenda, Succ, InDeg, Order, C1, C).

decrement([], T, T, R, R).
decrement([S|Ss], T0, T, R0, R) :-
    rb_lookup(S, D0, T0),
    D is D0-1,
    rb_update(T0, S, D, T1),
    (   D =:= 0
    ->  R1 = [S|R0]
    ;   R1 = R0
    ),
    decrement(Ss, T1, T, R1, R).

order_sum([], _, S, S).
order_sum([V|Vs], I, S0, S) :-
    S1 is (S0*31 + V*I) mod 1000000007,
    I1 is I+1,
    order_sum(Vs, I1, S1, S).

		 /*******************************
		 *           ORDSETS		*
		 *******************************/

ordset_test(Seed, Sum) :-
    random_sets(60, Seed, Sets),
    combine_sets(Sets, [], 0, Sum).

random_sets(0, _, []) :- !.
random_sets(N, S0, [Set|Sets]) :-
    random(150, S0, S1, Len0),
    Len is Len0+20,
    random_list(Len, S1, S2, L),
    sort(L, Set),
    N1 is N-1,
    random_sets(N1, S2, Sets).

random_list(0, S, S, []) :- !.
random_list(N, S0, S, [X|Xs]) :-
    random(1000, S0, S1, X),
    N1 is N-1,
    random_list(N1, S1, S, Xs).

combine_sets([], _, S, S).
combine_sets([Set|Sets], Acc0, S0, S) :-
    ord_union(Acc0, Set, U),
    ord_intersection(Acc0, Set, I),
    ord_subtract(U, I, Acc),
    length_(U, 0, LU),
    length_(I, 0, LI),
    length_(Acc, 0, LA),
    S1 is (S0*31 + LU*7 + LI*3 + LA) mod 1000000007,
    combine_sets(Sets, Acc, S1, S).

%   Ordered set operations in the style of library(ordsets): the
%   first argument is indexed and the comparison is dispatched on the
%   result of compare/3.

ord_union([], B, B).
ord_union([H1|T1], L2, U) :-
    union2(L2, H1, T1, U).

union2([], H1, T1, [H1|T1]).
union2([H2|T2], H1, T1, U) :-
    compare(Order, H1, H2),
    union3(Order, H1, T1, H2, T2, U).

union3(<, H1, T1, H2, T2, [H1|U]) :-
    union2(T1, H2, T2, U).
union3(=, H, T1, _, T2, [H|U]) :-
    ord_union(T1, T2, U).
union3(>, H1, T1, H2, T2, [H2|U]) :-
    union2(T2, H1, T1, U).

ord_intersection([], _, []).
ord_intersection([H1|T1], L2, I) :-
    isect2(L2, H1, T1, I).

isect2([], _, _, []).
isect2([H2|T2], H1, T1, I) :-
    compare(Order, H1, H2),
    isect3(Order, H1, T1, H2, T2, I).

isect3(<, _, T1, H2, T2, I) :-
    isect2(T1, H2, T2, I).
isect3(=, H, T1, _, T2, [H|I]) :-
    ord_intersection(T1, T2, I).
isect3(>, H1, T1, _, T2, I) :-
    isect2(T2, H1, T1, I).

ord_subtract([], _, []).
ord_subtract([H1|T1], L2, D) :-
    diff21(L2, H1, T1, D).

diff21([], H1, T1, [H1|T1]).
diff21([H2|T2], H1, T1, D) :-
    compare(Order, H1, H2),
    diff3(Order, H1, T1, H2, T2, D).

diff12([], _, _, []).
diff12([H1|T1], H2, T2, D) :-
    compare(Order, H1, H2),
    diff3(Order, H1, T1, H2, T2, D).

diff3(<, H1, T1, H2, T2, [H1|D]) :-
    diff12(T1, H2, T2, D).
diff3(=, _, T1, _, T2, D) :-
    ord_subtract(T1, T2, D).
diff3(>, H1, T1, _, T2, D) :-
    diff21(T2, H1, T1, D).

		 /*******************************
		 *        RED-BLACK TREES	*
		 *******************************/

%   Okasaki style red-black trees: t (empty) or
%   n(Colour, Left, Key, Value, Right).

rb_lookup(K, V, n(_, L, K0, V0, R)) :-
    compare(Order, K, K0),
    rb_lookup(Order, K, V, V0, L, R).

rb_lookup(=, _, V, V, _, _).
rb_lookup(<, K, V, _, L, _) :-
    rb_lookup(K, V, L).
rb_lookup(>, K, V, _, _, R) :-
    rb_lookup(K, V, R).

rb_update(n(C, L, K0, V0, R), K, V, T) :-
    compare(Order, K, K0),
    rb_update(Order, C, L, K0, V0, R, K, V, T).

rb_update(=, C, L, K0, _, R, _, V, n(C, L, K0, V, R)).
rb_update(<, C, L0, K0, V0, R, K, V, n(C, L, K0, V0, R)) :-
    rb_update(L0, K, V, L).
rb_update(>, C, L, K0, V0, R0, K, V, n(C, L, K0, V0, R)) :-
    rb_update(R0, K, V, R).

rb_insert(T0, K, V, T) :-
    rb_ins(T0, K, V, T1),
    blacken(T1, T).

blacken(n(_, L, K, V, R), n(b, L, K, V, R)).

rb_ins(t, K, V, n(r, t, K, V, t)).
rb_ins(n(C, L, K0, V0, R), K, V, T) :-
    compare(Order, K, K0),
    rb_ins(Order, C, L, K0, V0, R, K, V, T).

rb_ins(=, C, L, K0, _, R, _, V, n(C, L, K0, V, R)).
rb_ins(<, C, L0, K0, V0, R, K, V, T) :-
    rb_ins(L0, K, V, L),
    balance(C, L, K0, V0, R, T).
rb_ins(>, C, L, K0, V0, R0, K, V, T) :-
    rb_ins(R0, K, V, R),
    balance(C, L, K0, V0, R, T).

balance(b, n(r, n(r, A, XK, XV, B), YK, YV, C), ZK, ZV, D,
        n(r, n(b, A, XK, XV, B), YK, YV, n(b, C, ZK, ZV, D))) :- !.
balance(b, n(r, A, XK, XV, n(r, B, YK, YV, C)), ZK, ZV, D,
        n(r, n(b, A, XK, XV, B), YK, YV, n(b, C, ZK, ZV, D))) :- !.
balance(b, A, XK, XV, n(r, n(r, B, YK, YV, C), ZK, ZV, D),
        n(r, n(b, A, XK, XV, B), YK, YV, n(b, C, ZK, ZV, D))) :- !.
balance(b, A, XK, XV, n(r, B, YK, YV, n(r, C, ZK, ZV, D)),
        n(r, n(b, A, XK, XV, B), YK, YV, n(b, C, ZK, ZV, D))) :- !.
balance(C, L, K, V, R, n(C, L, K, V, R)).

rb_values(T, Vs) :-
    rb_values(T, Vs, []).

rb_values(t, Vs, Vs).
rb_values(n(_, L, _, V, R), Vs0, Vs) :-
    rb_values(L, Vs0, [V|Vs1]),
    rb_values(R, Vs1, Vs).

expected(764147631).
