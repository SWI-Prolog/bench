/*  compiler: compile and run programs in a small imperative language.

    Benchmark for the SWI-Prolog benchmark suite.  Copyright (c) 2026,
    SWI-Prolog Solutions b.v.  BSD-2-Clause license.

    A compiler for a small Pascal-like language, written in the style
    of compilers in Prolog: a tokenizer, a recursive-descent parser
    producing an abstract syntax tree, a checking pass with symbol
    tables, code generation for a stack machine with labels, a peephole
    optimiser and an assembler that resolves labels.  The generated
    code is executed by a virtual machine whose memory is a persistent
    balanced tree.  The sources of the programs are embedded as
    program_line/3 facts.  The result is checked using a checksum over
    the generated code and the program output.

    Only ISO builtins are used.
*/

top :-
    findall(P, program_line(P, 1, _), Programs),
    compile_run_all(Programs, 0, Sum),
    expected(Expected),
    (   Sum =:= Expected
    ->  true
    ;   throw(error(checksum(compiler, Sum), _))
    ).

%   top/0 checks the answer of the benchmark.

verify :- top.

compile_run_all([], Sum, Sum).
compile_run_all([P|Ps], Sum0, Sum) :-
    program_codes(P, Codes),
    compile(Codes, Code, Main, Globals),
    code_sum(Code, 0, CS),
    run(Code, Main, Globals, Output),
    output_sum(Output, 0, OS),
    Sum1 is (Sum0*31 + CS*7 + OS) mod 1000000007,
    compile_run_all(Ps, Sum1, Sum).

program_codes(P, Codes) :-
    program_lines(P, 1, Codes).

program_lines(P, N, Codes) :-
    (   program_line(P, N, Line)
    ->  atom_codes(Line, LCs),
        append_(LCs, [10|Tail], Codes),
        N1 is N+1,
        program_lines(P, N1, Tail)
    ;   Codes = []
    ).

append_([], L, L).
append_([H|T], L, [H|R]) :-
    append_(T, L, R).

output_sum([], S, S).
output_sum([X|Xs], S0, S) :-
    S1 is (S0*31 + X) mod 1000000007,
    output_sum(Xs, S1, S).

code_sum([], S, S).
code_sum([I|Is], S0, S) :-
    functor(I, Name, Arity),
    atom_length(Name, L),
    instr_arg(I, A),
    S1 is (S0*17 + L*5 + Arity + A) mod 1000000007,
    code_sum(Is, S1, S).

instr_arg(I, A) :-
    (   compound(I),
        arg(1, I, X),
        integer(X)
    ->  A = X
    ;   A = 0
    ).

compile(Codes, Code, Main, Globals) :-
    tokens(Codes, Tokens),
    parse_program(Tokens, AST),
    check(AST, Checked, Globals),
    gen(Checked, Code0, Main0),
    peephole(Code0, Code1),
    assemble(Code1, Main0, Code, Main).

		 /*******************************
		 *           TOKENIZER		*
		 *******************************/

%   tokens(+Codes, -Tokens)

tokens(Codes, Tokens) :-
    skip_ws(Codes, Codes1),
    (   Codes1 == []
    ->  Tokens = []
    ;   token(Codes1, T, Rest),
        Tokens = [T|Tokens1],
        tokens(Rest, Tokens1)
    ).

skip_ws([C|Cs], Rest) :-
    C =< 32,
    !,
    skip_ws(Cs, Rest).
skip_ws([0'{|Cs], Rest) :-
    !,
    skip_comment(Cs, Cs1),
    skip_ws(Cs1, Rest).
skip_ws(Rest, Rest).

skip_comment([0'}|Rest], Rest) :- !.
skip_comment([_|Cs], Rest) :-
    skip_comment(Cs, Rest).

token([C|Cs], T, Rest) :-
    code_kind(C, Type),
    token(Type, C, Cs, T, Rest).

token(alpha, C, Cs, T, Rest) :-
    ident_chars(Cs, Ids, Rest),
    atom_codes(Name, [C|Ids]),
    (   keyword(Name)
    ->  T = kw(Name)
    ;   T = id(Name)
    ).
token(digit, C, Cs, num(N), Rest) :-
    digit_chars(Cs, Ds, Rest),
    number_codes(N, [C|Ds]).
token(punct, C, Cs, T, Rest) :-
    punct(C, Cs, T, Rest).

ident_chars([C|Cs], [C|Ids], Rest) :-
    code_kind(C, Type),
    ident_type(Type),
    !,
    ident_chars(Cs, Ids, Rest).
ident_chars(Rest, [], Rest).

ident_type(alpha).
ident_type(digit).

digit_chars([C|Cs], [C|Ds], Rest) :-
    code_kind(C, digit),
    !,
    digit_chars(Cs, Ds, Rest).
digit_chars(Rest, [], Rest).

punct(0':, [0'=|Rest], p(':='), Rest) :- !.
punct(0'<, [0'=|Rest], p('<='), Rest) :- !.
punct(0'>, [0'=|Rest], p('>='), Rest) :- !.
punct(0'<, [0'>|Rest], p('<>'), Rest) :- !.
punct(0'., [0'.|Rest], p('..'), Rest) :- !.
punct(C, Rest, p(A), Rest) :-
    atom_codes(A, [C]).

code_kind(C, Kind) :-
    (   ascii_kind(C, Kind0)
    ->  Kind = Kind0
    ;   Kind = punct
    ).

%   ascii_kind(?Code, ?Kind): character table for the tokenizer.

ascii_kind(33, punct).
ascii_kind(34, punct).
ascii_kind(35, punct).
ascii_kind(36, punct).
ascii_kind(37, punct).
ascii_kind(38, punct).
ascii_kind(39, punct).
ascii_kind(40, punct).
ascii_kind(41, punct).
ascii_kind(42, punct).
ascii_kind(43, punct).
ascii_kind(44, punct).
ascii_kind(45, punct).
ascii_kind(46, punct).
ascii_kind(47, punct).
ascii_kind(48, digit).
ascii_kind(49, digit).
ascii_kind(50, digit).
ascii_kind(51, digit).
ascii_kind(52, digit).
ascii_kind(53, digit).
ascii_kind(54, digit).
ascii_kind(55, digit).
ascii_kind(56, digit).
ascii_kind(57, digit).
ascii_kind(58, punct).
ascii_kind(59, punct).
ascii_kind(60, punct).
ascii_kind(61, punct).
ascii_kind(62, punct).
ascii_kind(63, punct).
ascii_kind(64, punct).
ascii_kind(65, alpha).
ascii_kind(66, alpha).
ascii_kind(67, alpha).
ascii_kind(68, alpha).
ascii_kind(69, alpha).
ascii_kind(70, alpha).
ascii_kind(71, alpha).
ascii_kind(72, alpha).
ascii_kind(73, alpha).
ascii_kind(74, alpha).
ascii_kind(75, alpha).
ascii_kind(76, alpha).
ascii_kind(77, alpha).
ascii_kind(78, alpha).
ascii_kind(79, alpha).
ascii_kind(80, alpha).
ascii_kind(81, alpha).
ascii_kind(82, alpha).
ascii_kind(83, alpha).
ascii_kind(84, alpha).
ascii_kind(85, alpha).
ascii_kind(86, alpha).
ascii_kind(87, alpha).
ascii_kind(88, alpha).
ascii_kind(89, alpha).
ascii_kind(90, alpha).
ascii_kind(91, punct).
ascii_kind(92, punct).
ascii_kind(93, punct).
ascii_kind(94, punct).
ascii_kind(95, alpha).
ascii_kind(96, punct).
ascii_kind(97, alpha).
ascii_kind(98, alpha).
ascii_kind(99, alpha).
ascii_kind(100, alpha).
ascii_kind(101, alpha).
ascii_kind(102, alpha).
ascii_kind(103, alpha).
ascii_kind(104, alpha).
ascii_kind(105, alpha).
ascii_kind(106, alpha).
ascii_kind(107, alpha).
ascii_kind(108, alpha).
ascii_kind(109, alpha).
ascii_kind(110, alpha).
ascii_kind(111, alpha).
ascii_kind(112, alpha).
ascii_kind(113, alpha).
ascii_kind(114, alpha).
ascii_kind(115, alpha).
ascii_kind(116, alpha).
ascii_kind(117, alpha).
ascii_kind(118, alpha).
ascii_kind(119, alpha).
ascii_kind(120, alpha).
ascii_kind(121, alpha).
ascii_kind(122, alpha).
ascii_kind(123, punct).
ascii_kind(124, punct).
ascii_kind(125, punct).
ascii_kind(126, punct).

keyword(program).
keyword(var).
keyword(int).
keyword(array).
keyword(of).
keyword(function).
keyword(procedure).
keyword(begin).
keyword(end).
keyword(if).
keyword(then).
keyword(else).
keyword(while).
keyword(do).
keyword(for).
keyword(to).
keyword(return).
keyword(print).
keyword(and).
keyword(or).
keyword(not).
keyword(div).
keyword(mod).

		 /*******************************
		 *             PARSER		*
		 *******************************/

%   parse_program(+Tokens, -AST)
%
%   AST is program(Name, Vars, Routines, Body)

parse_program(Ts0, program(Name, Vars, Routines, Body)) :-
    expect(kw(program), Ts0, Ts1),
    ident(Name, Ts1, Ts2),
    expect(p(;), Ts2, Ts3),
    var_decls(Vars, Ts3, Ts4),
    routines(Routines, Ts4, Ts5),
    block(Body, Ts5, Ts6),
    expect(p('.'), Ts6, Ts7),
    (   Ts7 == []
    ->  true
    ;   syntax_error(end_of_program, Ts7)
    ).

expect(T, [T|Ts], Ts) :- !.
expect(T, Ts, _) :-
    syntax_error(expected(T), Ts).

syntax_error(What, Ts) :-
    throw(error(syntax_error(What), context(Ts))).

ident(Name, [id(Name)|Ts], Ts) :- !.
ident(_, Ts, _) :-
    syntax_error(identifier, Ts).

var_decls(Vars, [kw(var)|Ts0], Ts) :-
    !,
    var_group(Vars, Vars1, Ts0, Ts1),
    var_decls(Vars1, Ts1, Ts).
var_decls([], Ts, Ts).

var_group(Vars, Tail, Ts0, Ts) :-
    ident_list(Names, Ts0, [p(:)|Ts1]),
    type(Type, Ts1, Ts2),
    expect(p(;), Ts2, Ts),
    typed_vars(Names, Type, Vars, Tail).

typed_vars([], _, T, T).
typed_vars([N|Ns], Type, [var(N, Type)|Vs], T) :-
    typed_vars(Ns, Type, Vs, T).

ident_list([N|Ns], Ts0, Ts) :-
    ident(N, Ts0, Ts1),
    (   Ts1 = [p(',')|Ts2]
    ->  ident_list(Ns, Ts2, Ts)
    ;   Ns = [],
        Ts = Ts1
    ).

type(int, [kw(int)|Ts], Ts) :- !.
type(array(N), [kw(array), p('['), num(N), p(']'), kw(of), kw(int)|Ts], Ts) :- !.
type(_, Ts, _) :-
    syntax_error(type, Ts).

routines([R|Rs], Ts0, Ts) :-
    routine(R, Ts0, Ts1),
    !,
    routines(Rs, Ts1, Ts).
routines([], Ts, Ts).

routine(func(Name, Params, Locals, Body), [kw(function)|Ts0], Ts) :-
    ident(Name, Ts0, Ts1),
    params(Params, Ts1, Ts2),
    expect(p(:), Ts2, Ts3),
    expect(kw(int), Ts3, Ts4),
    expect(p(;), Ts4, Ts5),
    var_decls(Locals, Ts5, Ts6),
    block(Body, Ts6, Ts7),
    expect(p(;), Ts7, Ts).
routine(proc(Name, Params, Locals, Body), [kw(procedure)|Ts0], Ts) :-
    ident(Name, Ts0, Ts1),
    params(Params, Ts1, Ts2),
    expect(p(;), Ts2, Ts3),
    var_decls(Locals, Ts3, Ts4),
    block(Body, Ts4, Ts5),
    expect(p(;), Ts5, Ts).

params(Params, [p('(')|Ts0], Ts) :-
    !,
    (   Ts0 = [p(')')|Ts]
    ->  Params = []
    ;   ident_list(Params, Ts0, Ts1),
        expect(p(:), Ts1, Ts2),
        expect(kw(int), Ts2, Ts3),
        expect(p(')'), Ts3, Ts)
    ).
params([], Ts, Ts).

block(Stmts, [kw(begin)|Ts0], Ts) :-
    !,
    statements(Stmts, Ts0, Ts1),
    expect(kw(end), Ts1, Ts).
block(_, Ts, _) :-
    syntax_error(begin, Ts).

statements([S|Ss], Ts0, Ts) :-
    statement(S, Ts0, Ts1),
    (   Ts1 = [p(;)|Ts2]
    ->  statements(Ss, Ts2, Ts)
    ;   Ss = [],
        Ts = Ts1
    ).

%   statement(-Stmt, +Tokens0, -Tokens)

statement(S, [T|Ts0], Ts) :-
    statement(T, S, Ts0, Ts).

statement(id(Name), S, Ts0, Ts) :-
    !,
    id_statement(Ts0, Name, S, Ts).
statement(kw(if), if(C, Then, Else), Ts0, Ts) :-
    !,
    expr(C, Ts0, Ts1),
    expect(kw(then), Ts1, Ts2),
    statement(Then, Ts2, Ts3),
    (   Ts3 = [kw(else)|Ts4]
    ->  statement(Else, Ts4, Ts)
    ;   Else = skip,
        Ts = Ts3
    ).
statement(kw(while), while(C, Body), Ts0, Ts) :-
    !,
    expr(C, Ts0, Ts1),
    expect(kw(do), Ts1, Ts2),
    statement(Body, Ts2, Ts).
statement(kw(for), for(V, From, To, Body), Ts0, Ts) :-
    !,
    ident(V, Ts0, Ts1),
    expect(p(':='), Ts1, Ts2),
    expr(From, Ts2, Ts3),
    expect(kw(to), Ts3, Ts4),
    expr(To, Ts4, Ts5),
    expect(kw(do), Ts5, Ts6),
    statement(Body, Ts6, Ts).
statement(kw(begin), block(Stmts), Ts0, Ts) :-
    !,
    statements(Stmts, Ts0, Ts1),
    expect(kw(end), Ts1, Ts).
statement(kw(return), return(E), Ts0, Ts) :-
    !,
    expr(E, Ts0, Ts).
statement(kw(print), print(E), Ts0, Ts) :-
    !,
    expr(E, Ts0, Ts).
statement(T, _, Ts, _) :-
    syntax_error(statement, [T|Ts]).

id_statement([p(':=')|Ts0], Name, assign(Name, E), Ts) :-
    !,
    expr(E, Ts0, Ts).
id_statement([p('[')|Ts0], Name, assign_elem(Name, I, E), Ts) :-
    !,
    expr(I, Ts0, Ts1),
    expect(p(']'), Ts1, Ts2),
    expect(p(':='), Ts2, Ts3),
    expr(E, Ts3, Ts).
id_statement([p('(')|Ts0], Name, call(Name, Args), Ts) :-
    !,
    args(Args, Ts0, Ts).
id_statement(Ts, Name, call(Name, []), Ts).

args([], [p(')')|Ts], Ts) :- !.
args([A|As], Ts0, Ts) :-
    expr(A, Ts0, Ts1),
    (   Ts1 = [p(',')|Ts2]
    ->  args(As, Ts2, Ts)
    ;   As = [],
        expect(p(')'), Ts1, Ts)
    ).

%   expr(-Expr, +Tokens0, -Tokens)
%
%   Operator precedence: or < and < not < comparison < additive <
%   multiplicative < unary.

expr(E, Ts0, Ts) :-
    and_expr(L, Ts0, Ts1),
    or_rest(L, E, Ts1, Ts).

or_rest(L, E, [kw(or)|Ts0], Ts) :-
    !,
    and_expr(R, Ts0, Ts1),
    or_rest(or(L, R), E, Ts1, Ts).
or_rest(E, E, Ts, Ts).

and_expr(E, Ts0, Ts) :-
    not_expr(L, Ts0, Ts1),
    and_rest(L, E, Ts1, Ts).

and_rest(L, E, [kw(and)|Ts0], Ts) :-
    !,
    not_expr(R, Ts0, Ts1),
    and_rest(and(L, R), E, Ts1, Ts).
and_rest(E, E, Ts, Ts).

not_expr(not(E), [kw(not)|Ts0], Ts) :-
    !,
    not_expr(E, Ts0, Ts).
not_expr(E, Ts0, Ts) :-
    comparison(E, Ts0, Ts).

comparison(E, Ts0, Ts) :-
    additive(L, Ts0, Ts1),
    (   Ts1 = [p(Op)|Ts2],
        rel_op(Op, Rel)
    ->  additive(R, Ts2, Ts),
        E = rel(Rel, L, R)
    ;   E = L,
        Ts = Ts1
    ).

rel_op(=, eq).
rel_op('<>', ne).
rel_op(<, lt).
rel_op('<=', le).
rel_op(>, gt).
rel_op('>=', ge).

additive(E, Ts0, Ts) :-
    term(L, Ts0, Ts1),
    add_rest(L, E, Ts1, Ts).

add_rest(L, E, [p(+)|Ts0], Ts) :-
    !,
    term(R, Ts0, Ts1),
    add_rest(bin(add, L, R), E, Ts1, Ts).
add_rest(L, E, [p(-)|Ts0], Ts) :-
    !,
    term(R, Ts0, Ts1),
    add_rest(bin(sub, L, R), E, Ts1, Ts).
add_rest(E, E, Ts, Ts).

term(E, Ts0, Ts) :-
    factor(L, Ts0, Ts1),
    mul_rest(L, E, Ts1, Ts).

mul_rest(L, E, [T|Ts0], Ts) :-
    mul_op(T, Op),
    !,
    factor(R, Ts0, Ts1),
    mul_rest(bin(Op, L, R), E, Ts1, Ts).
mul_rest(E, E, Ts, Ts).

mul_op(p(*), mul).
mul_op(kw(div), div).
mul_op(kw(mod), mod).

factor(E, [T|Ts0], Ts) :-
    factor(T, E, Ts0, Ts).

factor(num(N), num(N), Ts, Ts) :- !.
factor(p(-), neg(E), Ts0, Ts) :-
    !,
    factor(E, Ts0, Ts).
factor(p('('), E, Ts0, Ts) :-
    !,
    expr(E, Ts0, Ts1),
    expect(p(')'), Ts1, Ts).
factor(id(Name), E, Ts0, Ts) :-
    !,
    id_factor(Ts0, Name, E, Ts).
factor(T, _, Ts, _) :-
    syntax_error(expression, [T|Ts]).

id_factor([p('[')|Ts0], Name, elem(Name, I), Ts) :-
    !,
    expr(I, Ts0, Ts1),
    expect(p(']'), Ts1, Ts).
id_factor([p('(')|Ts0], Name, fcall(Name, Args), Ts) :-
    !,
    args(Args, Ts0, Ts).
id_factor(Ts, Name, ref(Name), Ts).

		 /*******************************
		 *            CHECKER		*
		 *******************************/

%   check(+AST, -Checked, -GlobalSize)
%
%   Resolve names to addresses.  Globals are global(Addr), locals and
%   parameters local(Offset).  Arrays occupy N consecutive cells.
%   Routines are checked for arity.  Constant expressions are folded.

check(program(_, Vars, Routines, Body),
      program(CRoutines, CBody), Size) :-
    alloc_globals(Vars, 0, Size, t, Env0),
    routine_sigs(Routines, Env0, Env),
    check_routines(Routines, Env, CRoutines),
    check_stmts(Body, Env, none, CBody).

alloc_globals([], A, A, Env, Env).
alloc_globals([var(N, Type)|Vs], A0, A, Env0, Env) :-
    type_size(Type, S),
    kind(Type, global, A0, Info),
    env_put(Env0, N, Info, Env1),
    A1 is A0+S,
    alloc_globals(Vs, A1, A, Env1, Env).

type_size(int, 1).
type_size(array(N), N).

kind(int, Scope, A, var(Scope, A)).
kind(array(N), Scope, A, array(Scope, A, N)).

routine_sigs([], Env, Env).
routine_sigs([R|Rs], Env0, Env) :-
    routine_sig(R, Name, Info),
    env_put(Env0, Name, Info, Env1),
    routine_sigs(Rs, Env1, Env).

routine_sig(func(Name, Ps, _, _), Name, func(Name, N)) :-
    length_(Ps, 0, N).
routine_sig(proc(Name, Ps, _, _), Name, proc(Name, N)) :-
    length_(Ps, 0, N).

length_([], N, N).
length_([_|T], N0, N) :-
    N1 is N0+1,
    length_(T, N1, N).

check_routines([], _, []).
check_routines([R|Rs], Env, [C|Cs]) :-
    check_routine(R, Env, C),
    check_routines(Rs, Env, Cs).

check_routine(func(Name, Ps, Locals, Body), Env0, routine(Name, NP, Size, CBody)) :-
    local_env(Ps, Locals, Env0, Env, NP, Size),
    check_stmts(Body, Env, func, CBody).
check_routine(proc(Name, Ps, Locals, Body), Env0, routine(Name, NP, Size, CBody)) :-
    local_env(Ps, Locals, Env0, Env, NP, Size),
    check_stmts(Body, Env, proc, CBody).

local_env(Ps, Locals, Env0, Env, NP, Size) :-
    params_env(Ps, 0, NP, Env0, Env1),
    locals_env(Locals, NP, Size, Env1, Env).

params_env([], N, N, Env, Env).
params_env([P|Ps], N0, N, Env0, Env) :-
    env_put(Env0, P, var(local, N0), Env1),
    N1 is N0+1,
    params_env(Ps, N1, N, Env1, Env).

locals_env([], N, N, Env, Env).
locals_env([var(Name, Type)|Vs], N0, N, Env0, Env) :-
    type_size(Type, S),
    kind(Type, local, N0, Info),
    env_put(Env0, Name, Info, Env1),
    N1 is N0+S,
    locals_env(Vs, N1, N, Env1, Env).

check_stmts([], _, _, []).
check_stmts([S|Ss], Env, Ctx, [C|Cs]) :-
    check_stmt(S, Env, Ctx, C),
    check_stmts(Ss, Env, Ctx, Cs).

check_stmt(assign(Name, E), Env, _, store(Scope, A, CE)) :-
    lookup(Name, Env, Info),
    (   Info = var(Scope, A)
    ->  true
    ;   semantic_error(not_a_variable(Name))
    ),
    check_expr(E, Env, CE).
check_stmt(assign_elem(Name, I, E), Env, _, store_elem(Scope, A, N, CI, CE)) :-
    lookup(Name, Env, Info),
    (   Info = array(Scope, A, N)
    ->  true
    ;   semantic_error(not_an_array(Name))
    ),
    check_expr(I, Env, CI),
    check_expr(E, Env, CE).
check_stmt(call(Name, Args), Env, _, call(Name, CArgs)) :-
    lookup(Name, Env, Info),
    length_(Args, 0, NA),
    (   Info = proc(_, NA)
    ->  true
    ;   semantic_error(bad_call(Name, NA))
    ),
    check_exprs(Args, Env, CArgs).
check_stmt(if(C, T, E), Env, Ctx, if(CC, CT, CE)) :-
    check_expr(C, Env, CC),
    check_stmt(T, Env, Ctx, CT),
    check_stmt(E, Env, Ctx, CE).
check_stmt(while(C, B), Env, Ctx, while(CC, CB)) :-
    check_expr(C, Env, CC),
    check_stmt(B, Env, Ctx, CB).
check_stmt(for(V, F, T, B), Env, Ctx, for(Scope, A, CF, CT, CB)) :-
    lookup(V, Env, Info),
    (   Info = var(Scope, A)
    ->  true
    ;   semantic_error(not_a_variable(V))
    ),
    check_expr(F, Env, CF),
    check_expr(T, Env, CT),
    check_stmt(B, Env, Ctx, CB).
check_stmt(block(Ss), Env, Ctx, block(Cs)) :-
    check_stmts(Ss, Env, Ctx, Cs).
check_stmt(return(E), Env, Ctx, return(CE)) :-
    (   Ctx == func
    ->  true
    ;   semantic_error(return_outside_function)
    ),
    check_expr(E, Env, CE).
check_stmt(print(E), Env, _, print(CE)) :-
    check_expr(E, Env, CE).
check_stmt(skip, _, _, skip).

check_exprs([], _, []).
check_exprs([E|Es], Env, [C|Cs]) :-
    check_expr(E, Env, C),
    check_exprs(Es, Env, Cs).

%   check_expr(+Expr, +Env, -Checked)

check_expr(num(N), _, num(N)).
check_expr(ref(Name), Env, load(Scope, A)) :-
    lookup(Name, Env, Info),
    (   Info = var(Scope, A)
    ->  true
    ;   semantic_error(not_a_variable(Name))
    ).
check_expr(elem(Name, I), Env, load_elem(Scope, A, N, CI)) :-
    lookup(Name, Env, Info),
    (   Info = array(Scope, A, N)
    ->  true
    ;   semantic_error(not_an_array(Name))
    ),
    check_expr(I, Env, CI).
check_expr(fcall(Name, Args), Env, fcall(Name, CArgs)) :-
    lookup(Name, Env, Info),
    length_(Args, 0, NA),
    (   Info = func(_, NA)
    ->  true
    ;   semantic_error(bad_call(Name, NA))
    ),
    check_exprs(Args, Env, CArgs).
check_expr(neg(E), Env, C) :-
    check_expr(E, Env, CE),
    fold_neg(CE, C).
check_expr(bin(Op, L, R), Env, C) :-
    check_expr(L, Env, CL),
    check_expr(R, Env, CR),
    fold_bin(Op, CL, CR, C).
check_expr(rel(Op, L, R), Env, rel(Op, CL, CR)) :-
    check_expr(L, Env, CL),
    check_expr(R, Env, CR).
check_expr(and(L, R), Env, and(CL, CR)) :-
    check_expr(L, Env, CL),
    check_expr(R, Env, CR).
check_expr(or(L, R), Env, or(CL, CR)) :-
    check_expr(L, Env, CL),
    check_expr(R, Env, CR).
check_expr(not(E), Env, not(CE)) :-
    check_expr(E, Env, CE).

fold_neg(num(N), num(M)) :-
    !,
    M is -N.
fold_neg(E, neg(E)).

fold_bin(Op, num(A), num(B), num(C)) :-
    eval_op(Op, A, B, C),
    !.
fold_bin(add, E, num(0), E) :- !.
fold_bin(add, num(0), E, E) :- !.
fold_bin(sub, E, num(0), E) :- !.
fold_bin(mul, E, num(1), E) :- !.
fold_bin(mul, num(1), E, E) :- !.
fold_bin(Op, L, R, bin(Op, L, R)).

eval_op(add, A, B, C) :- C is A+B.
eval_op(sub, A, B, C) :- C is A-B.
eval_op(mul, A, B, C) :- C is A*B.
eval_op(div, A, B, C) :- B =\= 0, C is A // B.
eval_op(mod, A, B, C) :- B =\= 0, C is A mod B.

lookup(Name, Env, Info) :-
    (   avl_get(Env, Name, Info0)
    ->  Info = Info0
    ;   semantic_error(undefined(Name))
    ).

env_put(Env0, Name, Info, Env) :-
    avl_put(Env0, Name, Info, Env).

semantic_error(What) :-
    throw(error(semantic_error(What), _)).

		 /*******************************
		 *           CODE GEN		*
		 *******************************/

%   gen(+Checked, -Code, -MainLabel)
%
%   Generate stack machine code with symbolic labels lbl(N) and routine
%   labels r(Name).

gen(program(Routines, Body), Code, main) :-
    gen_routines(Routines, Code, Code1, 0, L1),
    Code1 = [label(r(main))|Code2],
    gen_stmts(Body, Code2, [halt], L1, _).

gen_routines([], C, C, L, L).
gen_routines([routine(Name, NP, Size, Body)|Rs], C0, C, L0, L) :-
    C0 = [label(r(Name)), enter(NP, Size)|C1],
    gen_stmts(Body, C1, [push(0), ret|C2], L0, L1),
    gen_routines(Rs, C2, C, L1, L).

gen_stmts([], C, C, L, L).
gen_stmts([S|Ss], C0, C, L0, L) :-
    gen_stmt(S, C0, C1, L0, L1),
    gen_stmts(Ss, C1, C, L1, L).

%   gen_stmt(+Stmt, -Code, ?Tail, +Label0, -Label)

gen_stmt(store(Scope, A, E), C0, C, L0, L) :-
    gen_expr(E, C0, [St|C], L0, L),
    store_instr(Scope, A, St).
gen_stmt(store_elem(Scope, A, N, I, E), C0, C, L0, L) :-
    gen_expr(I, C0, C1, L0, L1),
    gen_expr(E, C1, [St|C], L1, L),
    store_elem_instr(Scope, A, N, St).
gen_stmt(call(Name, Args), C0, C, L0, L) :-
    length_(Args, 0, NA),
    gen_exprs(Args, C0, [call(r(Name), NA), pop|C], L0, L).
gen_stmt(if(Cond, Then, Else), C0, C, L0, L) :-
    Else1 = L0,
    End = L1,
    L1 is L0+1,
    L2 is L0+2,
    gen_cond(Cond, false, lbl(Else1), C0, C1, L2, L3),
    gen_stmt(Then, C1, [jump(lbl(End)), label(lbl(Else1))|C2], L3, L4),
    gen_stmt(Else, C2, [label(lbl(End))|C], L4, L).
gen_stmt(while(Cond, Body), C0, C, L0, L) :-
    Top = L0,
    End is L0+1,
    L1 is L0+2,
    C0 = [label(lbl(Top))|C1],
    gen_cond(Cond, false, lbl(End), C1, C2, L1, L2),
    gen_stmt(Body, C2, [jump(lbl(Top)), label(lbl(End))|C], L2, L).
gen_stmt(for(Scope, A, From, To, Body), C0, C, L0, L) :-
    Top = L0,
    End is L0+1,
    L1 is L0+2,
    load_instr(Scope, A, Ld),
    store_instr(Scope, A, St),
    gen_expr(From, C0, [St, label(lbl(Top)), Ld|C1], L1, L2),
    gen_expr(To, C1, [jcmp(gt, lbl(End))|C2], L2, L3),
    gen_stmt(Body, C2, [Ld, push(1), add, St, jump(lbl(Top)), label(lbl(End))|C], L3, L).
gen_stmt(block(Ss), C0, C, L0, L) :-
    gen_stmts(Ss, C0, C, L0, L).
gen_stmt(return(E), C0, C, L0, L) :-
    gen_expr(E, C0, [ret|C], L0, L).
gen_stmt(print(E), C0, C, L0, L) :-
    gen_expr(E, C0, [print|C], L0, L).
gen_stmt(skip, C, C, L, L).

store_instr(global, A, gstore(A)).
store_instr(local, A, lstore(A)).

load_instr(global, A, gload(A)).
load_instr(local, A, lload(A)).

store_elem_instr(global, A, N, gstore_x(A, N)).
store_elem_instr(local, A, N, lstore_x(A, N)).

load_elem_instr(global, A, N, gload_x(A, N)).
load_elem_instr(local, A, N, lload_x(A, N)).

gen_exprs([], C, C, L, L).
gen_exprs([E|Es], C0, C, L0, L) :-
    gen_expr(E, C0, C1, L0, L1),
    gen_exprs(Es, C1, C, L1, L).

%   gen_expr(+Expr, -Code, ?Tail, +L0, -L)

gen_expr(num(N), [push(N)|C], C, L, L).
gen_expr(load(Scope, A), [I|C], C, L, L) :-
    load_instr(Scope, A, I).
gen_expr(load_elem(Scope, A, N, I), C0, C, L0, L) :-
    gen_expr(I, C0, [Ld|C], L0, L),
    load_elem_instr(Scope, A, N, Ld).
gen_expr(fcall(Name, Args), C0, C, L0, L) :-
    length_(Args, 0, NA),
    gen_exprs(Args, C0, [call(r(Name), NA)|C], L0, L).
gen_expr(neg(E), C0, C, L0, L) :-
    gen_expr(E, C0, [neg|C], L0, L).
gen_expr(bin(Op, A, B), C0, C, L0, L) :-
    gen_expr(A, C0, C1, L0, L1),
    gen_expr(B, C1, [Op|C], L1, L).
gen_expr(rel(Op, A, B), C0, C, L0, L) :-
    gen_expr(A, C0, C1, L0, L1),
    gen_expr(B, C1, [cmp(Op)|C], L1, L).
gen_expr(and(A, B), C0, C, L0, L) :-
    gen_bool(and(A, B), C0, C, L0, L).
gen_expr(or(A, B), C0, C, L0, L) :-
    gen_bool(or(A, B), C0, C, L0, L).
gen_expr(not(A), C0, C, L0, L) :-
    gen_bool(not(A), C0, C, L0, L).

gen_bool(E, C0, C, L0, L) :-
    False = L0,
    End is L0+1,
    L1 is L0+2,
    gen_cond(E, false, lbl(False), C0,
             [push(1), jump(lbl(End)), label(lbl(False)), push(0), label(lbl(End))|C],
             L1, L).

%   gen_cond(+Cond, +JumpIf, +Label, -Code, ?Tail, +L0, -L)
%
%   Generate code that jumps to Label if Cond evaluates to JumpIf and
%   falls through otherwise.

gen_cond(rel(Op, A, B), JumpIf, Lbl, C0, C, L0, L) :-
    !,
    gen_expr(A, C0, C1, L0, L1),
    gen_expr(B, C1, [jcmp(Op1, Lbl)|C], L1, L),
    jump_op(JumpIf, Op, Op1).
gen_cond(and(A, B), false, Lbl, C0, C, L0, L) :-
    !,
    gen_cond(A, false, Lbl, C0, C1, L0, L1),
    gen_cond(B, false, Lbl, C1, C, L1, L).
gen_cond(and(A, B), true, Lbl, C0, C, L0, L) :-
    !,
    Skip = L0,
    L1 is L0+1,
    gen_cond(A, false, lbl(Skip), C0, C1, L1, L2),
    gen_cond(B, true, Lbl, C1, [label(lbl(Skip))|C], L2, L).
gen_cond(or(A, B), true, Lbl, C0, C, L0, L) :-
    !,
    gen_cond(A, true, Lbl, C0, C1, L0, L1),
    gen_cond(B, true, Lbl, C1, C, L1, L).
gen_cond(or(A, B), false, Lbl, C0, C, L0, L) :-
    !,
    Skip = L0,
    L1 is L0+1,
    gen_cond(A, true, lbl(Skip), C0, C1, L1, L2),
    gen_cond(B, false, Lbl, C1, [label(lbl(Skip))|C], L2, L).
gen_cond(not(A), JumpIf, Lbl, C0, C, L0, L) :-
    !,
    negate(JumpIf, Neg),
    gen_cond(A, Neg, Lbl, C0, C, L0, L).
gen_cond(E, JumpIf, Lbl, C0, C, L0, L) :-
    gen_expr(E, C0, [push(0), jcmp(Op, Lbl)|C], L0, L),
    jump_op(JumpIf, ne, Op).

jump_op(true, Op, Op).
jump_op(false, Op, Neg) :-
    negate_rel(Op, Neg).

negate(true, false).
negate(false, true).

negate_rel(eq, ne).
negate_rel(ne, eq).
negate_rel(lt, ge).
negate_rel(ge, lt).
negate_rel(gt, le).
negate_rel(le, gt).

		 /*******************************
		 *           PEEPHOLE		*
		 *******************************/

%   peephole(+Code0, -Code)
%
%   Repeatedly apply local rewrite rules until nothing changes.

peephole(Code0, Code) :-
    peep_pass(Code0, Code1, false, Changed),
    (   Changed == true
    ->  peephole(Code1, Code)
    ;   Code = Code1
    ).

peep_pass([], [], Ch, Ch).
peep_pass([I|Is], Out, Ch0, Ch) :-
    (   peep(I, Is, Repl, Rest)
    ->  append_(Repl, Out1, Out),
        peep_pass(Rest, Out1, true, Ch)
    ;   Out = [I|Out1],
        peep_pass(Is, Out1, Ch0, Ch)
    ).

%   peep(+Instr, +Rest, -Replacement, -Continue)

peep(push(A), [push(B), Op|Is], [push(C)], Is) :-
    arith(Op),
    eval_op(Op, A, B, C).
peep(push(0), [add|Is], [], Is).
peep(push(1), [mul|Is], [], Is).
peep(gstore(A), [gload(A)|Is], [dup, gstore(A)], Is).
peep(lstore(A), [lload(A)|Is], [dup, lstore(A)], Is).
peep(jump(L), [label(L)|Is], [label(L)], Is).
peep(jump(L), [I|Is], [jump(L)], Is) :-
    \+ I = label(_).
peep(ret, [I|Is], [ret], Is) :-
    \+ I = label(_).
peep(neg, [neg|Is], [], Is).
peep(push(N), [neg|Is], [push(M)], Is) :-
    M is -N.
peep(gload(A), [push(N), add, gstore(A)|Is], [ginc(A, N)], Is).
peep(lload(A), [push(N), add, lstore(A)|Is], [linc(A, N)], Is).

arith(add).
arith(sub).
arith(mul).
arith(div).
arith(mod).

		 /*******************************
		 *           ASSEMBLER		*
		 *******************************/

%   assemble(+Code0, +Main, -Code, -Start)
%
%   Remove labels and replace label references by addresses.

assemble(Code0, Main, Code, Start) :-
    label_addrs(Code0, 0, t, Labels),
    resolve(Code0, Labels, Code),
    avl_get(Labels, r(Main), Start).

label_addrs([], _, L, L).
label_addrs([I|Is], A0, L0, L) :-
    (   I = label(Lbl)
    ->  avl_put(L0, Lbl, A0, L1),
        A1 = A0
    ;   L1 = L0,
        A1 is A0+1
    ),
    label_addrs(Is, A1, L1, L).

resolve([], _, []).
resolve([label(_)|Is], Ls, Code) :-
    !,
    resolve(Is, Ls, Code).
resolve([I0|Is], Ls, [I|Code]) :-
    resolve_instr(I0, Ls, I),
    resolve(Is, Ls, Code).

resolve_instr(jump(L), Ls, jump(A)) :-
    !,
    avl_get(Ls, L, A).
resolve_instr(jcmp(Op, L), Ls, jcmp(A, Op)) :-
    !,
    avl_get(Ls, L, A).
resolve_instr(call(L, N), Ls, call(A, N)) :-
    !,
    avl_get(Ls, L, A).
resolve_instr(I, _, I).

		 /*******************************
		 *        VIRTUAL MACHINE	*
		 *******************************/

%   run(+Code, +Start, +GlobalSize, -Output)
%
%   The code is stored in a balanced tree indexed by address.  The
%   machine state is s(PC, Stack, Frame, Frames, Globals); Frame is a
%   tree holding the locals of the current routine; Frames is the stack
%   of frame(ReturnPC, Frame, Stack) for the callers.

run(Code, Start, GSize, Output) :-
    list_tree(Code, Tree),
    zero_tree(GSize, Globals),
    exec(Tree, Start, [], t, [], Globals, Output, []).

exec(Tree, PC, Stack, Frame, Frames, Gs, Out0, Out) :-
    tree_get(Tree, PC, Instr),
    PC1 is PC+1,
    step(Instr, Tree, PC1, Stack, Frame, Frames, Gs, Out0, Out).

%   step(+Instr, +Tree, +PC, +Stack, +Frame, +Frames, +Globals, -Out0, ?Out)

step(push(N), T, PC, S, F, Fs, G, O0, O) :-
    exec(T, PC, [N|S], F, Fs, G, O0, O).
step(pop, T, PC, [_|S], F, Fs, G, O0, O) :-
    exec(T, PC, S, F, Fs, G, O0, O).
step(dup, T, PC, [X|S], F, Fs, G, O0, O) :-
    exec(T, PC, [X,X|S], F, Fs, G, O0, O).
step(gload(A), T, PC, S, F, Fs, G, O0, O) :-
    tree_get(G, A, V),
    exec(T, PC, [V|S], F, Fs, G, O0, O).
step(gstore(A), T, PC, [V|S], F, Fs, G0, O0, O) :-
    tree_set(G0, A, V, G),
    exec(T, PC, S, F, Fs, G, O0, O).
step(ginc(A, N), T, PC, S, F, Fs, G0, O0, O) :-
    tree_get(G0, A, V0),
    V is V0+N,
    tree_set(G0, A, V, G),
    exec(T, PC, S, F, Fs, G, O0, O).
step(lload(A), T, PC, S, F, Fs, G, O0, O) :-
    avl_get(F, A, V),
    exec(T, PC, [V|S], F, Fs, G, O0, O).
step(lstore(A), T, PC, [V|S], F0, Fs, G, O0, O) :-
    avl_put(F0, A, V, F),
    exec(T, PC, S, F, Fs, G, O0, O).
step(linc(A, N), T, PC, S, F0, Fs, G, O0, O) :-
    avl_get(F0, A, V0),
    V is V0+N,
    avl_put(F0, A, V, F),
    exec(T, PC, S, F, Fs, G, O0, O).
step(gload_x(A, N), T, PC, [I|S], F, Fs, G, O0, O) :-
    index(I, N, A, Addr),
    tree_get(G, Addr, V),
    exec(T, PC, [V|S], F, Fs, G, O0, O).
step(gstore_x(A, N), T, PC, [V,I|S], F, Fs, G0, O0, O) :-
    index(I, N, A, Addr),
    tree_set(G0, Addr, V, G),
    exec(T, PC, S, F, Fs, G, O0, O).
step(lload_x(A, N), T, PC, [I|S], F, Fs, G, O0, O) :-
    index(I, N, A, Addr),
    local_get(F, Addr, V),
    exec(T, PC, [V|S], F, Fs, G, O0, O).
step(lstore_x(A, N), T, PC, [V,I|S], F0, Fs, G, O0, O) :-
    index(I, N, A, Addr),
    avl_put(F0, Addr, V, F),
    exec(T, PC, S, F, Fs, G, O0, O).
step(add, T, PC, [B,A|S], F, Fs, G, O0, O) :-
    C is A+B,
    exec(T, PC, [C|S], F, Fs, G, O0, O).
step(sub, T, PC, [B,A|S], F, Fs, G, O0, O) :-
    C is A-B,
    exec(T, PC, [C|S], F, Fs, G, O0, O).
step(mul, T, PC, [B,A|S], F, Fs, G, O0, O) :-
    C is A*B,
    exec(T, PC, [C|S], F, Fs, G, O0, O).
step(div, T, PC, [B,A|S], F, Fs, G, O0, O) :-
    C is A // B,
    exec(T, PC, [C|S], F, Fs, G, O0, O).
step(mod, T, PC, [B,A|S], F, Fs, G, O0, O) :-
    C is A mod B,
    exec(T, PC, [C|S], F, Fs, G, O0, O).
step(neg, T, PC, [A|S], F, Fs, G, O0, O) :-
    C is -A,
    exec(T, PC, [C|S], F, Fs, G, O0, O).
step(cmp(Op), T, PC, [B,A|S], F, Fs, G, O0, O) :-
    (   compare_op(Op, A, B)
    ->  C = 1
    ;   C = 0
    ),
    exec(T, PC, [C|S], F, Fs, G, O0, O).
step(jump(A), T, _, S, F, Fs, G, O0, O) :-
    exec(T, A, S, F, Fs, G, O0, O).
step(jcmp(A, Op), T, PC, [Y,X|S], F, Fs, G, O0, O) :-
    (   compare_op(Op, X, Y)
    ->  exec(T, A, S, F, Fs, G, O0, O)
    ;   exec(T, PC, S, F, Fs, G, O0, O)
    ).
step(call(A, NA), T, PC, S0, F, Fs, G, O0, O) :-
    pop_args(NA, S0, t, F1, S),
    exec(T, A, [], F1, [frame(PC, F, S)|Fs], G, O0, O).
step(enter(NP, Size), T, PC, S, F0, Fs, G, O0, O) :-
    zero_locals(NP, Size, F0, F),
    exec(T, PC, S, F, Fs, G, O0, O).
step(ret, T, _, [V|_], _, [frame(PC, F, S)|Fs], G, O0, O) :-
    exec(T, PC, [V|S], F, Fs, G, O0, O).
step(print, T, PC, [V|S], F, Fs, G, [V|O0], O) :-
    exec(T, PC, S, F, Fs, G, O0, O).
step(halt, _, _, _, _, _, _, O, O).

%   pop_args(+N, +Stack0, +Frame0, -Frame, -Stack)
%
%   Pop N arguments from the stack into the locals 0..N-1 of a new
%   frame.  The last argument is on top of the stack.

pop_args(0, S, F, F, S) :- !.
pop_args(N, [A|S0], F0, F, S) :-
    N1 is N-1,
    avl_put(F0, N1, A, F1),
    pop_args(N1, S0, F1, F, S).

zero_locals(I, N, F0, F) :-
    (   I >= N
    ->  F = F0
    ;   avl_put(F0, I, 0, F1),
        I1 is I+1,
        zero_locals(I1, N, F1, F)
    ).

local_get(F, A, V) :-
    (   avl_get(F, A, V0)
    ->  V = V0
    ;   V = 0
    ).

index(I, N, A, Addr) :-
    (   I >= 0,
        I < N
    ->  Addr is A+I
    ;   throw(error(index_error(I, N), _))
    ).

compare_op(eq, A, B) :- A =:= B.
compare_op(ne, A, B) :- A =\= B.
compare_op(lt, A, B) :- A < B.
compare_op(le, A, B) :- A =< B.
compare_op(gt, A, B) :- A > B.
compare_op(ge, A, B) :- A >= B.

		 /*******************************
		 *        INDEXED TREES		*
		 *******************************/

%   Complete binary trees indexed by integer: n(Left, Value, Right)
%   with a size, used for the code (read-only) and the globals
%   (persistent update).

list_tree(List, tree(N, T)) :-
    length_(List, 0, N),
    build_tree(N, List, T, []).

build_tree(0, L, nil, L) :- !.
build_tree(N, L0, n(Left, V, Right), L) :-
    NL is (N-1) // 2,
    NR is N-1-NL,
    build_tree(NL, L0, Left, [V|L1]),
    build_tree(NR, L1, Right, L).

zero_tree(N, Tree) :-
    zeros(N, Zs),
    list_tree(Zs, Tree).

zeros(0, []) :- !.
zeros(N, [0|T]) :-
    N1 is N-1,
    zeros(N1, T).

tree_get(tree(N, T), I, V) :-
    node_get(T, N, I, V).

node_get(n(L, V0, R), N, I, V) :-
    NL is (N-1) // 2,
    (   I < NL
    ->  node_get(L, NL, I, V)
    ;   I =:= NL
    ->  V = V0
    ;   NR is N-1-NL,
        I1 is I-NL-1,
        node_get(R, NR, I1, V)
    ).

tree_set(tree(N, T0), I, V, tree(N, T)) :-
    node_set(T0, N, I, V, T).

node_set(n(L0, V0, R0), N, I, V, T) :-
    NL is (N-1) // 2,
    (   I < NL
    ->  node_set(L0, NL, I, V, L),
        T = n(L, V0, R0)
    ;   I =:= NL
    ->  T = n(L0, V, R0)
    ;   NR is N-1-NL,
        I1 is I-NL-1,
        node_set(R0, NR, I1, V, R),
        T = n(L0, V0, R)
    ).

		 /*******************************
		 *           AVL TREES		*
		 *******************************/

avl_get(t(K, V, _, L, R), Key, Val) :-
    compare(Order, Key, K),
    avl_get(Order, Key, Val, V, L, R).

avl_get(=, _, Val, Val, _, _).
avl_get(<, Key, Val, _, Tree, _) :-
    avl_get(Tree, Key, Val).
avl_get(>, Key, Val, _, _, Tree) :-
    avl_get(Tree, Key, Val).

avl_put(T0, Key, Val, T) :-
    avl_insert(T0, Key, Val, T, _).

avl_insert(t, K, V, t(K,V,=,t,t), yes).
avl_insert(t(K0,V0,B,L,R), K, V, T, Grew) :-
    compare(Order, K, K0),
    avl_insert(Order, K0, V0, B, L, R, K, V, T, Grew).

avl_insert(=, K0, _, B, L, R, _, V, t(K0,V,B,L,R), no).
avl_insert(<, K0, V0, B, L, R, K, V, T, Grew) :-
    avl_insert(L, K, V, L1, LGrew),
    left_grown(LGrew, B, K0, V0, L1, R, T, Grew).
avl_insert(>, K0, V0, B, L, R, K, V, T, Grew) :-
    avl_insert(R, K, V, R1, RGrew),
    right_grown(RGrew, B, K0, V0, L, R1, T, Grew).

left_grown(no, B, K, V, L, R, t(K,V,B,L,R), no).
left_grown(yes, B, K, V, L, R, T, Grew) :-
    left_grown(B, K, V, L, R, T, Grew).

left_grown(<, K, V, L, R, t(K,V,=,L,R), no).
left_grown(=, K, V, L, R, t(K,V,>,L,R), yes).
left_grown(>, K, V, L, R, T, no) :-
    rotate_right(L, K, V, R, T).

right_grown(no, B, K, V, L, R, t(K,V,B,L,R), no).
right_grown(yes, B, K, V, L, R, T, Grew) :-
    right_grown(B, K, V, L, R, T, Grew).

right_grown(>, K, V, L, R, t(K,V,=,L,R), no).
right_grown(=, K, V, L, R, t(K,V,<,L,R), yes).
right_grown(<, K, V, L, R, T, no) :-
    rotate_left(K, V, L, R, T).

rotate_right(t(LK,LV,>,LL,LR), K, V, R,
             t(LK,LV,=,LL,t(K,V,=,LR,R))).
rotate_right(t(LK,LV,<,LL,t(XK,XV,XB,XL,XR)), K, V, R,
             t(XK,XV,=,t(LK,LV,B1,LL,XL),t(K,V,B2,XR,R))) :-
    double_balance(XB, B1, B2).

rotate_left(K, V, L, t(RK,RV,<,RL,RR),
            t(RK,RV,=,t(K,V,=,L,RL),RR)).
rotate_left(K, V, L, t(RK,RV,>,t(XK,XV,XB,XL,XR),RR),
            t(XK,XV,=,t(K,V,B1,L,XL),t(RK,RV,B2,XR,RR))) :-
    double_balance(XB, B1, B2).

double_balance(>, =, <).
double_balance(=, =, =).
double_balance(<, >, =).

expected(533939612).

% Programs

program_line(big, 1, 'program big;').
program_line(big, 2, 'var g0, g1, g2, g3, total : int;').
program_line(big, 3, 'var tab : array[64] of int;').
program_line(big, 4, 'function f1(a, b : int) : int;').
program_line(big, 5, 'var x, y, k : int;').
program_line(big, 6, 'var loc : array[8] of int;').
program_line(big, 7, begin).
program_line(big, 8, '  x := a; y := b;').
program_line(big, 9, '  g1 := (((76 - g3) - (27 * loc[6 mod 8])) + (loc[2 mod 8] - 34));').
program_line(big, 10, '  g1 := -(20);').
program_line(big, 11, '  x := (-((y + loc[1 mod 8])) + ((g3 + 59) * -(g1)));').
program_line(big, 12, '  g1 := g3;').
program_line(big, 13, '  tab[(x + 64) mod 64] := ((45 + g3) + (loc[6 mod 8] + 63));').
program_line(big, 14, '  g1 := ((-(64) - (50 + loc[7 mod 8])) - ((loc[3 mod 8]  div 1 + g1) + (x  div 1 + 63)));').
program_line(big, 15, '  g1 := (-((y * 84)) - g3);').
program_line(big, 16, '  tab[(x + 64) mod 64] := ((36 + 46) - (g3  div 1 + 94));').
program_line(big, 17, '  return x + y').
program_line(big, 18, 'end;').
program_line(big, 19, 'function f2(a, b : int) : int;').
program_line(big, 20, 'var x, y, k : int;').
program_line(big, 21, 'var loc : array[8] of int;').
program_line(big, 22, begin).
program_line(big, 23, '  x := a; y := b;').
program_line(big, 24, '  x := x + f1(((y * g1) + (40 * g3)), 1) mod 7;').
program_line(big, 25, '  for k := 0 to 3 do begin loc[k] := (-(g3)  div 1 + (x - 19)); tab[(x + 64) mod 64] := -((86 + 85)) end;').
program_line(big, 26, '  for k := 0 to 3 do begin loc[k] := -(g1); g1 := (((95 + g1) * (loc[7 mod 8] - 61)) + ((6 + 18)  div 1 + (67 + 18))) end;').
program_line(big, 27, '  x := x + f1(((x  div 1 + loc[9 mod 8]) - (y * g3)), 1) mod 7;').
program_line(big, 28, '  return x + y').
program_line(big, 29, 'end;').
program_line(big, 30, 'function f3(a, b : int) : int;').
program_line(big, 31, 'var x, y, k : int;').
program_line(big, 32, 'var loc : array[8] of int;').
program_line(big, 33, begin).
program_line(big, 34, '  x := a; y := b;').
program_line(big, 35, '  g1 := (((g3 + x)  div 1 + g3)  div 1 + -((loc[7 mod 8] + 41)));').
program_line(big, 36, '  y := y - (-((84 + 51))) mod 5;').
program_line(big, 37, '  if (-(g3) - (g1 + g3)) < ((21 * x) * -(loc[1 mod 8])) then x := x + f2(-((x  div 1 + 3)), 1) mod 7 else x := x + f2(((93 + y) * (92 + 20)), 1) mod 7;').
program_line(big, 38, '  x := x + f2(98, 1) mod 7;').
program_line(big, 39, '  if ((x + x) * (y  div 1 + y)) >= ((22  div 1 + 41) + (g3  div 1 + 36)) and not (-(g3) = 0) then x := x + f2(((g3  div 1 + g3)  div 1 + (78  div 1 + 3)), 1) mod 7 else x := (-(-(39)) * -((loc[3 mod 8] - x)));').
program_line(big, 40, '  x := x + f2(y, 1) mod 7;').
program_line(big, 41, '  return x + y').
program_line(big, 42, 'end;').
program_line(big, 43, 'function f4(a, b : int) : int;').
program_line(big, 44, 'var x, y, k : int;').
program_line(big, 45, 'var loc : array[8] of int;').
program_line(big, 46, begin).
program_line(big, 47, '  x := a; y := b;').
program_line(big, 48, '  x := x + f2(27, 1) mod 7;').
program_line(big, 49, '  x := x + f2(((39 + g1) - x), 1) mod 7;').
program_line(big, 50, '  g1 := (((80  div 1 + g1) - 68) * -((y + x)));').
program_line(big, 51, '  for k := 0 to 3 do begin loc[k] := (loc[3 mod 8]  div 1 + (g1 - g1)); x := x + f2(((x + 37) * -(y)), 1) mod 7 end;').
program_line(big, 52, '  y := y - ((-(85) * (loc[5 mod 8]  div 1 + 76))) mod 5;').
program_line(big, 53, '  g1 := -((-(y) + y));').
program_line(big, 54, '  for k := 0 to 3 do begin loc[k] := -(73); g1 := (((49 + g3) + g3) * ((loc[8 mod 8] * g1) + (g3 + loc[6 mod 8]))) end;').
program_line(big, 55, '  x := x + f2((loc[0 mod 8]  div 1 + -(g3)), 1) mod 7;').
program_line(big, 56, '  return x + y').
program_line(big, 57, 'end;').
program_line(big, 58, 'function f5(a, b : int) : int;').
program_line(big, 59, 'var x, y, k : int;').
program_line(big, 60, 'var loc : array[8] of int;').
program_line(big, 61, begin).
program_line(big, 62, '  x := a; y := b;').
program_line(big, 63, '  y := y - (g1) mod 5;').
program_line(big, 64, '  x := -(g3);').
program_line(big, 65, '  for k := 0 to 3 do begin loc[k] := loc[4 mod 8]; for k := 0 to 3 do begin loc[k] := ((loc[8 mod 8] - loc[8 mod 8]) + (29 - loc[1 mod 8])); y := y - (((37 - g3) * (loc[9 mod 8] - loc[8 mod 8]))) mod 5 end end;').
program_line(big, 66, '  y := y - (-((2 * g3))) mod 5;').
program_line(big, 67, '  y := y - ((loc[5 mod 8] * (55  div 1 + g3))) mod 5;').
program_line(big, 68, '  if (-(g1)  div 1 + (g3 + g1)) < (loc[3 mod 8] + (41 + y)) then x := x + f2(-((x  div 1 + 40)), 1) mod 7 else y := (42 + -((g3  div 1 + 30)));').
program_line(big, 69, '  return x + y').
program_line(big, 70, 'end;').
program_line(big, 71, 'function f6(a, b : int) : int;').
program_line(big, 72, 'var x, y, k : int;').
program_line(big, 73, 'var loc : array[8] of int;').
program_line(big, 74, begin).
program_line(big, 75, '  x := a; y := b;').
program_line(big, 76, '  y := y - (g1) mod 5;').
program_line(big, 77, '  for k := 0 to 3 do begin loc[k] := ((x + g1) + g3); x := x + f5(-((loc[3 mod 8]  div 1 + 66)), 1) mod 7 end;').
program_line(big, 78, '  tab[(x + 64) mod 64] := ((loc[0 mod 8] + 92) * y);').
program_line(big, 79, '  for k := 0 to 3 do begin loc[k] := y; x := x + f5(((loc[6 mod 8]  div 1 + 2) - -(g3)), 1) mod 7 end;').
program_line(big, 80, '  if -((g1 * g3)) = x and not ((65 + 80) = 0) then tab[(x + 64) mod 64] := (loc[2 mod 8] + -(93)) else for k := 0 to 3 do begin loc[k] := 13; y := y - (96) mod 5 end;').
program_line(big, 81, '  x := x + f5(-((18 * x)), 1) mod 7;').
program_line(big, 82, '  y := -((-(43)  div 1 + (g1 + g3)));').
program_line(big, 83, '  return x + y').
program_line(big, 84, 'end;').
program_line(big, 85, 'function f7(a, b : int) : int;').
program_line(big, 86, 'var x, y, k : int;').
program_line(big, 87, 'var loc : array[8] of int;').
program_line(big, 88, begin).
program_line(big, 89, '  x := a; y := b;').
program_line(big, 90, '  x := x + f5(loc[2 mod 8], 1) mod 7;').
program_line(big, 91, '  tab[(x + 64) mod 64] := (-(g3) - (g3  div 1 + loc[0 mod 8]));').
program_line(big, 92, '  x := -(-((g3 + loc[4 mod 8])));').
program_line(big, 93, '  if ((57  div 1 + g1)  div 1 + (y  div 1 + 29)) >= (53  div 1 + (y - 11)) then y := y - (((g3 + loc[1 mod 8]) + (y * g3))) mod 5 else g1 := (((g3 * x) * (g1 + 20))  div 1 + (99  div 1 + 84));').
program_line(big, 94, '  y := 87;').
program_line(big, 95, '  x := x + f5(((g3  div 1 + g3) + -(g3)), 1) mod 7;').
program_line(big, 96, '  return x + y').
program_line(big, 97, 'end;').
program_line(big, 98, 'function f8(a, b : int) : int;').
program_line(big, 99, 'var x, y, k : int;').
program_line(big, 100, 'var loc : array[8] of int;').
program_line(big, 101, begin).
program_line(big, 102, '  x := a; y := b;').
program_line(big, 103, '  for k := 0 to 3 do begin loc[k] := (-(g3) + (42  div 1 + y)); if ((loc[8 mod 8] - x) - -(x)) > (40  div 1 + g1) then y := y - ((loc[3 mod 8] - (g1 + 66))) mod 5 else tab[(x + 64) mod 64] := x end;').
program_line(big, 104, '  if 54 > (-(9) - (28 * g3)) then x := x + f5(-((66 * 81)), 1) mod 7 else y := y - (((y  div 1 + y) * y)) mod 5;').
program_line(big, 105, '  for k := 0 to 3 do begin loc[k] := (-(loc[5 mod 8]) - loc[7 mod 8]); tab[(x + 64) mod 64] := (-(g3) * -(g3)) end;').
program_line(big, 106, '  y := y - (((53 + g3) + (loc[9 mod 8]  div 1 + g1))) mod 5;').
program_line(big, 107, '  g1 := -((67 + 59));').
program_line(big, 108, '  return x + y').
program_line(big, 109, 'end;').
program_line(big, 110, 'function f9(a, b : int) : int;').
program_line(big, 111, 'var x, y, k : int;').
program_line(big, 112, 'var loc : array[8] of int;').
program_line(big, 113, begin).
program_line(big, 114, '  x := a; y := b;').
program_line(big, 115, '  y := y - (loc[3 mod 8]) mod 5;').
program_line(big, 116, '  for k := 0 to 3 do begin loc[k] := (-(19)  div 1 + (loc[3 mod 8] * 72)); if ((y  div 1 + 32) * (loc[0 mod 8] + g3)) >= x then y := y - (((g3  div 1 + 41) * -(x))) mod 5 else y := y - ((-(g1) - -(g3))) mod 5 end;').
program_line(big, 117, '  for k := 0 to 3 do begin loc[k] := g1; x := x + f8(((61 + loc[0 mod 8])  div 1 + (g3  div 1 + 68)), 1) mod 7 end;').
program_line(big, 118, '  tab[(x + 64) mod 64] := (-(g3) - (x + 5));').
program_line(big, 119, '  x := (-((x + 36)) - ((loc[2 mod 8] + loc[4 mod 8]) + (47 - loc[1 mod 8])));').
program_line(big, 120, '  return x + y').
program_line(big, 121, 'end;').
program_line(big, 122, 'function f10(a, b : int) : int;').
program_line(big, 123, 'var x, y, k : int;').
program_line(big, 124, 'var loc : array[8] of int;').
program_line(big, 125, begin).
program_line(big, 126, '  x := a; y := b;').
program_line(big, 127, '  x := loc[6 mod 8];').
program_line(big, 128, '  tab[(x + 64) mod 64] := ((loc[6 mod 8]  div 1 + 26) * (loc[5 mod 8] + g3));').
program_line(big, 129, '  tab[(x + 64) mod 64] := -((loc[9 mod 8] * 85));').
program_line(big, 130, '  for k := 0 to 3 do begin loc[k] := -((44 - x)); x := -(((x  div 1 + g3)  div 1 + 1)) end;').
program_line(big, 131, '  x := x + f8(((x - loc[9 mod 8]) + y), 1) mod 7;').
program_line(big, 132, '  return x + y').
program_line(big, 133, 'end;').
program_line(big, 134, 'function f11(a, b : int) : int;').
program_line(big, 135, 'var x, y, k : int;').
program_line(big, 136, 'var loc : array[8] of int;').
program_line(big, 137, begin).
program_line(big, 138, '  x := a; y := b;').
program_line(big, 139, '  y := y - (((x * 84) + (y * x))) mod 5;').
program_line(big, 140, '  x := x + f8(-((g3 - 76)), 1) mod 7;').
program_line(big, 141, '  x := g3;').
program_line(big, 142, '  y := y - (((g3 + 92) + (y  div 1 + g3))) mod 5;').
program_line(big, 143, '  y := (-((75 * g1)) + ((x - loc[3 mod 8]) + 96));').
program_line(big, 144, '  return x + y').
program_line(big, 145, 'end;').
program_line(big, 146, 'function f12(a, b : int) : int;').
program_line(big, 147, 'var x, y, k : int;').
program_line(big, 148, 'var loc : array[8] of int;').
program_line(big, 149, begin).
program_line(big, 150, '  x := a; y := b;').
program_line(big, 151, '  if 32 = (x  div 1 + (y + 2)) then if loc[7 mod 8] <> ((g1 - y) + (y + y)) then y := y - (((loc[7 mod 8]  div 1 + g3) - (56 - 34))) mod 5 else y := y - ((x - -(39))) mod 5 else tab[(x + 64) mod 64] := -((loc[5 mod 8]  div 1 + 76));').
program_line(big, 152, '  y := (32 + -((58  div 1 + g1)));').
program_line(big, 153, '  tab[(x + 64) mod 64] := y;').
program_line(big, 154, '  y := y - ((g1 + -(y))) mod 5;').
program_line(big, 155, '  return x + y').
program_line(big, 156, 'end;').
program_line(big, 157, 'function f13(a, b : int) : int;').
program_line(big, 158, 'var x, y, k : int;').
program_line(big, 159, 'var loc : array[8] of int;').
program_line(big, 160, begin).
program_line(big, 161, '  x := a; y := b;').
program_line(big, 162, '  x := (-(x) + ((g3 + g3) + (y * 76)));').
program_line(big, 163, '  y := y - (x) mod 5;').
program_line(big, 164, '  x := x + f11(((88  div 1 + g1) + (g1 + loc[5 mod 8])), 1) mod 7;').
program_line(big, 165, '  g1 := (-((g1 + g3))  div 1 + (g3 + (28 - g1)));').
program_line(big, 166, '  y := y - (loc[6 mod 8]) mod 5;').
program_line(big, 167, '  return x + y').
program_line(big, 168, 'end;').
program_line(big, 169, 'function f14(a, b : int) : int;').
program_line(big, 170, 'var x, y, k : int;').
program_line(big, 171, 'var loc : array[8] of int;').
program_line(big, 172, begin).
program_line(big, 173, '  x := a; y := b;').
program_line(big, 174, '  y := y - (((y * 44) * (g1 * loc[4 mod 8]))) mod 5;').
program_line(big, 175, '  for k := 0 to 3 do begin loc[k] := (10 * (x  div 1 + 15)); for k := 0 to 3 do begin loc[k] := -(76); y := y - ((g3 + -(g3))) mod 5 end end;').
program_line(big, 176, '  y := y - (-((x - 64))) mod 5;').
program_line(big, 177, '  y := y - (((y + loc[9 mod 8])  div 1 + (x + 66))) mod 5;').
program_line(big, 178, '  x := (((g3 + x) - (17 + 67)) * (-(62)  div 1 + -(x)));').
program_line(big, 179, '  y := y - (-(g1)) mod 5;').
program_line(big, 180, '  if -((g3 - g1)) = 99 then x := x + f11(((49 - g3) - (98  div 1 + x)), 1) mod 7 else y := -(23);').
program_line(big, 181, '  y := -(((x * y) * (loc[7 mod 8] - loc[0 mod 8])));').
program_line(big, 182, '  return x + y').
program_line(big, 183, 'end;').
program_line(big, 184, 'function f15(a, b : int) : int;').
program_line(big, 185, 'var x, y, k : int;').
program_line(big, 186, 'var loc : array[8] of int;').
program_line(big, 187, begin).
program_line(big, 188, '  x := a; y := b;').
program_line(big, 189, '  x := x + f14(y, 1) mod 7;').
program_line(big, 190, '  tab[(x + 64) mod 64] := g3;').
program_line(big, 191, '  g1 := loc[9 mod 8];').
program_line(big, 192, '  for k := 0 to 3 do begin loc[k] := ((78  div 1 + 25) + g3); x := -(26) end;').
program_line(big, 193, '  y := y - (((loc[1 mod 8]  div 1 + y) - 4)) mod 5;').
program_line(big, 194, '  return x + y').
program_line(big, 195, 'end;').
program_line(big, 196, 'function f16(a, b : int) : int;').
program_line(big, 197, 'var x, y, k : int;').
program_line(big, 198, 'var loc : array[8] of int;').
program_line(big, 199, begin).
program_line(big, 200, '  x := a; y := b;').
program_line(big, 201, '  if -((g1  div 1 + loc[1 mod 8])) < ((y + x) + (y - x)) then tab[(x + 64) mod 64] := -((x  div 1 + loc[4 mod 8])) else g1 := (-(-(g3)) - -((x - loc[5 mod 8])));').
program_line(big, 202, '  tab[(x + 64) mod 64] := ((50  div 1 + g3) - loc[8 mod 8]);').
program_line(big, 203, '  if -((51  div 1 + 95)) <> ((loc[9 mod 8] * 39)  div 1 + (g3 + loc[9 mod 8])) then x := 7 else x := 66;').
program_line(big, 204, '  if -(-(g1)) >= -(-(54)) then x := -(((g1 + 47) + 93)) else g1 := (-((y + loc[3 mod 8])) + (loc[2 mod 8]  div 1 + (x * x)));').
program_line(big, 205, '  for k := 0 to 3 do begin loc[k] := -(-(g1)); tab[(x + 64) mod 64] := (loc[5 mod 8]  div 1 + (x - 6)) end;').
program_line(big, 206, '  x := x + f14((4 + (y - y)), 1) mod 7;').
program_line(big, 207, '  y := y - (-((g3 - loc[6 mod 8]))) mod 5;').
program_line(big, 208, '  return x + y').
program_line(big, 209, 'end;').
program_line(big, 210, 'function f17(a, b : int) : int;').
program_line(big, 211, 'var x, y, k : int;').
program_line(big, 212, 'var loc : array[8] of int;').
program_line(big, 213, begin).
program_line(big, 214, '  x := a; y := b;').
program_line(big, 215, '  x := ((4 * (y * 73))  div 1 + ((g1 + 53) + (g3 * 95)));').
program_line(big, 216, '  tab[(x + 64) mod 64] := ((75 + g3)  div 1 + 11);').
program_line(big, 217, '  tab[(x + 64) mod 64] := 12;').
program_line(big, 218, '  x := x + f14(((30 + loc[7 mod 8]) - -(g3)), 1) mod 7;').
program_line(big, 219, '  tab[(x + 64) mod 64] := ((41 * 34) * -(x));').
program_line(big, 220, '  g1 := g3;').
program_line(big, 221, '  tab[(x + 64) mod 64] := (-(loc[3 mod 8]) - 34);').
program_line(big, 222, '  return x + y').
program_line(big, 223, 'end;').
program_line(big, 224, 'function f18(a, b : int) : int;').
program_line(big, 225, 'var x, y, k : int;').
program_line(big, 226, 'var loc : array[8] of int;').
program_line(big, 227, begin).
program_line(big, 228, '  x := a; y := b;').
program_line(big, 229, '  for k := 0 to 3 do begin loc[k] := -(g3); y := (((81 - loc[7 mod 8]) - x)  div 1 + (-(g3) + (37  div 1 + loc[4 mod 8]))) end;').
program_line(big, 230, '  if -((x + x)) < x then y := y - (-(19)) mod 5 else tab[(x + 64) mod 64] := ((g3 * x) + 31);').
program_line(big, 231, '  tab[(x + 64) mod 64] := ((42  div 1 + 85) + loc[9 mod 8]);').
program_line(big, 232, '  if ((27 - 65)  div 1 + (g3 * 24)) > -((loc[6 mod 8]  div 1 + 60)) and not (g3 = 0) then y := y - (((x + 22) + (76 * loc[9 mod 8]))) mod 5 else x := x + f17((81 * g3), 1) mod 7;').
program_line(big, 233, '  g1 := -((-(51) - (17  div 1 + g3)));').
program_line(big, 234, '  tab[(x + 64) mod 64] := (loc[8 mod 8] + (33 * g1));').
program_line(big, 235, '  x := (-((9 * 59)) - ((x * 71) - -(y)));').
program_line(big, 236, '  x := x + f17(loc[8 mod 8], 1) mod 7;').
program_line(big, 237, '  return x + y').
program_line(big, 238, 'end;').
program_line(big, 239, 'function f19(a, b : int) : int;').
program_line(big, 240, 'var x, y, k : int;').
program_line(big, 241, 'var loc : array[8] of int;').
program_line(big, 242, begin).
program_line(big, 243, '  x := a; y := b;').
program_line(big, 244, '  y := g3;').
program_line(big, 245, '  for k := 0 to 3 do begin loc[k] := (-(y) - -(g1)); tab[(x + 64) mod 64] := (-(86) * (x  div 1 + 63)) end;').
program_line(big, 246, '  x := ((93 * (g3 + g3)) - -((loc[3 mod 8] * x)));').
program_line(big, 247, '  x := ((-(g3) + -(49))  div 1 + ((84 + g1) + (g1 + g1)));').
program_line(big, 248, '  g1 := (((loc[0 mod 8]  div 1 + x) + -(79)) + -((y + 55)));').
program_line(big, 249, '  return x + y').
program_line(big, 250, 'end;').
program_line(big, 251, 'function f20(a, b : int) : int;').
program_line(big, 252, 'var x, y, k : int;').
program_line(big, 253, 'var loc : array[8] of int;').
program_line(big, 254, begin).
program_line(big, 255, '  x := a; y := b;').
program_line(big, 256, '  y := y;').
program_line(big, 257, '  y := (((y  div 1 + g1) + (g1 + x)) + 12);').
program_line(big, 258, '  for k := 0 to 3 do begin loc[k] := ((loc[8 mod 8] + 6) + (18 + g3)); y := y - (((g1 + x)  div 1 + (52 + 6))) mod 5 end;').
program_line(big, 259, '  y := y - (((x * g3) + (g3  div 1 + g1))) mod 5;').
program_line(big, 260, '  y := y - ((g1  div 1 + (47 - g3))) mod 5;').
program_line(big, 261, '  x := x + f17(((31 + 2) + (loc[4 mod 8]  div 1 + g3)), 1) mod 7;').
program_line(big, 262, '  for k := 0 to 3 do begin loc[k] := ((g3 + g1) + (loc[6 mod 8] - loc[1 mod 8])); for k := 0 to 3 do begin loc[k] := ((g1 * g1) * g3); x := (28 + -(-(x))) end end;').
program_line(big, 263, '  return x + y').
program_line(big, 264, 'end;').
program_line(big, 265, 'function f21(a, b : int) : int;').
program_line(big, 266, 'var x, y, k : int;').
program_line(big, 267, 'var loc : array[8] of int;').
program_line(big, 268, begin).
program_line(big, 269, '  x := a; y := b;').
program_line(big, 270, '  if ((70 - loc[8 mod 8]) - -(g3)) >= ((g1 * y) * y) and not ((76 + g3) = 0) then y := (((16 + y)  div 1 + (14 * y)) + ((g1 + x) + (y + 48))) else for k := 0 to 3 do begin loc[k] := -((loc[5 mod 8] + y)); y := y - (((x + 19) - (g3  div 1 + g3))) mod 5 end;').
program_line(big, 271, '  for k := 0 to 3 do begin loc[k] := (-(g3) + y); y := (((g3 + g3) + -(g1)) - 59) end;').
program_line(big, 272, '  y := -(-(y));').
program_line(big, 273, '  if ((loc[9 mod 8]  div 1 + g3) - loc[8 mod 8]) <= -(-(g3)) then y := loc[2 mod 8] else x := (19 - (-(15) * (g1 + g3)));').
program_line(big, 274, '  y := y - (((55 + g1) + (16 + x))) mod 5;').
program_line(big, 275, '  tab[(x + 64) mod 64] := (-(95)  div 1 + (81  div 1 + y));').
program_line(big, 276, '  x := ((-(g1) + -(loc[1 mod 8])) + (-(97) * (loc[9 mod 8] + y)));').
program_line(big, 277, '  y := y - (((g1 * 59)  div 1 + (g3 + 72))) mod 5;').
program_line(big, 278, '  return x + y').
program_line(big, 279, 'end;').
program_line(big, 280, 'function f22(a, b : int) : int;').
program_line(big, 281, 'var x, y, k : int;').
program_line(big, 282, 'var loc : array[8] of int;').
program_line(big, 283, begin).
program_line(big, 284, '  x := a; y := b;').
program_line(big, 285, '  y := y - (((g1 + g3) + (22 - 87))) mod 5;').
program_line(big, 286, '  if -((y + g3)) < -(g3) then x := x + f20(-((71 + 69)), 1) mod 7 else x := x + f20(loc[0 mod 8], 1) mod 7;').
program_line(big, 287, '  y := y - (-(-(g3))) mod 5;').
program_line(big, 288, '  if ((g3 + y) + (2 - g3)) >= (g3 + (24 + g3)) then tab[(x + 64) mod 64] := ((86 + 43) - (x + x)) else if -(57) > -((g3 + x)) then y := y - (((g1  div 1 + 79)  div 1 + (y * 65))) mod 5 else y := x;').
program_line(big, 289, '  for k := 0 to 3 do begin loc[k] := ((g3  div 1 + 1)  div 1 + (85 + g3)); g1 := -(((g3 + g1) + (g3 + 33))) end;').
program_line(big, 290, '  y := (((x - x)  div 1 + (loc[4 mod 8] + x))  div 1 + -(17));').
program_line(big, 291, '  return x + y').
program_line(big, 292, 'end;').
program_line(big, 293, 'function f23(a, b : int) : int;').
program_line(big, 294, 'var x, y, k : int;').
program_line(big, 295, 'var loc : array[8] of int;').
program_line(big, 296, begin).
program_line(big, 297, '  x := a; y := b;').
program_line(big, 298, '  for k := 0 to 3 do begin loc[k] := ((62  div 1 + 49) + -(g1)); tab[(x + 64) mod 64] := (loc[6 mod 8] + -(93)) end;').
program_line(big, 299, '  y := y - ((-(22) + (98 + y))) mod 5;').
program_line(big, 300, '  for k := 0 to 3 do begin loc[k] := ((x + g3) + (g1 + y)); x := x + f20(y, 1) mod 7 end;').
program_line(big, 301, '  y := -(((35  div 1 + 19) * -(loc[6 mod 8])));').
program_line(big, 302, '  y := -(82);').
program_line(big, 303, '  y := y - ((y  div 1 + (g1 * g3))) mod 5;').
program_line(big, 304, '  return x + y').
program_line(big, 305, 'end;').
program_line(big, 306, 'function f24(a, b : int) : int;').
program_line(big, 307, 'var x, y, k : int;').
program_line(big, 308, 'var loc : array[8] of int;').
program_line(big, 309, begin).
program_line(big, 310, '  x := a; y := b;').
program_line(big, 311, '  tab[(x + 64) mod 64] := ((51 + 12)  div 1 + (99 + 35));').
program_line(big, 312, '  x := x + f23(((10 + 6)  div 1 + -(g3)), 1) mod 7;').
program_line(big, 313, '  tab[(x + 64) mod 64] := -((7  div 1 + loc[1 mod 8]));').
program_line(big, 314, '  if -(-(g3)) <= (g1 + (29 - 71)) then g1 := (y  div 1 + 1) else if loc[5 mod 8] >= ((39  div 1 + loc[7 mod 8]) * (66 * g3)) then y := y - (-(-(x))) mod 5 else tab[(x + 64) mod 64] := ((92 + g3) + y);').
program_line(big, 315, '  tab[(x + 64) mod 64] := g1;').
program_line(big, 316, '  return x + y').
program_line(big, 317, 'end;').
program_line(big, 318, 'function f25(a, b : int) : int;').
program_line(big, 319, 'var x, y, k : int;').
program_line(big, 320, 'var loc : array[8] of int;').
program_line(big, 321, begin).
program_line(big, 322, '  x := a; y := b;').
program_line(big, 323, '  for k := 0 to 3 do begin loc[k] := ((g1  div 1 + g1) + (g3 - g1)); tab[(x + 64) mod 64] := -((g1  div 1 + 58)) end;').
program_line(big, 324, '  tab[(x + 64) mod 64] := ((g1 + 96)  div 1 + (g1 - 84));').
program_line(big, 325, '  for k := 0 to 3 do begin loc[k] := -((loc[4 mod 8] + g3)); tab[(x + 64) mod 64] := (-(loc[4 mod 8])  div 1 + 12) end;').
program_line(big, 326, '  y := -(((x  div 1 + g3) + (g1 + 49)));').
program_line(big, 327, '  x := ((-(g1) - 93) + (75  div 1 + (g3 - g3)));').
program_line(big, 328, '  x := 67;').
program_line(big, 329, '  for k := 0 to 3 do begin loc[k] := ((g3 + y)  div 1 + -(g1)); y := ((65 * (98 + x))  div 1 + -((75 * 60))) end;').
program_line(big, 330, '  return x + y').
program_line(big, 331, 'end;').
program_line(big, 332, 'function f26(a, b : int) : int;').
program_line(big, 333, 'var x, y, k : int;').
program_line(big, 334, 'var loc : array[8] of int;').
program_line(big, 335, begin).
program_line(big, 336, '  x := a; y := b;').
program_line(big, 337, '  x := (-((g3 - g3)) - -((y * y)));').
program_line(big, 338, '  tab[(x + 64) mod 64] := -((64 * 84));').
program_line(big, 339, '  for k := 0 to 3 do begin loc[k] := ((loc[6 mod 8]  div 1 + 5) + 57); g1 := (((5 + g1) * (x + g1)) * -(-(g3))) end;').
program_line(big, 340, '  y := ((-(8) + 91) + y);').
program_line(big, 341, '  for k := 0 to 3 do begin loc[k] := (85 + (54 + g1)); tab[(x + 64) mod 64] := ((17 + 91) - (x + 72)) end;').
program_line(big, 342, '  x := x + f23(((loc[9 mod 8] - 64) - (61 - g3)), 1) mod 7;').
program_line(big, 343, '  for k := 0 to 3 do begin loc[k] := g3; y := y - (((loc[0 mod 8]  div 1 + g3) + (g3 * x))) mod 5 end;').
program_line(big, 344, '  g1 := -(x);').
program_line(big, 345, '  return x + y').
program_line(big, 346, 'end;').
program_line(big, 347, 'function f27(a, b : int) : int;').
program_line(big, 348, 'var x, y, k : int;').
program_line(big, 349, 'var loc : array[8] of int;').
program_line(big, 350, begin).
program_line(big, 351, '  x := a; y := b;').
program_line(big, 352, '  for k := 0 to 3 do begin loc[k] := (-(g3) - (46 * 38)); y := y - (71) mod 5 end;').
program_line(big, 353, '  tab[(x + 64) mod 64] := ((g3  div 1 + 3) + 13);').
program_line(big, 354, '  for k := 0 to 3 do begin loc[k] := (-(g3) * (21 * loc[2 mod 8])); for k := 0 to 3 do begin loc[k] := x; y := y - (-((75 + 5))) mod 5 end end;').
program_line(big, 355, '  x := x + f26(((39 - g3) + x), 1) mod 7;').
program_line(big, 356, '  return x + y').
program_line(big, 357, 'end;').
program_line(big, 358, 'function f28(a, b : int) : int;').
program_line(big, 359, 'var x, y, k : int;').
program_line(big, 360, 'var loc : array[8] of int;').
program_line(big, 361, begin).
program_line(big, 362, '  x := a; y := b;').
program_line(big, 363, '  g1 := loc[9 mod 8];').
program_line(big, 364, '  if (-(loc[9 mod 8]) - (g3 + 58)) = ((97 + loc[6 mod 8]) + loc[4 mod 8]) then y := y - (((loc[8 mod 8] * 73)  div 1 + -(21))) mod 5 else x := -((-(y) - (y - loc[2 mod 8])));').
program_line(big, 365, '  x := (((g1 + loc[3 mod 8])  div 1 + (55 + 86)) - ((40 + x) - loc[3 mod 8]));').
program_line(big, 366, '  for k := 0 to 3 do begin loc[k] := 96; for k := 0 to 3 do begin loc[k] := -((g3 - y)); g1 := (((74  div 1 + y) + -(y)) * ((g1 + g1) * (67 + loc[3 mod 8]))) end end;').
program_line(big, 367, '  return x + y').
program_line(big, 368, 'end;').
program_line(big, 369, 'function f29(a, b : int) : int;').
program_line(big, 370, 'var x, y, k : int;').
program_line(big, 371, 'var loc : array[8] of int;').
program_line(big, 372, begin).
program_line(big, 373, '  x := a; y := b;').
program_line(big, 374, '  y := y - ((-(y)  div 1 + -(g3))) mod 5;').
program_line(big, 375, '  x := x + f26(-((g1 - loc[6 mod 8])), 1) mod 7;').
program_line(big, 376, '  y := -(((34 - y)  div 1 + (x  div 1 + 53)));').
program_line(big, 377, '  g1 := (((y + g1) * (y * 51)) + ((46  div 1 + 54) - (g3 + 36)));').
program_line(big, 378, '  x := -(loc[9 mod 8]);').
program_line(big, 379, '  return x + y').
program_line(big, 380, 'end;').
program_line(big, 381, 'function f30(a, b : int) : int;').
program_line(big, 382, 'var x, y, k : int;').
program_line(big, 383, 'var loc : array[8] of int;').
program_line(big, 384, begin).
program_line(big, 385, '  x := a; y := b;').
program_line(big, 386, '  for k := 0 to 3 do begin loc[k] := (-(y) + (g3  div 1 + g3)); x := x + f29(-(-(x)), 1) mod 7 end;').
program_line(big, 387, '  x := x + f29(x, 1) mod 7;').
program_line(big, 388, '  y := y - (g1) mod 5;').
program_line(big, 389, '  tab[(x + 64) mod 64] := (-(g3) + (g3 * g1));').
program_line(big, 390, '  g1 := -((g3  div 1 + -(25)));').
program_line(big, 391, '  y := (((g3 - loc[3 mod 8]) - (loc[1 mod 8] * 35)) + 77);').
program_line(big, 392, '  x := x + f29(((g3  div 1 + x) - g1), 1) mod 7;').
program_line(big, 393, '  tab[(x + 64) mod 64] := ((loc[6 mod 8]  div 1 + y) + -(5));').
program_line(big, 394, '  return x + y').
program_line(big, 395, 'end;').
program_line(big, 396, 'function f31(a, b : int) : int;').
program_line(big, 397, 'var x, y, k : int;').
program_line(big, 398, 'var loc : array[8] of int;').
program_line(big, 399, begin).
program_line(big, 400, '  x := a; y := b;').
program_line(big, 401, '  if x >= ((g3  div 1 + 8) * (92 + g3)) then y := y - (((g3 * loc[5 mod 8]) - (37 + 97))) mod 5 else x := g3;').
program_line(big, 402, '  tab[(x + 64) mod 64] := ((70  div 1 + loc[9 mod 8]) * 4);').
program_line(big, 403, '  if g1 < -((x  div 1 + x)) then y := g3 else y := loc[9 mod 8];').
program_line(big, 404, '  if -((x - loc[5 mod 8])) <= 76 then tab[(x + 64) mod 64] := ((75 + loc[3 mod 8]) + g3) else if ((g1 + y) + -(loc[6 mod 8])) <= ((g3 + 49) - (x * loc[3 mod 8])) then y := (g3 + -((41  div 1 + g3))) else y := y - (y) mod 5;').
program_line(big, 405, '  return x + y').
program_line(big, 406, 'end;').
program_line(big, 407, 'function f32(a, b : int) : int;').
program_line(big, 408, 'var x, y, k : int;').
program_line(big, 409, 'var loc : array[8] of int;').
program_line(big, 410, begin).
program_line(big, 411, '  x := a; y := b;').
program_line(big, 412, '  y := 95;').
program_line(big, 413, '  tab[(x + 64) mod 64] := -((y - g1));').
program_line(big, 414, '  if ((g3 * 82) + -(81)) = g3 then y := y - (((7 + x) + (76 + loc[8 mod 8]))) mod 5 else for k := 0 to 3 do begin loc[k] := ((49 * loc[0 mod 8]) + (y * 1)); y := y - (-((x + 17))) mod 5 end;').
program_line(big, 415, '  tab[(x + 64) mod 64] := (y - (g1 * y));').
program_line(big, 416, '  return x + y').
program_line(big, 417, 'end;').
program_line(big, 418, 'function f33(a, b : int) : int;').
program_line(big, 419, 'var x, y, k : int;').
program_line(big, 420, 'var loc : array[8] of int;').
program_line(big, 421, begin).
program_line(big, 422, '  x := a; y := b;').
program_line(big, 423, '  tab[(x + 64) mod 64] := x;').
program_line(big, 424, '  g1 := (loc[4 mod 8]  div 1 + ((x * 82) + -(64)));').
program_line(big, 425, '  y := (-((x * g3)) - -((x  div 1 + loc[6 mod 8])));').
program_line(big, 426, '  y := y - ((-(28) + (loc[7 mod 8] - g1))) mod 5;').
program_line(big, 427, '  x := -((-(g3) + (6 + g1)));').
program_line(big, 428, '  return x + y').
program_line(big, 429, 'end;').
program_line(big, 430, 'function f34(a, b : int) : int;').
program_line(big, 431, 'var x, y, k : int;').
program_line(big, 432, 'var loc : array[8] of int;').
program_line(big, 433, begin).
program_line(big, 434, '  x := a; y := b;').
program_line(big, 435, '  if ((40 + 19) - (39  div 1 + loc[4 mod 8])) > y and not (g1 = 0) then x := x + f32((-(g1) * (y + loc[9 mod 8])), 1) mod 7 else y := y - (((92 + g1)  div 1 + 96)) mod 5;').
program_line(big, 436, '  for k := 0 to 3 do begin loc[k] := 73; x := x + f32(-(74), 1) mod 7 end;').
program_line(big, 437, '  y := (-(-(63)) + (-(loc[6 mod 8])  div 1 + (g3 * 34)));').
program_line(big, 438, '  for k := 0 to 3 do begin loc[k] := g1; for k := 0 to 3 do begin loc[k] := (39 * 24); y := y - (-((x * g1))) mod 5 end end;').
program_line(big, 439, '  if -(g1) > (-(g1) * (x + g3)) then x := x + f32(-((y + g3)), 1) mod 7 else x := x + f32((-(g3)  div 1 + (36  div 1 + y)), 1) mod 7;').
program_line(big, 440, '  return x + y').
program_line(big, 441, 'end;').
program_line(big, 442, 'function f35(a, b : int) : int;').
program_line(big, 443, 'var x, y, k : int;').
program_line(big, 444, 'var loc : array[8] of int;').
program_line(big, 445, begin).
program_line(big, 446, '  x := a; y := b;').
program_line(big, 447, '  g1 := loc[6 mod 8];').
program_line(big, 448, '  tab[(x + 64) mod 64] := -(94);').
program_line(big, 449, '  x := x + f32(-(-(x)), 1) mod 7;').
program_line(big, 450, '  tab[(x + 64) mod 64] := ((83 + g3) + (g3  div 1 + 35));').
program_line(big, 451, '  return x + y').
program_line(big, 452, 'end;').
program_line(big, 453, 'function f36(a, b : int) : int;').
program_line(big, 454, 'var x, y, k : int;').
program_line(big, 455, 'var loc : array[8] of int;').
program_line(big, 456, begin).
program_line(big, 457, '  x := a; y := b;').
program_line(big, 458, '  x := ((-(g1) + (23 - g1)) * ((y  div 1 + x) + (x  div 1 + y)));').
program_line(big, 459, '  x := x + f35(y, 1) mod 7;').
program_line(big, 460, '  x := x + f35((loc[9 mod 8]  div 1 + (g3 * 52)), 1) mod 7;').
program_line(big, 461, '  y := (((g3 * g3)  div 1 + (46  div 1 + y))  div 1 + ((y * 35) * (33 + x)));').
program_line(big, 462, '  y := y - (((loc[4 mod 8] + g1) + (g3 + loc[1 mod 8]))) mod 5;').
program_line(big, 463, '  return x + y').
program_line(big, 464, 'end;').
program_line(big, 465, 'function f37(a, b : int) : int;').
program_line(big, 466, 'var x, y, k : int;').
program_line(big, 467, 'var loc : array[8] of int;').
program_line(big, 468, begin).
program_line(big, 469, '  x := a; y := b;').
program_line(big, 470, '  if (-(71) + (63  div 1 + 74)) <= (-(y) + 21) then y := y - (-(-(x))) mod 5 else y := y - (g1) mod 5;').
program_line(big, 471, '  y := y - (-(g1)) mod 5;').
program_line(big, 472, '  tab[(x + 64) mod 64] := -((loc[4 mod 8]  div 1 + g3));').
program_line(big, 473, '  tab[(x + 64) mod 64] := g1;').
program_line(big, 474, '  for k := 0 to 3 do begin loc[k] := ((85 + g1)  div 1 + (g3 + y)); for k := 0 to 3 do begin loc[k] := (-(89) + (x - x)); y := x end end;').
program_line(big, 475, '  tab[(x + 64) mod 64] := ((g3 + 76) + -(loc[8 mod 8]));').
program_line(big, 476, '  return x + y').
program_line(big, 477, 'end;').
program_line(big, 478, 'function f38(a, b : int) : int;').
program_line(big, 479, 'var x, y, k : int;').
program_line(big, 480, 'var loc : array[8] of int;').
program_line(big, 481, begin).
program_line(big, 482, '  x := a; y := b;').
program_line(big, 483, '  for k := 0 to 3 do begin loc[k] := 96; for k := 0 to 3 do begin loc[k] := 81; tab[(x + 64) mod 64] := -((x - x)) end end;').
program_line(big, 484, '  g1 := -(g3);').
program_line(big, 485, '  tab[(x + 64) mod 64] := ((18  div 1 + g3)  div 1 + (y - 41));').
program_line(big, 486, '  for k := 0 to 3 do begin loc[k] := ((x * 90)  div 1 + (62  div 1 + 89)); x := loc[8 mod 8] end;').
program_line(big, 487, '  x := ((x  div 1 + (g3 + g3)) + (-(15)  div 1 + -(loc[2 mod 8])));').
program_line(big, 488, '  return x + y').
program_line(big, 489, 'end;').
program_line(big, 490, 'function f39(a, b : int) : int;').
program_line(big, 491, 'var x, y, k : int;').
program_line(big, 492, 'var loc : array[8] of int;').
program_line(big, 493, begin).
program_line(big, 494, '  x := a; y := b;').
program_line(big, 495, '  x := y;').
program_line(big, 496, '  y := y - ((loc[2 mod 8] + (27 + x))) mod 5;').
program_line(big, 497, '  g1 := (((y + y) * (x + 38)) - y);').
program_line(big, 498, '  y := (y + -(g1));').
program_line(big, 499, '  for k := 0 to 3 do begin loc[k] := ((x - 88) + g3); g1 := g3 end;').
program_line(big, 500, '  tab[(x + 64) mod 64] := ((loc[2 mod 8] + y) - -(loc[4 mod 8]));').
program_line(big, 501, '  tab[(x + 64) mod 64] := ((54  div 1 + g3) + (6 * loc[9 mod 8]));').
program_line(big, 502, '  return x + y').
program_line(big, 503, 'end;').
program_line(big, 504, 'function f40(a, b : int) : int;').
program_line(big, 505, 'var x, y, k : int;').
program_line(big, 506, 'var loc : array[8] of int;').
program_line(big, 507, begin).
program_line(big, 508, '  x := a; y := b;').
program_line(big, 509, '  if ((y * y) + -(37)) >= 56 then tab[(x + 64) mod 64] := (-(g1) * 36) else for k := 0 to 3 do begin loc[k] := ((g3 * x) - (loc[5 mod 8] + x)); g1 := (((g1 + g3) * -(67)) * (-(g1) + (41  div 1 + g3))) end;').
program_line(big, 510, '  tab[(x + 64) mod 64] := g1;').
program_line(big, 511, '  if (-(g1) - 96) = ((y + 33) * (y * x)) then x := (((54 + loc[5 mod 8]) * (85 * loc[3 mod 8]))  div 1 + ((g3 + g3) + (x + y))) else x := -((-(x) + (g1 + 57)));').
program_line(big, 512, '  x := x + f38(((loc[2 mod 8] * 23) + (44 + 76)), 1) mod 7;').
program_line(big, 513, '  g1 := -(-(x));').
program_line(big, 514, '  for k := 0 to 3 do begin loc[k] := -((69  div 1 + y)); x := x + f38(((g3 * y) - -(loc[6 mod 8])), 1) mod 7 end;').
program_line(big, 515, '  return x + y').
program_line(big, 516, 'end;').
program_line(big, 517, 'function f41(a, b : int) : int;').
program_line(big, 518, 'var x, y, k : int;').
program_line(big, 519, 'var loc : array[8] of int;').
program_line(big, 520, begin).
program_line(big, 521, '  x := a; y := b;').
program_line(big, 522, '  tab[(x + 64) mod 64] := ((g3 * 36) + y);').
program_line(big, 523, '  y := y - (((g1 + x)  div 1 + y)) mod 5;').
program_line(big, 524, '  y := y - (y) mod 5;').
program_line(big, 525, '  x := -((-(12) + -(25)));').
program_line(big, 526, '  tab[(x + 64) mod 64] := 92;').
program_line(big, 527, '  return x + y').
program_line(big, 528, 'end;').
program_line(big, 529, 'function f42(a, b : int) : int;').
program_line(big, 530, 'var x, y, k : int;').
program_line(big, 531, 'var loc : array[8] of int;').
program_line(big, 532, begin).
program_line(big, 533, '  x := a; y := b;').
program_line(big, 534, '  x := x + f41(-(y), 1) mod 7;').
program_line(big, 535, '  x := x + f41(-((61 + g1)), 1) mod 7;').
program_line(big, 536, '  y := 93;').
program_line(big, 537, '  x := x + f41(((loc[0 mod 8] - 16) - g1), 1) mod 7;').
program_line(big, 538, '  return x + y').
program_line(big, 539, 'end;').
program_line(big, 540, 'function f43(a, b : int) : int;').
program_line(big, 541, 'var x, y, k : int;').
program_line(big, 542, 'var loc : array[8] of int;').
program_line(big, 543, begin).
program_line(big, 544, '  x := a; y := b;').
program_line(big, 545, '  x := (((1  div 1 + 85) + -(g3))  div 1 + ((g3 - loc[1 mod 8]) + (86 + y)));').
program_line(big, 546, '  y := x;').
program_line(big, 547, '  y := (((54 + g3) * (g3 + g3))  div 1 + ((loc[8 mod 8] * 87) + x));').
program_line(big, 548, '  y := (22  div 1 + ((27 + 95)  div 1 + loc[1 mod 8]));').
program_line(big, 549, '  y := y - (-((1 - g3))) mod 5;').
program_line(big, 550, '  return x + y').
program_line(big, 551, 'end;').
program_line(big, 552, 'function f44(a, b : int) : int;').
program_line(big, 553, 'var x, y, k : int;').
program_line(big, 554, 'var loc : array[8] of int;').
program_line(big, 555, begin).
program_line(big, 556, '  x := a; y := b;').
program_line(big, 557, '  x := x + f41(((6 + 63) * (x * g1)), 1) mod 7;').
program_line(big, 558, '  g1 := -(((loc[7 mod 8] - x) + -(57)));').
program_line(big, 559, '  tab[(x + 64) mod 64] := ((loc[7 mod 8] + 98) - (y * g3));').
program_line(big, 560, '  x := x + f41(((loc[6 mod 8] + g1) + (g1 + 69)), 1) mod 7;').
program_line(big, 561, '  return x + y').
program_line(big, 562, 'end;').
program_line(big, 563, 'function f45(a, b : int) : int;').
program_line(big, 564, 'var x, y, k : int;').
program_line(big, 565, 'var loc : array[8] of int;').
program_line(big, 566, begin).
program_line(big, 567, '  x := a; y := b;').
program_line(big, 568, '  tab[(x + 64) mod 64] := ((30 * g3)  div 1 + loc[9 mod 8]);').
program_line(big, 569, '  tab[(x + 64) mod 64] := ((x - 72) + (loc[0 mod 8] + 88));').
program_line(big, 570, '  for k := 0 to 3 do begin loc[k] := ((x + g3) + 7); for k := 0 to 3 do begin loc[k] := ((y + 77)  div 1 + -(39)); x := (-(-(g1)) - -((g3  div 1 + y))) end end;').
program_line(big, 571, '  x := x + f44((-(y) - -(g1)), 1) mod 7;').
program_line(big, 572, '  for k := 0 to 3 do begin loc[k] := loc[8 mod 8]; if ((y + g3) * (loc[7 mod 8] * loc[6 mod 8])) = -(-(35)) then y := y - (((loc[8 mod 8] + loc[4 mod 8]) + -(y))) mod 5 else y := -(((loc[8 mod 8]  div 1 + g3) + (loc[2 mod 8] - g3))) end;').
program_line(big, 573, '  g1 := (((67 + loc[3 mod 8])  div 1 + (61 * 68)) + (g3 + (5 + g3)));').
program_line(big, 574, '  return x + y').
program_line(big, 575, 'end;').
program_line(big, 576, 'function f46(a, b : int) : int;').
program_line(big, 577, 'var x, y, k : int;').
program_line(big, 578, 'var loc : array[8] of int;').
program_line(big, 579, begin).
program_line(big, 580, '  x := a; y := b;').
program_line(big, 581, '  x := x + f44(-((y + x)), 1) mod 7;').
program_line(big, 582, '  for k := 0 to 3 do begin loc[k] := -(-(loc[7 mod 8])); x := 78 end;').
program_line(big, 583, '  if loc[8 mod 8] <> -(57) and not (-(36) = 0) then if ((46 + x) + loc[6 mod 8]) <= (-(loc[9 mod 8]) + (g3 + g3)) and not ((y + 86) = 0) then y := y - (-((60 + g1))) mod 5 else y := y - ((-(47) + (97 + loc[3 mod 8]))) mod 5 else y := (-((90  div 1 + y)) * ((93 - g3) + -(x)));').
program_line(big, 584, '  tab[(x + 64) mod 64] := y;').
program_line(big, 585, '  for k := 0 to 3 do begin loc[k] := (loc[6 mod 8]  div 1 + (loc[7 mod 8] * g3)); y := (((y + g1)  div 1 + -(y)) + (x  div 1 + (y  div 1 + y))) end;').
program_line(big, 586, '  x := x + f44(y, 1) mod 7;').
program_line(big, 587, '  return x + y').
program_line(big, 588, 'end;').
program_line(big, 589, 'function f47(a, b : int) : int;').
program_line(big, 590, 'var x, y, k : int;').
program_line(big, 591, 'var loc : array[8] of int;').
program_line(big, 592, begin).
program_line(big, 593, '  x := a; y := b;').
program_line(big, 594, '  for k := 0 to 3 do begin loc[k] := (-(49)  div 1 + 30); y := y - (-((x - y))) mod 5 end;').
program_line(big, 595, '  for k := 0 to 3 do begin loc[k] := ((g3 - loc[8 mod 8]) + (14 + g3)); y := y - (((57  div 1 + g3) * (39 * 45))) mod 5 end;').
program_line(big, 596, '  tab[(x + 64) mod 64] := g3;').
program_line(big, 597, '  g1 := (((57  div 1 + 73)  div 1 + (61 - 30))  div 1 + g1);').
program_line(big, 598, '  return x + y').
program_line(big, 599, 'end;').
program_line(big, 600, 'function f48(a, b : int) : int;').
program_line(big, 601, 'var x, y, k : int;').
program_line(big, 602, 'var loc : array[8] of int;').
program_line(big, 603, begin).
program_line(big, 604, '  x := a; y := b;').
program_line(big, 605, '  y := -((-(58) + (47 * 83)));').
program_line(big, 606, '  for k := 0 to 3 do begin loc[k] := (59 + 70); tab[(x + 64) mod 64] := y end;').
program_line(big, 607, '  x := x + f47(((g1 * g3) - (x - g3)), 1) mod 7;').
program_line(big, 608, '  y := y - (-(-(y))) mod 5;').
program_line(big, 609, '  return x + y').
program_line(big, 610, 'end;').
program_line(big, 611, 'function f49(a, b : int) : int;').
program_line(big, 612, 'var x, y, k : int;').
program_line(big, 613, 'var loc : array[8] of int;').
program_line(big, 614, begin).
program_line(big, 615, '  x := a; y := b;').
program_line(big, 616, '  y := y - (-(78)) mod 5;').
program_line(big, 617, '  for k := 0 to 3 do begin loc[k] := 41; y := y - ((89  div 1 + loc[2 mod 8])) mod 5 end;').
program_line(big, 618, '  x := x + f47(((12 + g3) + (loc[7 mod 8] + g1)), 1) mod 7;').
program_line(big, 619, '  if g3 > ((g1 - g3) + -(loc[0 mod 8])) and not (g1 = 0) then for k := 0 to 3 do begin loc[k] := ((loc[5 mod 8] * g3) + (41 * 70)); y := ((64 * (g3 + loc[1 mod 8])) + (g1 + (13 + 86))) end else for k := 0 to 3 do begin loc[k] := -(-(81)); tab[(x + 64) mod 64] := ((44 + x) * -(g3)) end;').
program_line(big, 620, '  x := x + f47((g1 * (y * g3)), 1) mod 7;').
program_line(big, 621, '  return x + y').
program_line(big, 622, 'end;').
program_line(big, 623, 'function f50(a, b : int) : int;').
program_line(big, 624, 'var x, y, k : int;').
program_line(big, 625, 'var loc : array[8] of int;').
program_line(big, 626, begin).
program_line(big, 627, '  x := a; y := b;').
program_line(big, 628, '  if (x + (x  div 1 + g3)) = -(g1) and not ((loc[5 mod 8] + g3) = 0) then tab[(x + 64) mod 64] := loc[5 mod 8] else y := 31;').
program_line(big, 629, '  tab[(x + 64) mod 64] := -((92 - loc[5 mod 8]));').
program_line(big, 630, '  for k := 0 to 3 do begin loc[k] := -((88 - y)); x := x + f47(((g1 + y) + (8  div 1 + loc[8 mod 8])), 1) mod 7 end;').
program_line(big, 631, '  if ((8 + g3) - -(loc[8 mod 8])) = -((loc[2 mod 8] - x)) then g1 := (g1 + -((27 * x))) else x := x + f47(((g3 + loc[2 mod 8]) * (loc[1 mod 8] + 62)), 1) mod 7;').
program_line(big, 632, '  if (-(92)  div 1 + (75 + 94)) <> ((64 + x) * 67) and not (-(56) = 0) then x := x + f47(-((loc[6 mod 8] + 25)), 1) mod 7 else g1 := ((47 * y) - ((x - x)  div 1 + 94));').
program_line(big, 633, '  x := (64  div 1 + ((56 + 85) + (32  div 1 + loc[6 mod 8])));').
program_line(big, 634, '  return x + y').
program_line(big, 635, 'end;').
program_line(big, 636, 'function f51(a, b : int) : int;').
program_line(big, 637, 'var x, y, k : int;').
program_line(big, 638, 'var loc : array[8] of int;').
program_line(big, 639, begin).
program_line(big, 640, '  x := a; y := b;').
program_line(big, 641, '  g1 := 32;').
program_line(big, 642, '  if ((56 * g3)  div 1 + (loc[3 mod 8] * 42)) >= ((19 + g3) * (g3  div 1 + x)) and not (-(g3) = 0) then tab[(x + 64) mod 64] := (-(42)  div 1 + (g3 - 50)) else tab[(x + 64) mod 64] := ((x + 56) - (36 - x));').
program_line(big, 643, '  tab[(x + 64) mod 64] := ((g3 + g1)  div 1 + (77 - loc[8 mod 8]));').
program_line(big, 644, '  tab[(x + 64) mod 64] := -((g1 - 17));').
program_line(big, 645, '  x := (((loc[5 mod 8] + loc[6 mod 8])  div 1 + (g1 * g1)) + (loc[7 mod 8] - (g1 - g1)));').
program_line(big, 646, '  return x + y').
program_line(big, 647, 'end;').
program_line(big, 648, 'function f52(a, b : int) : int;').
program_line(big, 649, 'var x, y, k : int;').
program_line(big, 650, 'var loc : array[8] of int;').
program_line(big, 651, begin).
program_line(big, 652, '  x := a; y := b;').
program_line(big, 653, '  x := x + f50(g3, 1) mod 7;').
program_line(big, 654, '  if ((loc[3 mod 8] - x)  div 1 + -(loc[8 mod 8])) = ((g3 + x) + -(g3)) and not ((g3 + x) = 0) then g1 := ((-(loc[0 mod 8]) + 88)  div 1 + 77) else if ((99 * 97)  div 1 + (97 - loc[5 mod 8])) <= ((g1 + x) + (y  div 1 + x)) and not ((loc[8 mod 8] * loc[6 mod 8]) = 0) then y := y - ((-(14)  div 1 + (y * 23))) mod 5 else y := y - (-((84 * x))) mod 5;').
program_line(big, 655, '  y := y - ((g3 * (g3  div 1 + loc[8 mod 8]))) mod 5;').
program_line(big, 656, '  y := y - (g3) mod 5;').
program_line(big, 657, '  y := 7;').
program_line(big, 658, '  return x + y').
program_line(big, 659, 'end;').
program_line(big, 660, 'function f53(a, b : int) : int;').
program_line(big, 661, 'var x, y, k : int;').
program_line(big, 662, 'var loc : array[8] of int;').
program_line(big, 663, begin).
program_line(big, 664, '  x := a; y := b;').
program_line(big, 665, '  x := x + f50(((y - g1) * (0  div 1 + 12)), 1) mod 7;').
program_line(big, 666, '  y := -(((loc[5 mod 8] + y) + x));').
program_line(big, 667, '  g1 := (-(20)  div 1 + (71 + (3 + y)));').
program_line(big, 668, '  y := y - (-((70 + g3))) mod 5;').
program_line(big, 669, '  tab[(x + 64) mod 64] := (3  div 1 + g1);').
program_line(big, 670, '  y := y - (y) mod 5;').
program_line(big, 671, '  return x + y').
program_line(big, 672, 'end;').
program_line(big, 673, 'function f54(a, b : int) : int;').
program_line(big, 674, 'var x, y, k : int;').
program_line(big, 675, 'var loc : array[8] of int;').
program_line(big, 676, begin).
program_line(big, 677, '  x := a; y := b;').
program_line(big, 678, '  y := y - (g1) mod 5;').
program_line(big, 679, '  y := y - (((loc[5 mod 8] + 5)  div 1 + -(g3))) mod 5;').
program_line(big, 680, '  g1 := (-((55 - 43)) * ((x - g3) + (y - g3)));').
program_line(big, 681, '  x := ((-(g3) + (g1 * g1)) + ((93  div 1 + loc[7 mod 8]) - (x + 12)));').
program_line(big, 682, '  y := y - ((g1 + (y + loc[4 mod 8]))) mod 5;').
program_line(big, 683, '  return x + y').
program_line(big, 684, 'end;').
program_line(big, 685, 'function f55(a, b : int) : int;').
program_line(big, 686, 'var x, y, k : int;').
program_line(big, 687, 'var loc : array[8] of int;').
program_line(big, 688, begin).
program_line(big, 689, '  x := a; y := b;').
program_line(big, 690, '  tab[(x + 64) mod 64] := -((loc[4 mod 8] + x));').
program_line(big, 691, '  x := x + f53(-((loc[2 mod 8] + 56)), 1) mod 7;').
program_line(big, 692, '  g1 := (loc[6 mod 8] * g3);').
program_line(big, 693, '  y := y - (((loc[3 mod 8]  div 1 + 44) + (58 * 63))) mod 5;').
program_line(big, 694, '  x := x + f53((4 - g1), 1) mod 7;').
program_line(big, 695, '  y := loc[0 mod 8];').
program_line(big, 696, '  x := (y + 7);').
program_line(big, 697, '  return x + y').
program_line(big, 698, 'end;').
program_line(big, 699, 'function f56(a, b : int) : int;').
program_line(big, 700, 'var x, y, k : int;').
program_line(big, 701, 'var loc : array[8] of int;').
program_line(big, 702, begin).
program_line(big, 703, '  x := a; y := b;').
program_line(big, 704, '  for k := 0 to 3 do begin loc[k] := ((x + g1) - (y + 11)); if ((g3 * g3) * (g3  div 1 + 18)) <> ((47 + g3)  div 1 + -(20)) then g1 := 78 else y := ((loc[8 mod 8] + g3) + loc[2 mod 8]) end;').
program_line(big, 705, '  if ((y + 86) * (g3  div 1 + y)) = 29 and not (g3 = 0) then g1 := (((58 + g3) * -(g3))  div 1 + -((g3  div 1 + loc[1 mod 8]))) else if (loc[4 mod 8] + loc[7 mod 8]) <> (-(g3)  div 1 + (loc[2 mod 8] + loc[5 mod 8])) and not (-(loc[4 mod 8]) = 0) then g1 := ((-(g3) + (loc[5 mod 8] * g3)) + 98) else y := y - (((42 - y) * 80)) mod 5;').
program_line(big, 706, '  y := y - ((g3  div 1 + (loc[3 mod 8] * g3))) mod 5;').
program_line(big, 707, '  y := (((g3  div 1 + x)  div 1 + (32 - 49)) + loc[2 mod 8]);').
program_line(big, 708, '  y := 47;').
program_line(big, 709, '  tab[(x + 64) mod 64] := g3;').
program_line(big, 710, '  g1 := loc[5 mod 8];').
program_line(big, 711, '  if (loc[2 mod 8] - -(y)) > (-(55) + (g3 - g3)) and not (-(loc[0 mod 8]) = 0) then y := -(-(-(47))) else if (-(g3)  div 1 + -(83)) <= ((46 - 43) - -(g1)) then y := y - (-(-(95))) mod 5 else y := y - (((54 - g1)  div 1 + (loc[9 mod 8]  div 1 + loc[2 mod 8]))) mod 5;').
program_line(big, 712, '  return x + y').
program_line(big, 713, 'end;').
program_line(big, 714, 'function f57(a, b : int) : int;').
program_line(big, 715, 'var x, y, k : int;').
program_line(big, 716, 'var loc : array[8] of int;').
program_line(big, 717, begin).
program_line(big, 718, '  x := a; y := b;').
program_line(big, 719, '  for k := 0 to 3 do begin loc[k] := -((65 * 7)); if -(-(y)) < ((78 * g3)  div 1 + -(g3)) and not ((81  div 1 + g3) = 0) then y := y - ((y  div 1 + g3)) mod 5 else y := y - (-(x)) mod 5 end;').
program_line(big, 720, '  y := y - (((10 - 21) + g3)) mod 5;').
program_line(big, 721, '  if -((51 + g1)) < ((81  div 1 + x) * -(g1)) then if ((loc[0 mod 8] + y)  div 1 + g3) <> (-(g1) - -(loc[6 mod 8])) then g1 := (((59 - x) + (93  div 1 + 9)) + ((y * 14) * (2 + g1))) else y := y - (75) mod 5 else g1 := ((x + (55 + g3)) + (x  div 1 + g1));').
program_line(big, 722, '  g1 := (62  div 1 + (y * x));').
program_line(big, 723, '  tab[(x + 64) mod 64] := ((loc[2 mod 8] + 9) - (x + 51));').
program_line(big, 724, '  return x + y').
program_line(big, 725, 'end;').
program_line(big, 726, 'function f58(a, b : int) : int;').
program_line(big, 727, 'var x, y, k : int;').
program_line(big, 728, 'var loc : array[8] of int;').
program_line(big, 729, begin).
program_line(big, 730, '  x := a; y := b;').
program_line(big, 731, '  for k := 0 to 3 do begin loc[k] := -((3 - y)); y := ((-(y) + (loc[0 mod 8] - loc[4 mod 8])) + y) end;').
program_line(big, 732, '  x := x + f56(-((59 + g3)), 1) mod 7;').
program_line(big, 733, '  x := x + f56(((loc[8 mod 8] * x) * (70  div 1 + g3)), 1) mod 7;').
program_line(big, 734, '  tab[(x + 64) mod 64] := ((loc[2 mod 8] + 79)  div 1 + (69 - loc[3 mod 8]));').
program_line(big, 735, '  return x + y').
program_line(big, 736, 'end;').
program_line(big, 737, 'function f59(a, b : int) : int;').
program_line(big, 738, 'var x, y, k : int;').
program_line(big, 739, 'var loc : array[8] of int;').
program_line(big, 740, begin).
program_line(big, 741, '  x := a; y := b;').
program_line(big, 742, '  y := (g3 - g1);').
program_line(big, 743, '  tab[(x + 64) mod 64] := -((92 * x));').
program_line(big, 744, '  y := (-(-(y)) + -((68 * loc[8 mod 8])));').
program_line(big, 745, '  tab[(x + 64) mod 64] := -((22  div 1 + x));').
program_line(big, 746, '  y := -(((g3 * loc[6 mod 8]) - (g1 + x)));').
program_line(big, 747, '  return x + y').
program_line(big, 748, 'end;').
program_line(big, 749, 'function f60(a, b : int) : int;').
program_line(big, 750, 'var x, y, k : int;').
program_line(big, 751, 'var loc : array[8] of int;').
program_line(big, 752, begin).
program_line(big, 753, '  x := a; y := b;').
program_line(big, 754, '  tab[(x + 64) mod 64] := ((g1 - loc[9 mod 8]) + (y * loc[3 mod 8]));').
program_line(big, 755, '  tab[(x + 64) mod 64] := (-(loc[9 mod 8]) + (98 + x));').
program_line(big, 756, '  for k := 0 to 3 do begin loc[k] := (g3 + y); x := (-((y - 1)) + (g1 - (x - loc[4 mod 8]))) end;').
program_line(big, 757, '  x := ((-(g1) + (x + 80))  div 1 + -(-(g1)));').
program_line(big, 758, '  g1 := (-((x - g1)) + ((g1 + g3) + loc[6 mod 8]));').
program_line(big, 759, '  return x + y').
program_line(big, 760, 'end;').
program_line(big, 761, 'function f61(a, b : int) : int;').
program_line(big, 762, 'var x, y, k : int;').
program_line(big, 763, 'var loc : array[8] of int;').
program_line(big, 764, begin).
program_line(big, 765, '  x := a; y := b;').
program_line(big, 766, '  y := y - (((58 + g3) + x)) mod 5;').
program_line(big, 767, '  for k := 0 to 3 do begin loc[k] := -(y); tab[(x + 64) mod 64] := -(-(g3)) end;').
program_line(big, 768, '  for k := 0 to 3 do begin loc[k] := g3; x := (((63 + loc[7 mod 8]) + (g3 * loc[6 mod 8]))  div 1 + -((g3 - 6))) end;').
program_line(big, 769, '  x := x + f59(-(g3), 1) mod 7;').
program_line(big, 770, '  tab[(x + 64) mod 64] := (-(y) + -(g1));').
program_line(big, 771, '  y := -(loc[1 mod 8]);').
program_line(big, 772, '  for k := 0 to 3 do begin loc[k] := -(-(93)); for k := 0 to 3 do begin loc[k] := ((g1 * y) + (g1 * 24)); x := -(-((x - g3))) end end;').
program_line(big, 773, '  return x + y').
program_line(big, 774, 'end;').
program_line(big, 775, 'function f62(a, b : int) : int;').
program_line(big, 776, 'var x, y, k : int;').
program_line(big, 777, 'var loc : array[8] of int;').
program_line(big, 778, begin).
program_line(big, 779, '  x := a; y := b;').
program_line(big, 780, '  y := y - (-((g1 * loc[6 mod 8]))) mod 5;').
program_line(big, 781, '  y := y - (loc[0 mod 8]) mod 5;').
program_line(big, 782, '  if ((71 - g1) + g3) < loc[5 mod 8] then x := x + f59(78, 1) mod 7 else x := x + f59(((g1 * 74) - (g3  div 1 + g3)), 1) mod 7;').
program_line(big, 783, '  tab[(x + 64) mod 64] := -((g3 + 6));').
program_line(big, 784, '  y := y - (-((91 * 26))) mod 5;').
program_line(big, 785, '  for k := 0 to 3 do begin loc[k] := ((g3  div 1 + g3) - (g3  div 1 + x)); tab[(x + 64) mod 64] := g3 end;').
program_line(big, 786, '  for k := 0 to 3 do begin loc[k] := -((loc[5 mod 8]  div 1 + 38)); tab[(x + 64) mod 64] := ((g1 * y) + -(17)) end;').
program_line(big, 787, '  y := ((-(86) - (x + loc[0 mod 8])) + -((loc[6 mod 8] + g3)));').
program_line(big, 788, '  return x + y').
program_line(big, 789, 'end;').
program_line(big, 790, 'function f63(a, b : int) : int;').
program_line(big, 791, 'var x, y, k : int;').
program_line(big, 792, 'var loc : array[8] of int;').
program_line(big, 793, begin).
program_line(big, 794, '  x := a; y := b;').
program_line(big, 795, '  if ((50  div 1 + 2) - (g3 + 77)) <> (loc[2 mod 8] + -(x)) then for k := 0 to 3 do begin loc[k] := g3; y := y - ((-(21) * (g1 - loc[6 mod 8]))) mod 5 end else x := x + f62(((loc[1 mod 8] + 92) + -(64)), 1) mod 7;').
program_line(big, 796, '  y := y - (((loc[3 mod 8] + g1) * (y - 20))) mod 5;').
program_line(big, 797, '  y := y - ((-(g1)  div 1 + (24 * x))) mod 5;').
program_line(big, 798, '  y := (-(x) - x);').
program_line(big, 799, '  return x + y').
program_line(big, 800, 'end;').
program_line(big, 801, 'function f64(a, b : int) : int;').
program_line(big, 802, 'var x, y, k : int;').
program_line(big, 803, 'var loc : array[8] of int;').
program_line(big, 804, begin).
program_line(big, 805, '  x := a; y := b;').
program_line(big, 806, '  g1 := g1;').
program_line(big, 807, '  for k := 0 to 3 do begin loc[k] := 65; x := x + f62(((loc[8 mod 8] + loc[1 mod 8]) + (loc[5 mod 8] + y)), 1) mod 7 end;').
program_line(big, 808, '  x := x + f62(((g3 + g1) * (loc[5 mod 8] + 72)), 1) mod 7;').
program_line(big, 809, '  for k := 0 to 3 do begin loc[k] := -(-(g3)); x := loc[8 mod 8] end;').
program_line(big, 810, '  for k := 0 to 3 do begin loc[k] := ((x  div 1 + g3)  div 1 + (15  div 1 + x)); y := y - ((-(43)  div 1 + (g3  div 1 + 41))) mod 5 end;').
program_line(big, 811, '  x := g1;').
program_line(big, 812, '  y := (((y + 31) - x)  div 1 + ((84 + g3) - (loc[3 mod 8] + 98)));').
program_line(big, 813, '  tab[(x + 64) mod 64] := -((g3 - 79));').
program_line(big, 814, '  return x + y').
program_line(big, 815, 'end;').
program_line(big, 816, 'function f65(a, b : int) : int;').
program_line(big, 817, 'var x, y, k : int;').
program_line(big, 818, 'var loc : array[8] of int;').
program_line(big, 819, begin).
program_line(big, 820, '  x := a; y := b;').
program_line(big, 821, '  x := x + f62(((52 + x)  div 1 + (x + x)), 1) mod 7;').
program_line(big, 822, '  tab[(x + 64) mod 64] := ((64 - g3) * (78 * 23));').
program_line(big, 823, '  y := (((x + 25)  div 1 + 37) + (-(82) - x));').
program_line(big, 824, '  tab[(x + 64) mod 64] := -((y + g3));').
program_line(big, 825, '  y := y - (-((16  div 1 + 30))) mod 5;').
program_line(big, 826, '  return x + y').
program_line(big, 827, 'end;').
program_line(big, 828, 'function f66(a, b : int) : int;').
program_line(big, 829, 'var x, y, k : int;').
program_line(big, 830, 'var loc : array[8] of int;').
program_line(big, 831, begin).
program_line(big, 832, '  x := a; y := b;').
program_line(big, 833, '  for k := 0 to 3 do begin loc[k] := -(-(loc[2 mod 8])); g1 := (y + ((y  div 1 + g1) * (54 + x))) end;').
program_line(big, 834, '  g1 := (73 - ((x * 17) - -(loc[5 mod 8])));').
program_line(big, 835, '  x := (g1 + -(-(g1)));').
program_line(big, 836, '  y := y - (-((x * 17))) mod 5;').
program_line(big, 837, '  x := (-((5 + x)) + ((loc[5 mod 8] - g3) + (71 * g3)));').
program_line(big, 838, '  y := y - (((59 - 66) * -(y))) mod 5;').
program_line(big, 839, '  tab[(x + 64) mod 64] := ((58 - g3) + -(67));').
program_line(big, 840, '  return x + y').
program_line(big, 841, 'end;').
program_line(big, 842, 'function f67(a, b : int) : int;').
program_line(big, 843, 'var x, y, k : int;').
program_line(big, 844, 'var loc : array[8] of int;').
program_line(big, 845, begin).
program_line(big, 846, '  x := a; y := b;').
program_line(big, 847, '  if 57 <= -((21 * g3)) and not ((g3  div 1 + y) = 0) then if ((loc[2 mod 8] + 13) + -(g1)) <> (-(g3)  div 1 + (x + 10)) and not ((g3 * loc[8 mod 8]) = 0) then y := y - (((78 - g1)  div 1 + (g3  div 1 + x))) mod 5 else x := g3 else y := y - (-(87)) mod 5;').
program_line(big, 848, '  x := (-((34 + 1)) * ((7  div 1 + loc[7 mod 8])  div 1 + (73 - 59)));').
program_line(big, 849, '  x := g3;').
program_line(big, 850, '  tab[(x + 64) mod 64] := (77 * (y - loc[2 mod 8]));').
program_line(big, 851, '  return x + y').
program_line(big, 852, 'end;').
program_line(big, 853, 'function f68(a, b : int) : int;').
program_line(big, 854, 'var x, y, k : int;').
program_line(big, 855, 'var loc : array[8] of int;').
program_line(big, 856, begin).
program_line(big, 857, '  x := a; y := b;').
program_line(big, 858, '  if -((g1 - g1)) > loc[5 mod 8] then y := y - (((33 + x) + 96)) mod 5 else for k := 0 to 3 do begin loc[k] := ((g3  div 1 + loc[3 mod 8]) + (43 * loc[2 mod 8])); y := y - (x) mod 5 end;').
program_line(big, 859, '  for k := 0 to 3 do begin loc[k] := -(-(10)); tab[(x + 64) mod 64] := -((g3  div 1 + 7)) end;').
program_line(big, 860, '  g1 := (-((g3  div 1 + 92)) + ((95 + g3) * g1));').
program_line(big, 861, '  y := y - (((14 - 37) * -(loc[2 mod 8]))) mod 5;').
program_line(big, 862, '  for k := 0 to 3 do begin loc[k] := -(-(x)); g1 := -(((80 * 24) - 89)) end;').
program_line(big, 863, '  x := (((loc[4 mod 8] + loc[6 mod 8]) + (g1  div 1 + 92))  div 1 + ((29 - g1)  div 1 + -(loc[5 mod 8])));').
program_line(big, 864, '  y := y - (((2 + 86) + (loc[6 mod 8] + 81))) mod 5;').
program_line(big, 865, '  return x + y').
program_line(big, 866, 'end;').
program_line(big, 867, 'function f69(a, b : int) : int;').
program_line(big, 868, 'var x, y, k : int;').
program_line(big, 869, 'var loc : array[8] of int;').
program_line(big, 870, begin).
program_line(big, 871, '  x := a; y := b;').
program_line(big, 872, '  x := (g3 * ((y + 17) + -(g3)));').
program_line(big, 873, '  y := y - ((-(87) + (g3 + g1))) mod 5;').
program_line(big, 874, '  if -((g3 * g3)) = g3 and not ((g1  div 1 + loc[6 mod 8]) = 0) then x := x + f68(((g3  div 1 + 83) - (21 + g1)), 1) mod 7 else x := -((22 + -(91)));').
program_line(big, 875, '  for k := 0 to 3 do begin loc[k] := (76 * 92); x := (loc[2 mod 8] + g1) end;').
program_line(big, 876, '  y := y - (((g3  div 1 + x) + (g3  div 1 + g1))) mod 5;').
program_line(big, 877, '  g1 := (g3 + (28 * (g1 * g3)));').
program_line(big, 878, '  y := y - (((43  div 1 + loc[4 mod 8]) + -(58))) mod 5;').
program_line(big, 879, '  for k := 0 to 3 do begin loc[k] := y; x := x + f68((loc[7 mod 8] * -(loc[6 mod 8])), 1) mod 7 end;').
program_line(big, 880, '  return x + y').
program_line(big, 881, 'end;').
program_line(big, 882, 'function f70(a, b : int) : int;').
program_line(big, 883, 'var x, y, k : int;').
program_line(big, 884, 'var loc : array[8] of int;').
program_line(big, 885, begin).
program_line(big, 886, '  x := a; y := b;').
program_line(big, 887, '  tab[(x + 64) mod 64] := 63;').
program_line(big, 888, '  x := x + f68(-((y + x)), 1) mod 7;').
program_line(big, 889, '  x := x + f68(((y - 90) + (loc[6 mod 8] * loc[6 mod 8])), 1) mod 7;').
program_line(big, 890, '  tab[(x + 64) mod 64] := ((14 + g3) * g1);').
program_line(big, 891, '  if y <> -((x - g3)) then g1 := (((loc[9 mod 8] + x) - (0 * 1)) - g1) else y := y - (-(y)) mod 5;').
program_line(big, 892, '  for k := 0 to 3 do begin loc[k] := g3; x := x + f68(y, 1) mod 7 end;').
program_line(big, 893, '  x := x + f68((-(30) + (64 - g3)), 1) mod 7;').
program_line(big, 894, '  return x + y').
program_line(big, 895, 'end;').
program_line(big, 896, 'function f71(a, b : int) : int;').
program_line(big, 897, 'var x, y, k : int;').
program_line(big, 898, 'var loc : array[8] of int;').
program_line(big, 899, begin).
program_line(big, 900, '  x := a; y := b;').
program_line(big, 901, '  if ((g3 + 68) * (25 + g1)) > -(64) and not (-(g1) = 0) then x := x + f68((-(g3) * (92 + loc[3 mod 8])), 1) mod 7 else y := (-(67) * (9  div 1 + (g3 + 85)));').
program_line(big, 902, '  if (g3 - (34 + g3)) >= -((70 * 30)) and not ((y  div 1 + g3) = 0) then g1 := (g1 * -(g3)) else for k := 0 to 3 do begin loc[k] := 69; y := y - (23) mod 5 end;').
program_line(big, 903, '  for k := 0 to 3 do begin loc[k] := x; g1 := 1 end;').
program_line(big, 904, '  x := x + f68(-(y), 1) mod 7;').
program_line(big, 905, '  return x + y').
program_line(big, 906, 'end;').
program_line(big, 907, 'function f72(a, b : int) : int;').
program_line(big, 908, 'var x, y, k : int;').
program_line(big, 909, 'var loc : array[8] of int;').
program_line(big, 910, begin).
program_line(big, 911, '  x := a; y := b;').
program_line(big, 912, '  for k := 0 to 3 do begin loc[k] := (-(g3) + (g3 - 6)); g1 := ((-(10) + -(x)) * (-(x)  div 1 + (79 * 35))) end;').
program_line(big, 913, '  if -((x - 86)) <> g1 and not ((g1 + 64) = 0) then y := y - (((y  div 1 + 68) + (77 - 41))) mod 5 else if ((y - 17)  div 1 + (2 * g3)) <= (x + g1) and not ((g3 + x) = 0) then y := y - (loc[2 mod 8]) mod 5 else y := y - (((y - loc[2 mod 8]) - 92)) mod 5;').
program_line(big, 914, '  x := (((g1 + loc[1 mod 8]) * (32 + y)) * 72);').
program_line(big, 915, '  g1 := 23;').
program_line(big, 916, '  tab[(x + 64) mod 64] := ((51 + 57) - (g1  div 1 + 42));').
program_line(big, 917, '  x := (((x  div 1 + loc[7 mod 8]) + g3) - -((loc[1 mod 8] * x)));').
program_line(big, 918, '  g1 := (-(-(g3)) * ((g3 + y) - -(69)));').
program_line(big, 919, '  y := loc[4 mod 8];').
program_line(big, 920, '  return x + y').
program_line(big, 921, 'end;').
program_line(big, 922, 'function f73(a, b : int) : int;').
program_line(big, 923, 'var x, y, k : int;').
program_line(big, 924, 'var loc : array[8] of int;').
program_line(big, 925, begin).
program_line(big, 926, '  x := a; y := b;').
program_line(big, 927, '  x := x + f71(-((x - 37)), 1) mod 7;').
program_line(big, 928, '  for k := 0 to 3 do begin loc[k] := g3; g1 := (-((g3  div 1 + x)) + 86) end;').
program_line(big, 929, '  tab[(x + 64) mod 64] := ((y * 58)  div 1 + (y  div 1 + g3));').
program_line(big, 930, '  for k := 0 to 3 do begin loc[k] := 80; tab[(x + 64) mod 64] := y end;').
program_line(big, 931, '  if -(y) <= ((loc[2 mod 8] + 22)  div 1 + (8 - y)) and not ((loc[9 mod 8]  div 1 + g3) = 0) then if ((loc[7 mod 8] + 73) + -(g1)) <> ((y * g3)  div 1 + (43 + y)) then y := y - (-(10)) mod 5 else g1 := 10 else y := y - (-((59 + 27))) mod 5;').
program_line(big, 932, '  if 96 = ((22 + x)  div 1 + (loc[7 mod 8]  div 1 + 76)) then x := (-(-(27))  div 1 + -(-(x))) else y := (((18 * g1) + (loc[0 mod 8] * g1)) * -((g3 + 1)));').
program_line(big, 933, '  return x + y').
program_line(big, 934, 'end;').
program_line(big, 935, 'function f74(a, b : int) : int;').
program_line(big, 936, 'var x, y, k : int;').
program_line(big, 937, 'var loc : array[8] of int;').
program_line(big, 938, begin).
program_line(big, 939, '  x := a; y := b;').
program_line(big, 940, '  y := (-((84 * loc[5 mod 8]))  div 1 + g3);').
program_line(big, 941, '  for k := 0 to 3 do begin loc[k] := -((loc[3 mod 8]  div 1 + loc[6 mod 8])); y := y - ((-(g3) - -(49))) mod 5 end;').
program_line(big, 942, '  tab[(x + 64) mod 64] := (12 - 93);').
program_line(big, 943, '  y := y - ((g3 + (y * 82))) mod 5;').
program_line(big, 944, '  x := g1;').
program_line(big, 945, '  return x + y').
program_line(big, 946, 'end;').
program_line(big, 947, 'function f75(a, b : int) : int;').
program_line(big, 948, 'var x, y, k : int;').
program_line(big, 949, 'var loc : array[8] of int;').
program_line(big, 950, begin).
program_line(big, 951, '  x := a; y := b;').
program_line(big, 952, '  g1 := (-(30)  div 1 + ((loc[8 mod 8] + 44) * (44 - g3)));').
program_line(big, 953, '  x := (-((loc[2 mod 8] - loc[7 mod 8])) - (32 - (y - y)));').
program_line(big, 954, '  y := y - ((-(37) + (g3 + x))) mod 5;').
program_line(big, 955, '  x := x;').
program_line(big, 956, '  if ((x  div 1 + loc[0 mod 8]) * (g3 + g3)) > (-(y) + (x + g1)) then if ((g1  div 1 + 96) + -(loc[5 mod 8])) >= -(-(g1)) then y := y - (((43  div 1 + loc[4 mod 8]) + (67 * x))) mod 5 else g1 := 59 else x := (-((g1 * 11)) * 97);').
program_line(big, 957, '  y := y - (-((loc[6 mod 8] + 81))) mod 5;').
program_line(big, 958, '  return x + y').
program_line(big, 959, 'end;').
program_line(big, 960, 'function f76(a, b : int) : int;').
program_line(big, 961, 'var x, y, k : int;').
program_line(big, 962, 'var loc : array[8] of int;').
program_line(big, 963, begin).
program_line(big, 964, '  x := a; y := b;').
program_line(big, 965, '  for k := 0 to 3 do begin loc[k] := 17; tab[(x + 64) mod 64] := g3 end;').
program_line(big, 966, '  tab[(x + 64) mod 64] := (g1 + (83 + g1));').
program_line(big, 967, '  for k := 0 to 3 do begin loc[k] := g3; for k := 0 to 3 do begin loc[k] := ((g1 + 20)  div 1 + (g1 - 36)); tab[(x + 64) mod 64] := ((loc[2 mod 8] * g3)  div 1 + -(35)) end end;').
program_line(big, 968, '  tab[(x + 64) mod 64] := ((5 + g3) + (g1 - loc[8 mod 8]));').
program_line(big, 969, '  tab[(x + 64) mod 64] := (-(g3)  div 1 + (y  div 1 + loc[6 mod 8]));').
program_line(big, 970, '  return x + y').
program_line(big, 971, 'end;').
program_line(big, 972, 'function f77(a, b : int) : int;').
program_line(big, 973, 'var x, y, k : int;').
program_line(big, 974, 'var loc : array[8] of int;').
program_line(big, 975, begin).
program_line(big, 976, '  x := a; y := b;').
program_line(big, 977, '  y := y - (((g3 + g3) * (y + loc[3 mod 8]))) mod 5;').
program_line(big, 978, '  x := x + f74(((x + x)  div 1 + loc[8 mod 8]), 1) mod 7;').
program_line(big, 979, '  tab[(x + 64) mod 64] := ((x + 16) + -(loc[9 mod 8]));').
program_line(big, 980, '  y := y - (((y + 73)  div 1 + (79 + 96))) mod 5;').
program_line(big, 981, '  x := ((-(y) + (y - g3)) + (-(40) * (g1 + loc[4 mod 8])));').
program_line(big, 982, '  y := y - (23) mod 5;').
program_line(big, 983, '  tab[(x + 64) mod 64] := -((x + g3));').
program_line(big, 984, '  return x + y').
program_line(big, 985, 'end;').
program_line(big, 986, 'function f78(a, b : int) : int;').
program_line(big, 987, 'var x, y, k : int;').
program_line(big, 988, 'var loc : array[8] of int;').
program_line(big, 989, begin).
program_line(big, 990, '  x := a; y := b;').
program_line(big, 991, '  g1 := -(((y + y) + -(g3)));').
program_line(big, 992, '  if (-(22) + (21 + loc[3 mod 8])) > -(-(y)) then y := -(-((loc[0 mod 8]  div 1 + x))) else if 35 = ((g3  div 1 + loc[8 mod 8]) * (36 * 29)) and not (-(93) = 0) then y := -(((x  div 1 + g1) - (x + x))) else y := y - (((y - 42) - 80)) mod 5;').
program_line(big, 993, '  tab[(x + 64) mod 64] := (18 + x);').
program_line(big, 994, '  tab[(x + 64) mod 64] := (g1 + (2 - g1));').
program_line(big, 995, '  return x + y').
program_line(big, 996, 'end;').
program_line(big, 997, 'function f79(a, b : int) : int;').
program_line(big, 998, 'var x, y, k : int;').
program_line(big, 999, 'var loc : array[8] of int;').
program_line(big, 1000, begin).
program_line(big, 1001, '  x := a; y := b;').
program_line(big, 1002, '  for k := 0 to 3 do begin loc[k] := 60; x := x + f77(((24 + x) - -(x)), 1) mod 7 end;').
program_line(big, 1003, '  x := x + f77(((g3 * g1) + (87  div 1 + 9)), 1) mod 7;').
program_line(big, 1004, '  tab[(x + 64) mod 64] := (40 + x);').
program_line(big, 1005, '  for k := 0 to 3 do begin loc[k] := -((x * 36)); x := x + f77((-(y) + (y + 63)), 1) mod 7 end;').
program_line(big, 1006, '  if (-(g3) + (g3 * g3)) >= (-(92) + (g1 * 97)) then g1 := 68 else x := x + f77(((y + y) + 24), 1) mod 7;').
program_line(big, 1007, '  y := y - (((x + loc[8 mod 8])  div 1 + (loc[0 mod 8] + x))) mod 5;').
program_line(big, 1008, '  return x + y').
program_line(big, 1009, 'end;').
program_line(big, 1010, 'function f80(a, b : int) : int;').
program_line(big, 1011, 'var x, y, k : int;').
program_line(big, 1012, 'var loc : array[8] of int;').
program_line(big, 1013, begin).
program_line(big, 1014, '  x := a; y := b;').
program_line(big, 1015, '  g1 := (g3 * 59);').
program_line(big, 1016, '  for k := 0 to 3 do begin loc[k] := -(-(35)); tab[(x + 64) mod 64] := -(71) end;').
program_line(big, 1017, '  tab[(x + 64) mod 64] := -((44 + 6));').
program_line(big, 1018, '  if (-(55) - -(g1)) <> -((y * loc[8 mod 8])) then y := y - (-(-(g1))) mod 5 else for k := 0 to 3 do begin loc[k] := ((y + loc[3 mod 8])  div 1 + (g3 + g1)); tab[(x + 64) mod 64] := -((loc[9 mod 8] - g1)) end;').
program_line(big, 1019, '  y := (55 * -((loc[5 mod 8]  div 1 + x)));').
program_line(big, 1020, '  tab[(x + 64) mod 64] := ((g3 * loc[4 mod 8]) + x);').
program_line(big, 1021, '  return x + y').
program_line(big, 1022, 'end;').
program_line(big, 1023, 'function f81(a, b : int) : int;').
program_line(big, 1024, 'var x, y, k : int;').
program_line(big, 1025, 'var loc : array[8] of int;').
program_line(big, 1026, begin).
program_line(big, 1027, '  x := a; y := b;').
program_line(big, 1028, '  x := x + f80((x * -(g1)), 1) mod 7;').
program_line(big, 1029, '  tab[(x + 64) mod 64] := (-(g3) + (g1 + x));').
program_line(big, 1030, '  x := g3;').
program_line(big, 1031, '  x := x + f80(-(-(g1)), 1) mod 7;').
program_line(big, 1032, '  if (loc[1 mod 8] * (g3  div 1 + g1)) > g3 then g1 := -(-(-(y))) else tab[(x + 64) mod 64] := ((loc[3 mod 8] + loc[0 mod 8]) - (40  div 1 + loc[6 mod 8]));').
program_line(big, 1033, '  x := x + f80(-(-(loc[5 mod 8])), 1) mod 7;').
program_line(big, 1034, '  for k := 0 to 3 do begin loc[k] := -((loc[9 mod 8] + 4)); g1 := (((15 * loc[7 mod 8]) + (61 - g1)) + ((loc[4 mod 8] + 20) + (26 * loc[9 mod 8]))) end;').
program_line(big, 1035, '  return x + y').
program_line(big, 1036, 'end;').
program_line(big, 1037, 'function f82(a, b : int) : int;').
program_line(big, 1038, 'var x, y, k : int;').
program_line(big, 1039, 'var loc : array[8] of int;').
program_line(big, 1040, begin).
program_line(big, 1041, '  x := a; y := b;').
program_line(big, 1042, '  if ((72  div 1 + y) * (x  div 1 + g1)) = g1 then y := -(((g3 + loc[1 mod 8]) - g3)) else x := x + f80(loc[1 mod 8], 1) mod 7;').
program_line(big, 1043, '  tab[(x + 64) mod 64] := x;').
program_line(big, 1044, '  x := -(((loc[6 mod 8] + 95) - (g3 + y)));').
program_line(big, 1045, '  tab[(x + 64) mod 64] := 58;').
program_line(big, 1046, '  tab[(x + 64) mod 64] := ((66 - g3)  div 1 + loc[5 mod 8]);').
program_line(big, 1047, '  if ((9 + x)  div 1 + loc[6 mod 8]) < -((g1 * 26)) and not (-(loc[7 mod 8]) = 0) then tab[(x + 64) mod 64] := loc[3 mod 8] else x := x + f80((-(loc[9 mod 8]) - (x  div 1 + x)), 1) mod 7;').
program_line(big, 1048, '  if -((47  div 1 + loc[1 mod 8])) >= (-(22)  div 1 + (78 - 34)) then x := (((x + loc[9 mod 8]) - (x + 73)) + ((g1 + g1) - 75)) else y := (((loc[4 mod 8] * 92) + g1)  div 1 + 60);').
program_line(big, 1049, '  y := y - (((46 - 12) + (80 - loc[5 mod 8]))) mod 5;').
program_line(big, 1050, '  return x + y').
program_line(big, 1051, 'end;').
program_line(big, 1052, 'function f83(a, b : int) : int;').
program_line(big, 1053, 'var x, y, k : int;').
program_line(big, 1054, 'var loc : array[8] of int;').
program_line(big, 1055, begin).
program_line(big, 1056, '  x := a; y := b;').
program_line(big, 1057, '  x := -(((g1  div 1 + loc[2 mod 8]) * -(81)));').
program_line(big, 1058, '  x := g1;').
program_line(big, 1059, '  x := -(-((g1 * loc[0 mod 8])));').
program_line(big, 1060, '  if ((92 * 5) + (39 - g3)) >= g1 then tab[(x + 64) mod 64] := (loc[1 mod 8] + (loc[1 mod 8] * 23)) else x := x + f80(-((98 + 31)), 1) mod 7;').
program_line(big, 1061, '  x := x + f80(-(-(g3)), 1) mod 7;').
program_line(big, 1062, '  return x + y').
program_line(big, 1063, 'end;').
program_line(big, 1064, 'function f84(a, b : int) : int;').
program_line(big, 1065, 'var x, y, k : int;').
program_line(big, 1066, 'var loc : array[8] of int;').
program_line(big, 1067, begin).
program_line(big, 1068, '  x := a; y := b;').
program_line(big, 1069, '  tab[(x + 64) mod 64] := (-(g1) - -(g3));').
program_line(big, 1070, '  tab[(x + 64) mod 64] := -(11);').
program_line(big, 1071, '  for k := 0 to 3 do begin loc[k] := (y * -(96)); g1 := ((-(loc[6 mod 8])  div 1 + (g1 + g1)) * (g3  div 1 + (g3 - 99))) end;').
program_line(big, 1072, '  y := y - (-((40  div 1 + loc[1 mod 8]))) mod 5;').
program_line(big, 1073, '  for k := 0 to 3 do begin loc[k] := (g3  div 1 + (loc[2 mod 8] + g1)); x := x + f83(y, 1) mod 7 end;').
program_line(big, 1074, '  g1 := -((-(loc[6 mod 8]) - -(y)));').
program_line(big, 1075, '  return x + y').
program_line(big, 1076, 'end;').
program_line(big, 1077, 'function f85(a, b : int) : int;').
program_line(big, 1078, 'var x, y, k : int;').
program_line(big, 1079, 'var loc : array[8] of int;').
program_line(big, 1080, begin).
program_line(big, 1081, '  x := a; y := b;').
program_line(big, 1082, '  for k := 0 to 3 do begin loc[k] := ((x  div 1 + loc[4 mod 8]) + -(g3)); g1 := (((48 + y) + (loc[9 mod 8] + loc[1 mod 8])) * ((g1 * x) + (70 + 69))) end;').
program_line(big, 1083, '  x := x + f83((g1 + (71 - g3)), 1) mod 7;').
program_line(big, 1084, '  g1 := (((95 - 68)  div 1 + loc[6 mod 8]) + ((g1 + 93) - 23));').
program_line(big, 1085, '  if ((loc[3 mod 8]  div 1 + 43) + (81 + 87)) = -((g1 + 77)) then tab[(x + 64) mod 64] := 40 else x := y;').
program_line(big, 1086, '  tab[(x + 64) mod 64] := g3;').
program_line(big, 1087, '  g1 := (g1 + ((x + y) - (41 + loc[2 mod 8])));').
program_line(big, 1088, '  x := (((y * 86) * (72 * y)) * 29);').
program_line(big, 1089, '  if (g3  div 1 + (48 - x)) <> ((loc[1 mod 8] - 38) * (loc[9 mod 8] + loc[5 mod 8])) and not ((y * 48) = 0) then if -((y  div 1 + g1)) >= 56 and not ((17 * loc[6 mod 8]) = 0) then y := y - ((loc[5 mod 8]  div 1 + 23)) mod 5 else y := loc[8 mod 8] else y := y - (((loc[7 mod 8] * loc[0 mod 8]) + (63 - loc[6 mod 8]))) mod 5;').
program_line(big, 1090, '  return x + y').
program_line(big, 1091, 'end;').
program_line(big, 1092, 'function f86(a, b : int) : int;').
program_line(big, 1093, 'var x, y, k : int;').
program_line(big, 1094, 'var loc : array[8] of int;').
program_line(big, 1095, begin).
program_line(big, 1096, '  x := a; y := b;').
program_line(big, 1097, '  if ((y - x)  div 1 + (99 - y)) >= ((g3 + y) * (95 - 44)) then tab[(x + 64) mod 64] := ((x + g3) + (g3 - x)) else tab[(x + 64) mod 64] := 84;').
program_line(big, 1098, '  y := y - (((10 - y) * (g1 * loc[1 mod 8]))) mod 5;').
program_line(big, 1099, '  for k := 0 to 3 do begin loc[k] := ((x * 84) + (loc[2 mod 8]  div 1 + g1)); x := x + f83(82, 1) mod 7 end;').
program_line(big, 1100, '  g1 := ((-(g3) + (g3  div 1 + g1)) + (-(56) * y));').
program_line(big, 1101, '  for k := 0 to 3 do begin loc[k] := -(-(8)); if x <> ((5 + 54) + -(x)) then y := y - (((73 * y) - (x + loc[8 mod 8]))) mod 5 else tab[(x + 64) mod 64] := 97 end;').
program_line(big, 1102, '  tab[(x + 64) mod 64] := (-(g3) - (g1 + x));').
program_line(big, 1103, '  return x + y').
program_line(big, 1104, 'end;').
program_line(big, 1105, 'function f87(a, b : int) : int;').
program_line(big, 1106, 'var x, y, k : int;').
program_line(big, 1107, 'var loc : array[8] of int;').
program_line(big, 1108, begin).
program_line(big, 1109, '  x := a; y := b;').
program_line(big, 1110, '  x := x + f86(-((g3 + y)), 1) mod 7;').
program_line(big, 1111, '  y := y - (g3) mod 5;').
program_line(big, 1112, '  x := x + f86(-(y), 1) mod 7;').
program_line(big, 1113, '  y := (loc[7 mod 8] * (y * -(72)));').
program_line(big, 1114, '  for k := 0 to 3 do begin loc[k] := (g3 + (loc[0 mod 8] - 71)); x := (-((y  div 1 + g3)) * (g3  div 1 + (loc[6 mod 8] * loc[7 mod 8]))) end;').
program_line(big, 1115, '  y := y - (((g1 * 48)  div 1 + (y * g1))) mod 5;').
program_line(big, 1116, '  if ((x * 7) + (82  div 1 + loc[3 mod 8])) <= (x * -(23)) and not ((g3 + g3) = 0) then for k := 0 to 3 do begin loc[k] := (28  div 1 + (y + loc[9 mod 8])); tab[(x + 64) mod 64] := (-(loc[2 mod 8]) + (g3 - g1)) end else g1 := (((loc[5 mod 8]  div 1 + g3) - 16) * -((g3 + 90)));').
program_line(big, 1117, '  for k := 0 to 3 do begin loc[k] := (-(y) + (g1 + y)); x := x + f86(-(x), 1) mod 7 end;').
program_line(big, 1118, '  return x + y').
program_line(big, 1119, 'end;').
program_line(big, 1120, 'function f88(a, b : int) : int;').
program_line(big, 1121, 'var x, y, k : int;').
program_line(big, 1122, 'var loc : array[8] of int;').
program_line(big, 1123, begin).
program_line(big, 1124, '  x := a; y := b;').
program_line(big, 1125, '  x := (((g3  div 1 + 11) + (61 + 90)) + (y - (y * 83)));').
program_line(big, 1126, '  x := x + f86(((73 + 32) + (g3 * x)), 1) mod 7;').
program_line(big, 1127, '  y := y - (-((loc[6 mod 8] * g3))) mod 5;').
program_line(big, 1128, '  x := (((loc[1 mod 8] + 91) * (g3 * g1)) - -((g3  div 1 + loc[2 mod 8])));').
program_line(big, 1129, '  tab[(x + 64) mod 64] := ((46 + 77) * (g1 - 46));').
program_line(big, 1130, '  for k := 0 to 3 do begin loc[k] := ((19 + 34)  div 1 + -(y)); if ((x + 56) - (66 * 34)) <> -((7 * g3)) then x := (((loc[7 mod 8] + g1) - (59 + loc[4 mod 8])) - y) else y := y - (-((g3 - g3))) mod 5 end;').
program_line(big, 1131, '  x := -((y + (g3  div 1 + y)));').
program_line(big, 1132, '  return x + y').
program_line(big, 1133, 'end;').
program_line(big, 1134, 'function f89(a, b : int) : int;').
program_line(big, 1135, 'var x, y, k : int;').
program_line(big, 1136, 'var loc : array[8] of int;').
program_line(big, 1137, begin).
program_line(big, 1138, '  x := a; y := b;').
program_line(big, 1139, '  y := y - ((10 * -(y))) mod 5;').
program_line(big, 1140, '  x := x + f86(((29 + 26) * (loc[8 mod 8] + g3)), 1) mod 7;').
program_line(big, 1141, '  if 73 >= ((loc[2 mod 8] - g1) + -(55)) and not (-(y) = 0) then x := x + f86((-(loc[7 mod 8]) + (g3 + 33)), 1) mod 7 else for k := 0 to 3 do begin loc[k] := ((83 - 37) + (x + 56)); g1 := ((g3 + (loc[1 mod 8] * 65)) + g1) end;').
program_line(big, 1142, '  for k := 0 to 3 do begin loc[k] := (x - -(loc[0 mod 8])); for k := 0 to 3 do begin loc[k] := -((x * g3)); g1 := g3 end end;').
program_line(big, 1143, '  return x + y').
program_line(big, 1144, 'end;').
program_line(big, 1145, 'function f90(a, b : int) : int;').
program_line(big, 1146, 'var x, y, k : int;').
program_line(big, 1147, 'var loc : array[8] of int;').
program_line(big, 1148, begin).
program_line(big, 1149, '  x := a; y := b;').
program_line(big, 1150, '  x := x + f89(((24 * 25) - -(78)), 1) mod 7;').
program_line(big, 1151, '  x := x + f89(-((42 - g1)), 1) mod 7;').
program_line(big, 1152, '  y := y - (-((loc[2 mod 8] + loc[8 mod 8]))) mod 5;').
program_line(big, 1153, '  tab[(x + 64) mod 64] := -(-(g1));').
program_line(big, 1154, '  return x + y').
program_line(big, 1155, 'end;').
program_line(big, 1156, 'function f91(a, b : int) : int;').
program_line(big, 1157, 'var x, y, k : int;').
program_line(big, 1158, 'var loc : array[8] of int;').
program_line(big, 1159, begin).
program_line(big, 1160, '  x := a; y := b;').
program_line(big, 1161, '  for k := 0 to 3 do begin loc[k] := ((loc[2 mod 8]  div 1 + g3) + (x + loc[3 mod 8])); if ((g3 - g3) + g3) = ((g1 + 75) - (loc[4 mod 8] - y)) and not ((g3 - g3) = 0) then y := y - (-((14 * g3))) mod 5 else x := ((loc[7 mod 8] + (11 * 43))  div 1 + -(-(x))) end;').
program_line(big, 1162, '  g1 := ((-(x) + (x + x)) + -(g3));').
program_line(big, 1163, '  x := 78;').
program_line(big, 1164, '  for k := 0 to 3 do begin loc[k] := (-(11) * (y  div 1 + 97)); y := y - (((8 - 84) + (4 + y))) mod 5 end;').
program_line(big, 1165, '  return x + y').
program_line(big, 1166, 'end;').
program_line(big, 1167, 'function f92(a, b : int) : int;').
program_line(big, 1168, 'var x, y, k : int;').
program_line(big, 1169, 'var loc : array[8] of int;').
program_line(big, 1170, begin).
program_line(big, 1171, '  x := a; y := b;').
program_line(big, 1172, '  x := (y * -((y * 28)));').
program_line(big, 1173, '  g1 := loc[5 mod 8];').
program_line(big, 1174, '  y := y - (loc[8 mod 8]) mod 5;').
program_line(big, 1175, '  tab[(x + 64) mod 64] := ((g3 + x) - -(66));').
program_line(big, 1176, '  return x + y').
program_line(big, 1177, 'end;').
program_line(big, 1178, 'function f93(a, b : int) : int;').
program_line(big, 1179, 'var x, y, k : int;').
program_line(big, 1180, 'var loc : array[8] of int;').
program_line(big, 1181, begin).
program_line(big, 1182, '  x := a; y := b;').
program_line(big, 1183, '  x := ((loc[9 mod 8]  div 1 + (g1 + g3)) + ((84 + g3) * (x + g3)));').
program_line(big, 1184, '  if ((x * 64) + (x + loc[3 mod 8])) >= y then if (g3  div 1 + -(91)) < ((84 + y) + (31 + y)) then x := (((x - 89) + -(g3)) + g1) else g1 := ((71 - x) + (-(g3)  div 1 + (loc[6 mod 8] * g1))) else if (-(y) + -(y)) < x then tab[(x + 64) mod 64] := ((92 * x) - (y + loc[1 mod 8])) else y := y - (((x + g3) + (loc[0 mod 8] + y))) mod 5;').
program_line(big, 1185, '  x := ((g3 * -(g3)) + (-(loc[0 mod 8]) + (y - loc[2 mod 8])));').
program_line(big, 1186, '  g1 := ((-(g1) * (loc[5 mod 8] + 1)) - ((y + 17) + y));').
program_line(big, 1187, '  tab[(x + 64) mod 64] := g1;').
program_line(big, 1188, '  for k := 0 to 3 do begin loc[k] := ((y - loc[6 mod 8]) * (g3 * 56)); x := x + f92((-(g3) + (g1 * 50)), 1) mod 7 end;').
program_line(big, 1189, '  return x + y').
program_line(big, 1190, 'end;').
program_line(big, 1191, 'function f94(a, b : int) : int;').
program_line(big, 1192, 'var x, y, k : int;').
program_line(big, 1193, 'var loc : array[8] of int;').
program_line(big, 1194, begin).
program_line(big, 1195, '  x := a; y := b;').
program_line(big, 1196, '  for k := 0 to 3 do begin loc[k] := ((44 + 98) + 76); g1 := ((-(1) * (48 - 78))  div 1 + (x - -(67))) end;').
program_line(big, 1197, '  if -(g3) = (g3 + (y + 54)) and not ((x  div 1 + 87) = 0) then tab[(x + 64) mod 64] := (-(loc[2 mod 8]) * g1) else x := x + f92(((x  div 1 + x) - 54), 1) mod 7;').
program_line(big, 1198, '  tab[(x + 64) mod 64] := (loc[6 mod 8]  div 1 + x);').
program_line(big, 1199, '  x := loc[6 mod 8];').
program_line(big, 1200, '  x := x + f92((-(g3) + g3), 1) mod 7;').
program_line(big, 1201, '  return x + y').
program_line(big, 1202, 'end;').
program_line(big, 1203, 'function f95(a, b : int) : int;').
program_line(big, 1204, 'var x, y, k : int;').
program_line(big, 1205, 'var loc : array[8] of int;').
program_line(big, 1206, begin).
program_line(big, 1207, '  x := a; y := b;').
program_line(big, 1208, '  x := x + f92(((g1 + y) * (96 + loc[6 mod 8])), 1) mod 7;').
program_line(big, 1209, '  x := x + f92((y + loc[5 mod 8]), 1) mod 7;').
program_line(big, 1210, '  y := y - ((-(18) - (88  div 1 + g1))) mod 5;').
program_line(big, 1211, '  x := x + f92(((46 + g1) * g3), 1) mod 7;').
program_line(big, 1212, '  for k := 0 to 3 do begin loc[k] := (-(g3)  div 1 + (g1 + g3)); x := x + f92(((g3 + 53)  div 1 + (g1 * g1)), 1) mod 7 end;').
program_line(big, 1213, '  return x + y').
program_line(big, 1214, 'end;').
program_line(big, 1215, 'function f96(a, b : int) : int;').
program_line(big, 1216, 'var x, y, k : int;').
program_line(big, 1217, 'var loc : array[8] of int;').
program_line(big, 1218, begin).
program_line(big, 1219, '  x := a; y := b;').
program_line(big, 1220, '  x := x + f95(-((57 * g3)), 1) mod 7;').
program_line(big, 1221, '  g1 := loc[2 mod 8];').
program_line(big, 1222, '  y := 59;').
program_line(big, 1223, '  tab[(x + 64) mod 64] := ((14 * g3) + -(53));').
program_line(big, 1224, '  x := x + f95(((65 + y) + -(y)), 1) mod 7;').
program_line(big, 1225, '  for k := 0 to 3 do begin loc[k] := ((x + y)  div 1 + (y * g3)); y := y - (((loc[9 mod 8]  div 1 + g3)  div 1 + (y  div 1 + g3))) mod 5 end;').
program_line(big, 1226, '  for k := 0 to 3 do begin loc[k] := ((46  div 1 + g1) + -(56)); x := -(y) end;').
program_line(big, 1227, '  return x + y').
program_line(big, 1228, 'end;').
program_line(big, 1229, 'function f97(a, b : int) : int;').
program_line(big, 1230, 'var x, y, k : int;').
program_line(big, 1231, 'var loc : array[8] of int;').
program_line(big, 1232, begin).
program_line(big, 1233, '  x := a; y := b;').
program_line(big, 1234, '  g1 := -((-(loc[9 mod 8]) + -(x)));').
program_line(big, 1235, '  x := y;').
program_line(big, 1236, '  tab[(x + 64) mod 64] := x;').
program_line(big, 1237, '  for k := 0 to 3 do begin loc[k] := -((92 + g3)); tab[(x + 64) mod 64] := -((75 + 17)) end;').
program_line(big, 1238, '  y := y - ((6 * (57 * 33))) mod 5;').
program_line(big, 1239, '  return x + y').
program_line(big, 1240, 'end;').
program_line(big, 1241, 'function f98(a, b : int) : int;').
program_line(big, 1242, 'var x, y, k : int;').
program_line(big, 1243, 'var loc : array[8] of int;').
program_line(big, 1244, begin).
program_line(big, 1245, '  x := a; y := b;').
program_line(big, 1246, '  y := y - (-((loc[1 mod 8] * 22))) mod 5;').
program_line(big, 1247, '  g1 := g3;').
program_line(big, 1248, '  if y > (loc[2 mod 8] + (x + g3)) then for k := 0 to 3 do begin loc[k] := -((70  div 1 + 76)); g1 := g3 end else for k := 0 to 3 do begin loc[k] := ((15 + g3) * (33  div 1 + x)); x := (loc[8 mod 8] + g1) end;').
program_line(big, 1249, '  for k := 0 to 3 do begin loc[k] := g3; y := -(((g3 + 6) - (58 + g3))) end;').
program_line(big, 1250, '  g1 := (((70 * y) + (26 + g1)) + (-(g1) - (loc[0 mod 8] - y)));').
program_line(big, 1251, '  tab[(x + 64) mod 64] := -(-(g1));').
program_line(big, 1252, '  return x + y').
program_line(big, 1253, 'end;').
program_line(big, 1254, 'function f99(a, b : int) : int;').
program_line(big, 1255, 'var x, y, k : int;').
program_line(big, 1256, 'var loc : array[8] of int;').
program_line(big, 1257, begin).
program_line(big, 1258, '  x := a; y := b;').
program_line(big, 1259, '  for k := 0 to 3 do begin loc[k] := ((loc[2 mod 8] - 42) * (y  div 1 + g1)); y := x end;').
program_line(big, 1260, '  if ((loc[2 mod 8] + g3) * (loc[4 mod 8] + 92)) >= ((g1 - loc[5 mod 8]) + (x - 34)) then x := -((6 * (g1  div 1 + 50))) else tab[(x + 64) mod 64] := ((22 + y) + loc[1 mod 8]);').
program_line(big, 1261, '  g1 := (-(-(g3)) * (-(loc[2 mod 8]) * (loc[7 mod 8] + g1)));').
program_line(big, 1262, '  if g3 > ((66 * y)  div 1 + (y  div 1 + 62)) then for k := 0 to 3 do begin loc[k] := (g1 + (loc[3 mod 8] + g1)); y := y - ((-(g1)  div 1 + (7 + g1))) mod 5 end else x := x + f98((-(x) - (y - x)), 1) mod 7;').
program_line(big, 1263, '  return x + y').
program_line(big, 1264, 'end;').
program_line(big, 1265, 'function f100(a, b : int) : int;').
program_line(big, 1266, 'var x, y, k : int;').
program_line(big, 1267, 'var loc : array[8] of int;').
program_line(big, 1268, begin).
program_line(big, 1269, '  x := a; y := b;').
program_line(big, 1270, '  x := x + f98((g1 * -(45)), 1) mod 7;').
program_line(big, 1271, '  tab[(x + 64) mod 64] := ((19 + 84) + -(loc[0 mod 8]));').
program_line(big, 1272, '  for k := 0 to 3 do begin loc[k] := 42; x := x + f98(-((g3 - x)), 1) mod 7 end;').
program_line(big, 1273, '  y := y - (g3) mod 5;').
program_line(big, 1274, '  g1 := -(x);').
program_line(big, 1275, '  return x + y').
program_line(big, 1276, 'end;').
program_line(big, 1277, 'function f101(a, b : int) : int;').
program_line(big, 1278, 'var x, y, k : int;').
program_line(big, 1279, 'var loc : array[8] of int;').
program_line(big, 1280, begin).
program_line(big, 1281, '  x := a; y := b;').
program_line(big, 1282, '  for k := 0 to 3 do begin loc[k] := (y + 77); if loc[0 mod 8] < -((6 + loc[5 mod 8])) and not ((60 * loc[4 mod 8]) = 0) then y := y - (g3) mod 5 else tab[(x + 64) mod 64] := ((g3 - y) + (g3 + loc[9 mod 8])) end;').
program_line(big, 1283, '  for k := 0 to 3 do begin loc[k] := g3; y := y - (-(98)) mod 5 end;').
program_line(big, 1284, '  x := x + f98(loc[4 mod 8], 1) mod 7;').
program_line(big, 1285, '  g1 := (-((0 + 14)) * -((75  div 1 + 91)));').
program_line(big, 1286, '  x := x + f98(((g3 + 34) + (g1 - 89)), 1) mod 7;').
program_line(big, 1287, '  return x + y').
program_line(big, 1288, 'end;').
program_line(big, 1289, 'function f102(a, b : int) : int;').
program_line(big, 1290, 'var x, y, k : int;').
program_line(big, 1291, 'var loc : array[8] of int;').
program_line(big, 1292, begin).
program_line(big, 1293, '  x := a; y := b;').
program_line(big, 1294, '  if ((g1 - x) + (31 + x)) <> ((g1  div 1 + 13) - (62 + g3)) then for k := 0 to 3 do begin loc[k] := ((y + x) + (x * 47)); g1 := loc[8 mod 8] end else for k := 0 to 3 do begin loc[k] := ((97 + g1) + loc[0 mod 8]); g1 := 69 end;').
program_line(big, 1295, '  for k := 0 to 3 do begin loc[k] := (g3 * g1); y := y - (g1) mod 5 end;').
program_line(big, 1296, '  for k := 0 to 3 do begin loc[k] := 4; for k := 0 to 3 do begin loc[k] := ((g1 + g3) * y); x := (-(loc[4 mod 8]) - -(-(x))) end end;').
program_line(big, 1297, '  x := x + f101((loc[3 mod 8]  div 1 + (87 + 5)), 1) mod 7;').
program_line(big, 1298, '  x := (-(loc[9 mod 8]) * ((g1 - g3) - (80 * 37)));').
program_line(big, 1299, '  tab[(x + 64) mod 64] := (y + (17  div 1 + loc[0 mod 8]));').
program_line(big, 1300, '  x := x + f101(-(-(99)), 1) mod 7;').
program_line(big, 1301, '  if -(g1) > (g1 + -(y)) then x := x + f101(((97 + 12)  div 1 + loc[7 mod 8]), 1) mod 7 else x := x + f101((-(59) - (loc[0 mod 8] + 43)), 1) mod 7;').
program_line(big, 1302, '  return x + y').
program_line(big, 1303, 'end;').
program_line(big, 1304, 'function f103(a, b : int) : int;').
program_line(big, 1305, 'var x, y, k : int;').
program_line(big, 1306, 'var loc : array[8] of int;').
program_line(big, 1307, begin).
program_line(big, 1308, '  x := a; y := b;').
program_line(big, 1309, '  for k := 0 to 3 do begin loc[k] := ((g3 + y) + -(g3)); x := x + f101(((93  div 1 + loc[8 mod 8]) * -(90)), 1) mod 7 end;').
program_line(big, 1310, '  x := (((x * 13) + (g3 + x)) + y);').
program_line(big, 1311, '  tab[(x + 64) mod 64] := ((96 - loc[4 mod 8]) * (g1 + g1));').
program_line(big, 1312, '  x := x + f101(((y * 88) - -(14)), 1) mod 7;').
program_line(big, 1313, '  x := (((g1  div 1 + 29) + 66) - -((g1 * g3)));').
program_line(big, 1314, '  return x + y').
program_line(big, 1315, 'end;').
program_line(big, 1316, 'function f104(a, b : int) : int;').
program_line(big, 1317, 'var x, y, k : int;').
program_line(big, 1318, 'var loc : array[8] of int;').
program_line(big, 1319, begin).
program_line(big, 1320, '  x := a; y := b;').
program_line(big, 1321, '  y := ((-(59)  div 1 + (44 - g3)) - ((94 - 21) + (g1 + 64)));').
program_line(big, 1322, '  x := x + f101(((loc[5 mod 8] - g1) - (18 + 5)), 1) mod 7;').
program_line(big, 1323, '  tab[(x + 64) mod 64] := (-(99) + (g1 + loc[4 mod 8]));').
program_line(big, 1324, '  x := x + f101(((y - y) + -(x)), 1) mod 7;').
program_line(big, 1325, '  x := x + f101(-((19 + g1)), 1) mod 7;').
program_line(big, 1326, '  return x + y').
program_line(big, 1327, 'end;').
program_line(big, 1328, 'function f105(a, b : int) : int;').
program_line(big, 1329, 'var x, y, k : int;').
program_line(big, 1330, 'var loc : array[8] of int;').
program_line(big, 1331, begin).
program_line(big, 1332, '  x := a; y := b;').
program_line(big, 1333, '  for k := 0 to 3 do begin loc[k] := 44; y := y - (((g1  div 1 + 31) + (80 * g3))) mod 5 end;').
program_line(big, 1334, '  y := y - ((x + (x  div 1 + 14))) mod 5;').
program_line(big, 1335, '  x := x + f104((-(g1) + -(44)), 1) mod 7;').
program_line(big, 1336, '  tab[(x + 64) mod 64] := 80;').
program_line(big, 1337, '  return x + y').
program_line(big, 1338, 'end;').
program_line(big, 1339, 'function f106(a, b : int) : int;').
program_line(big, 1340, 'var x, y, k : int;').
program_line(big, 1341, 'var loc : array[8] of int;').
program_line(big, 1342, begin).
program_line(big, 1343, '  x := a; y := b;').
program_line(big, 1344, '  g1 := (loc[0 mod 8] * loc[1 mod 8]);').
program_line(big, 1345, '  x := g3;').
program_line(big, 1346, '  x := x + f104(((loc[0 mod 8] + loc[8 mod 8]) + (g1  div 1 + g1)), 1) mod 7;').
program_line(big, 1347, '  y := y - (-((y  div 1 + 43))) mod 5;').
program_line(big, 1348, '  tab[(x + 64) mod 64] := ((x * g1)  div 1 + g3);').
program_line(big, 1349, '  g1 := ((loc[8 mod 8] * g3) + 38);').
program_line(big, 1350, '  tab[(x + 64) mod 64] := -((loc[7 mod 8] * g3));').
program_line(big, 1351, '  return x + y').
program_line(big, 1352, 'end;').
program_line(big, 1353, 'function f107(a, b : int) : int;').
program_line(big, 1354, 'var x, y, k : int;').
program_line(big, 1355, 'var loc : array[8] of int;').
program_line(big, 1356, begin).
program_line(big, 1357, '  x := a; y := b;').
program_line(big, 1358, '  tab[(x + 64) mod 64] := -(-(41));').
program_line(big, 1359, '  tab[(x + 64) mod 64] := -(-(loc[8 mod 8]));').
program_line(big, 1360, '  g1 := (37  div 1 + ((57 + 63) * 76));').
program_line(big, 1361, '  x := x + f104(((g3 - loc[9 mod 8])  div 1 + (97 + g3)), 1) mod 7;').
program_line(big, 1362, '  y := y - (-((g3 * 60))) mod 5;').
program_line(big, 1363, '  for k := 0 to 3 do begin loc[k] := (46 + (loc[9 mod 8] * 30)); g1 := (g1 + ((g1 * 77) + (g3 * y))) end;').
program_line(big, 1364, '  return x + y').
program_line(big, 1365, 'end;').
program_line(big, 1366, 'function f108(a, b : int) : int;').
program_line(big, 1367, 'var x, y, k : int;').
program_line(big, 1368, 'var loc : array[8] of int;').
program_line(big, 1369, begin).
program_line(big, 1370, '  x := a; y := b;').
program_line(big, 1371, '  y := y - (-((x - 83))) mod 5;').
program_line(big, 1372, '  x := x + f107(((loc[0 mod 8]  div 1 + g3) * x), 1) mod 7;').
program_line(big, 1373, '  g1 := 77;').
program_line(big, 1374, '  y := y - ((-(19) + 98)) mod 5;').
program_line(big, 1375, '  g1 := y;').
program_line(big, 1376, '  tab[(x + 64) mod 64] := -((y * 51));').
program_line(big, 1377, '  for k := 0 to 3 do begin loc[k] := (-(g1) * (y + loc[9 mod 8])); tab[(x + 64) mod 64] := (loc[9 mod 8] - (g3  div 1 + 27)) end;').
program_line(big, 1378, '  tab[(x + 64) mod 64] := -((70 - loc[1 mod 8]));').
program_line(big, 1379, '  return x + y').
program_line(big, 1380, 'end;').
program_line(big, 1381, 'function f109(a, b : int) : int;').
program_line(big, 1382, 'var x, y, k : int;').
program_line(big, 1383, 'var loc : array[8] of int;').
program_line(big, 1384, begin).
program_line(big, 1385, '  x := a; y := b;').
program_line(big, 1386, '  y := y - (((g1 + x) + (x + 21))) mod 5;').
program_line(big, 1387, '  tab[(x + 64) mod 64] := (loc[7 mod 8] + (27 * loc[8 mod 8]));').
program_line(big, 1388, '  x := x + f107(((g3  div 1 + 19)  div 1 + (16  div 1 + loc[5 mod 8])), 1) mod 7;').
program_line(big, 1389, '  tab[(x + 64) mod 64] := (-(g3) * (x - 41));').
program_line(big, 1390, '  for k := 0 to 3 do begin loc[k] := (8  div 1 + (10 + loc[4 mod 8])); tab[(x + 64) mod 64] := ((97 - g3) * (g3 + loc[5 mod 8])) end;').
program_line(big, 1391, '  return x + y').
program_line(big, 1392, 'end;').
program_line(big, 1393, 'function f110(a, b : int) : int;').
program_line(big, 1394, 'var x, y, k : int;').
program_line(big, 1395, 'var loc : array[8] of int;').
program_line(big, 1396, begin).
program_line(big, 1397, '  x := a; y := b;').
program_line(big, 1398, '  y := (((50 * x) - -(0)) + x);').
program_line(big, 1399, '  g1 := -(((y - g1) + (50 + g1)));').
program_line(big, 1400, '  x := x + f107(-(-(loc[0 mod 8])), 1) mod 7;').
program_line(big, 1401, '  for k := 0 to 3 do begin loc[k] := (68  div 1 + (g1 + y)); x := x + f107((99 + (87 - 86)), 1) mod 7 end;').
program_line(big, 1402, '  return x + y').
program_line(big, 1403, 'end;').
program_line(big, 1404, 'function f111(a, b : int) : int;').
program_line(big, 1405, 'var x, y, k : int;').
program_line(big, 1406, 'var loc : array[8] of int;').
program_line(big, 1407, begin).
program_line(big, 1408, '  x := a; y := b;').
program_line(big, 1409, '  if ((y  div 1 + 11) + -(80)) = (-(loc[2 mod 8]) * loc[9 mod 8]) then for k := 0 to 3 do begin loc[k] := ((loc[0 mod 8] * g3)  div 1 + (loc[3 mod 8] - loc[0 mod 8])); x := ((54 * (x * 55)) * (31 * (g3 * loc[6 mod 8]))) end else if ((loc[8 mod 8]  div 1 + x) + -(20)) < ((g3 + 3) + loc[0 mod 8]) then y := y - (g3) mod 5 else y := y - (97) mod 5;').
program_line(big, 1410, '  tab[(x + 64) mod 64] := ((g1  div 1 + y)  div 1 + (g1  div 1 + g3));').
program_line(big, 1411, '  tab[(x + 64) mod 64] := ((g3 * g1) * -(y));').
program_line(big, 1412, '  if (g3  div 1 + (x + loc[0 mod 8])) > y and not ((x + g3) = 0) then tab[(x + 64) mod 64] := (g3 + loc[8 mod 8]) else y := -(80);').
program_line(big, 1413, '  return x + y').
program_line(big, 1414, 'end;').
program_line(big, 1415, 'function f112(a, b : int) : int;').
program_line(big, 1416, 'var x, y, k : int;').
program_line(big, 1417, 'var loc : array[8] of int;').
program_line(big, 1418, begin).
program_line(big, 1419, '  x := a; y := b;').
program_line(big, 1420, '  x := x + f110(91, 1) mod 7;').
program_line(big, 1421, '  tab[(x + 64) mod 64] := ((y  div 1 + 54) - -(79));').
program_line(big, 1422, '  if ((x - loc[9 mod 8])  div 1 + (g3 + g3)) < (loc[7 mod 8]  div 1 + 56) then if ((59  div 1 + g3)  div 1 + -(loc[7 mod 8])) <= g3 and not (57 = 0) then y := (((17  div 1 + 20) - -(x)) + ((y + 43) + (89  div 1 + 86))) else g1 := x else for k := 0 to 3 do begin loc[k] := -((g1 - x)); x := (((loc[9 mod 8]  div 1 + 51) + x) + (-(42) * -(61))) end;').
program_line(big, 1423, '  x := (56 * ((loc[4 mod 8] - x) + (g3 - g1)));').
program_line(big, 1424, '  tab[(x + 64) mod 64] := -(-(y));').
program_line(big, 1425, '  return x + y').
program_line(big, 1426, 'end;').
program_line(big, 1427, 'function f113(a, b : int) : int;').
program_line(big, 1428, 'var x, y, k : int;').
program_line(big, 1429, 'var loc : array[8] of int;').
program_line(big, 1430, begin).
program_line(big, 1431, '  x := a; y := b;').
program_line(big, 1432, '  g1 := -(((13 + loc[0 mod 8]) + (loc[1 mod 8] + 41)));').
program_line(big, 1433, '  y := (y  div 1 + 19);').
program_line(big, 1434, '  x := x + f110(-(loc[6 mod 8]), 1) mod 7;').
program_line(big, 1435, '  x := x + f110(g3, 1) mod 7;').
program_line(big, 1436, '  y := y - (((x  div 1 + g1) - (loc[5 mod 8]  div 1 + 3))) mod 5;').
program_line(big, 1437, '  x := -(-((75 + 12)));').
program_line(big, 1438, '  g1 := (loc[1 mod 8]  div 1 + -((g3 - 50)));').
program_line(big, 1439, '  tab[(x + 64) mod 64] := (-(56) + -(39));').
program_line(big, 1440, '  return x + y').
program_line(big, 1441, 'end;').
program_line(big, 1442, 'function f114(a, b : int) : int;').
program_line(big, 1443, 'var x, y, k : int;').
program_line(big, 1444, 'var loc : array[8] of int;').
program_line(big, 1445, begin).
program_line(big, 1446, '  x := a; y := b;').
program_line(big, 1447, '  tab[(x + 64) mod 64] := ((23 * g3) + -(y));').
program_line(big, 1448, '  g1 := g3;').
program_line(big, 1449, '  x := (10 * ((90 + 78) + g3));').
program_line(big, 1450, '  x := (-(80) * ((g1  div 1 + g3) + (y  div 1 + g3)));').
program_line(big, 1451, '  return x + y').
program_line(big, 1452, 'end;').
program_line(big, 1453, 'function f115(a, b : int) : int;').
program_line(big, 1454, 'var x, y, k : int;').
program_line(big, 1455, 'var loc : array[8] of int;').
program_line(big, 1456, begin).
program_line(big, 1457, '  x := a; y := b;').
program_line(big, 1458, '  for k := 0 to 3 do begin loc[k] := ((loc[2 mod 8]  div 1 + loc[9 mod 8]) + -(x)); if 72 <= ((58 + g3) - g3) then y := y - (g1) mod 5 else y := y - (y) mod 5 end;').
program_line(big, 1459, '  g1 := (g1 + -((loc[0 mod 8] + loc[6 mod 8])));').
program_line(big, 1460, '  g1 := x;').
program_line(big, 1461, '  if ((y * 4) + loc[5 mod 8]) < (-(g1) - (42 + 6)) and not ((loc[3 mod 8]  div 1 + 45) = 0) then g1 := ((13  div 1 + (g3 + y)) - -(-(51))) else g1 := (loc[4 mod 8] + ((34 + 9) + (46 + loc[5 mod 8])));').
program_line(big, 1462, '  tab[(x + 64) mod 64] := ((11 + 16)  div 1 + (loc[2 mod 8] + g3));').
program_line(big, 1463, '  y := (92 + -((loc[4 mod 8] + y)));').
program_line(big, 1464, '  if -(-(loc[6 mod 8])) > ((loc[3 mod 8] - y) + (loc[9 mod 8] * loc[6 mod 8])) then y := y - (((loc[8 mod 8] - x) - (x * 64))) mod 5 else g1 := -(((loc[6 mod 8] + g3) + (loc[6 mod 8] + g1)));').
program_line(big, 1465, '  return x + y').
program_line(big, 1466, 'end;').
program_line(big, 1467, 'function f116(a, b : int) : int;').
program_line(big, 1468, 'var x, y, k : int;').
program_line(big, 1469, 'var loc : array[8] of int;').
program_line(big, 1470, begin).
program_line(big, 1471, '  x := a; y := b;').
program_line(big, 1472, '  y := y - (loc[2 mod 8]) mod 5;').
program_line(big, 1473, '  if -((x + y)) <= 58 then for k := 0 to 3 do begin loc[k] := (g1 * (46 + x)); x := 13 end else if ((g3 - loc[7 mod 8]) + (54  div 1 + 95)) > (y - -(g3)) then y := y - (((11 + g3) - (g1 - g3))) mod 5 else y := y - (-((g3 + g3))) mod 5;').
program_line(big, 1474, '  if x > -(loc[6 mod 8]) then for k := 0 to 3 do begin loc[k] := (-(x)  div 1 + (g1 + g1)); x := (g3 * (-(g3) - (y + 17))) end else x := x + f113(((g3 + 43)  div 1 + -(g3)), 1) mod 7;').
program_line(big, 1475, '  g1 := (-((loc[4 mod 8] + g3))  div 1 + ((x + 50) + (x + g3)));').
program_line(big, 1476, '  y := ((loc[6 mod 8] + -(g3)) - g3);').
program_line(big, 1477, '  y := ((-(16) - (loc[1 mod 8] - y)) * 15);').
program_line(big, 1478, '  y := y - (-(g3)) mod 5;').
program_line(big, 1479, '  tab[(x + 64) mod 64] := ((g3 + x)  div 1 + (89 + loc[8 mod 8]));').
program_line(big, 1480, '  return x + y').
program_line(big, 1481, 'end;').
program_line(big, 1482, 'function f117(a, b : int) : int;').
program_line(big, 1483, 'var x, y, k : int;').
program_line(big, 1484, 'var loc : array[8] of int;').
program_line(big, 1485, begin).
program_line(big, 1486, '  x := a; y := b;').
program_line(big, 1487, '  tab[(x + 64) mod 64] := (x * (loc[0 mod 8] - y));').
program_line(big, 1488, '  if 87 <= ((loc[7 mod 8] - y) + y) then tab[(x + 64) mod 64] := -((loc[3 mod 8] - 88)) else x := x + f116((-(y) - -(g3)), 1) mod 7;').
program_line(big, 1489, '  tab[(x + 64) mod 64] := ((g3 * loc[6 mod 8]) - (g3 + 27));').
program_line(big, 1490, '  for k := 0 to 3 do begin loc[k] := -((g1 + 64)); g1 := -((-(10)  div 1 + (g1 - 88))) end;').
program_line(big, 1491, '  if (-(x) - g3) <> (g3  div 1 + g3) then y := -(g3) else g1 := (((x  div 1 + loc[9 mod 8]) * (23 + loc[6 mod 8])) + g1);').
program_line(big, 1492, '  y := 86;').
program_line(big, 1493, '  return x + y').
program_line(big, 1494, 'end;').
program_line(big, 1495, 'function f118(a, b : int) : int;').
program_line(big, 1496, 'var x, y, k : int;').
program_line(big, 1497, 'var loc : array[8] of int;').
program_line(big, 1498, begin).
program_line(big, 1499, '  x := a; y := b;').
program_line(big, 1500, '  tab[(x + 64) mod 64] := (-(84) + (12 - loc[8 mod 8]));').
program_line(big, 1501, '  if ((loc[1 mod 8] + loc[2 mod 8]) + (g3 + 88)) > ((loc[8 mod 8]  div 1 + x)  div 1 + (loc[4 mod 8] + 7)) then y := y - (92) mod 5 else for k := 0 to 3 do begin loc[k] := (78 + (y  div 1 + 80)); y := y - (((x * x) - 11)) mod 5 end;').
program_line(big, 1502, '  if ((18  div 1 + g3) + (45 + 13)) <> -(-(57)) and not (78 = 0) then y := g1 else x := x + f116(((loc[9 mod 8] + 69) + (loc[6 mod 8] + g1)), 1) mod 7;').
program_line(big, 1503, '  g1 := ((-(97) - (24  div 1 + g3)) + ((y + x) - g3));').
program_line(big, 1504, '  return x + y').
program_line(big, 1505, 'end;').
program_line(big, 1506, 'function f119(a, b : int) : int;').
program_line(big, 1507, 'var x, y, k : int;').
program_line(big, 1508, 'var loc : array[8] of int;').
program_line(big, 1509, begin).
program_line(big, 1510, '  x := a; y := b;').
program_line(big, 1511, '  if (-(y) + (g3 + loc[1 mod 8])) >= ((x * 68) * (g3 + loc[6 mod 8])) and not (g3 = 0) then if -(6) < g3 then y := (((y + loc[8 mod 8]) + (loc[6 mod 8]  div 1 + g3))  div 1 + ((17 + x) + (8 + x))) else x := 1 else x := x + f116(50, 1) mod 7;').
program_line(big, 1512, '  y := y - ((-(y) - -(g1))) mod 5;').
program_line(big, 1513, '  x := x + f116(-((g1 * loc[8 mod 8])), 1) mod 7;').
program_line(big, 1514, '  y := y - (((g3 + g1) * (g3 - loc[5 mod 8]))) mod 5;').
program_line(big, 1515, '  return x + y').
program_line(big, 1516, 'end;').
program_line(big, 1517, 'function f120(a, b : int) : int;').
program_line(big, 1518, 'var x, y, k : int;').
program_line(big, 1519, 'var loc : array[8] of int;').
program_line(big, 1520, begin).
program_line(big, 1521, '  x := a; y := b;').
program_line(big, 1522, '  y := (((y  div 1 + g3)  div 1 + (64 + x)) - (-(g3) + (g3 * x)));').
program_line(big, 1523, '  tab[(x + 64) mod 64] := (-(loc[8 mod 8]) + (g3 + g1));').
program_line(big, 1524, '  for k := 0 to 3 do begin loc[k] := 71; y := y - (((g3  div 1 + 19) - (42 * loc[5 mod 8]))) mod 5 end;').
program_line(big, 1525, '  g1 := -(-((22  div 1 + 23)));').
program_line(big, 1526, '  g1 := -((-(loc[4 mod 8]) + (loc[9 mod 8]  div 1 + x)));').
program_line(big, 1527, '  for k := 0 to 3 do begin loc[k] := -((g1 + g1)); for k := 0 to 3 do begin loc[k] := x; y := g3 end end;').
program_line(big, 1528, '  x := (((10 - g3) - -(loc[0 mod 8])) - (-(g3) + (loc[4 mod 8]  div 1 + y)));').
program_line(big, 1529, '  return x + y').
program_line(big, 1530, 'end;').
program_line(big, 1531, 'function f121(a, b : int) : int;').
program_line(big, 1532, 'var x, y, k : int;').
program_line(big, 1533, 'var loc : array[8] of int;').
program_line(big, 1534, begin).
program_line(big, 1535, '  x := a; y := b;').
program_line(big, 1536, '  y := y - (12) mod 5;').
program_line(big, 1537, '  x := x + f119(y, 1) mod 7;').
program_line(big, 1538, '  tab[(x + 64) mod 64] := -((g3 - 80));').
program_line(big, 1539, '  if (-(g3) + g3) <= x then for k := 0 to 3 do begin loc[k] := (loc[7 mod 8] * (g3 - 24)); g1 := ((g1 + -(loc[9 mod 8])) * g1) end else if ((97  div 1 + 76)  div 1 + (5  div 1 + g1)) <> (-(45) - (x + loc[3 mod 8])) then y := y - ((-(loc[9 mod 8]) + g1)) mod 5 else y := -((-(g1)  div 1 + (6 + g1)));').
program_line(big, 1540, '  return x + y').
program_line(big, 1541, 'end;').
program_line(big, 1542, 'function f122(a, b : int) : int;').
program_line(big, 1543, 'var x, y, k : int;').
program_line(big, 1544, 'var loc : array[8] of int;').
program_line(big, 1545, begin).
program_line(big, 1546, '  x := a; y := b;').
program_line(big, 1547, '  for k := 0 to 3 do begin loc[k] := ((15 * 43)  div 1 + -(loc[5 mod 8])); y := y - ((81 - -(g3))) mod 5 end;').
program_line(big, 1548, '  tab[(x + 64) mod 64] := ((x - x)  div 1 + (91 + g1));').
program_line(big, 1549, '  g1 := (x - (-(loc[8 mod 8]) + (77 * loc[4 mod 8])));').
program_line(big, 1550, '  x := x + f119((loc[7 mod 8] * (y - 49)), 1) mod 7;').
program_line(big, 1551, '  for k := 0 to 3 do begin loc[k] := g1; for k := 0 to 3 do begin loc[k] := (g3 + (loc[7 mod 8] - g3)); y := y - (((loc[8 mod 8] + g1) + (y + x))) mod 5 end end;').
program_line(big, 1552, '  for k := 0 to 3 do begin loc[k] := x; x := y end;').
program_line(big, 1553, '  return x + y').
program_line(big, 1554, 'end;').
program_line(big, 1555, 'function f123(a, b : int) : int;').
program_line(big, 1556, 'var x, y, k : int;').
program_line(big, 1557, 'var loc : array[8] of int;').
program_line(big, 1558, begin).
program_line(big, 1559, '  x := a; y := b;').
program_line(big, 1560, '  tab[(x + 64) mod 64] := -((g1 + g3));').
program_line(big, 1561, '  tab[(x + 64) mod 64] := ((g3 * y) * (55  div 1 + g1));').
program_line(big, 1562, '  for k := 0 to 3 do begin loc[k] := ((loc[0 mod 8] * y)  div 1 + (x - loc[0 mod 8])); x := x + f122(-(-(x)), 1) mod 7 end;').
program_line(big, 1563, '  y := y - (x) mod 5;').
program_line(big, 1564, '  tab[(x + 64) mod 64] := -((g3  div 1 + x));').
program_line(big, 1565, '  x := x + f122(-((loc[5 mod 8]  div 1 + 48)), 1) mod 7;').
program_line(big, 1566, '  return x + y').
program_line(big, 1567, 'end;').
program_line(big, 1568, 'function f124(a, b : int) : int;').
program_line(big, 1569, 'var x, y, k : int;').
program_line(big, 1570, 'var loc : array[8] of int;').
program_line(big, 1571, begin).
program_line(big, 1572, '  x := a; y := b;').
program_line(big, 1573, '  y := (((loc[6 mod 8] * g3) + x) + ((loc[6 mod 8]  div 1 + 9)  div 1 + (loc[1 mod 8] - g1)));').
program_line(big, 1574, '  x := x + f122(((30 - g3) + (g1 * g3)), 1) mod 7;').
program_line(big, 1575, '  y := (((y - g3) + g1) + 54);').
program_line(big, 1576, '  x := x + f122(((g3 * loc[0 mod 8]) * (y * x)), 1) mod 7;').
program_line(big, 1577, '  g1 := (-((loc[0 mod 8] + g3)) + ((98 * x) + (g3 + loc[6 mod 8])));').
program_line(big, 1578, '  for k := 0 to 3 do begin loc[k] := (-(g3)  div 1 + 29); if (-(g3) - (y + 18)) < x then y := y - (-(-(g3))) mod 5 else y := (((5 * 71) + -(g1))  div 1 + 18) end;').
program_line(big, 1579, '  if 82 = ((x + g1) + -(loc[9 mod 8])) then x := -((g3 + x)) else y := 64;').
program_line(big, 1580, '  return x + y').
program_line(big, 1581, 'end;').
program_line(big, 1582, 'function f125(a, b : int) : int;').
program_line(big, 1583, 'var x, y, k : int;').
program_line(big, 1584, 'var loc : array[8] of int;').
program_line(big, 1585, begin).
program_line(big, 1586, '  x := a; y := b;').
program_line(big, 1587, '  x := -(((loc[1 mod 8]  div 1 + g3) * (61 + 53)));').
program_line(big, 1588, '  y := y - (-((55 - y))) mod 5;').
program_line(big, 1589, '  y := y - ((y + -(92))) mod 5;').
program_line(big, 1590, '  x := -(-((38 - x)));').
program_line(big, 1591, '  x := x + f122(((47 + g3) * (89  div 1 + 24)), 1) mod 7;').
program_line(big, 1592, '  if (42 + (51 + g3)) <> -((g3 + 43)) then y := (78 * (x + (g1 * loc[8 mod 8]))) else for k := 0 to 3 do begin loc[k] := (g1 * (x - g3)); x := -(((loc[9 mod 8] * g1) + (loc[3 mod 8] - y))) end;').
program_line(big, 1593, '  x := -(loc[4 mod 8]);').
program_line(big, 1594, '  return x + y').
program_line(big, 1595, 'end;').
program_line(big, 1596, 'function f126(a, b : int) : int;').
program_line(big, 1597, 'var x, y, k : int;').
program_line(big, 1598, 'var loc : array[8] of int;').
program_line(big, 1599, begin).
program_line(big, 1600, '  x := a; y := b;').
program_line(big, 1601, '  y := y - (((g1 + 36) - -(g3))) mod 5;').
program_line(big, 1602, '  x := x + f125(loc[8 mod 8], 1) mod 7;').
program_line(big, 1603, '  x := g3;').
program_line(big, 1604, '  for k := 0 to 3 do begin loc[k] := (-(g3) + g1); y := (((g1 + loc[1 mod 8])  div 1 + x) * ((loc[9 mod 8] * y) + 23)) end;').
program_line(big, 1605, '  g1 := -(1);').
program_line(big, 1606, '  for k := 0 to 3 do begin loc[k] := (-(g3) - (y  div 1 + loc[6 mod 8])); y := y - (-(x)) mod 5 end;').
program_line(big, 1607, '  for k := 0 to 3 do begin loc[k] := (-(y)  div 1 + (loc[8 mod 8]  div 1 + x)); y := y - ((-(47) + (g1  div 1 + 37))) mod 5 end;').
program_line(big, 1608, '  return x + y').
program_line(big, 1609, 'end;').
program_line(big, 1610, 'function f127(a, b : int) : int;').
program_line(big, 1611, 'var x, y, k : int;').
program_line(big, 1612, 'var loc : array[8] of int;').
program_line(big, 1613, begin).
program_line(big, 1614, '  x := a; y := b;').
program_line(big, 1615, '  y := y - (-(-(1))) mod 5;').
program_line(big, 1616, '  for k := 0 to 3 do begin loc[k] := -(48); x := x + f125(((x - x)  div 1 + (loc[6 mod 8]  div 1 + loc[8 mod 8])), 1) mod 7 end;').
program_line(big, 1617, '  tab[(x + 64) mod 64] := -(g1);').
program_line(big, 1618, '  tab[(x + 64) mod 64] := ((g1 * y) + -(loc[0 mod 8]));').
program_line(big, 1619, '  x := x + f125(-(-(x)), 1) mod 7;').
program_line(big, 1620, '  return x + y').
program_line(big, 1621, 'end;').
program_line(big, 1622, 'function f128(a, b : int) : int;').
program_line(big, 1623, 'var x, y, k : int;').
program_line(big, 1624, 'var loc : array[8] of int;').
program_line(big, 1625, begin).
program_line(big, 1626, '  x := a; y := b;').
program_line(big, 1627, '  y := y - (((y * y) - -(39))) mod 5;').
program_line(big, 1628, '  y := (g1 + ((x  div 1 + 94) - (loc[0 mod 8] + g3)));').
program_line(big, 1629, '  x := x + f125((-(g1) - (loc[9 mod 8] * g3)), 1) mod 7;').
program_line(big, 1630, '  for k := 0 to 3 do begin loc[k] := 75; g1 := (-((73 + loc[8 mod 8])) * ((y  div 1 + loc[2 mod 8]) + (62  div 1 + 48))) end;').
program_line(big, 1631, '  tab[(x + 64) mod 64] := ((56 + 0)  div 1 + (g3 - loc[5 mod 8]));').
program_line(big, 1632, '  g1 := -(((loc[1 mod 8] * 39) * (g3  div 1 + loc[5 mod 8])));').
program_line(big, 1633, '  for k := 0 to 3 do begin loc[k] := ((y + 9) + -(loc[8 mod 8])); tab[(x + 64) mod 64] := (g3 + -(y)) end;').
program_line(big, 1634, '  for k := 0 to 3 do begin loc[k] := 13; tab[(x + 64) mod 64] := ((loc[0 mod 8] + loc[4 mod 8]) + (g1 + y)) end;').
program_line(big, 1635, '  return x + y').
program_line(big, 1636, 'end;').
program_line(big, 1637, 'function f129(a, b : int) : int;').
program_line(big, 1638, 'var x, y, k : int;').
program_line(big, 1639, 'var loc : array[8] of int;').
program_line(big, 1640, begin).
program_line(big, 1641, '  x := a; y := b;').
program_line(big, 1642, '  y := ((-(43)  div 1 + x) + g1);').
program_line(big, 1643, '  y := 23;').
program_line(big, 1644, '  if ((loc[4 mod 8] * 58) * -(loc[9 mod 8])) > (x * (y + 84)) then g1 := 85 else y := y - ((-(x) - -(g3))) mod 5;').
program_line(big, 1645, '  if 73 < loc[0 mod 8] then y := y - (((x - y) - (x - x))) mod 5 else y := y - (((61  div 1 + loc[2 mod 8])  div 1 + (x + x))) mod 5;').
program_line(big, 1646, '  y := y - (((85 + 31) + (g3 + 58))) mod 5;').
program_line(big, 1647, '  return x + y').
program_line(big, 1648, 'end;').
program_line(big, 1649, 'function f130(a, b : int) : int;').
program_line(big, 1650, 'var x, y, k : int;').
program_line(big, 1651, 'var loc : array[8] of int;').
program_line(big, 1652, begin).
program_line(big, 1653, '  x := a; y := b;').
program_line(big, 1654, '  for k := 0 to 3 do begin loc[k] := ((g3 * 12) + (y * 7)); g1 := (-((96 + y)) + ((g1 + x)  div 1 + g1)) end;').
program_line(big, 1655, '  g1 := (x + 25);').
program_line(big, 1656, '  for k := 0 to 3 do begin loc[k] := ((x - loc[5 mod 8]) * (g3  div 1 + 40)); y := y - (-(y)) mod 5 end;').
program_line(big, 1657, '  x := (g3 - -(-(g1)));').
program_line(big, 1658, '  y := y - ((-(g3) - -(g3))) mod 5;').
program_line(big, 1659, '  return x + y').
program_line(big, 1660, 'end;').
program_line(big, 1661, 'function f131(a, b : int) : int;').
program_line(big, 1662, 'var x, y, k : int;').
program_line(big, 1663, 'var loc : array[8] of int;').
program_line(big, 1664, begin).
program_line(big, 1665, '  x := a; y := b;').
program_line(big, 1666, '  if ((x * 49) + (g1 * loc[7 mod 8])) = ((g3 + y) + -(loc[9 mod 8])) then for k := 0 to 3 do begin loc[k] := 8; g1 := x end else y := -(((loc[3 mod 8] + y) * g3));').
program_line(big, 1667, '  if 80 < ((g3 - g1) + -(g3)) and not ((loc[2 mod 8] - 29) = 0) then y := y - (-((y * g3))) mod 5 else if -((loc[3 mod 8] + g1)) <= ((g3 * y) - (y - y)) then g1 := g1 else y := y - ((-(2) + (x  div 1 + y))) mod 5;').
program_line(big, 1668, '  g1 := (((x + y) - (x  div 1 + g1)) + ((y - 20)  div 1 + (g1 + loc[0 mod 8])));').
program_line(big, 1669, '  for k := 0 to 3 do begin loc[k] := ((g1 + g3)  div 1 + (loc[9 mod 8] - y)); x := x + f128(-(32), 1) mod 7 end;').
program_line(big, 1670, '  if -((loc[5 mod 8] + g3)) = y and not ((g3  div 1 + y) = 0) then x := x + f128(((g3  div 1 + y) + g3), 1) mod 7 else g1 := -(((68 * 29) + -(loc[5 mod 8])));').
program_line(big, 1671, '  if 90 >= ((g3 + x)  div 1 + -(y)) then if (g1 + (y + y)) > (-(x)  div 1 + (51 * g3)) then y := y - ((-(58) - (loc[5 mod 8] + x))) mod 5 else x := -(x) else y := -(((0  div 1 + g1) + -(76)));').
program_line(big, 1672, '  return x + y').
program_line(big, 1673, 'end;').
program_line(big, 1674, 'function f132(a, b : int) : int;').
program_line(big, 1675, 'var x, y, k : int;').
program_line(big, 1676, 'var loc : array[8] of int;').
program_line(big, 1677, begin).
program_line(big, 1678, '  x := a; y := b;').
program_line(big, 1679, '  if ((loc[3 mod 8] + 10) + x) < (g3 + (56 * g1)) then for k := 0 to 3 do begin loc[k] := ((g3 - y)  div 1 + (loc[2 mod 8] * 62)); g1 := (-((loc[6 mod 8] + loc[7 mod 8])) * 9) end else tab[(x + 64) mod 64] := ((loc[7 mod 8] + loc[0 mod 8]) - -(31));').
program_line(big, 1680, '  for k := 0 to 3 do begin loc[k] := y; y := y - (-(loc[7 mod 8])) mod 5 end;').
program_line(big, 1681, '  x := x + f131((g3 + 77), 1) mod 7;').
program_line(big, 1682, '  y := -(((14  div 1 + g3) + g3));').
program_line(big, 1683, '  x := x + f131(-(-(y)), 1) mod 7;').
program_line(big, 1684, '  if ((g1 * g3)  div 1 + loc[0 mod 8]) <> x then for k := 0 to 3 do begin loc[k] := ((loc[3 mod 8] + g3) + y); x := -(((g3 * y) - (y  div 1 + 79))) end else if (-(y) - -(11)) > 51 and not (17 = 0) then g1 := (((g3 + g1) * (78 + 94)) + (y - (29 + loc[2 mod 8]))) else y := y - (((loc[6 mod 8] - g3) * x)) mod 5;').
program_line(big, 1685, '  for k := 0 to 3 do begin loc[k] := (g1 + 57); if (g1  div 1 + -(g3)) = -(y) then tab[(x + 64) mod 64] := y else y := y - ((loc[6 mod 8] + -(g1))) mod 5 end;').
program_line(big, 1686, '  y := (-((46  div 1 + y))  div 1 + ((g3 * loc[5 mod 8]) + g3));').
program_line(big, 1687, '  return x + y').
program_line(big, 1688, 'end;').
program_line(big, 1689, 'function f133(a, b : int) : int;').
program_line(big, 1690, 'var x, y, k : int;').
program_line(big, 1691, 'var loc : array[8] of int;').
program_line(big, 1692, begin).
program_line(big, 1693, '  x := a; y := b;').
program_line(big, 1694, '  if ((g3 - loc[5 mod 8]) - (g1 + 30)) < ((loc[0 mod 8] * g1) - -(61)) then x := -(-(x)) else x := -((x + y));').
program_line(big, 1695, '  x := (((21 + x) - (x + loc[7 mod 8])) + ((g1 - g1) + (g3  div 1 + 6)));').
program_line(big, 1696, '  if (g3 * (y + 66)) > ((78  div 1 + 84) - (6  div 1 + y)) then x := ((31 + (loc[1 mod 8] * loc[4 mod 8])) + -((2 + x))) else y := (((loc[3 mod 8] + 96)  div 1 + (loc[8 mod 8] + loc[5 mod 8])) + (-(71)  div 1 + (loc[7 mod 8] + 86)));').
program_line(big, 1697, '  x := ((g1 + loc[9 mod 8]) * ((y  div 1 + 38) + (x - y)));').
program_line(big, 1698, '  return x + y').
program_line(big, 1699, 'end;').
program_line(big, 1700, 'function f134(a, b : int) : int;').
program_line(big, 1701, 'var x, y, k : int;').
program_line(big, 1702, 'var loc : array[8] of int;').
program_line(big, 1703, begin).
program_line(big, 1704, '  x := a; y := b;').
program_line(big, 1705, '  tab[(x + 64) mod 64] := ((g3 + g1) + (y + g3));').
program_line(big, 1706, '  y := y - (y) mod 5;').
program_line(big, 1707, '  x := ((y + (loc[9 mod 8]  div 1 + loc[0 mod 8])) + 74);').
program_line(big, 1708, '  for k := 0 to 3 do begin loc[k] := x; tab[(x + 64) mod 64] := ((19  div 1 + 29) + 88) end;').
program_line(big, 1709, '  return x + y').
program_line(big, 1710, 'end;').
program_line(big, 1711, 'function f135(a, b : int) : int;').
program_line(big, 1712, 'var x, y, k : int;').
program_line(big, 1713, 'var loc : array[8] of int;').
program_line(big, 1714, begin).
program_line(big, 1715, '  x := a; y := b;').
program_line(big, 1716, '  if (g3 * (y  div 1 + loc[3 mod 8])) < (y  div 1 + -(loc[7 mod 8])) and not ((loc[5 mod 8] + g1) = 0) then tab[(x + 64) mod 64] := (-(y)  div 1 + (9 + 26)) else tab[(x + 64) mod 64] := -(loc[7 mod 8]);').
program_line(big, 1717, '  if ((g1 + x) + (14 + loc[0 mod 8])) > -(g3) then x := x + f134(-(-(y)), 1) mod 7 else y := y - (((g1 + loc[6 mod 8])  div 1 + (g3 * g3))) mod 5;').
program_line(big, 1718, '  tab[(x + 64) mod 64] := -(-(loc[4 mod 8]));').
program_line(big, 1719, '  for k := 0 to 3 do begin loc[k] := g3; x := 52 end;').
program_line(big, 1720, '  tab[(x + 64) mod 64] := 49;').
program_line(big, 1721, '  g1 := (((72  div 1 + loc[7 mod 8]) * (g3 + loc[6 mod 8])) * (y + (85 * y)));').
program_line(big, 1722, '  tab[(x + 64) mod 64] := -((68 + 97));').
program_line(big, 1723, '  for k := 0 to 3 do begin loc[k] := -((44 - 75)); g1 := (((x + y) + 62)  div 1 + 18) end;').
program_line(big, 1724, '  return x + y').
program_line(big, 1725, 'end;').
program_line(big, 1726, 'function f136(a, b : int) : int;').
program_line(big, 1727, 'var x, y, k : int;').
program_line(big, 1728, 'var loc : array[8] of int;').
program_line(big, 1729, begin).
program_line(big, 1730, '  x := a; y := b;').
program_line(big, 1731, '  y := y - (g3) mod 5;').
program_line(big, 1732, '  tab[(x + 64) mod 64] := ((loc[9 mod 8] - x)  div 1 + (73 + y));').
program_line(big, 1733, '  y := ((42 * -(94)) * (-(g3) - (g1 + y)));').
program_line(big, 1734, '  for k := 0 to 3 do begin loc[k] := -((g1 - loc[0 mod 8])); y := y - (((g1 + y) - (g3  div 1 + loc[6 mod 8]))) mod 5 end;').
program_line(big, 1735, '  g1 := ((-(68) + (y - 72))  div 1 + -((g3 + g3)));').
program_line(big, 1736, '  return x + y').
program_line(big, 1737, 'end;').
program_line(big, 1738, 'function f137(a, b : int) : int;').
program_line(big, 1739, 'var x, y, k : int;').
program_line(big, 1740, 'var loc : array[8] of int;').
program_line(big, 1741, begin).
program_line(big, 1742, '  x := a; y := b;').
program_line(big, 1743, '  tab[(x + 64) mod 64] := (53 + (23 + y));').
program_line(big, 1744, '  x := -(((loc[9 mod 8] - x) * 63));').
program_line(big, 1745, '  x := x + f134(((x * 72) - (loc[5 mod 8] + g3)), 1) mod 7;').
program_line(big, 1746, '  if 86 > 67 then x := x + f134((g1 + (21 * 45)), 1) mod 7 else for k := 0 to 3 do begin loc[k] := (-(10) + -(y)); y := y - (((x * 37)  div 1 + -(58))) mod 5 end;').
program_line(big, 1747, '  if -((x - 39)) > -((75 + 91)) and not ((g3 - 52) = 0) then y := y - (37) mod 5 else y := y - ((-(g3) + (24 + x))) mod 5;').
program_line(big, 1748, '  if -(-(g3)) = g1 then if (-(x) - (y + g3)) < -((g3 - 93)) then x := (((loc[6 mod 8] + 58)  div 1 + (g3 - 79)) - ((g3 + 74) + (loc[4 mod 8] + 45))) else tab[(x + 64) mod 64] := ((loc[0 mod 8] * g3)  div 1 + (0 * g3)) else y := (-((x + x)) + y);').
program_line(big, 1749, '  y := y - ((g3 + (g3 - 80))) mod 5;').
program_line(big, 1750, '  tab[(x + 64) mod 64] := (-(57) * (53 + y));').
program_line(big, 1751, '  return x + y').
program_line(big, 1752, 'end;').
program_line(big, 1753, 'function f138(a, b : int) : int;').
program_line(big, 1754, 'var x, y, k : int;').
program_line(big, 1755, 'var loc : array[8] of int;').
program_line(big, 1756, begin).
program_line(big, 1757, '  x := a; y := b;').
program_line(big, 1758, '  for k := 0 to 3 do begin loc[k] := (-(x) + (80 + 63)); y := (7 - (g1 + (78 * g3))) end;').
program_line(big, 1759, '  g1 := -(y);').
program_line(big, 1760, '  x := -(g3);').
program_line(big, 1761, '  if ((62 + loc[3 mod 8]) * (y + 81)) = -(77) and not ((g1 - 52) = 0) then if -((42 + x)) <= loc[4 mod 8] then tab[(x + 64) mod 64] := (g3 + (82 * g1)) else y := y - ((6 - loc[1 mod 8])) mod 5 else tab[(x + 64) mod 64] := ((33 * 1)  div 1 + (60  div 1 + x));').
program_line(big, 1762, '  x := (-((99 + g1)) + ((g3 + 44) + (loc[6 mod 8] + g3)));').
program_line(big, 1763, '  g1 := g1;').
program_line(big, 1764, '  return x + y').
program_line(big, 1765, 'end;').
program_line(big, 1766, 'function f139(a, b : int) : int;').
program_line(big, 1767, 'var x, y, k : int;').
program_line(big, 1768, 'var loc : array[8] of int;').
program_line(big, 1769, begin).
program_line(big, 1770, '  x := a; y := b;').
program_line(big, 1771, '  x := ((-(y)  div 1 + (g1 + g1))  div 1 + ((x + 58) + 64));').
program_line(big, 1772, '  y := y - ((-(g1)  div 1 + (g1 + g3))) mod 5;').
program_line(big, 1773, '  tab[(x + 64) mod 64] := (g1 + (68 - loc[9 mod 8]));').
program_line(big, 1774, '  y := ((-(45) - (g3 + y))  div 1 + (-(73) + -(g1)));').
program_line(big, 1775, '  tab[(x + 64) mod 64] := -(86);').
program_line(big, 1776, '  for k := 0 to 3 do begin loc[k] := ((g3 * 89) * (x - 68)); if y >= (loc[5 mod 8] + -(10)) and not (y = 0) then g1 := (loc[5 mod 8] - ((loc[0 mod 8] + y)  div 1 + (50 + loc[2 mod 8]))) else tab[(x + 64) mod 64] := ((91 - y) - (x * loc[3 mod 8])) end;').
program_line(big, 1777, '  tab[(x + 64) mod 64] := x;').
program_line(big, 1778, '  if ((g1 - x) + 75) <= -(-(g3)) then if 14 <> 84 and not (-(g3) = 0) then y := y - ((g3 * -(78))) mod 5 else tab[(x + 64) mod 64] := ((loc[7 mod 8] + x)  div 1 + (g1  div 1 + y)) else tab[(x + 64) mod 64] := -((loc[7 mod 8] + y));').
program_line(big, 1779, '  return x + y').
program_line(big, 1780, 'end;').
program_line(big, 1781, 'function f140(a, b : int) : int;').
program_line(big, 1782, 'var x, y, k : int;').
program_line(big, 1783, 'var loc : array[8] of int;').
program_line(big, 1784, begin).
program_line(big, 1785, '  x := a; y := b;').
program_line(big, 1786, '  y := y - (((99 * 40) * (loc[0 mod 8]  div 1 + loc[7 mod 8]))) mod 5;').
program_line(big, 1787, '  g1 := -((43  div 1 + (loc[2 mod 8] * 38)));').
program_line(big, 1788, '  y := loc[9 mod 8];').
program_line(big, 1789, '  x := (y + 50);').
program_line(big, 1790, '  if ((g1 * 5) * (74  div 1 + 85)) > (75 + g1) and not (-(y) = 0) then y := y - (((x * 2) * 20)) mod 5 else for k := 0 to 3 do begin loc[k] := -(g1); y := ((-(30) + (g3 * 32)) + y) end;').
program_line(big, 1791, '  return x + y').
program_line(big, 1792, 'end;').
program_line(big, 1793, 'function f141(a, b : int) : int;').
program_line(big, 1794, 'var x, y, k : int;').
program_line(big, 1795, 'var loc : array[8] of int;').
program_line(big, 1796, begin).
program_line(big, 1797, '  x := a; y := b;').
program_line(big, 1798, '  for k := 0 to 3 do begin loc[k] := ((47 + 6) - -(62)); g1 := y end;').
program_line(big, 1799, '  if ((y + g3) + (x + g3)) > -((g1 - g3)) and not ((75 + loc[8 mod 8]) = 0) then x := ((6 + (33 + loc[2 mod 8])) - -((g1  div 1 + 74))) else for k := 0 to 3 do begin loc[k] := x; g1 := (((g3 * g3) - (y - loc[0 mod 8])) + ((26 * 54)  div 1 + (19 + loc[3 mod 8]))) end;').
program_line(big, 1800, '  x := x + f140(((75  div 1 + x) * (98 + 35)), 1) mod 7;').
program_line(big, 1801, '  x := 2;').
program_line(big, 1802, '  x := x + f140(((94  div 1 + y) + (loc[8 mod 8]  div 1 + loc[4 mod 8])), 1) mod 7;').
program_line(big, 1803, '  y := y - ((y - loc[9 mod 8])) mod 5;').
program_line(big, 1804, '  return x + y').
program_line(big, 1805, 'end;').
program_line(big, 1806, 'function f142(a, b : int) : int;').
program_line(big, 1807, 'var x, y, k : int;').
program_line(big, 1808, 'var loc : array[8] of int;').
program_line(big, 1809, begin).
program_line(big, 1810, '  x := a; y := b;').
program_line(big, 1811, '  if g3 < ((y + g3) - -(g3)) then x := ((-(y) - x) + -((91 + g1))) else x := ((-(y)  div 1 + (60 - g1)) + ((y + loc[1 mod 8]) - (loc[9 mod 8] - g3)));').
program_line(big, 1812, '  x := (((y * 47) + 58) + loc[1 mod 8]);').
program_line(big, 1813, '  for k := 0 to 3 do begin loc[k] := ((y + 97)  div 1 + (71 + g1)); tab[(x + 64) mod 64] := 11 end;').
program_line(big, 1814, '  x := -(((loc[3 mod 8] - g3) * g3));').
program_line(big, 1815, '  if -(-(35)) > ((loc[5 mod 8] - x) + 29) then x := x + f140(x, 1) mod 7 else y := -((38 + loc[6 mod 8]));').
program_line(big, 1816, '  y := y - (((y + loc[1 mod 8]) + -(g3))) mod 5;').
program_line(big, 1817, '  return x + y').
program_line(big, 1818, 'end;').
program_line(big, 1819, 'function f143(a, b : int) : int;').
program_line(big, 1820, 'var x, y, k : int;').
program_line(big, 1821, 'var loc : array[8] of int;').
program_line(big, 1822, begin).
program_line(big, 1823, '  x := a; y := b;').
program_line(big, 1824, '  if -((g3 + x)) >= -(-(g1)) and not ((loc[2 mod 8] + 93) = 0) then y := 75 else x := -(-((loc[9 mod 8] - 91)));').
program_line(big, 1825, '  y := y - (-(-(loc[0 mod 8]))) mod 5;').
program_line(big, 1826, '  y := g3;').
program_line(big, 1827, '  x := x + f140(((74  div 1 + g1)  div 1 + (24  div 1 + g1)), 1) mod 7;').
program_line(big, 1828, '  y := y - (x) mod 5;').
program_line(big, 1829, '  if (85 * (29 - 52)) <> (-(50) * (x - x)) and not (-(g1) = 0) then y := 95 else if ((4 + g3) + (73 + 47)) >= (loc[0 mod 8]  div 1 + (88  div 1 + loc[7 mod 8])) then g1 := 73 else tab[(x + 64) mod 64] := ((20 + 55) * (g1 - g3));').
program_line(big, 1830, '  return x + y').
program_line(big, 1831, 'end;').
program_line(big, 1832, 'function f144(a, b : int) : int;').
program_line(big, 1833, 'var x, y, k : int;').
program_line(big, 1834, 'var loc : array[8] of int;').
program_line(big, 1835, begin).
program_line(big, 1836, '  x := a; y := b;').
program_line(big, 1837, '  for k := 0 to 3 do begin loc[k] := (-(g1) - (x * g1)); if 45 < ((15 - g1) + x) then x := (((16 + 74) - (29 + x)) * x) else y := y - (-((g1 + 2))) mod 5 end;').
program_line(big, 1838, '  if (7 - (y * 14)) < ((22 - loc[0 mod 8]) + (y - g3)) then tab[(x + 64) mod 64] := -(g1) else if g3 <> ((40 + y) + loc[5 mod 8]) and not ((g3 + loc[2 mod 8]) = 0) then g1 := x else g1 := (-((y + g3)) + (37 - (g3 + loc[9 mod 8])));').
program_line(big, 1839, '  if ((80 + 43) * loc[0 mod 8]) < (g1  div 1 + (x  div 1 + g1)) then y := y - (((95  div 1 + y) + -(g3))) mod 5 else tab[(x + 64) mod 64] := g3;').
program_line(big, 1840, '  if 54 > ((g3 - g3) + g3) then for k := 0 to 3 do begin loc[k] := (-(loc[0 mod 8])  div 1 + 70); tab[(x + 64) mod 64] := (-(y) + -(43)) end else x := x + f143(-(y), 1) mod 7;').
program_line(big, 1841, '  y := y - ((y * (34 - y))) mod 5;').
program_line(big, 1842, '  y := y - (26) mod 5;').
program_line(big, 1843, '  return x + y').
program_line(big, 1844, 'end;').
program_line(big, 1845, 'function f145(a, b : int) : int;').
program_line(big, 1846, 'var x, y, k : int;').
program_line(big, 1847, 'var loc : array[8] of int;').
program_line(big, 1848, begin).
program_line(big, 1849, '  x := a; y := b;').
program_line(big, 1850, '  if ((g3 - 24) * x) <= ((g3 * x) + loc[4 mod 8]) then y := -(((x - g3) - (g3  div 1 + g3))) else for k := 0 to 3 do begin loc[k] := (-(loc[7 mod 8]) * (g1 + y)); tab[(x + 64) mod 64] := ((y  div 1 + 99) + -(63)) end;').
program_line(big, 1851, '  tab[(x + 64) mod 64] := (g3  div 1 + (12 + g1));').
program_line(big, 1852, '  for k := 0 to 3 do begin loc[k] := ((g3 - x) + g1); y := y - (-(47)) mod 5 end;').
program_line(big, 1853, '  y := (((25  div 1 + g3) + (y * 41)) * ((y + 28) * (29 + g1)));').
program_line(big, 1854, '  y := y - (((loc[9 mod 8] - loc[8 mod 8]) + (g3 * loc[8 mod 8]))) mod 5;').
program_line(big, 1855, '  for k := 0 to 3 do begin loc[k] := ((28 + g1)  div 1 + -(38)); y := 95 end;').
program_line(big, 1856, '  y := -(80);').
program_line(big, 1857, '  return x + y').
program_line(big, 1858, 'end;').
program_line(big, 1859, 'function f146(a, b : int) : int;').
program_line(big, 1860, 'var x, y, k : int;').
program_line(big, 1861, 'var loc : array[8] of int;').
program_line(big, 1862, begin).
program_line(big, 1863, '  x := a; y := b;').
program_line(big, 1864, '  tab[(x + 64) mod 64] := -((5  div 1 + x));').
program_line(big, 1865, '  x := x + f143((-(82) - (g3 + g3)), 1) mod 7;').
program_line(big, 1866, '  g1 := -(((loc[0 mod 8] + g3) - (g3 + g3)));').
program_line(big, 1867, '  x := 39;').
program_line(big, 1868, '  y := ((-(13) + (88  div 1 + g1)) * (-(g1) + (x + g1)));').
program_line(big, 1869, '  if (-(x) * (g3 + g1)) <> -((y + 35)) then x := 24 else if -(g3) <> ((x * loc[5 mod 8]) + (y  div 1 + loc[3 mod 8])) then tab[(x + 64) mod 64] := -((g3  div 1 + 60)) else y := y - (((g3 - 47) - (g3 + loc[6 mod 8]))) mod 5;').
program_line(big, 1870, '  return x + y').
program_line(big, 1871, 'end;').
program_line(big, 1872, 'function f147(a, b : int) : int;').
program_line(big, 1873, 'var x, y, k : int;').
program_line(big, 1874, 'var loc : array[8] of int;').
program_line(big, 1875, begin).
program_line(big, 1876, '  x := a; y := b;').
program_line(big, 1877, '  x := x + f146((-(58) + (g1 - loc[4 mod 8])), 1) mod 7;').
program_line(big, 1878, '  y := y - (82) mod 5;').
program_line(big, 1879, '  y := y - ((-(24) - -(x))) mod 5;').
program_line(big, 1880, '  for k := 0 to 3 do begin loc[k] := (88 + (loc[8 mod 8]  div 1 + 92)); tab[(x + 64) mod 64] := (-(7) + (46  div 1 + 37)) end;').
program_line(big, 1881, '  x := (25 - ((18 * 28) + -(g3)));').
program_line(big, 1882, '  return x + y').
program_line(big, 1883, 'end;').
program_line(big, 1884, 'function f148(a, b : int) : int;').
program_line(big, 1885, 'var x, y, k : int;').
program_line(big, 1886, 'var loc : array[8] of int;').
program_line(big, 1887, begin).
program_line(big, 1888, '  x := a; y := b;').
program_line(big, 1889, '  y := (((19 + loc[6 mod 8]) + (11 - 39))  div 1 + ((12 * loc[7 mod 8]) + (g3 * loc[7 mod 8])));').
program_line(big, 1890, '  x := 74;').
program_line(big, 1891, '  y := y - (((39 + 64)  div 1 + g3)) mod 5;').
program_line(big, 1892, '  if ((93 + g1)  div 1 + loc[2 mod 8]) > ((33 * loc[2 mod 8]) + (loc[9 mod 8] - x)) then tab[(x + 64) mod 64] := -((g1 - g1)) else g1 := 74;').
program_line(big, 1893, '  for k := 0 to 3 do begin loc[k] := -(loc[3 mod 8]); x := x + f146((-(g1) + (y * g1)), 1) mod 7 end;').
program_line(big, 1894, '  return x + y').
program_line(big, 1895, 'end;').
program_line(big, 1896, 'function f149(a, b : int) : int;').
program_line(big, 1897, 'var x, y, k : int;').
program_line(big, 1898, 'var loc : array[8] of int;').
program_line(big, 1899, begin).
program_line(big, 1900, '  x := a; y := b;').
program_line(big, 1901, '  x := (-((g3 - 14))  div 1 + loc[7 mod 8]);').
program_line(big, 1902, '  for k := 0 to 3 do begin loc[k] := (g1 + (22  div 1 + y)); for k := 0 to 3 do begin loc[k] := -((12 + g1)); y := y - (((68  div 1 + g3) + (30 + loc[8 mod 8]))) mod 5 end end;').
program_line(big, 1903, '  x := x + f146((-(g3) * (g3  div 1 + g3)), 1) mod 7;').
program_line(big, 1904, '  y := y - (g1) mod 5;').
program_line(big, 1905, '  if loc[0 mod 8] >= ((y + loc[7 mod 8]) + x) then y := (((x + 13) - (loc[9 mod 8] - loc[9 mod 8])) + ((93  div 1 + y) + (51 - g3))) else y := y - ((-(46) + -(50))) mod 5;').
program_line(big, 1906, '  g1 := -(((g3  div 1 + y) - (x + g1)));').
program_line(big, 1907, '  x := x + f146(((loc[2 mod 8]  div 1 + x) + (79 * x)), 1) mod 7;').
program_line(big, 1908, '  return x + y').
program_line(big, 1909, 'end;').
program_line(big, 1910, 'function f150(a, b : int) : int;').
program_line(big, 1911, 'var x, y, k : int;').
program_line(big, 1912, 'var loc : array[8] of int;').
program_line(big, 1913, begin).
program_line(big, 1914, '  x := a; y := b;').
program_line(big, 1915, '  tab[(x + 64) mod 64] := ((g3 - 7) + (g3 - 14));').
program_line(big, 1916, '  if x < ((g1 + g3)  div 1 + -(g3)) and not (-(g1) = 0) then g1 := -(((g1 * loc[7 mod 8]) + (g3 * x))) else x := ((-(x) + (77 + 73))  div 1 + ((x + x) + (loc[7 mod 8] + 3)));').
program_line(big, 1917, '  x := x + f149(g3, 1) mod 7;').
program_line(big, 1918, '  x := x + f149((-(y) * loc[9 mod 8]), 1) mod 7;').
program_line(big, 1919, '  y := y - ((-(g3) * (x + g3))) mod 5;').
program_line(big, 1920, '  return x + y').
program_line(big, 1921, 'end;').
program_line(big, 1922, 'function f151(a, b : int) : int;').
program_line(big, 1923, 'var x, y, k : int;').
program_line(big, 1924, 'var loc : array[8] of int;').
program_line(big, 1925, begin).
program_line(big, 1926, '  x := a; y := b;').
program_line(big, 1927, '  g1 := (-(g1) + loc[7 mod 8]);').
program_line(big, 1928, '  if -((loc[5 mod 8] - y)) > 9 and not ((y + x) = 0) then x := (x - (y * (y + g3))) else y := y - (((x * 53) - (58 * g1))) mod 5;').
program_line(big, 1929, '  tab[(x + 64) mod 64] := (g1 + 11);').
program_line(big, 1930, '  g1 := (loc[9 mod 8] * ((x + y) - (94 + y)));').
program_line(big, 1931, '  x := x + f149((-(3) * (g3 + 2)), 1) mod 7;').
program_line(big, 1932, '  y := y;').
program_line(big, 1933, '  g1 := ((-(66) * (g1 - y)) + (-(52)  div 1 + x));').
program_line(big, 1934, '  if 84 <> ((20  div 1 + loc[2 mod 8])  div 1 + (25 - g3)) then if -((g3 + y)) <> -((g1 * loc[2 mod 8])) then tab[(x + 64) mod 64] := -((g1 + loc[9 mod 8])) else y := y - ((g1 * g3)) mod 5 else for k := 0 to 3 do begin loc[k] := y; y := (g3 + ((x  div 1 + x) + (loc[4 mod 8] + x))) end;').
program_line(big, 1935, '  return x + y').
program_line(big, 1936, 'end;').
program_line(big, 1937, 'function f152(a, b : int) : int;').
program_line(big, 1938, 'var x, y, k : int;').
program_line(big, 1939, 'var loc : array[8] of int;').
program_line(big, 1940, begin).
program_line(big, 1941, '  x := a; y := b;').
program_line(big, 1942, '  tab[(x + 64) mod 64] := ((g1 * 0) + -(x));').
program_line(big, 1943, '  for k := 0 to 3 do begin loc[k] := (-(96) * -(g3)); g1 := 65 end;').
program_line(big, 1944, '  for k := 0 to 3 do begin loc[k] := (-(42) - (61 + loc[0 mod 8])); g1 := (((g3 + 57)  div 1 + -(56)) * ((1 * loc[7 mod 8]) + -(15))) end;').
program_line(big, 1945, '  y := y - ((-(g3) - (45 - g3))) mod 5;').
program_line(big, 1946, '  for k := 0 to 3 do begin loc[k] := ((x * 48) + g1); y := y - (((loc[1 mod 8] + x) + (g1 - g3))) mod 5 end;').
program_line(big, 1947, '  if -(loc[8 mod 8]) <= -((g3 + g3)) then y := y - (((g3 + y) - (18 + 32))) mod 5 else for k := 0 to 3 do begin loc[k] := ((55  div 1 + y) + (loc[8 mod 8] - g1)); y := y - (10) mod 5 end;').
program_line(big, 1948, '  g1 := -(-((x + 44)));').
program_line(big, 1949, '  tab[(x + 64) mod 64] := ((86 - g3) - -(4));').
program_line(big, 1950, '  return x + y').
program_line(big, 1951, 'end;').
program_line(big, 1952, 'function f153(a, b : int) : int;').
program_line(big, 1953, 'var x, y, k : int;').
program_line(big, 1954, 'var loc : array[8] of int;').
program_line(big, 1955, begin).
program_line(big, 1956, '  x := a; y := b;').
program_line(big, 1957, '  y := (((y * loc[7 mod 8]) + -(loc[0 mod 8])) + 21);').
program_line(big, 1958, '  x := (((21 - 23) * (x + loc[4 mod 8]))  div 1 + (-(74) + (g3 + 36)));').
program_line(big, 1959, '  g1 := -(-(y));').
program_line(big, 1960, '  tab[(x + 64) mod 64] := (-(loc[3 mod 8])  div 1 + y);').
program_line(big, 1961, '  return x + y').
program_line(big, 1962, 'end;').
program_line(big, 1963, 'function f154(a, b : int) : int;').
program_line(big, 1964, 'var x, y, k : int;').
program_line(big, 1965, 'var loc : array[8] of int;').
program_line(big, 1966, begin).
program_line(big, 1967, '  x := a; y := b;').
program_line(big, 1968, '  x := x + f152((8 + (loc[8 mod 8] + 30)), 1) mod 7;').
program_line(big, 1969, '  if -((y * y)) < -(g1) and not ((77  div 1 + g3) = 0) then x := (((g3 - loc[4 mod 8]) * -(87)) + -(g3)) else tab[(x + 64) mod 64] := ((loc[8 mod 8] * 95) - (15 + 92));').
program_line(big, 1970, '  if -((x - 77)) = ((y * g3) * -(g1)) then if x <> (g1 - (x + y)) and not ((54 + 37) = 0) then y := y - (((g3 + y) * (g3 + x))) mod 5 else y := (34 * x) else y := y - ((-(g3) - -(76))) mod 5;').
program_line(big, 1971, '  x := g3;').
program_line(big, 1972, '  x := x + f152(((g3 - y)  div 1 + (y + y)), 1) mod 7;').
program_line(big, 1973, '  y := y - (-((y - 17))) mod 5;').
program_line(big, 1974, '  x := x + f152((y - (g1 + 82)), 1) mod 7;').
program_line(big, 1975, '  return x + y').
program_line(big, 1976, 'end;').
program_line(big, 1977, 'function f155(a, b : int) : int;').
program_line(big, 1978, 'var x, y, k : int;').
program_line(big, 1979, 'var loc : array[8] of int;').
program_line(big, 1980, begin).
program_line(big, 1981, '  x := a; y := b;').
program_line(big, 1982, '  x := -(((y + 49) * (loc[6 mod 8] - x)));').
program_line(big, 1983, '  y := y - (((g3 + g3) + (g3 + x))) mod 5;').
program_line(big, 1984, '  y := y - (((g1 - loc[4 mod 8]) + (x + 96))) mod 5;').
program_line(big, 1985, '  if 88 <> ((89 - 36) + -(loc[2 mod 8])) and not ((loc[2 mod 8]  div 1 + g1) = 0) then for k := 0 to 3 do begin loc[k] := (-(y) + -(g1)); y := -(((x + 1) * (loc[6 mod 8] + g3))) end else for k := 0 to 3 do begin loc[k] := ((y + x)  div 1 + (loc[0 mod 8] + loc[3 mod 8])); g1 := (-((79 + x)) + (g1 + (loc[0 mod 8] + g3))) end;').
program_line(big, 1986, '  if ((73 - loc[0 mod 8]) * (g1 * g3)) < x then tab[(x + 64) mod 64] := (-(22) + (61 * x)) else y := y - (((loc[5 mod 8] * y) * (54  div 1 + 15))) mod 5;').
program_line(big, 1987, '  if ((g3 * y) + g1) = ((32 - loc[8 mod 8]) + (y - loc[3 mod 8])) then for k := 0 to 3 do begin loc[k] := -((loc[5 mod 8]  div 1 + g3)); y := y - (-((y - loc[2 mod 8]))) mod 5 end else x := x + f152(((g3 + y) + 84), 1) mod 7;').
program_line(big, 1988, '  y := y - (((5  div 1 + 4) - -(96))) mod 5;').
program_line(big, 1989, '  x := x + f152(-(x), 1) mod 7;').
program_line(big, 1990, '  return x + y').
program_line(big, 1991, 'end;').
program_line(big, 1992, 'function f156(a, b : int) : int;').
program_line(big, 1993, 'var x, y, k : int;').
program_line(big, 1994, 'var loc : array[8] of int;').
program_line(big, 1995, begin).
program_line(big, 1996, '  x := a; y := b;').
program_line(big, 1997, '  if x > (-(g1) + (46  div 1 + 47)) then x := (g3  div 1 + ((y - 29) + -(y))) else y := y;').
program_line(big, 1998, '  x := (-((7  div 1 + g3)) + ((g3 * x) + (loc[2 mod 8] + loc[7 mod 8])));').
program_line(big, 1999, '  if -((y  div 1 + 25)) > ((g3 + g3)  div 1 + (91 * g3)) then y := y - (g3) mod 5 else if ((g1 + g1) * (73 - x)) <= -((loc[0 mod 8]  div 1 + g3)) then x := (((46  div 1 + loc[1 mod 8]) + g1) * 9) else y := y - (((g1 + y) + x)) mod 5;').
program_line(big, 2000, '  for k := 0 to 3 do begin loc[k] := ((7 + g1) - -(y)); y := -(((63 - 9) - (loc[6 mod 8] * 56))) end;').
program_line(big, 2001, '  x := x + f155((-(g1) * (87 * loc[3 mod 8])), 1) mod 7;').
program_line(big, 2002, '  if (x  div 1 + x) <= (y - (g3 + g3)) then for k := 0 to 3 do begin loc[k] := loc[5 mod 8]; y := -((-(g3) + (29 * x))) end else for k := 0 to 3 do begin loc[k] := ((42 * g1)  div 1 + -(y)); y := (65  div 1 + -(-(x))) end;').
program_line(big, 2003, '  return x + y').
program_line(big, 2004, 'end;').
program_line(big, 2005, 'function f157(a, b : int) : int;').
program_line(big, 2006, 'var x, y, k : int;').
program_line(big, 2007, 'var loc : array[8] of int;').
program_line(big, 2008, begin).
program_line(big, 2009, '  x := a; y := b;').
program_line(big, 2010, '  if ((92 - y) * (g3 + x)) <> ((x - 73) * -(27)) then if g1 >= ((y * 52) * (loc[7 mod 8] - x)) then y := y - (((g1 - 91)  div 1 + -(loc[2 mod 8]))) mod 5 else g1 := ((-(y) * y) * (g1 * g3)) else tab[(x + 64) mod 64] := (-(2) + -(13));').
program_line(big, 2011, '  tab[(x + 64) mod 64] := ((loc[3 mod 8] * 14) - (x + 69));').
program_line(big, 2012, '  x := x + f155(66, 1) mod 7;').
program_line(big, 2013, '  tab[(x + 64) mod 64] := (g1 * g3);').
program_line(big, 2014, '  return x + y').
program_line(big, 2015, 'end;').
program_line(big, 2016, 'function f158(a, b : int) : int;').
program_line(big, 2017, 'var x, y, k : int;').
program_line(big, 2018, 'var loc : array[8] of int;').
program_line(big, 2019, begin).
program_line(big, 2020, '  x := a; y := b;').
program_line(big, 2021, '  for k := 0 to 3 do begin loc[k] := ((g1 + 42) + (y + g1)); if 51 <> ((52 + 93)  div 1 + x) then y := y - (loc[5 mod 8]) mod 5 else y := (-((x * g1)) + x) end;').
program_line(big, 2022, '  y := y - (g3) mod 5;').
program_line(big, 2023, '  x := x + f155(((20 + 2) + x), 1) mod 7;').
program_line(big, 2024, '  y := y - (((48 + g3) - (loc[3 mod 8] - 29))) mod 5;').
program_line(big, 2025, '  g1 := (((y * y) - -(89)) + ((9 - g3) + -(loc[0 mod 8])));').
program_line(big, 2026, '  if (22 + -(x)) <> ((96  div 1 + g3) + (64  div 1 + 24)) and not ((g3 + x) = 0) then for k := 0 to 3 do begin loc[k] := ((86 - x)  div 1 + -(x)); y := y - (loc[0 mod 8]) mod 5 end else y := y - (18) mod 5;').
program_line(big, 2027, '  x := x + f155(46, 1) mod 7;').
program_line(big, 2028, '  return x + y').
program_line(big, 2029, 'end;').
program_line(big, 2030, 'function f159(a, b : int) : int;').
program_line(big, 2031, 'var x, y, k : int;').
program_line(big, 2032, 'var loc : array[8] of int;').
program_line(big, 2033, begin).
program_line(big, 2034, '  x := a; y := b;').
program_line(big, 2035, '  x := y;').
program_line(big, 2036, '  g1 := 95;').
program_line(big, 2037, '  if ((x + y) * -(x)) <= (x  div 1 + x) then tab[(x + 64) mod 64] := g3 else if (-(loc[3 mod 8]) + (loc[3 mod 8] + g3)) <> -(-(75)) then tab[(x + 64) mod 64] := ((g1 + loc[0 mod 8]) * (37 + loc[2 mod 8])) else y := y - (((x  div 1 + 1) - (g3 + y))) mod 5;').
program_line(big, 2038, '  x := x + f158(97, 1) mod 7;').
program_line(big, 2039, '  x := 97;').
program_line(big, 2040, '  x := x + f158(28, 1) mod 7;').
program_line(big, 2041, '  return x + y').
program_line(big, 2042, 'end;').
program_line(big, 2043, 'function f160(a, b : int) : int;').
program_line(big, 2044, 'var x, y, k : int;').
program_line(big, 2045, 'var loc : array[8] of int;').
program_line(big, 2046, begin).
program_line(big, 2047, '  x := a; y := b;').
program_line(big, 2048, '  for k := 0 to 3 do begin loc[k] := (-(loc[0 mod 8]) - 75); for k := 0 to 3 do begin loc[k] := loc[5 mod 8]; x := (loc[2 mod 8]  div 1 + (loc[3 mod 8] + (g1  div 1 + x))) end end;').
program_line(big, 2049, '  tab[(x + 64) mod 64] := -((74 + x));').
program_line(big, 2050, '  y := y - (-(-(y))) mod 5;').
program_line(big, 2051, '  g1 := (((x  div 1 + 71) + -(x)) * -((61 * 37)));').
program_line(big, 2052, '  x := x + f158(loc[9 mod 8], 1) mod 7;').
program_line(big, 2053, '  for k := 0 to 3 do begin loc[k] := (g1 + (x * g3)); if g1 < ((loc[5 mod 8] + x) - (g3  div 1 + y)) then x := (((y  div 1 + g1) + (loc[3 mod 8] * x))  div 1 + ((24 * x) + (78  div 1 + x))) else g1 := (g3 - 64) end;').
program_line(big, 2054, '  y := -(-(-(x)));').
program_line(big, 2055, '  return x + y').
program_line(big, 2056, 'end;').
program_line(big, 2057, begin).
program_line(big, 2058, '  total := 0;').
program_line(big, 2059, '  total := f1(1, 2) + f2(3, 4);').
program_line(big, 2060, '  print total').
program_line(big, 2061, 'end.').

program_line(sieve, 1, 'program sieve;').
program_line(sieve, 2, 'var n, i, j, count : int;').
program_line(sieve, 3, 'var flags : array[300] of int;').
program_line(sieve, 4, '{ count the primes below n }').
program_line(sieve, 5, begin).
program_line(sieve, 6, '  n := 300;').
program_line(sieve, 7, '  count := 0;').
program_line(sieve, 8, '  for i := 2 to n - 1 do flags[i] := 1;').
program_line(sieve, 9, '  for i := 2 to n - 1 do').
program_line(sieve, 10, '    if flags[i] = 1 then').
program_line(sieve, 11, '    begin').
program_line(sieve, 12, '      count := count + 1;').
program_line(sieve, 13, '      j := i + i;').
program_line(sieve, 14, '      while j < n do').
program_line(sieve, 15, '      begin').
program_line(sieve, 16, '        flags[j] := 0;').
program_line(sieve, 17, '        j := j + i').
program_line(sieve, 18, '      end').
program_line(sieve, 19, '    end;').
program_line(sieve, 20, '  print count').
program_line(sieve, 21, 'end.').

program_line(fib, 1, 'program fib;').
program_line(fib, 2, 'var i : int;').
program_line(fib, 3, 'function fib(n : int) : int;').
program_line(fib, 4, begin).
program_line(fib, 5, '  if n < 2 then return n;').
program_line(fib, 6, '  return fib(n - 1) + fib(n - 2)').
program_line(fib, 7, 'end;').
program_line(fib, 8, 'function fibiter(n : int) : int;').
program_line(fib, 9, 'var a, b, t, k : int;').
program_line(fib, 10, begin).
program_line(fib, 11, '  a := 0; b := 1;').
program_line(fib, 12, '  for k := 1 to n do').
program_line(fib, 13, '  begin').
program_line(fib, 14, '    t := a + b; a := b; b := t mod 1000000007').
program_line(fib, 15, '  end;').
program_line(fib, 16, '  return a').
program_line(fib, 17, 'end;').
program_line(fib, 18, begin).
program_line(fib, 19, '  for i := 6 to 11 do print fib(i);').
program_line(fib, 20, '  for i := 1 to 15 do print fibiter(i * 5)').
program_line(fib, 21, 'end.').

program_line(sort, 1, 'program sorting;').
program_line(sort, 2, 'var n, seed, i, sum : int;').
program_line(sort, 3, 'var data : array[120] of int;').
program_line(sort, 4, 'function random(max : int) : int;').
program_line(sort, 5, begin).
program_line(sort, 6, '  seed := ((seed * 16838 mod 32768) * 65536 + seed * 20077 + 12345) mod 2147483648;').
program_line(sort, 7, '  return (seed div 256) mod max').
program_line(sort, 8, 'end;').
program_line(sort, 9, 'procedure swap(i, j : int);').
program_line(sort, 10, 'var t : int;').
program_line(sort, 11, begin).
program_line(sort, 12, '  t := data[i]; data[i] := data[j]; data[j] := t').
program_line(sort, 13, 'end;').
program_line(sort, 14, 'procedure bubble(n : int);').
program_line(sort, 15, 'var i, j, done : int;').
program_line(sort, 16, begin).
program_line(sort, 17, '  done := 0;').
program_line(sort, 18, '  i := n - 1;').
program_line(sort, 19, '  while i > 0 and not done do').
program_line(sort, 20, '  begin').
program_line(sort, 21, '    done := 1;').
program_line(sort, 22, '    for j := 0 to i - 1 do').
program_line(sort, 23, '      if data[j] > data[j + 1] then').
program_line(sort, 24, '      begin').
program_line(sort, 25, '        swap(j, j + 1);').
program_line(sort, 26, '        done := 0').
program_line(sort, 27, '      end;').
program_line(sort, 28, '    i := i - 1').
program_line(sort, 29, '  end').
program_line(sort, 30, 'end;').
program_line(sort, 31, 'procedure quick(lo, hi : int);').
program_line(sort, 32, 'var p, i, j : int;').
program_line(sort, 33, begin).
program_line(sort, 34, '  if lo < hi then').
program_line(sort, 35, '  begin').
program_line(sort, 36, '    p := data[(lo + hi) div 2];').
program_line(sort, 37, '    i := lo; j := hi;').
program_line(sort, 38, '    while i <= j do').
program_line(sort, 39, '    begin').
program_line(sort, 40, '      while data[i] < p do i := i + 1;').
program_line(sort, 41, '      while data[j] > p do j := j - 1;').
program_line(sort, 42, '      if i <= j then').
program_line(sort, 43, '      begin').
program_line(sort, 44, '        swap(i, j); i := i + 1; j := j - 1').
program_line(sort, 45, '      end').
program_line(sort, 46, '    end;').
program_line(sort, 47, '    quick(lo, j);').
program_line(sort, 48, '    quick(i, hi)').
program_line(sort, 49, '  end').
program_line(sort, 50, 'end;').
program_line(sort, 51, begin).
program_line(sort, 52, '  n := 60; seed := 42;').
program_line(sort, 53, '  for i := 0 to n - 1 do data[i] := random(10000);').
program_line(sort, 54, '  bubble(30);').
program_line(sort, 55, '  quick(0, n - 1);').
program_line(sort, 56, '  sum := 0;').
program_line(sort, 57, '  for i := 0 to n - 1 do').
program_line(sort, 58, '  begin').
program_line(sort, 59, '    if i > 0 and data[i - 1] > data[i] then print 0 - 1;').
program_line(sort, 60, '    sum := (sum * 31 + data[i]) mod 1000003').
program_line(sort, 61, '  end;').
program_line(sort, 62, '  print sum; print data[0]; print data[n - 1]').
program_line(sort, 63, 'end.').

program_line(queens, 1, 'program queens;').
program_line(queens, 2, 'var n, solutions : int;').
program_line(queens, 3, 'var col : array[12] of int;').
program_line(queens, 4, 'function safe(row, c : int) : int;').
program_line(queens, 5, 'var r, d : int;').
program_line(queens, 6, begin).
program_line(queens, 7, '  for r := 0 to row - 1 do').
program_line(queens, 8, '  begin').
program_line(queens, 9, '    d := col[r] - c;').
program_line(queens, 10, '    if d = 0 or d = row - r or d = r - row then return 0').
program_line(queens, 11, '  end;').
program_line(queens, 12, '  return 1').
program_line(queens, 13, 'end;').
program_line(queens, 14, 'procedure place(row : int);').
program_line(queens, 15, 'var c : int;').
program_line(queens, 16, begin).
program_line(queens, 17, '  if row = n then solutions := solutions + 1').
program_line(queens, 18, '  else').
program_line(queens, 19, '    for c := 0 to n - 1 do').
program_line(queens, 20, '      if safe(row, c) then').
program_line(queens, 21, '      begin').
program_line(queens, 22, '        col[row] := c;').
program_line(queens, 23, '        place(row + 1)').
program_line(queens, 24, '      end').
program_line(queens, 25, 'end;').
program_line(queens, 26, begin).
program_line(queens, 27, '  for n := 4 to 5 do').
program_line(queens, 28, '  begin').
program_line(queens, 29, '    solutions := 0;').
program_line(queens, 30, '    place(0);').
program_line(queens, 31, '    print solutions').
program_line(queens, 32, '  end').
program_line(queens, 33, 'end.').

program_line(collatz, 1, 'program collatz;').
program_line(collatz, 2, 'var i, best, bestlen, len, total : int;').
program_line(collatz, 3, 'function steps(x : int) : int;').
program_line(collatz, 4, 'var s : int;').
program_line(collatz, 5, begin).
program_line(collatz, 6, '  s := 0;').
program_line(collatz, 7, '  while x <> 1 do').
program_line(collatz, 8, '  begin').
program_line(collatz, 9, '    if x mod 2 = 0 then x := x div 2 else x := 3 * x + 1;').
program_line(collatz, 10, '    s := s + 1').
program_line(collatz, 11, '  end;').
program_line(collatz, 12, '  return s').
program_line(collatz, 13, 'end;').
program_line(collatz, 14, begin).
program_line(collatz, 15, '  best := 0; bestlen := 0; total := 0;').
program_line(collatz, 16, '  for i := 1 to 80 do').
program_line(collatz, 17, '  begin').
program_line(collatz, 18, '    len := steps(i);').
program_line(collatz, 19, '    total := total + len;').
program_line(collatz, 20, '    if len > bestlen then begin best := i; bestlen := len end').
program_line(collatz, 21, '  end;').
program_line(collatz, 22, '  print best; print bestlen; print total').
program_line(collatz, 23, 'end.').

program_line(matrix, 1, 'program matrix;').
program_line(matrix, 2, 'var n, i, j, k, s, trace : int;').
program_line(matrix, 3, 'var a : array[400] of int;').
program_line(matrix, 4, 'var b : array[400] of int;').
program_line(matrix, 5, 'var c : array[400] of int;').
program_line(matrix, 6, 'procedure mult(n : int);').
program_line(matrix, 7, 'var i, j, k, s : int;').
program_line(matrix, 8, begin).
program_line(matrix, 9, '  for i := 0 to n - 1 do').
program_line(matrix, 10, '    for j := 0 to n - 1 do').
program_line(matrix, 11, '    begin').
program_line(matrix, 12, '      s := 0;').
program_line(matrix, 13, '      for k := 0 to n - 1 do').
program_line(matrix, 14, '        s := s + a[i * n + k] * b[k * n + j];').
program_line(matrix, 15, '      c[i * n + j] := s mod 10007').
program_line(matrix, 16, '    end').
program_line(matrix, 17, 'end;').
program_line(matrix, 18, begin).
program_line(matrix, 19, '  n := 6;').
program_line(matrix, 20, '  for i := 0 to n - 1 do').
program_line(matrix, 21, '    for j := 0 to n - 1 do').
program_line(matrix, 22, '    begin').
program_line(matrix, 23, '      a[i * n + j] := (i + 2 * j + 1) mod 17;').
program_line(matrix, 24, '      b[i * n + j] := (3 * i - j + 20) mod 13').
program_line(matrix, 25, '    end;').
program_line(matrix, 26, '  mult(n);').
program_line(matrix, 27, '  trace := 0;').
program_line(matrix, 28, '  for i := 0 to n - 1 do trace := trace + c[i * n + i];').
program_line(matrix, 29, '  print trace;').
program_line(matrix, 30, '  for i := 0 to n * n - 1 do a[i] := c[i];').
program_line(matrix, 31, '  mult(n);').
program_line(matrix, 32, '  s := 0;').
program_line(matrix, 33, '  for i := 0 to n * n - 1 do s := (s * 7 + c[i]) mod 1000003;').
program_line(matrix, 34, '  print s').
program_line(matrix, 35, 'end.').
