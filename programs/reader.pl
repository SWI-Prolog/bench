/*  reader: tokenise and parse Prolog source text.

    Benchmark for the SWI-Prolog benchmark suite.  Copyright (c) 2026,
    SWI-Prolog Solutions b.v.  BSD-2-Clause license.

    The program reads a few thousand lines of real Prolog source (SWI-Prolog
    library files and DEC-10 library files, embedded below as text_line/2
    facts), converts the text into a single list of character codes,
    tokenises it and parses the clauses with an operator precedence parser
    using its own operator table.  The result is checked using a checksum
    over the parsed clauses.

    The code is written in the style of typical hand-written Prolog
    tokenisers and parsers: character classification by code ranges,
    first-argument dispatch on tokens and type tests followed by a cut.
    Only ISO builtins are used.
*/

top :-
    text_codes(Codes),
    read_clauses(Codes, Clauses),
    checksum(Clauses, Sum),
    expected(Sum0),
    (   Sum =:= Sum0
    ->  true
    ;   throw(error(checksum(reader, Sum), _))
    ).

%   top/0 checks the answer of the benchmark.

verify :- top.

%   text_codes(-Codes)
%
%   Concatenate all lines into one code list, each line followed by
%   a newline.

text_codes(Codes) :-
    text_lines(1, Codes).

text_lines(N, Codes) :-
    (   text_line(N, Line)
    ->  atom_codes(Line, LineCodes),
        append_nl(LineCodes, Codes, Tail),
        N1 is N+1,
        text_lines(N1, Tail)
    ;   Codes = []
    ).

append_nl([], [0'\n|T], T).
append_nl([H|T0], [H|T], Tail) :-
    append_nl(T0, T, Tail).

		 /*******************************
		 *           CLAUSES		*
		 *******************************/

%   read_clauses(+Codes, -Clauses)
%
%   Read all clauses from Codes.  Each clause is a term c(Term, VarNames).

read_clauses(Codes, Clauses) :-
    skip_layout(Codes, Codes1),
    (   Codes1 == []
    ->  Clauses = []
    ;   read_tokens(Codes1, Tokens, Rest),
        parse_clause(Tokens, Term, VarNames),
        Clauses = [c(Term, VarNames)|More],
        read_clauses(Rest, More)
    ).

parse_clause(Tokens, Term, VarNames) :-
    parse(Tokens, 1200, Term, _Pri, [end], [], Dict0),
    !,
    close_dict(Dict0, VarNames).
parse_clause(Tokens, _, _) :-
    throw(error(syntax_error(cannot_parse), context(Tokens))).

close_dict([], []).
close_dict([Name=Var|T0], VarNames) :-
    (   Name == '_'
    ->  VarNames = VarNames1
    ;   VarNames = [Name=Var|VarNames1]
    ),
    close_dict(T0, VarNames1).

		 /*******************************
		 *           TOKENISER		*
		 *******************************/

%   read_tokens(+Codes, -Tokens, -Rest)
%
%   Read the tokens of one clause.  Tokens are
%
%     - name(Atom)	an atom
%     - fname(Atom)	an atom directly followed by (
%     - var(Name)	a variable
%     - int(I), float(F)
%     - str(Codes)	a "string", read as a code list
%     - bq(Codes)	a `back quoted` string
%     - punct(P)	one of ( ) [ ] { } , |
%     - end		the end of the clause

read_tokens(Codes, Tokens, Rest) :-
    skip_layout(Codes, Codes1),
    read_token(Codes1, Tokens, Rest).

read_token([], [end], []) :- !.
read_token([C|Cs], Tokens, Rest) :-
    char_class(C, Class),
    token(Class, C, Cs, Tokens, Rest).

token(lower, C, Cs, [Tok|Tokens], Rest) :-
    alnum_chars(Cs, Chars, Cs1),
    atom_codes(Name, [C|Chars]),
    name_token(Cs1, Name, Tok),
    read_tokens(Cs1, Tokens, Rest).
token(upper, C, Cs, [var(Name)|Tokens], Rest) :-
    alnum_chars(Cs, Chars, Cs1),
    atom_codes(Name, [C|Chars]),
    read_tokens(Cs1, Tokens, Rest).
token(digit, C, Cs, [Tok|Tokens], Rest) :-
    number_token(C, Cs, Tok, Cs1),
    read_tokens(Cs1, Tokens, Rest).
token(symbol, C, Cs, Tokens, Rest) :-
    symbol_token(C, Cs, Tokens, Rest).
token(solo, C, Cs, [Tok|Tokens], Rest) :-
    solo_token(C, Cs, Tok, Cs1),
    read_tokens(Cs1, Tokens, Rest).
token(punct, C, Cs, [Tok|Tokens], Rest) :-
    punct_token(C, Tok),
    read_tokens(Cs, Tokens, Rest).
token(quote, C, Cs, [Tok|Tokens], Rest) :-
    quoted(Cs, C, Chars, Cs1),
    quoted_token(C, Chars, Cs1, Tok),
    read_tokens(Cs1, Tokens, Rest).

name_token([0'(|_], Name, fname(Name)) :- !.
name_token(_, Name, name(Name)).

punct_token(0'(, punct('(')).
punct_token(0'), punct(')')).
punct_token(0'[, punct('[')).
punct_token(0'], punct(']')).
punct_token(0'{, punct('{')).
punct_token(0'}, punct('}')).
punct_token(0',, punct(',')).
punct_token(0'|, punct('|')).

quoted_token(0'\', Chars, Cs, Tok) :-
    atom_codes(Name, Chars),
    name_token(Cs, Name, Tok).
quoted_token(0'", Chars, _, str(Chars)).
quoted_token(0'`, Chars, _, bq(Chars)).

solo_token(0'!, Cs, Tok, Cs) :-
    name_token(Cs, !, Tok).
solo_token(0';, Cs, Tok, Cs) :-
    name_token(Cs, ;, Tok).

%   char_class(+Code, -Class)
%
%   Classify a character using a table for ASCII.  Layout and comments
%   are handled by skip_layout/2.

char_class(C, Class) :-
    C > 127,
    !,
    Class = lower.
char_class(C, Class) :-
    code_class(C, Class).

code_class(33, solo).  	% !
code_class(34, quote). 	% "
code_class(35, symbol).	% #
code_class(36, symbol).	% $
code_class(37, punct). 	% %
code_class(38, symbol).	% &
code_class(39, quote). 	% '
code_class(40, punct). 	% (
code_class(41, punct). 	% )
code_class(42, symbol).	% *
code_class(43, symbol).	% +
code_class(44, punct). 	% ,
code_class(45, symbol).	% -
code_class(46, symbol).	% .
code_class(47, symbol).	% /
code_class(0'0, digit).
code_class(0'1, digit).
code_class(0'2, digit).
code_class(0'3, digit).
code_class(0'4, digit).
code_class(0'5, digit).
code_class(0'6, digit).
code_class(0'7, digit).
code_class(0'8, digit).
code_class(0'9, digit).
code_class(58, symbol).	% :
code_class(59, solo).  	% ;
code_class(60, symbol).	% <
code_class(61, symbol).	% =
code_class(62, symbol).	% >
code_class(63, symbol).	% ?
code_class(64, symbol).	% @
code_class(0'A, upper).
code_class(0'B, upper).
code_class(0'C, upper).
code_class(0'D, upper).
code_class(0'E, upper).
code_class(0'F, upper).
code_class(0'G, upper).
code_class(0'H, upper).
code_class(0'I, upper).
code_class(0'J, upper).
code_class(0'K, upper).
code_class(0'L, upper).
code_class(0'M, upper).
code_class(0'N, upper).
code_class(0'O, upper).
code_class(0'P, upper).
code_class(0'Q, upper).
code_class(0'R, upper).
code_class(0'S, upper).
code_class(0'T, upper).
code_class(0'U, upper).
code_class(0'V, upper).
code_class(0'W, upper).
code_class(0'X, upper).
code_class(0'Y, upper).
code_class(0'Z, upper).
code_class(91, punct). 	% [
code_class(92, symbol).	% \
code_class(93, punct). 	% ]
code_class(94, symbol).	% ^
code_class(0'_, upper).
code_class(96, quote). 	% `
code_class(0'a, lower).
code_class(0'b, lower).
code_class(0'c, lower).
code_class(0'd, lower).
code_class(0'e, lower).
code_class(0'f, lower).
code_class(0'g, lower).
code_class(0'h, lower).
code_class(0'i, lower).
code_class(0'j, lower).
code_class(0'k, lower).
code_class(0'l, lower).
code_class(0'm, lower).
code_class(0'n, lower).
code_class(0'o, lower).
code_class(0'p, lower).
code_class(0'q, lower).
code_class(0'r, lower).
code_class(0's, lower).
code_class(0't, lower).
code_class(0'u, lower).
code_class(0'v, lower).
code_class(0'w, lower).
code_class(0'x, lower).
code_class(0'y, lower).
code_class(0'z, lower).
code_class(123, punct). 	% {
code_class(124, punct). 	% |
code_class(125, punct). 	% }
code_class(126, symbol).	% ~

symbol_char(0'+).
symbol_char(0'-).
symbol_char(0'*).
symbol_char(0'/).
symbol_char(0'\\).
symbol_char(0'^).
symbol_char(0'<).
symbol_char(0'>).
symbol_char(0'=).
symbol_char(0'~).
symbol_char(0':).
symbol_char(0'.).
symbol_char(0'?).
symbol_char(0'@).
symbol_char(0'#).
symbol_char(0'&).
symbol_char(0'$).

alnum_chars([C|Cs], [C|Chars], Rest) :-
    alnum_char(C),
    !,
    alnum_chars(Cs, Chars, Rest).
alnum_chars(Rest, [], Rest).

alnum_char(C) :- C >= 0'a, C =< 0'z, !.
alnum_char(C) :- C >= 0'A, C =< 0'Z, !.
alnum_char(C) :- C >= 0'0, C =< 0'9, !.
alnum_char(0'_) :- !.
alnum_char(C) :- C > 127.

symbol_chars([C|Cs], [C|Chars], Rest) :-
    symbol_char(C),
    !,
    symbol_chars(Cs, Chars, Rest).
symbol_chars(Rest, [], Rest).

%   symbol_token(+C, +Cs, -Tokens, -Rest)
%
%   Symbol characters: the end of a clause, a /* comment or a symbol
%   atom.

symbol_token(0'., Cs, Tokens, Rest) :-
    end_char(Cs),
    !,
    Tokens = [end],
    Rest = Cs.
symbol_token(0'/, [0'*|Cs], Tokens, Rest) :-
    !,
    skip_comment(Cs, Cs1),
    read_tokens(Cs1, Tokens, Rest).
symbol_token(C, Cs, [Tok|Tokens], Rest) :-
    symbol_chars(Cs, Chars, Cs1),
    atom_codes(Name, [C|Chars]),
    name_token(Cs1, Name, Tok),
    read_tokens(Cs1, Tokens, Rest).

end_char([]).
end_char([C|_]) :-
    end_char_code(C).

end_char_code(C) :- C =< 32, !.
end_char_code(0'%).

%   skip_layout(+Codes, -Rest)
%
%   Skip white space and % comments.

skip_layout([C|Cs], Rest) :-
    C =< 32,
    !,
    skip_layout(Cs, Rest).
skip_layout([0'%|Cs], Rest) :-
    !,
    skip_line(Cs, Cs1),
    skip_layout(Cs1, Rest).
skip_layout([0'/, 0'*|Cs], Rest) :-
    !,
    skip_comment(Cs, Cs1),
    skip_layout(Cs1, Rest).
skip_layout(Rest, Rest).

skip_line([], []).
skip_line([C|Cs], Rest) :-
    (   C == 0'\n
    ->  Rest = Cs
    ;   skip_line(Cs, Rest)
    ).

skip_comment([0'*, 0'/|Cs], Rest) :-
    !,
    Rest = Cs.
skip_comment([_|Cs], Rest) :-
    skip_comment(Cs, Rest).

%   number_token(+C, +Cs, -Token, -Rest)

number_token(0'0, [0'\', Q|Cs], int(Code), Rest) :-
    !,
    char_code_lit(Q, Cs, Code, Rest).
number_token(0'0, [B|Cs], int(I), Rest) :-
    radix(B, Base),
    !,
    radix_digits(Cs, Base, 0, I, Rest).
number_token(C, Cs, Tok, Rest) :-
    digits(Cs, Ds, Cs1),
    fraction(Cs1, Fs, Rest, Float),
    append_codes([C|Ds], Fs, NumCodes),
    number_codes(N, NumCodes),
    (   Float == true
    ->  Tok = float(N)
    ;   Tok = int(N)
    ).

radix(0'x, 16).
radix(0'o, 8).
radix(0'b, 2).

char_code_lit(0'\\, Cs, Code, Rest) :-
    !,
    escape(Cs, Code, Rest).
char_code_lit(0'\', [0'\'|Cs], 0'\', Cs) :- !.
char_code_lit(C, Cs, C, Cs).

radix_digits([C|Cs], Base, I0, I, Rest) :-
    digit_weight(C, W),
    W < Base,
    !,
    I1 is I0*Base+W,
    radix_digits(Cs, Base, I1, I, Rest).
radix_digits(Rest, _, I, I, Rest).

digit_weight(C, W) :- C >= 0'0, C =< 0'9, !, W is C-0'0.
digit_weight(C, W) :- C >= 0'a, C =< 0'f, !, W is C-0'a+10.
digit_weight(C, W) :- C >= 0'A, C =< 0'F, !, W is C-0'A+10.

digits([C|Cs], [C|Ds], Rest) :-
    C >= 0'0, C =< 0'9,
    !,
    digits(Cs, Ds, Rest).
digits([0'_, C|Cs], Ds, Rest) :-		% digit groups 1_000_000
    C >= 0'0, C =< 0'9,
    !,
    digits([C|Cs], Ds, Rest).
digits(Rest, [], Rest).

fraction([0'., C|Cs], [0'., C|Fs], Rest, true) :-
    C >= 0'0, C =< 0'9,
    !,
    digits(Cs, Ds, Cs1),
    exponent(Cs1, Es, Rest),
    append_codes(Ds, Es, Fs).
fraction(Rest, [], Rest, false).

exponent([E|Cs], [E|Es], Rest) :-
    ( E == 0'e ; E == 0'E ),
    !,
    exp_sign(Cs, Es, Rest).
exponent(Rest, [], Rest).

exp_sign([S|Cs], [S|Ds], Rest) :-
    ( S == 0'+ ; S == 0'- ),
    !,
    digits(Cs, Ds, Rest).
exp_sign(Cs, Ds, Rest) :-
    digits(Cs, Ds, Rest).

append_codes([], L, L).
append_codes([H|T], L, [H|R]) :-
    append_codes(T, L, R).

%   quoted(+Codes, +Quote, -Chars, -Rest)
%
%   Read the body of a quoted item.

quoted([Q|Cs], Q, Chars, Rest) :-
    !,
    (   Cs = [Q|Cs1]
    ->  Chars = [Q|Chars1],
        quoted(Cs1, Q, Chars1, Rest)
    ;   Chars = [],
        Rest = Cs
    ).
quoted([0'\\|Cs], Q, Chars, Rest) :-
    !,
    (   Cs = [0'\n|Cs1]
    ->  quoted(Cs1, Q, Chars, Rest)
    ;   escape(Cs, C, Cs1),
        Chars = [C|Chars1],
        quoted(Cs1, Q, Chars1, Rest)
    ).
quoted([C|Cs], Q, [C|Chars], Rest) :-
    quoted(Cs, Q, Chars, Rest).

escape([C|Cs], Code, Rest) :-
    escape_char(C, Code0),
    !,
    Code = Code0,
    Rest = Cs.
escape([0'x|Cs], Code, Rest) :-
    !,
    radix_digits(Cs, 16, 0, Code, [0'\\|Rest]).
escape([C|Cs], Code, Rest) :-
    C >= 0'0, C =< 0'7,
    !,
    radix_digits([C|Cs], 8, 0, Code, [0'\\|Rest]).

escape_char(0'n, 10).
escape_char(0't, 9).
escape_char(0'r, 13).
escape_char(0'a, 7).
escape_char(0'b, 8).
escape_char(0'f, 12).
escape_char(0'v, 11).
escape_char(0'e, 27).
escape_char(0's, 32).
escape_char(0'\\, 0'\\).
escape_char(0'\', 0'\').
escape_char(0'", 0'").
escape_char(0'`, 0'`).

		 /*******************************
		 *            PARSER		*
		 *******************************/

%   parse(+Tokens, +MaxPri, -Term, -Pri, -Rest, +Dict0, -Dict)
%
%   Operator precedence parser.  Dict is the variable dictionary, a
%   list Name=Var.

parse(Tokens, Max, Term, Pri, Rest, D0, D) :-
    primary(Tokens, Max, Left, LeftPri, Tokens1, D0, D1),
    infix(Tokens1, Max, Left, LeftPri, Term, Pri, Rest, D1, D).

%   primary(+Tokens, +Max, -Term, -Pri, -Rest, +D0, -D)

primary([Tok|Tokens], Max, Term, Pri, Rest, D0, D) :-
    primary(Tok, Tokens, Max, Term, Pri, Rest, D0, D).

primary(int(I), Tokens, _, I, 0, Tokens, D, D).
primary(float(F), Tokens, _, F, 0, Tokens, D, D).
primary(var(Name), Tokens, _, Var, 0, Tokens, D0, D) :-
    lookup_var(Name, Var, D0, D).
primary(str(Codes), Tokens, _, Codes, 0, Tokens, D, D).
primary(bq(Codes), Tokens, _, Codes, 0, Tokens, D, D).
primary(punct(P), Tokens, _, Term, 0, Rest, D0, D) :-
    bracketed(P, Tokens, Term, Rest, D0, D).
primary(fname(Name), [punct('(')|Tokens], _, Term, 0, Rest, D0, D) :-
    arguments(Tokens, Args, Rest, D0, D),
    Term =.. [Name|Args].
primary(name(Name), Tokens, Max, Term, Pri, Rest, D0, D) :-
    prefix_term(Name, Tokens, Max, Term, Pri, Rest, D0, D).

bracketed('(', Tokens, Term, Rest, D0, D) :-
    parse(Tokens, 1200, Term, _, [punct(')')|Rest], D0, D).
bracketed('[', [punct(']')|Tokens], Term, Rest, D, D) :-
    !,
    name_or_call(Tokens, [], Term, Rest).
bracketed('[', Tokens, List, Rest, D0, D) :-
    parse(Tokens, 999, H, _, Tokens1, D0, D1),
    list_tail(Tokens1, T, Rest, D1, D),
    List = [H|T].
bracketed('{', [punct('}')|Tokens], Term, Rest, D, D) :-
    !,
    name_or_call(Tokens, '{}', Term, Rest).
bracketed('{', Tokens, {Term}, Rest, D0, D) :-
    parse(Tokens, 1200, Term, _, [punct('}')|Rest], D0, D).

name_or_call(Tokens, Name, Name, Tokens).

list_tail([punct(',')|Tokens], [H|T], Rest, D0, D) :-
    !,
    parse(Tokens, 999, H, _, Tokens1, D0, D1),
    list_tail(Tokens1, T, Rest, D1, D).
list_tail([punct('|')|Tokens], T, Rest, D0, D) :-
    !,
    parse(Tokens, 999, T, _, [punct(']')|Rest], D0, D).
list_tail([punct(']')|Rest], [], Rest, D, D).

arguments(Tokens, [A|As], Rest, D0, D) :-
    parse(Tokens, 999, A, _, Tokens1, D0, D1),
    more_arguments(Tokens1, As, Rest, D1, D).

more_arguments([punct(',')|Tokens], [A|As], Rest, D0, D) :-
    !,
    parse(Tokens, 999, A, _, Tokens1, D0, D1),
    more_arguments(Tokens1, As, Rest, D1, D).
more_arguments([punct(')')|Rest], [], Rest, D, D).

%   prefix_term(+Name, +Tokens, +Max, -Term, -Pri, -Rest, +D0, -D)
%
%   Name is an atom that is not followed by (.  Handle negative
%   numbers, prefix operators and plain atoms.

prefix_term(-, [Tok|Tokens], _, Term, 0, Tokens, D, D) :-
    negative(Tok, Term),
    !.
prefix_term(Name, Tokens, Max, Term, Pri, Rest, D0, D) :-
    prefix_op(Name, OpPri, Type),
    \+ term_end(Tokens),
    \+ infix_next(Tokens),
    OpPri =< Max,
    arg_pri(Type, OpPri, ArgMax),
    parse(Tokens, ArgMax, Arg, _, Rest, D0, D),
    !,
    Term =.. [Name, Arg],
    Pri = OpPri.
prefix_term(Name, Tokens, Max, Name, Pri, Tokens, D, D) :-
    (   op_pri(Name, OpPri),
        OpPri =< Max
    ->  Pri = OpPri
    ;   Pri = 0
    ).

negative(int(I), N) :- N is -I.
negative(float(F), N) :- N is -F.

term_end([Tok|_]) :-
    term_end_token(Tok).

term_end_token(end).
term_end_token(punct(P)) :-
    close_punct(P).

close_punct(')').
close_punct(']').
close_punct('}').
close_punct(',').
close_punct('|').

infix_next([name(Name)|Tokens]) :-
    infix_op(Name, _, _),
    \+ prefix_op(Name, _, _),
    \+ term_end(Tokens).

op_pri(Name, Pri) :-
    prefix_op(Name, Pri, _),
    !.
op_pri(Name, Pri) :-
    infix_op(Name, Pri, _),
    !.

arg_pri(fy, P, P).
arg_pri(fx, P, A) :- A is P-1.

%   infix(+Tokens, +Max, +Left, +LeftPri, -Term, -Pri, -Rest, +D0, -D)

infix([Tok|Tokens], Max, Left, LeftPri, Term, Pri, Rest, D0, D) :-
    infix_token(Tok, Name),
    infix_op(Name, OpPri, Type),
    OpPri =< Max,
    infix_arg_pri(Type, OpPri, LeftMax, RightMax),
    LeftPri =< LeftMax,
    parse(Tokens, RightMax, Right, _, Tokens1, D0, D1),
    !,
    Term1 =.. [Name, Left, Right],
    infix(Tokens1, Max, Term1, OpPri, Term, Pri, Rest, D1, D).
infix([name(Name)|Tokens], Max, Left, LeftPri, Term, Pri, Rest, D0, D) :-
    postfix_op(Name, OpPri, Type),
    OpPri =< Max,
    postfix_arg_pri(Type, OpPri, LeftMax),
    LeftPri =< LeftMax,
    !,
    Term1 =.. [Name, Left],
    infix(Tokens, Max, Term1, OpPri, Term, Pri, Rest, D0, D).
infix(Tokens, _, Term, Pri, Term, Pri, Tokens, D, D).

infix_token(name(Name), Name).
infix_token(punct(','), ',').
infix_token(punct('|'), ';').

infix_arg_pri(xfx, P, L, R) :- L is P-1, R is P-1.
infix_arg_pri(xfy, P, L, P) :- L is P-1.
infix_arg_pri(yfx, P, P, R) :- R is P-1.

postfix_arg_pri(xf, P, L) :- L is P-1.
postfix_arg_pri(yf, P, P).

%   lookup_var(+Name, -Var, +Dict0, -Dict)

lookup_var('_', Var, D, ['_'=Var|D]) :- !.
lookup_var(Name, Var, D0, D) :-
    (   dict_lookup(D0, Name, Var0)
    ->  Var = Var0,
        D = D0
    ;   D = [Name=Var|D0]
    ).

dict_lookup([N=V|T], Name, Var) :-
    (   N == Name
    ->  Var = V
    ;   dict_lookup(T, Name, Var)
    ).

		 /*******************************
		 *           OPERATORS		*
		 *******************************/

prefix_op(:-, 1200, fx).
prefix_op(?-, 1200, fx).
prefix_op(dynamic, 1150, fx).
prefix_op(discontiguous, 1150, fx).
prefix_op(initialization, 1150, fx).
prefix_op(meta_predicate, 1150, fx).
prefix_op(module_transparent, 1150, fx).
prefix_op(multifile, 1150, fx).
prefix_op(public, 1150, fx).
prefix_op(thread_local, 1150, fx).
prefix_op(table, 1150, fx).
prefix_op(mode, 1150, fx).
prefix_op(\+, 900, fy).
prefix_op(?, 500, fx).
prefix_op(-, 200, fy).
prefix_op(+, 200, fy).
prefix_op(\, 200, fy).
prefix_op($, 1, fx).

infix_op(:-, 1200, xfx).
infix_op(-->, 1200, xfx).
infix_op(=>, 1200, xfx).
infix_op(;, 1100, xfy).
infix_op('|', 1100, xfy).
infix_op(->, 1050, xfy).
infix_op(*->, 1050, xfy).
infix_op(',', 1000, xfy).
infix_op(:=, 990, xfx).
infix_op(=, 700, xfx).
infix_op(\=, 700, xfx).
infix_op(==, 700, xfx).
infix_op(\==, 700, xfx).
infix_op(@<, 700, xfx).
infix_op(@>, 700, xfx).
infix_op(@=<, 700, xfx).
infix_op(@>=, 700, xfx).
infix_op(=.., 700, xfx).
infix_op(is, 700, xfx).
infix_op(=:=, 700, xfx).
infix_op(=\=, 700, xfx).
infix_op(<, 700, xfx).
infix_op(>, 700, xfx).
infix_op(=<, 700, xfx).
infix_op(>=, 700, xfx).
infix_op(>:<, 700, xfx).
infix_op(:<, 700, xfx).
infix_op(as, 700, xfx).
infix_op(:, 600, xfy).
infix_op(+, 500, yfx).
infix_op(-, 500, yfx).
infix_op(/\, 500, yfx).
infix_op(\/, 500, yfx).
infix_op(xor, 500, yfx).
infix_op(*, 400, yfx).
infix_op(/, 400, yfx).
infix_op(//, 400, yfx).
infix_op(rdiv, 400, yfx).
infix_op(<<, 400, yfx).
infix_op(>>, 400, yfx).
infix_op(mod, 400, yfx).
infix_op(rem, 400, yfx).
infix_op(div, 400, yfx).
infix_op(**, 200, xfx).
infix_op(^, 200, xfy).

postfix_op(_, _, _) :- fail.

		 /*******************************
		 *           CHECKSUM		*
		 *******************************/

%   checksum(+Clauses, -Sum)
%
%   Compute a checksum over the clauses.  Variables are numbered in
%   order of appearance per clause.

checksum(Clauses, Sum) :-
    checksum(Clauses, 0, Sum).

checksum([], Sum, Sum).
checksum([c(Term, VarNames)|T], Sum0, Sum) :-
    length_list(VarNames, 0, NV),
    term_sum(Term, 0, S, [], _),
    Sum1 is (Sum0*31 + S + NV) mod 1000000007,
    checksum(T, Sum1, Sum).

length_list([], N, N).
length_list([_|T], N0, N) :-
    N1 is N0+1,
    length_list(T, N1, N).

term_sum(T, S0, S, V0, V) :-
    var(T),
    !,
    var_index(V0, T, 1, I, V),
    S is (S0*7 + I) mod 1000000007.
term_sum(T, S0, S, V, V) :-
    integer(T),
    !,
    S is (S0*13 + T) mod 1000000007.
term_sum(T, S0, S, V, V) :-
    float(T),
    !,
    S is (S0*13 + 3) mod 1000000007.
term_sum(T, S0, S, V, V) :-
    atom(T),
    !,
    atom_length(T, L),
    S is (S0*17 + L) mod 1000000007.
term_sum(T, S0, S, V, V) :-		% SWI-Prolog 7 [] is not an atom
    T == [],
    !,
    S is (S0*17 + 2) mod 1000000007.
term_sum([H|T], S0, S, V0, V) :-		% list cell names differ
    !,
    S1 is (S0*23 + 1) mod 1000000007,
    term_sum(H, S1, S2, V0, V1),
    term_sum(T, S2, S, V1, V).
term_sum(T, S0, S, V0, V) :-
    compound(T),
    functor(T, Name, Arity),
    atom_length(Name, L),
    S1 is (S0*19 + L*8 + Arity) mod 1000000007,
    args_sum(1, Arity, T, S1, S, V0, V).

args_sum(I, N, T, S0, S, V0, V) :-
    (   I > N
    ->  S = S0,
        V = V0
    ;   arg(I, T, A),
        term_sum(A, S0, S1, V0, V1),
        I1 is I+1,
        args_sum(I1, N, T, S1, S, V1, V)
    ).

var_index([], V, I, I, [V]).
var_index([H|T], V, I0, I, [H|T1]) :-
    (   H == V
    ->  I = I0,
        T1 = T
    ;   I1 is I0+1,
        var_index(T, V, I1, I, T1)
    ).

expected(2919080).

% Source text: [../../../library/lists.pl,../../../library/ordsets.pl,../../../library/assoc.pl,../../../library/pairs.pl,../../../library/occurs.pl,/home/jan/3rdparty/dec10/prolog/write.pl,/home/jan/3rdparty/dec10/prolog/read.pl,/home/jan/3rdparty/dec10/prolog/ixref.pl,/home/jan/3rdparty/dec10/prolog/ordset.pl]

text_line(1, '/*  Part of SWI-Prolog').
text_line(2, '').
text_line(3, '    Author:        Jan Wielemaker and Richard O\'Keefe').
text_line(4, '    E-mail:        jan@swi-prolog.org').
text_line(5, '    WWW:           https://www.swi-prolog.org').
text_line(6, '    Copyright (c)  2002-2026, University of Amsterdam').
text_line(7, '                              VU University Amsterdam').
text_line(8, '                              SWI-Prolog Solutions b.v.').
text_line(9, '    All rights reserved.').
text_line(10, '').
text_line(11, '    Redistribution and use in source and binary forms, with or without').
text_line(12, '    modification, are permitted provided that the following conditions').
text_line(13, '    are met:').
text_line(14, '').
text_line(15, '    1. Redistributions of source code must retain the above copyright').
text_line(16, '       notice, this list of conditions and the following disclaimer.').
text_line(17, '').
text_line(18, '    2. Redistributions in binary form must reproduce the above copyright').
text_line(19, '       notice, this list of conditions and the following disclaimer in').
text_line(20, '       the documentation and/or other materials provided with the').
text_line(21, '       distribution.').
text_line(22, '').
text_line(23, '    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS').
text_line(24, '    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT').
text_line(25, '    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS').
text_line(26, '    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE').
text_line(27, '    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,').
text_line(28, '    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,').
text_line(29, '    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;').
text_line(30, '    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER').
text_line(31, '    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT').
text_line(32, '    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN').
text_line(33, '    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE').
text_line(34, '    POSSIBILITY OF SUCH DAMAGE.').
text_line(35, */).
text_line(36, '').
text_line(37, ':- module(lists,').
text_line(38, '        [ member/2,                     % ?X, ?List').
text_line(39, '          memberchk/2,                  % ?X, ?List').
text_line(40, '          append/2,                     % +ListOfLists, -List').
text_line(41, '          append/3,                     % ?A, ?B, ?AB').
text_line(42, '          prefix/2,                     % ?Part, ?Whole').
text_line(43, '          select/3,                     % ?X, ?List, ?Rest').
text_line(44, '          selectchk/3,                  % ?X, ?List, ?Rest').
text_line(45, '          select/4,                     % ?X, ?XList, ?Y, ?YList').
text_line(46, '          selectchk/4,                  % ?X, ?XList, ?Y, ?YList').
text_line(47, '          nextto/3,                     % ?X, ?Y, ?List').
text_line(48, '          delete/3,                     % ?List, ?X, ?Rest').
text_line(49, '          nth0/3,                       % ?N, ?List, ?Elem').
text_line(50, '          nth1/3,                       % ?N, ?List, ?Elem').
text_line(51, '          nth0/4,                       % ?N, ?List, ?Elem, ?Rest').
text_line(52, '          nth1/4,                       % ?N, ?List, ?Elem, ?Rest').
text_line(53, '          last/2,                       % +List, -Element').
text_line(54, '          proper_length/2,              % @List, -Length').
text_line(55, '          same_length/2,                % ?List1, ?List2').
text_line(56, '          reverse/2,                    % +List, -Reversed').
text_line(57, '          permutation/2,                % ?List, ?Permutation').
text_line(58, '          flatten/2,                    % +Nested, -Flat').
text_line(59, '          clumped/2,                    % +Items,-Pairs').
text_line(60, '          subseq/3,                     % ?List, ?SubList, ?Complement').
text_line(61, '').
text_line(62, '                                        % Ordered operations').
text_line(63, '          max_member/2,                 % -Max, +List').
text_line(64, '          min_member/2,                 % -Min, +List').
text_line(65, '          max_member/3,                 % :Pred, -Max, +List').
text_line(66, '          min_member/3,                 % :Pred, -Min, +List').
text_line(67, '').
text_line(68, '                                        % Lists of numbers').
text_line(69, '          sum_list/2,                   % +List, -Sum').
text_line(70, '          max_list/2,                   % +List, -Max').
text_line(71, '          min_list/2,                   % +List, -Min').
text_line(72, '          numlist/3,                    % +Low, +High, -List').
text_line(73, '').
text_line(74, '                                        % set manipulation').
text_line(75, '          is_set/1,                     % +List').
text_line(76, '          list_to_set/2,                % +List, -Set').
text_line(77, '          intersection/3,               % +List1, +List2, -Intersection').
text_line(78, '          union/3,                      % +List1, +List2, -Union').
text_line(79, '          subset/2,                     % +SubSet, +Set').
text_line(80, '          subtract/3                    % +Set, +Delete, -Remaining').
text_line(81, '        ]).').
text_line(82, ':- autoload(library(error), [must_be/2, instantiation_error/1]).').
text_line(83, ':- autoload(library(pairs), [pairs_keys/2]).').
text_line(84, '').
text_line(85, ':- meta_predicate').
text_line(86, '    max_member(2, -, +),').
text_line(87, '    min_member(2, -, +).').
text_line(88, '').
text_line(89, ':- set_prolog_flag(generate_debug_info, false).').
text_line(90, '').
text_line(91, '/** <module> List Manipulation').
text_line(92, '').
text_line(93, 'This library provides  commonly  accepted   basic  predicates  for  list').
text_line(94, 'manipulation in the Prolog community. Some additional list manipulations').
text_line(95, 'are built-in. See e.g., memberchk/2, length/2.').
text_line(96, '').
text_line(97, 'The implementation of this library  is   copied  from many places. These').
text_line(98, 'include: "The Craft of Prolog", the   DEC-10  Prolog library (LISTRO.PL)').
text_line(99, 'and the YAP lists library. Some   predicates  are reimplemented based on').
text_line(100, 'their specification by Quintus and SICStus.').
text_line(101, '').
text_line(102, '@compat Virtually every Prolog system has library(lists), but the set').
text_line(103, '        of provided predicates is diverse.  There is a fair agreement').
text_line(104, '        on the semantics of most of these predicates, although error').
text_line(105, '        handling may vary.').
text_line(106, */).
text_line(107, '').
text_line(108, '%!  member(?Elem, ?List)').
text_line(109, '%').
text_line(110, '%   True if Elem is a  member   of  List.  The SWI-Prolog definition').
text_line(111, '%   differs from the classical one.  Elements   that  do not unify with').
text_line(112, '%   Elem are skipped in C, without   creating a choicepoint for them. The').
text_line(113, '%   definition provides determinism on the last  element. E.g. this is').
text_line(114, '%   deterministic:').
text_line(115, '%').
text_line(116, '%       ```').
text_line(117, '%           member(X, [One]).').
text_line(118, '%       ```').
text_line(119, '%').
text_line(120, '%   @error type_error(list, Tail) if List  does   not  end in `[]` or a').
text_line(121, '%   variable.').
text_line(122, '%   @error type_error(list, List) if List is   cyclic and no element').
text_line(123, '%   unifies with Elem.  See the Prolog flag `ill_typed` to make member/2').
text_line(124, '%   fail silently in these cases.').
text_line(125, '').
text_line(126, 'member(El, List) :-').
text_line(127, '    (   var(El)').
text_line(128, '    ->  member_var(List, El)').
text_line(129, '    ;   \'$member\'(El, List, H, T),').
text_line(130, '        member_(T, El, H)').
text_line(131, '    ).').
text_line(132, '').
text_line(133, 'member_(_, El, El).').
text_line(134, 'member_(T, El, _) :-').
text_line(135, '    T = [_|_],').
text_line(136, '    member(El, T).').
text_line(137, '').
text_line(138, '% If El is unbound, all elements  are  candidates   and  there  is no').
text_line(139, '% point skipping in C.  Use a  plain   Prolog  loop.  The SSU rules keep').
text_line(140, '% member/2 deterministic on the last  element.   A  non-list  tail is').
text_line(141, '% handled by \'$member\'/4, raising or failing depending on the flag').
text_line(142, '% `ill_typed`.').
text_line(143, '').
text_line(144, 'member_var(L, El), L = [H|T] => member_var_(T, El, H).').
text_line(145, 'member_var([], _) => fail.').
text_line(146, 'member_var(L, El), var(L) => L = [H|T], member_var_(T, El, H).').
text_line(147, 'member_var(L, El) => \'$member\'(El, L, _, _).').
text_line(148, '').
text_line(149, 'member_var_(L, El, H), L = [H1|T] => ( El = H ; member_var_(T, El, H1) ).').
text_line(150, 'member_var_([], El, H) => El = H.').
text_line(151, 'member_var_(L, El, H), var(L) =>').
text_line(152, '    (   El = H').
text_line(153, '    ;   L = [H1|T],').
text_line(154, '        member_var_(T, El, H1)').
text_line(155, '    ).').
text_line(156, 'member_var_(L, El, H) => ( El = H ; \'$member\'(El, L, _, _) ).').
text_line(157, '').
text_line(158, '%!  append(?List1, ?List2, ?List1AndList2)').
text_line(159, '%').
text_line(160, '%   List1AndList2 is the concatenation of List1 and List2').
text_line(161, '').
text_line(162, 'append([], L, L).').
text_line(163, 'append([H|T], L, [H|R]) :-').
text_line(164, '    append(T, L, R).').
text_line(165, '').
text_line(166, '%!  append(+ListOfLists, ?List)').
text_line(167, '%').
text_line(168, '%   Concatenate a list of lists.  Is  true   if  ListOfLists  is a list of').
text_line(169, '%   lists, and List is the concatenation of these lists.').
text_line(170, '%').
text_line(171, '%   @arg  ListOfLists must be a list of _possibly_ partial lists').
text_line(172, '').
text_line(173, 'append(ListOfLists, List) :-').
text_line(174, '    must_be(list, ListOfLists),').
text_line(175, '    append_(ListOfLists, List).').
text_line(176, '').
text_line(177, 'append_([], []).').
text_line(178, 'append_([L|Ls], As) :-').
text_line(179, '    append(L, Ws, As),').
text_line(180, '    append_(Ls, Ws).').
text_line(181, '').
text_line(182, '').
text_line(183, '%!  prefix(?Part, ?Whole)').
text_line(184, '%').
text_line(185, '%   True iff Part is a leading substring of Whole.  This is the same').
text_line(186, '%   as append(Part, _, Whole).').
text_line(187, '').
text_line(188, 'prefix([], _).').
text_line(189, 'prefix([E|T0], [E|T]) :-').
text_line(190, '    prefix(T0, T).').
text_line(191, '').
text_line(192, '').
text_line(193, '%!  select(?Elem, ?List1, ?List2)').
text_line(194, '%').
text_line(195, '%   Is true when List1,  with  Elem   removed,  results  in  List2. This').
text_line(196, '%   implementation is determinsitic if the  last   element  of List1 has').
text_line(197, '%   been selected.').
text_line(198, '').
text_line(199, 'select(X, [Head|Tail], Rest) :-').
text_line(200, '    select3_(Tail, Head, X, Rest).').
text_line(201, '').
text_line(202, 'select3_(Tail, Head, Head, Tail).').
text_line(203, 'select3_([Head2|Tail], Head, X, [Head|Rest]) :-').
text_line(204, '    select3_(Tail, Head2, X, Rest).').
text_line(205, '').
text_line(206, '').
text_line(207, '%!  selectchk(+Elem, +List, -Rest) is semidet.').
text_line(208, '%').
text_line(209, '%   Semi-deterministic removal of first element in List that unifies').
text_line(210, '%   with Elem.').
text_line(211, '').
text_line(212, 'selectchk(Elem, List, Rest) :-').
text_line(213, '    select(Elem, List, Rest0),').
text_line(214, '    !,').
text_line(215, '    Rest = Rest0.').
text_line(216, '').
text_line(217, '').
text_line(218, '%!  select(?X, ?XList, ?Y, ?YList) is nondet.').
text_line(219, '%').
text_line(220, '%   Select from two lists  at  the  same   position.  True  if  XList is').
text_line(221, '%   unifiable with YList apart a  single   element  at the same position').
text_line(222, '%   that is unified with X in XList and   with Y in YList. A typical use').
text_line(223, '%   for this predicate is to  _replace_  an   element,  as  shown in the').
text_line(224, '%   example  below.  All  possible  substitutions    are   performed  on').
text_line(225, '%   backtracking.').
text_line(226, '%').
text_line(227, '%     ```').
text_line(228, '%     ?- select(b, [a,b,c,b], 2, X).').
text_line(229, '%     X = [a, 2, c, b] ;').
text_line(230, '%     X = [a, b, c, 2] ;').
text_line(231, '%     false.').
text_line(232, '%     ```').
text_line(233, '%').
text_line(234, '%   @see selectchk/4 provides a semidet version.').
text_line(235, '').
text_line(236, 'select(X, XList, Y, YList) :-').
text_line(237, '    select4_(XList, X, Y, YList).').
text_line(238, '').
text_line(239, 'select4_([X|List], X, Y, [Y|List]).').
text_line(240, 'select4_([X0|XList], X, Y, [X0|YList]) :-').
text_line(241, '    select4_(XList, X, Y, YList).').
text_line(242, '').
text_line(243, '%!  selectchk(?X, ?XList, ?Y, ?YList) is semidet.').
text_line(244, '%').
text_line(245, '%   Semi-deterministic version of select/4.').
text_line(246, '').
text_line(247, 'selectchk(X, XList, Y, YList) :-').
text_line(248, '    select(X, XList, Y, YList),').
text_line(249, '    !.').
text_line(250, '').
text_line(251, '%!  nextto(?X, ?Y, ?List)').
text_line(252, '%').
text_line(253, '%   True if Y directly follows X in List.').
text_line(254, '').
text_line(255, 'nextto(X, Y, [X,Y|_]).').
text_line(256, 'nextto(X, Y, [_|Zs]) :-').
text_line(257, '    nextto(X, Y, Zs).').
text_line(258, '').
text_line(259, '%!  delete(+List1, @Elem, -List2) is det.').
text_line(260, '%').
text_line(261, '%   Delete matching elements from a list. True  when List2 is a list').
text_line(262, '%   with all elements from List1 except   for  those that unify with').
text_line(263, '%   Elem. Matching Elem with elements of List1  is uses ``\\+ Elem \\=').
text_line(264, '%   H``, which implies that Elem is not changed.').
text_line(265, '%').
text_line(266, '%   @deprecated There are too many ways in which one might want to').
text_line(267, '%               delete elements from a list to justify the name.').
text_line(268, '%               Think of matching (= vs. ==), delete first/all,').
text_line(269, '%               be deterministic or not.').
text_line(270, '%   @see select/3, subtract/3.').
text_line(271, '').
text_line(272, 'delete([], _, []).').
text_line(273, 'delete([Elem|Tail], Del, Result) :-').
text_line(274, '    (   \\+ Elem \\= Del').
text_line(275, '    ->  delete(Tail, Del, Result)').
text_line(276, '    ;   Result = [Elem|Rest],').
text_line(277, '        delete(Tail, Del, Rest)').
text_line(278, '    ).').
text_line(279, '').
text_line(280, '').
text_line(281, '/*  nth0/3, nth1/3 are improved versions from').
text_line(282, '    Martin Jansche <martin@pc03.idf.uni-heidelberg.de>').
text_line(283, */).
text_line(284, '').
text_line(285, '%!  nth0(?Index, ?List, ?Elem)').
text_line(286, '%').
text_line(287, '%   True when Elem is the Index\'th  element of List. Counting starts').
text_line(288, '%   at 0.').
text_line(289, '%').
text_line(290, '%   @error  type_error(integer, Index) if Index is not an integer or').
text_line(291, '%           unbound.').
text_line(292, '%   @see nth1/3.').
text_line(293, '').
text_line(294, 'nth0(Index, List, Elem) :-').
text_line(295, '    (   integer(Index)').
text_line(296, '    ->  \'$seek_list\'(Index, List, RestIndex, RestList),').
text_line(297, '        nth0_det(RestIndex, RestList, Elem) % take nth det').
text_line(298, '    ;   var(Index)').
text_line(299, '    ->  List = [H|T],').
text_line(300, '        nth_gen(T, Elem, H, 0, Index)       % match').
text_line(301, '    ;   must_be(integer, Index)').
text_line(302, '    ).').
text_line(303, '').
text_line(304, 'nth0_det(0, [Elem|_], Elem) :- !.').
text_line(305, 'nth0_det(N, [_|Tail], Elem) :-').
text_line(306, '    M is N - 1,').
text_line(307, '    M >= 0,').
text_line(308, '    nth0_det(M, Tail, Elem).').
text_line(309, '').
text_line(310, 'nth_gen(_, Elem, Elem, Base, Base).').
text_line(311, 'nth_gen([H|Tail], Elem, _, N, Base) :-').
text_line(312, '    M is N + 1,').
text_line(313, '    nth_gen(Tail, Elem, H, M, Base).').
text_line(314, '').
text_line(315, '').
text_line(316, '%!  nth1(?Index, ?List, ?Elem)').
text_line(317, '%').
text_line(318, '%   Is true when Elem is  the   Index\'th  element  of List. Counting').
text_line(319, '%   starts at 1.').
text_line(320, '%').
text_line(321, '%   @see nth0/3.').
text_line(322, '').
text_line(323, 'nth1(Index, List, Elem) :-').
text_line(324, '    (   integer(Index)').
text_line(325, '    ->  Index0 is Index - 1,').
text_line(326, '        \'$seek_list\'(Index0, List, RestIndex, RestList),').
text_line(327, '        nth0_det(RestIndex, RestList, Elem) % take nth det').
text_line(328, '    ;   var(Index)').
text_line(329, '    ->  List = [H|T],').
text_line(330, '        nth_gen(T, Elem, H, 1, Index)       % match').
text_line(331, '    ;   must_be(integer, Index)').
text_line(332, '    ).').
text_line(333, '').
text_line(334, '%!  nth0(?N, ?List, ?Elem, ?Rest) is det.').
text_line(335, '%').
text_line(336, '%   Select/insert element at index.  True  when   Elem  is  the N\'th').
text_line(337, '%   (0-based) element of List and Rest is   the  remainder (as in by').
text_line(338, '%   select/3) of List.  For example:').
text_line(339, '%').
text_line(340, '%     ```').
text_line(341, '%     ?- nth0(I, [a,b,c], E, R).').
text_line(342, '%     I = 0, E = a, R = [b, c] ;').
text_line(343, '%     I = 1, E = b, R = [a, c] ;').
text_line(344, '%     I = 2, E = c, R = [a, b] ;').
text_line(345, '%     false.').
text_line(346, '%     ```').
text_line(347, '%').
text_line(348, '%     ```').
text_line(349, '%     ?- nth0(1, L, a1, [a,b]).').
text_line(350, '%     L = [a, a1, b].').
text_line(351, '%     ```').
text_line(352, '').
text_line(353, 'nth0(V, In, Element, Rest) :-').
text_line(354, '    var(V),').
text_line(355, '    !,').
text_line(356, '    generate_nth(0, V, In, Element, Rest).').
text_line(357, 'nth0(V, In, Element, Rest) :-').
text_line(358, '    must_be(nonneg, V),').
text_line(359, '    find_nth0(V, In, Element, Rest).').
text_line(360, '').
text_line(361, '%!  nth1(?N, ?List, ?Elem, ?Rest) is det.').
text_line(362, '%').
text_line(363, '%   As nth0/4, but counting starts at 1.').
text_line(364, '').
text_line(365, 'nth1(V, In, Element, Rest) :-').
text_line(366, '    var(V),').
text_line(367, '    !,').
text_line(368, '    generate_nth(1, V, In, Element, Rest).').
text_line(369, 'nth1(V, In, Element, Rest) :-').
text_line(370, '    must_be(positive_integer, V),').
text_line(371, '    succ(V0, V),').
text_line(372, '    find_nth0(V0, In, Element, Rest).').
text_line(373, '').
text_line(374, 'generate_nth(I, I, [Head|Rest], Head, Rest).').
text_line(375, 'generate_nth(I, IN, [H|List], El, [H|Rest]) :-').
text_line(376, '    I1 is I+1,').
text_line(377, '    generate_nth(I1, IN, List, El, Rest).').
text_line(378, '').
text_line(379, 'find_nth0(0, [Head|Rest], Head, Rest) :- !.').
text_line(380, 'find_nth0(N, [Head|Rest0], Elem, [Head|Rest]) :-').
text_line(381, '    M is N-1,').
text_line(382, '    find_nth0(M, Rest0, Elem, Rest).').
text_line(383, '').
text_line(384, '').
text_line(385, '%!  last(?List, ?Last)').
text_line(386, '%').
text_line(387, '%   Succeeds when Last is the last element   of  List. This predicate is').
text_line(388, '%   `semidet` if List is a list and `multi` if List is a partial list.').
text_line(389, '%').
text_line(390, '%   @compat There is no de-facto standard for the argument order of').
text_line(391, '%           last/2.  Be careful when porting code or use').
text_line(392, '%           append(_, [Last], List) as a portable alternative.').
text_line(393, '').
text_line(394, 'last([X|Xs], Last) :-').
text_line(395, '    last_(Xs, X, Last).').
text_line(396, '').
text_line(397, 'last_([], Last, Last).').
text_line(398, 'last_([X|Xs], _, Last) :-').
text_line(399, '    last_(Xs, X, Last).').
text_line(400, '').
text_line(401, '').
text_line(402, '%!  proper_length(@List, -Length) is semidet.').
text_line(403, '%').
text_line(404, '%   True when Length is the number of   elements  in the proper list').
text_line(405, '%   List.  This is equivalent to').
text_line(406, '%').
text_line(407, '%     ```').
text_line(408, '%     proper_length(List, Length) :-').
text_line(409, '%           is_list(List),').
text_line(410, '%           length(List, Length).').
text_line(411, '%     ```').
text_line(412, '').
text_line(413, 'proper_length(List, Length) :-').
text_line(414, '    \'$skip_list\'(Length0, List, Tail),').
text_line(415, '    Tail == [],').
text_line(416, '    Length = Length0.').
text_line(417, '').
text_line(418, '').
text_line(419, '%!  same_length(?List1, ?List2)').
text_line(420, '%').
text_line(421, '%   Is true when List1 and List2 are   lists with the same number of').
text_line(422, '%   elements. The predicate is deterministic if  at least one of the').
text_line(423, '%   arguments is a proper list.  It   is  non-deterministic  if both').
text_line(424, '%   arguments are partial lists.').
text_line(425, '%').
text_line(426, '%   @see length/2').
text_line(427, '').
text_line(428, 'same_length([], []).').
text_line(429, 'same_length([_|T1], [_|T2]) :-').
text_line(430, '    same_length(T1, T2).').
text_line(431, '').
text_line(432, '').
text_line(433, '%!  reverse(?List1, ?List2)').
text_line(434, '%').
text_line(435, '%   Is true when the elements of List2  are in reverse order compared to').
text_line(436, '%   List1. This predicate is deterministic if   either  list is a proper').
text_line(437, '%   list. If both  lists  are   _partial  lists_  backtracking generates').
text_line(438, '%   increasingly long lists.').
text_line(439, '').
text_line(440, 'reverse(Xs, Ys) :-').
text_line(441, '    reverse(Xs, Ys, [], Ys).').
text_line(442, '').
text_line(443, 'reverse([], [], Ys, Ys).').
text_line(444, 'reverse([X|Xs], [_|Bound], Rs, Ys) :-').
text_line(445, '    reverse(Xs, Bound, [X|Rs], Ys).').
text_line(446, '').
text_line(447, '').
text_line(448, '%!  permutation(?Xs, ?Ys) is nondet.').
text_line(449, '%').
text_line(450, '%   True when Xs is a permutation of Ys. This can solve for Ys given').
text_line(451, '%   Xs or Xs given Ys, or  even   enumerate  Xs and Ys together. The').
text_line(452, '%   predicate  permutation/2  is  primarily   intended  to  generate').
text_line(453, '%   permutations. Note that a list of  length N has N! permutations,').
text_line(454, '%   and  unbounded  permutation  generation   becomes  prohibitively').
text_line(455, '%   expensive, even for rather short lists (10! = 3,628,800).').
text_line(456, '%').
text_line(457, '%   If both Xs and Ys are provided  and both lists have equal length').
text_line(458, '%   the order is |Xs|^2. Simply testing  whether Xs is a permutation').
text_line(459, '%   of Ys can be  achieved  in   order  log(|Xs|)  using  msort/2 as').
text_line(460, '%   illustrated below with the `semidet` predicate is_permutation/2:').
text_line(461, '%').
text_line(462, '%     ```').
text_line(463, '%     is_permutation(Xs, Ys) :-').
text_line(464, '%       msort(Xs, Sorted),').
text_line(465, '%       msort(Ys, Sorted).').
text_line(466, '%     ```').
text_line(467, '%').
text_line(468, '%   The example below illustrates that Xs   and Ys being proper lists').
text_line(469, '%   is not a sufficient condition to use the above replacement.').
text_line(470, '%').
text_line(471, '%     ```').
text_line(472, '%     ?- permutation([1,2], [X,Y]).').
text_line(473, '%     X = 1, Y = 2 ;').
text_line(474, '%     X = 2, Y = 1 ;').
text_line(475, '%     false.').
text_line(476, '%     ```').
text_line(477, '%').
text_line(478, '%   @error  type_error(list, Arg) if either argument is not a proper').
text_line(479, '%           or partial list.').
text_line(480, '').
text_line(481, 'permutation(Xs, Ys) :-').
text_line(482, '    \'$skip_list\'(Xlen, Xs, XTail),').
text_line(483, '    \'$skip_list\'(Ylen, Ys, YTail),').
text_line(484, '    (   XTail == [], YTail == []            % both proper lists').
text_line(485, '    ->  Xlen == Ylen').
text_line(486, '    ;   var(XTail), YTail == []             % partial, proper').
text_line(487, '    ->  length(Xs, Ylen)').
text_line(488, '    ;   XTail == [], var(YTail)             % proper, partial').
text_line(489, '    ->  length(Ys, Xlen)').
text_line(490, '    ;   var(XTail), var(YTail)              % partial, partial').
text_line(491, '    ->  length(Xs, Len),').
text_line(492, '        length(Ys, Len)').
text_line(493, '    ;   must_be(list, Xs),                  % either is not a list').
text_line(494, '        must_be(list, Ys)').
text_line(495, '    ),').
text_line(496, '    perm(Xs, Ys).').
text_line(497, '').
text_line(498, 'perm([], []).').
text_line(499, 'perm(List, [First|Perm]) :-').
text_line(500, '    select(First, List, Rest),').
text_line(501, '    perm(Rest, Perm).').
text_line(502, '').
text_line(503, '%!  flatten(+NestedList, -FlatList) is det.').
text_line(504, '%').
text_line(505, '%   Is true if FlatList is a  non-nested version of NestedList. Note').
text_line(506, '%   that empty lists are removed. In   standard Prolog, this implies').
text_line(507, '%   that the atom \'[]\' is removed  too.   In  SWI7, `[]` is distinct').
text_line(508, '%   from \'[]\'.').
text_line(509, '%').
text_line(510, '%   Ending up needing flatten/2 often   indicates, like append/3 for').
text_line(511, '%   appending two lists, a bad design. Efficient code that generates').
text_line(512, '%   lists from generated small  lists   must  use  difference lists,').
text_line(513, '%   often possible through grammar rules for optimal readability.').
text_line(514, '%').
text_line(515, '%   @see append/2').
text_line(516, '').
text_line(517, 'flatten(List, FlatList) :-').
text_line(518, '    flatten(List, [], FlatList0),').
text_line(519, '    !,').
text_line(520, '    FlatList = FlatList0.').
text_line(521, '').
text_line(522, 'flatten(Var, Tl, [Var|Tl]) :-').
text_line(523, '    var(Var),').
text_line(524, '    !.').
text_line(525, 'flatten([], Tl, Tl) :- !.').
text_line(526, 'flatten([Hd|Tl], Tail, List) :-').
text_line(527, '    !,').
text_line(528, '    flatten(Hd, FlatHeadTail, List),').
text_line(529, '    flatten(Tl, Tail, FlatHeadTail).').
text_line(530, 'flatten(NonList, Tl, [NonList|Tl]).').
text_line(531, '').
text_line(532, '').
text_line(533, '\t\t /*******************************').
text_line(534, '\t\t *            CLUMPS\t\t*').
text_line(535, '\t\t *******************************/').
text_line(536, '').
text_line(537, '%!  clumped(+Items, -Pairs)').
text_line(538, '%').
text_line(539, '%   Pairs is a list  of  `Item-Count`   pairs  that  represents the _run').
text_line(540, '%   length encoding_ of Items.  For example:').
text_line(541, '%').
text_line(542, '%   ```').
text_line(543, '%   ?- clumped([a,a,b,a,a,a,a,c,c,c], R).').
text_line(544, '%   R = [a-2, b-1, a-4, c-3].').
text_line(545, '%   ```').
text_line(546, '%').
text_line(547, '%   @compat SICStus').
text_line(548, '').
text_line(549, 'clumped(Items, Counts) :-').
text_line(550, '    clump(Items, Counts).').
text_line(551, '').
text_line(552, 'clump([], []).').
text_line(553, 'clump([H|T0], [H-C|T]) :-').
text_line(554, '    ccount(T0, H, T1, 1, C),').
text_line(555, '    clump(T1, T).').
text_line(556, '').
text_line(557, 'ccount([H|T0], E, T, C0, C) :-').
text_line(558, '    E == H,').
text_line(559, '    !,').
text_line(560, '    C1 is C0+1,').
text_line(561, '    ccount(T0, E, T, C1, C).').
text_line(562, 'ccount(List, _, List, C, C).').
text_line(563, '').
text_line(564, '').
text_line(565, '%!  subseq(+List, -SubList, -Complement) is nondet.').
text_line(566, '%!  subseq(-List, +SubList, +Complement) is nondet.').
text_line(567, '%').
text_line(568, '%   Is true when SubList contains a subset   of  the elements of List in').
text_line(569, '%   the same order and Complement contains all   elements of List not in').
text_line(570, '%   SubList, also in the order they appear in List.').
text_line(571, '%').
text_line(572, '%   @compat SICStus.  The SWI-Prolog version raises an error for less').
text_line(573, '%   instantiated modes as these do not terminate.').
text_line(574, '').
text_line(575, 'subseq(L, S, C), is_list(L) => subseq_(L, S, C).').
text_line(576, 'subseq(L, S, C), is_list(S), is_list(C) => subseq_(L, S, C).').
text_line(577, 'subseq(L, S, C) =>').
text_line(578, '    must_be(list_or_partial_list, L),').
text_line(579, '    must_be(list_or_partial_list, S),').
text_line(580, '    must_be(list_or_partial_list, C),').
text_line(581, '    instantiation_error(L).').
text_line(582, '').
text_line(583, 'subseq_([], [], []).').
text_line(584, 'subseq_([H|T0], T1, [H|C]) :-').
text_line(585, '    subseq_(T0, T1, C).').
text_line(586, 'subseq_([H|T0], [H|T1], C) :-').
text_line(587, '    subseq_(T0, T1, C).').
text_line(588, '').
text_line(589, '').
text_line(590, '                 /*******************************').
text_line(591, '                 *       ORDER OPERATIONS       *').
text_line(592, '                 *******************************/').
text_line(593, '').
text_line(594, '%!  max_member(-Max, +List) is semidet.').
text_line(595, '%').
text_line(596, '%   True when Max is the largest  member   in  the standard order of').
text_line(597, '%   terms.  Fails if List is empty.').
text_line(598, '%').
text_line(599, '%   @see compare/3').
text_line(600, '%   @see max_list/2 for the maximum of a list of numbers.').
text_line(601, '').
text_line(602, 'max_member(Max, [H|T]) =>').
text_line(603, '    max_member_(T, H, Max).').
text_line(604, 'max_member(_, []) =>').
text_line(605, '    fail.').
text_line(606, '').
text_line(607, 'max_member_([], Max0, Max) =>').
text_line(608, '    Max = Max0.').
text_line(609, 'max_member_([H|T], Max0, Max) =>').
text_line(610, '    (   H @=< Max0').
text_line(611, '    ->  max_member_(T, Max0, Max)').
text_line(612, '    ;   max_member_(T, H, Max)').
text_line(613, '    ).').
text_line(614, '').
text_line(615, '').
text_line(616, '%!  min_member(-Min, +List) is semidet.').
text_line(617, '%').
text_line(618, '%   True when Min is the smallest member   in  the standard order of').
text_line(619, '%   terms. Fails if List is empty.').
text_line(620, '%').
text_line(621, '%   @see compare/3').
text_line(622, '%   @see min_list/2 for the minimum of a list of numbers.').
text_line(623, '').
text_line(624, 'min_member(Min, [H|T]) =>').
text_line(625, '    min_member_(T, H, Min).').
text_line(626, 'min_member(_, []) =>').
text_line(627, '    fail.').
text_line(628, '').
text_line(629, 'min_member_([], Min0, Min) =>').
text_line(630, '    Min = Min0.').
text_line(631, 'min_member_([H|T], Min0, Min) =>').
text_line(632, '    (   H @>= Min0').
text_line(633, '    ->  min_member_(T, Min0, Min)').
text_line(634, '    ;   min_member_(T, H, Min)').
text_line(635, '    ).').
text_line(636, '').
text_line(637, '').
text_line(638, '%!  max_member(:Pred, -Max, +List) is semidet.').
text_line(639, '%').
text_line(640, '%   True when Max is the largest member according to Pred, which must be').
text_line(641, '%   a 2-argument callable that behaves like   (@=<)/2.  Fails if List is').
text_line(642, '%   empty.  The following call is equivalent to max_member/2:').
text_line(643, '%').
text_line(644, '%       ?- max_member(@=<, X, [6,1,8,4]).').
text_line(645, '%       X = 8.').
text_line(646, '%').
text_line(647, '%   @see max_list/2 for the maximum of a list of numbers.').
text_line(648, '').
text_line(649, 'max_member(Pred, Max, [H|T]) =>').
text_line(650, '    max_member_(T, Pred, H, Max).').
text_line(651, 'max_member(_, _, []) =>').
text_line(652, '    fail.').
text_line(653, '').
text_line(654, 'max_member_([], _, Max0, Max) =>').
text_line(655, '    Max = Max0.').
text_line(656, 'max_member_([H|T], Pred, Max0, Max) =>').
text_line(657, '    (   call(Pred, H, Max0)').
text_line(658, '    ->  max_member_(T, Pred, Max0, Max)').
text_line(659, '    ;   max_member_(T, Pred, H, Max)').
text_line(660, '    ).').
text_line(661, '').
text_line(662, '').
text_line(663, '%!  min_member(:Pred, -Min, +List) is semidet.').
text_line(664, '%').
text_line(665, '%   True when Min is the smallest member   according to Pred, which must').
text_line(666, '%   be a 2-argument callable that behaves like (@=<)/2. Fails if List is').
text_line(667, '%   empty. The following call is equivalent to max_member/2:').
text_line(668, '%').
text_line(669, '%       ?- min_member(@=<, X, [6,1,8,4]).').
text_line(670, '%       X = 1.').
text_line(671, '%').
text_line(672, '%   @see min_list/2 for the minimum of a list of numbers.').
text_line(673, '').
text_line(674, 'min_member(Pred, Min, [H|T]) =>').
text_line(675, '    min_member_(T, Pred, H, Min).').
text_line(676, 'min_member(_, _, []) =>').
text_line(677, '    fail.').
text_line(678, '').
text_line(679, 'min_member_([], _, Min0, Min) =>').
text_line(680, '    Min = Min0.').
text_line(681, 'min_member_([H|T], Pred, Min0, Min) =>').
text_line(682, '    (   call(Pred, Min0, H)').
text_line(683, '    ->  min_member_(T, Pred, Min0, Min)').
text_line(684, '    ;   min_member_(T, Pred, H, Min)').
text_line(685, '    ).').
text_line(686, '').
text_line(687, '').
text_line(688, '                 /*******************************').
text_line(689, '                 *       LISTS OF NUMBERS       *').
text_line(690, '                 *******************************/').
text_line(691, '').
text_line(692, '%!  sum_list(+List, -Sum) is det.').
text_line(693, '%').
text_line(694, '%   Sum is the result of adding all numbers in List.').
text_line(695, '').
text_line(696, 'sum_list(Xs, Sum) :-').
text_line(697, '    sum_list(Xs, 0, Sum).').
text_line(698, '').
text_line(699, 'sum_list([], Sum0, Sum) =>').
text_line(700, '    Sum = Sum0.').
text_line(701, 'sum_list([X|Xs], Sum0, Sum) =>').
text_line(702, '    Sum1 is Sum0 + X,').
text_line(703, '    sum_list(Xs, Sum1, Sum).').
text_line(704, '').
text_line(705, '%!  max_list(+List:list(number), -Max:number) is semidet.').
text_line(706, '%').
text_line(707, '%   True if Max is the largest number in List.  Fails if List is').
text_line(708, '%   empty.').
text_line(709, '%').
text_line(710, '%   @see max_member/2.').
text_line(711, '').
text_line(712, 'max_list([H|T], Max) =>').
text_line(713, '    max_list(T, H, Max).').
text_line(714, 'max_list([], _) => fail.').
text_line(715, '').
text_line(716, 'max_list([], Max0, Max) =>').
text_line(717, '    Max = Max0.').
text_line(718, 'max_list([H|T], Max0, Max) =>').
text_line(719, '    Max1 is max(H, Max0),').
text_line(720, '    max_list(T, Max1, Max).').
text_line(721, '').
text_line(722, '').
text_line(723, '%!  min_list(+List:list(number), -Min:number) is semidet.').
text_line(724, '%').
text_line(725, '%   True if Min is the smallest  number   in  List. Fails if List is').
text_line(726, '%   empty.').
text_line(727, '%').
text_line(728, '%   @see min_member/2.').
text_line(729, '').
text_line(730, 'min_list([H|T], Min) =>').
text_line(731, '    min_list(T, H, Min).').
text_line(732, 'min_list([], _) => fail.').
text_line(733, '').
text_line(734, 'min_list([], Min0, Min) =>').
text_line(735, '    Min = Min0.').
text_line(736, 'min_list([H|T], Min0, Min) =>').
text_line(737, '    Min1 is min(H, Min0),').
text_line(738, '    min_list(T, Min1, Min).').
text_line(739, '').
text_line(740, '').
text_line(741, '%!  numlist(+Low, +High, -List) is semidet.').
text_line(742, '%').
text_line(743, '%   List is a list [Low, Low+1, ... High].  Fails if High < Low.').
text_line(744, '%').
text_line(745, '%   @error type_error(integer, Low)').
text_line(746, '%   @error type_error(integer, High)').
text_line(747, '').
text_line(748, 'numlist(L, U, Ns) :-').
text_line(749, '    must_be(integer, L),').
text_line(750, '    must_be(integer, U),').
text_line(751, '    L =< U,').
text_line(752, '    numlist_(L, U, Ns).').
text_line(753, '').
text_line(754, 'numlist_(U, U, List) :-').
text_line(755, '    !,').
text_line(756, '    List = [U].').
text_line(757, 'numlist_(L, U, [L|Ns]) :-').
text_line(758, '    L2 is L+1,').
text_line(759, '    numlist_(L2, U, Ns).').
text_line(760, '').
text_line(761, '').
text_line(762, '                /********************************').
text_line(763, '                *       SET MANIPULATION        *').
text_line(764, '                *********************************/').
text_line(765, '').
text_line(766, '%!  is_set(@Set) is semidet.').
text_line(767, '%').
text_line(768, '%   True if Set is a proper  list without duplicates. Equivalence is').
text_line(769, '%   based on ==/2. The  implementation   uses  sort/2, which implies').
text_line(770, '%   that the complexity is N*log(N) and   the  predicate may cause a').
text_line(771, '%   resource-error. There are no other error conditions.').
text_line(772, '').
text_line(773, 'is_set(Set) :-').
text_line(774, '    \'$skip_list\'(Len, Set, Tail),').
text_line(775, '    Tail == [],                             % Proper list').
text_line(776, '    sort(Set, Sorted),').
text_line(777, '    length(Sorted, Len).').
text_line(778, '').
text_line(779, '').
text_line(780, '%!  list_to_set(+List, ?Set) is det.').
text_line(781, '%').
text_line(782, '%   True when Set has the same elements   as List in the same order.').
text_line(783, '%   The left-most copy of duplicate elements   is retained. List may').
text_line(784, '%   contain  variables.  Elements  _E1_  and   _E2_  are  considered').
text_line(785, '%   duplicates iff _E1_  ==  _E2_  holds.   The  complexity  of  the').
text_line(786, '%   implementation is N*log(N).').
text_line(787, '%').
text_line(788, '%   @see    sort/2 can be used to create an ordered set.  Many').
text_line(789, '%           set operations on ordered sets are order N rather than').
text_line(790, '%           order N**2.  The list_to_set/2 predicate is more').
text_line(791, '%           expensive than sort/2 because it involves, two sorts').
text_line(792, '%           and a linear scan.').
text_line(793, '%   @compat Up to version 6.3.11, list_to_set/2 had complexity').
text_line(794, '%           N**2 and equality was tested using =/2.').
text_line(795, '%   @error  List is type-checked.').
text_line(796, '').
text_line(797, 'list_to_set(List, Set) :-').
text_line(798, '    must_be(list, List),').
text_line(799, '    number_list(List, 1, Numbered),').
text_line(800, '    sort(1, @=<, Numbered, ONum),').
text_line(801, '    remove_dup_keys(ONum, NumSet),').
text_line(802, '    sort(2, @=<, NumSet, ONumSet),').
text_line(803, '    pairs_keys(ONumSet, Set).').
text_line(804, '').
text_line(805, 'number_list([], _, []).').
text_line(806, 'number_list([H|T0], N, [H-N|T]) :-').
text_line(807, '    N1 is N+1,').
text_line(808, '    number_list(T0, N1, T).').
text_line(809, '').
text_line(810, 'remove_dup_keys([], []).').
text_line(811, 'remove_dup_keys([H|T0], [H|T]) :-').
text_line(812, '    H = V-_,').
text_line(813, '    remove_same_key(T0, V, T1),').
text_line(814, '    remove_dup_keys(T1, T).').
text_line(815, '').
text_line(816, 'remove_same_key([V1-_|T0], V, T) :-').
text_line(817, '    V1 == V,').
text_line(818, '    !,').
text_line(819, '    remove_same_key(T0, V, T).').
text_line(820, 'remove_same_key(L, _, L).').
text_line(821, '').
text_line(822, '').
text_line(823, '%!  intersection(+Set1, +Set2, -Set3) is det.').
text_line(824, '%').
text_line(825, '%   True if Set3 unifies with the  intersection   of  Set1 and Set2. The').
text_line(826, '%   complexity of this predicate is |Set1|*|Set2|. A _set_ is defined to').
text_line(827, '%   be an unordered list  without   duplicates.  Elements are considered').
text_line(828, '%   duplicates if they can be unified.').
text_line(829, '%').
text_line(830, '%   @see ord_intersection/3.').
text_line(831, '').
text_line(832, 'intersection([], _, Set) =>').
text_line(833, '    Set = [].').
text_line(834, 'intersection([X|T], L, Intersect) =>').
text_line(835, '    (   memberchk(X, L)').
text_line(836, '    ->  Intersect = [X|R],').
text_line(837, '        intersection(T, L, R)').
text_line(838, '    ;   intersection(T, L, Intersect)').
text_line(839, '    ).').
text_line(840, '').
text_line(841, '%!  union(+Set1, +Set2, -Set3) is det.').
text_line(842, '%').
text_line(843, '%   True if Set3 unifies with the union of  the lists Set1 and Set2. The').
text_line(844, '%   complexity of this predicate is |Set1|*|Set2|. A _set_ is defined to').
text_line(845, '%   be an unordered list  without   duplicates.  Elements are considered').
text_line(846, '%   duplicates if they can be unified.').
text_line(847, '%').
text_line(848, '%   @see ord_union/3').
text_line(849, '').
text_line(850, 'union([], L0, L) =>').
text_line(851, '    L = L0.').
text_line(852, 'union([H|T], L, Union) =>').
text_line(853, '    (   memberchk(H, L)').
text_line(854, '    ->  union(T, L, Union)').
text_line(855, '    ;   Union = [H|R],').
text_line(856, '        union(T, L, R)').
text_line(857, '    ).').
text_line(858, '').
text_line(859, '%!  subset(+SubSet, +Set) is semidet.').
text_line(860, '%').
text_line(861, '%   True if all elements of SubSet  belong   to  Set as well. Membership').
text_line(862, '%   test is based on memberchk/2. The   complexity  is |SubSet|*|Set|. A').
text_line(863, '%   _set_ is defined  to  be  an   unordered  list  without  duplicates.').
text_line(864, '%   Elements are considered duplicates if they can be unified.').
text_line(865, '%').
text_line(866, '%   @see ord_subset/2.').
text_line(867, '').
text_line(868, 'subset([], _) => true.').
text_line(869, 'subset([E|R], Set) =>').
text_line(870, '    memberchk(E, Set),').
text_line(871, '    subset(R, Set).').
text_line(872, '').
text_line(873, '').
text_line(874, '%!  subtract(+Set, +Delete, -Result) is det.').
text_line(875, '%').
text_line(876, '%   Delete all elements  in  Delete  from   Set.  Deletion  is  based on').
text_line(877, '%   unification using memberchk/2. The complexity   is |Delete|*|Set|. A').
text_line(878, '%   _set_ is defined  to  be  an   unordered  list  without  duplicates.').
text_line(879, '%   Elements are considered duplicates if they can be unified.').
text_line(880, '%').
text_line(881, '%   @see ord_subtract/3.').
text_line(882, '').
text_line(883, 'subtract([], _, R) =>').
text_line(884, '    R = [].').
text_line(885, 'subtract([E|T], D, R) =>').
text_line(886, '    (   memberchk(E, D)').
text_line(887, '    ->  subtract(T, D, R)').
text_line(888, '    ;   R = [E|R1],').
text_line(889, '        subtract(T, D, R1)').
text_line(890, '    ).').
text_line(891, '/*  Part of SWI-Prolog').
text_line(892, '').
text_line(893, '    Author:        Jan Wielemaker and Jon Jagger').
text_line(894, '    E-mail:        J.Wielemaker@vu.nl').
text_line(895, '    WWW:           http://www.swi-prolog.org').
text_line(896, '    Copyright (c)  2001-2021, University of Amsterdam').
text_line(897, '                              VU University Amsterdam').
text_line(898, '                              SWI-Prolog Solutions b.v.').
text_line(899, '    All rights reserved.').
text_line(900, '').
text_line(901, '    Redistribution and use in source and binary forms, with or without').
text_line(902, '    modification, are permitted provided that the following conditions').
text_line(903, '    are met:').
text_line(904, '').
text_line(905, '    1. Redistributions of source code must retain the above copyright').
text_line(906, '       notice, this list of conditions and the following disclaimer.').
text_line(907, '').
text_line(908, '    2. Redistributions in binary form must reproduce the above copyright').
text_line(909, '       notice, this list of conditions and the following disclaimer in').
text_line(910, '       the documentation and/or other materials provided with the').
text_line(911, '       distribution.').
text_line(912, '').
text_line(913, '    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS').
text_line(914, '    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT').
text_line(915, '    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS').
text_line(916, '    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE').
text_line(917, '    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,').
text_line(918, '    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,').
text_line(919, '    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;').
text_line(920, '    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER').
text_line(921, '    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT').
text_line(922, '    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN').
text_line(923, '    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE').
text_line(924, '    POSSIBILITY OF SUCH DAMAGE.').
text_line(925, */).
text_line(926, '').
text_line(927, ':- module(ordsets,').
text_line(928, '          [ is_ordset/1,                % @Term').
text_line(929, '            list_to_ord_set/2,          % +List, -OrdSet').
text_line(930, '            ord_add_element/3,          % +Set, +Element, -NewSet').
text_line(931, '            ord_del_element/3,          % +Set, +Element, -NewSet').
text_line(932, '            ord_selectchk/3,            % +Item, ?Set1, ?Set2').
text_line(933, '            ord_intersect/2,            % +Set1, +Set2 (test non-empty)').
text_line(934, '            ord_intersect/3,            % +Set1, +Set2, -Intersection').
text_line(935, '            ord_intersection/3,         % +Set1, +Set2, -Intersection').
text_line(936, '            ord_intersection/4,         % +Set1, +Set2, -Intersection, -Diff').
text_line(937, '            ord_disjoint/2,             % +Set1, +Set2').
text_line(938, '            ord_subtract/3,             % +Set, +Delete, -Remaining').
text_line(939, '            ord_union/2,                % +SetOfOrdSets, -Set').
text_line(940, '            ord_union/3,                % +Set1, +Set2, -Union').
text_line(941, '            ord_union/4,                % +Set1, +Set2, -Union, -New').
text_line(942, '            ord_subset/2,               % +Sub, +Super (test Sub is in Super)').
text_line(943, '                                        % Non-Quintus extensions').
text_line(944, '            ord_empty/1,                % ?Set').
text_line(945, '            ord_memberchk/2,            % +Element, +Set,').
text_line(946, '            ord_range/4,                % +Set, +Min, +Max, -Range').
text_line(947, '            ord_symdiff/3,              % +Set1, +Set2, ?Diff').
text_line(948, '                                        % SICSTus extensions').
text_line(949, '            ord_seteq/2,                % +Set1, +Set2').
text_line(950, '            ord_intersection/2          % +PowerSet, -Intersection').
text_line(951, '          ]).').
text_line(952, ':- use_module(library(error)).').
text_line(953, '').
text_line(954, ':- set_prolog_flag(generate_debug_info, false).').
text_line(955, '').
text_line(956, '/** <module> Ordered set manipulation').
text_line(957, '').
text_line(958, 'Ordered sets are lists with unique elements sorted to the standard order').
text_line(959, 'of terms (see sort/2). Exploiting ordering,   many of the set operations').
text_line(960, 'can be expressed in order N rather  than N^2 when dealing with unordered').
text_line(961, 'sets that may contain duplicates. The library(ordsets) is available in a').
text_line(962, 'number of Prolog implementations. Our  predicates   are  designed  to be').
text_line(963, 'compatible  with  common  practice   in    the   Prolog  community.  The').
text_line(964, 'implementation is incomplete and  relies   partly  on  library(oset), an').
text_line(965, 'older ordered set library distributed  with SWI-Prolog. New applications').
text_line(966, 'are advised to use library(ordsets).').
text_line(967, '').
text_line(968, 'Some  of  these  predicates  match    directly   to  corresponding  list').
text_line(969, 'operations. It is advised to use the  versions from this library to make').
text_line(970, 'clear you are operating on ordered sets.   An exception is member/2. See').
text_line(971, 'ord_memberchk/2.').
text_line(972, '').
text_line(973, 'The ordsets library is based  on  the   standard  order  of  terms. This').
text_line(974, 'implies it can handle  all  Prolog   terms,  including  variables.  Note').
text_line(975, 'however, that the ordering is not stable  if   a  term inside the set is').
text_line(976, 'further instantiated. Also  note  that   variable  ordering  changes  if').
text_line(977, 'variables in the set are unified with each   other  or a variable in the').
text_line(978, 'set is unified with a variable that  is `older\' than the newest variable').
text_line(979, 'in the set. In  practice,  this  implies   that  it  is  allowed  to use').
text_line(980, 'member(X, OrdSet) on an ordered set that holds  variables only if X is a').
text_line(981, 'fresh variable. In other cases one should   cease  using it as an ordset').
text_line(982, 'because the order it relies on may have been changed.').
text_line(983, */).
text_line(984, '').
text_line(985, '%!  is_ordset(@Term) is semidet.').
text_line(986, '%').
text_line(987, '%   True if Term is an ordered set.   All predicates in this library').
text_line(988, '%   expect ordered sets as input arguments.  Failing to fullfil this').
text_line(989, '%   assumption results in undefined   behaviour.  Typically, ordered').
text_line(990, '%   sets are created by predicates  from   this  library,  sort/2 or').
text_line(991, '%   setof/3.').
text_line(992, '').
text_line(993, 'is_ordset(Term) :-').
text_line(994, '    is_list(Term),').
text_line(995, '    is_ordset2(Term).').
text_line(996, '').
text_line(997, 'is_ordset2([]).').
text_line(998, 'is_ordset2([H|T]) :-').
text_line(999, '    is_ordset3(T, H).').
text_line(1000, '').
text_line(1001, 'is_ordset3([], _).').
text_line(1002, 'is_ordset3([H2|T], H) :-').
text_line(1003, '    H2 @> H,').
text_line(1004, '    is_ordset3(T, H2).').
text_line(1005, '').
text_line(1006, '').
text_line(1007, '%!  ord_empty(?List) is semidet.').
text_line(1008, '%').
text_line(1009, '%   True when List is the  empty   ordered  set. Simply unifies list').
text_line(1010, '%   with the empty list. Not part of Quintus.').
text_line(1011, '').
text_line(1012, 'ord_empty([]).').
text_line(1013, '').
text_line(1014, '').
text_line(1015, '%!  ord_seteq(+Set1, +Set2) is semidet.').
text_line(1016, '%').
text_line(1017, '%   True if Set1 and Set2  have  the   same  elements.  As  both are').
text_line(1018, '%   canonical sorted lists, this is the same as ==/2.').
text_line(1019, '%').
text_line(1020, '%   @compat sicstus').
text_line(1021, '').
text_line(1022, 'ord_seteq(Set1, Set2) :-').
text_line(1023, '    Set1 == Set2.').
text_line(1024, '').
text_line(1025, '').
text_line(1026, '%!  list_to_ord_set(+List, -OrdSet) is det.').
text_line(1027, '%').
text_line(1028, '%   Transform a list into an ordered set.  This is the same as').
text_line(1029, '%   sorting the list.').
text_line(1030, '').
text_line(1031, 'list_to_ord_set(List, Set) :-').
text_line(1032, '    sort(List, Set).').
text_line(1033, '').
text_line(1034, '').
text_line(1035, '%!  ord_intersect(+Set1, +Set2) is semidet.').
text_line(1036, '%').
text_line(1037, '%   True if both ordered sets have a non-empty intersection.').
text_line(1038, '').
text_line(1039, 'ord_intersect([H1|T1], L2) :-').
text_line(1040, '    ord_intersect_(L2, H1, T1).').
text_line(1041, '').
text_line(1042, 'ord_intersect_([H2|T2], H1, T1) :-').
text_line(1043, '    compare(Order, H1, H2),').
text_line(1044, '    ord_intersect__(Order, H1, T1, H2, T2).').
text_line(1045, '').
text_line(1046, 'ord_intersect__(<, _H1, T1,  H2, T2) :-').
text_line(1047, '    ord_intersect_(T1, H2, T2).').
text_line(1048, 'ord_intersect__(=, _H1, _T1, _H2, _T2).').
text_line(1049, 'ord_intersect__(>, H1, T1,  _H2, T2) :-').
text_line(1050, '    ord_intersect_(T2, H1, T1).').
text_line(1051, '').
text_line(1052, '').
text_line(1053, '%!  ord_disjoint(+Set1, +Set2) is semidet.').
text_line(1054, '%').
text_line(1055, '%   True if Set1 and Set2  have  no   common  elements.  This is the').
text_line(1056, '%   negation of ord_intersect/2.').
text_line(1057, '').
text_line(1058, 'ord_disjoint(Set1, Set2) :-').
text_line(1059, '    \\+ ord_intersect(Set1, Set2).').
text_line(1060, '').
text_line(1061, '').
text_line(1062, '%!  ord_intersect(+Set1, +Set2, -Intersection)').
text_line(1063, '%').
text_line(1064, '%   Intersection  holds  the  common  elements  of  Set1  and  Set2.').
text_line(1065, '%').
text_line(1066, '%   @deprecated Use ord_intersection/3').
text_line(1067, '').
text_line(1068, 'ord_intersect(Set1, Set2, Intersection) :-').
text_line(1069, '    ord_intersection(Set1, Set2, Intersection).').
text_line(1070, '').
text_line(1071, '').
text_line(1072, '%!  ord_intersection(+PowerSet, -Intersection) is semidet.').
text_line(1073, '%').
text_line(1074, '%   Intersection of a powerset. True when Intersection is an ordered set').
text_line(1075, '%   holding all elements common  to  all   sets  in  PowerSet.  Fails if').
text_line(1076, '%   PowerSet is an empty list.').
text_line(1077, '%').
text_line(1078, '%   @compat sicstus').
text_line(1079, '').
text_line(1080, 'ord_intersection(PowerSet, Intersection) :-').
text_line(1081, '    must_be(list, PowerSet),').
text_line(1082, '    key_by_length(PowerSet, Pairs),').
text_line(1083, '    keysort(Pairs, [_-S|Sorted]),').
text_line(1084, '    l_int(Sorted, S, Intersection).').
text_line(1085, '').
text_line(1086, 'key_by_length([], []).').
text_line(1087, 'key_by_length([H|T0], [L-H|T]) :-').
text_line(1088, '    \'$skip_list\'(L, H, Tail),').
text_line(1089, '    (   Tail == []').
text_line(1090, '    ->  key_by_length(T0, T)').
text_line(1091, '    ;   type_error(list, H)').
text_line(1092, '    ).').
text_line(1093, '').
text_line(1094, 'l_int(_, [], I) =>').
text_line(1095, '    I = [].').
text_line(1096, 'l_int([], S, I) =>').
text_line(1097, '    I = S.').
text_line(1098, 'l_int([_-H|T], S0, S) =>').
text_line(1099, '    ord_intersection(S0, H, S1),').
text_line(1100, '    l_int(T, S1, S).').
text_line(1101, '').
text_line(1102, '').
text_line(1103, '%!  ord_intersection(+Set1, +Set2, -Intersection) is det.').
text_line(1104, '%').
text_line(1105, '%   Intersection holds the common  elements  of   Set1  and  Set2.  Uses').
text_line(1106, '%   ord_disjoint/2 if Intersection is bound to `[]` on entry.').
text_line(1107, '').
text_line(1108, 'ord_intersection(Set1, Set2, Intersection) :-').
text_line(1109, '    (   Intersection == []').
text_line(1110, '    ->  ord_disjoint(Set1, Set2)').
text_line(1111, '    ;   ord_intersection_(Set1, Set2, Intersection)').
text_line(1112, '    ).').
text_line(1113, '').
text_line(1114, 'ord_intersection_([], _Int, []).').
text_line(1115, 'ord_intersection_([H1|T1], L2, Int) :-').
text_line(1116, '    isect2(L2, H1, T1, Int).').
text_line(1117, '').
text_line(1118, 'isect2([], _H1, _T1, []).').
text_line(1119, 'isect2([H2|T2], H1, T1, Int) :-').
text_line(1120, '    compare(Order, H1, H2),').
text_line(1121, '    isect3(Order, H1, T1, H2, T2, Int).').
text_line(1122, '').
text_line(1123, 'isect3(<, _H1, T1,  H2, T2, Int) :-').
text_line(1124, '    isect2(T1, H2, T2, Int).').
text_line(1125, 'isect3(=, H1, T1, _H2, T2, [H1|Int]) :-').
text_line(1126, '    ord_intersection_(T1, T2, Int).').
text_line(1127, 'isect3(>, H1, T1,  _H2, T2, Int) :-').
text_line(1128, '    isect2(T2, H1, T1, Int).').
text_line(1129, '').
text_line(1130, '').
text_line(1131, '%!  ord_intersection(+Set1, +Set2, ?Intersection, ?Difference) is det.').
text_line(1132, '%').
text_line(1133, '%   Intersection  and  difference   between    two   ordered   sets.').
text_line(1134, '%   Intersection is the intersection between   Set1  and Set2, while').
text_line(1135, '%   Difference is defined by ord_subtract(Set2, Set1, Difference).').
text_line(1136, '%').
text_line(1137, '%   @see ord_intersection/3 and ord_subtract/3.').
text_line(1138, '').
text_line(1139, 'ord_intersection([], L, [], L) :- !.').
text_line(1140, 'ord_intersection([_|_], [], [], []) :- !.').
text_line(1141, 'ord_intersection([H1|T1], [H2|T2], Intersection, Difference) :-').
text_line(1142, '    compare(Diff, H1, H2),').
text_line(1143, '    ord_intersection2(Diff, H1, T1, H2, T2, Intersection, Difference).').
text_line(1144, '').
text_line(1145, 'ord_intersection2(=, H1, T1, _H2, T2, [H1|T], Difference) :-').
text_line(1146, '    ord_intersection(T1, T2, T, Difference).').
text_line(1147, 'ord_intersection2(<, _, T1, H2, T2, Intersection, Difference) :-').
text_line(1148, '    ord_intersection(T1, [H2|T2], Intersection, Difference).').
text_line(1149, 'ord_intersection2(>, H1, T1, H2, T2, Intersection, [H2|HDiff]) :-').
text_line(1150, '    ord_intersection([H1|T1], T2, Intersection, HDiff).').
text_line(1151, '').
text_line(1152, '').
text_line(1153, '%!  ord_add_element(+Set1, +Element, ?Set2) is det.').
text_line(1154, '%').
text_line(1155, '%   Insert  an  element  into  the  set.    This   is  the  same  as').
text_line(1156, '%   ord_union(Set1, [Element], Set2).').
text_line(1157, '').
text_line(1158, 'ord_add_element([], El, [El]).').
text_line(1159, 'ord_add_element([H|T], El, Add) :-').
text_line(1160, '    compare(Order, H, El),').
text_line(1161, '    addel(Order, H, T, El, Add).').
text_line(1162, '').
text_line(1163, 'addel(<, H, T,  El, [H|Add]) :-').
text_line(1164, '    ord_add_element(T, El, Add).').
text_line(1165, 'addel(=, H, T, _El, [H|T]).').
text_line(1166, 'addel(>, H, T,  El, [El,H|T]).').
text_line(1167, '').
text_line(1168, '').
text_line(1169, '').
text_line(1170, '%!  ord_del_element(+Set, +Element, -NewSet) is det.').
text_line(1171, '%').
text_line(1172, '%   Delete an element from an  ordered  set.   This  is  the same as').
text_line(1173, '%   ord_subtract(Set, [Element], NewSet).').
text_line(1174, '').
text_line(1175, 'ord_del_element([], _El, []).').
text_line(1176, 'ord_del_element([H|T], El, Del) :-').
text_line(1177, '    compare(Order, H, El),').
text_line(1178, '    delel(Order, H, T, El, Del).').
text_line(1179, '').
text_line(1180, 'delel(<,  H, T,  El, [H|Del]) :-').
text_line(1181, '    ord_del_element(T, El, Del).').
text_line(1182, 'delel(=, _H, T, _El, T).').
text_line(1183, 'delel(>,  H, T, _El, [H|T]).').
text_line(1184, '').
text_line(1185, '').
text_line(1186, '%!  ord_selectchk(+Item, ?Set1, ?Set2) is semidet.').
text_line(1187, '%').
text_line(1188, '%   Selectchk/3,  specialised  for  ordered  sets.    Is  true  when').
text_line(1189, '%   select(Item, Set1, Set2) and Set1, Set2   are  both sorted lists').
text_line(1190, '%   without duplicates. This implementation is only expected to work').
text_line(1191, '%   for Item ground and either Set1 or Set2 ground. The "chk" suffix').
text_line(1192, '%   is meant to remind you of   memberchk/2,  which also expects its').
text_line(1193, '%   first  argument  to  be  ground.    ord_selectchk(X,  S,  T)  =>').
text_line(1194, '%   ord_memberchk(X, S) & \\+ ord_memberchk(X, T).').
text_line(1195, '%').
text_line(1196, '%   @author Richard O\'Keefe').
text_line(1197, '').
text_line(1198, 'ord_selectchk(Item, [X|Set1], [X|Set2]) :-').
text_line(1199, '    X @< Item,').
text_line(1200, '    !,').
text_line(1201, '    ord_selectchk(Item, Set1, Set2).').
text_line(1202, 'ord_selectchk(Item, [Item|Set1], Set1) :-').
text_line(1203, '    (   Set1 == []').
text_line(1204, '    ->  true').
text_line(1205, '    ;   Set1 = [Y|_]').
text_line(1206, '    ->  Item @< Y').
text_line(1207, '    ).').
text_line(1208, '').
text_line(1209, '').
text_line(1210, '%!  ord_memberchk(+Element, +OrdSet) is semidet.').
text_line(1211, '%').
text_line(1212, '%   True if Element is a member of   OrdSet, compared using ==. Note').
text_line(1213, '%   that _enumerating_ elements of an ordered  set can be done using').
text_line(1214, '%   member/2.').
text_line(1215, '%').
text_line(1216, '%   Some Prolog implementations also provide  ord_member/2, with the').
text_line(1217, '%   same semantics as ord_memberchk/2.  We   believe  that  having a').
text_line(1218, '%   semidet ord_member/2 is unacceptably inconsistent with the *_chk').
text_line(1219, '%   convention.  Portable  code  should    use   ord_memberchk/2  or').
text_line(1220, '%   member/2.').
text_line(1221, '%').
text_line(1222, '%   @author Richard O\'Keefe').
text_line(1223, '').
text_line(1224, 'ord_memberchk(Item, [X1,X2,X3,X4|Xs]) :-').
text_line(1225, '    !,').
text_line(1226, '    compare(R4, Item, X4),').
text_line(1227, '    (   R4 = (>) -> ord_memberchk(Item, Xs)').
text_line(1228, '    ;   R4 = (<) ->').
text_line(1229, '        compare(R2, Item, X2),').
text_line(1230, '        (   R2 = (>) -> Item == X3').
text_line(1231, '        ;   R2 = (<) -> Item == X1').
text_line(1232, '        ;/* R2 = (=),   Item == X2 */ true').
text_line(1233, '        )').
text_line(1234, '    ;/* R4 = (=) */ true').
text_line(1235, '    ).').
text_line(1236, 'ord_memberchk(Item, [X1,X2|Xs]) :-').
text_line(1237, '    !,').
text_line(1238, '    compare(R2, Item, X2),').
text_line(1239, '    (   R2 = (>) -> ord_memberchk(Item, Xs)').
text_line(1240, '    ;   R2 = (<) -> Item == X1').
text_line(1241, '    ;/* R2 = (=) */ true').
text_line(1242, '    ).').
text_line(1243, 'ord_memberchk(Item, [X1]) :-').
text_line(1244, '    Item == X1.').
text_line(1245, '').
text_line(1246, '%!  ord_range(+Set, +Min, +Max, -Range) is det.').
text_line(1247, '%').
text_line(1248, '%   Retrieves a range of elements between `Min` and `Max` (inclusive)').
text_line(1249, '%   from a set using standard term comparison.').
text_line(1250, '').
text_line(1251, 'ord_range([X1, X2, X3, X4|Xs], Min, Max, Range) =>').
text_line(1252, '    (   X4 @< Min').
text_line(1253, '    ->  ord_range(Xs, Min, Max, Range)').
text_line(1254, '    ;   (   X2 @< Min').
text_line(1255, '        ->  (   X3 @< Min').
text_line(1256, '            ->  ord_take([X4 | Xs], Max, Range)').
text_line(1257, '            ;   ord_take([X3, X4 | Xs], Max, Range)').
text_line(1258, '            )').
text_line(1259, '        ;   (   X1 @< Min').
text_line(1260, '            ->  ord_take([X2, X3, X4 | Xs], Max, Range)').
text_line(1261, '            ;   ord_take([X1, X2, X3, X4 | Xs], Max, Range)').
text_line(1262, '            )').
text_line(1263, '        )').
text_line(1264, '    ).').
text_line(1265, 'ord_range([X1, X2 | Xs], Min, Max, Range) =>').
text_line(1266, '    (   X2 @< Min').
text_line(1267, '    ->  ord_range(Xs, Min, Max, Range)').
text_line(1268, '    ;   (   X1 @< Min').
text_line(1269, '        ->  ord_take([X2 | Xs], Max, Range)').
text_line(1270, '        ;   ord_take([X1, X2 | Xs], Max, Range)').
text_line(1271, '        )').
text_line(1272, '    ).').
text_line(1273, 'ord_range([X], Min, Max, Range) =>').
text_line(1274, '    (   X @>= Min, X @=< Max').
text_line(1275, '    -> Range = [X]').
text_line(1276, '    ;   Range = []').
text_line(1277, '    ).').
text_line(1278, 'ord_range([], _Min, _Max, Range) =>').
text_line(1279, '    Range = [].').
text_line(1280, '').
text_line(1281, 'ord_take([X1, X2, X3, X4|Xs], Max, Range) =>').
text_line(1282, '    (   X4 @=< Max').
text_line(1283, '    ->  Range = [X1, X2, X3, X4|Rest],').
text_line(1284, '        ord_take(Xs, Max, Rest)').
text_line(1285, '    ;   (   X2 @=< Max').
text_line(1286, '        ->  (   X3 @=< Max').
text_line(1287, '            ->  Range = [X1, X2, X3]').
text_line(1288, '            ;   Range = [X1, X2]').
text_line(1289, '            )').
text_line(1290, '        ;   (   X1 @=< Max').
text_line(1291, '            ->  Range = [X1]').
text_line(1292, '            ;   Range = []').
text_line(1293, '            )').
text_line(1294, '        )').
text_line(1295, '    ).').
text_line(1296, 'ord_take([X1, X2 | Xs], Max, Range) =>').
text_line(1297, '    (   X2 @=< Max').
text_line(1298, '    ->  Range = [X1, X2 | Rest],').
text_line(1299, '        ord_take(Xs, Max, Rest)').
text_line(1300, '    ;   (   X1 @=< Max').
text_line(1301, '        ->  Range = [X1]').
text_line(1302, '        ;   Range = []').
text_line(1303, '        )').
text_line(1304, '    ).').
text_line(1305, 'ord_take([X], Max, Range) =>').
text_line(1306, '    (   X @=< Max').
text_line(1307, '    ->  Range = [X]').
text_line(1308, '    ;   Range = []').
text_line(1309, '    ).').
text_line(1310, 'ord_take([], _Max, Range) =>').
text_line(1311, '    Range = [].').
text_line(1312, '').
text_line(1313, '%!  ord_subset(+Sub, +Super) is semidet.').
text_line(1314, '%').
text_line(1315, '%   Is true if all elements of Sub are in Super').
text_line(1316, '').
text_line(1317, 'ord_subset([], _).').
text_line(1318, 'ord_subset([H1|T1], [H2|T2]) :-').
text_line(1319, '    compare(Order, H1, H2),').
text_line(1320, '    ord_subset_(Order, H1, T1, T2).').
text_line(1321, '').
text_line(1322, 'ord_subset_(>, H1, T1, [H2|T2]) :-').
text_line(1323, '    compare(Order, H1, H2),').
text_line(1324, '    ord_subset_(Order, H1, T1, T2).').
text_line(1325, 'ord_subset_(=, _, T1, T2) :-').
text_line(1326, '    ord_subset(T1, T2).').
text_line(1327, '').
text_line(1328, '').
text_line(1329, '%!  ord_subtract(+InOSet, +NotInOSet, -Diff) is det.').
text_line(1330, '%').
text_line(1331, '%   Diff is the set holding all elements of InOSet that are not in').
text_line(1332, '%   NotInOSet.').
text_line(1333, '').
text_line(1334, 'ord_subtract([], _Not, Diff) =>').
text_line(1335, '    Diff = [].').
text_line(1336, 'ord_subtract(List, [], Diff) =>').
text_line(1337, '    Diff = List.').
text_line(1338, 'ord_subtract([H1|T1], L2, Diff) =>').
text_line(1339, '    diff21(L2, H1, T1, Diff).').
text_line(1340, '').
text_line(1341, 'diff21([], H1, T1, [H1|T1]).').
text_line(1342, 'diff21([H2|T2], H1, T1, Diff) :-').
text_line(1343, '    compare(Order, H1, H2),').
text_line(1344, '    diff3(Order, H1, T1, H2, T2, Diff).').
text_line(1345, '').
text_line(1346, 'diff12([], _H2, _T2, []).').
text_line(1347, 'diff12([H1|T1], H2, T2, Diff) :-').
text_line(1348, '    compare(Order, H1, H2),').
text_line(1349, '    diff3(Order, H1, T1, H2, T2, Diff).').
text_line(1350, '').
text_line(1351, 'diff3(<,  H1, T1,  H2, T2, [H1|Diff]) :-').
text_line(1352, '    diff12(T1, H2, T2, Diff).').
text_line(1353, 'diff3(=, _H1, T1, _H2, T2, Diff) :-').
text_line(1354, '    ord_subtract(T1, T2, Diff).').
text_line(1355, 'diff3(>,  H1, T1, _H2, T2, Diff) :-').
text_line(1356, '    diff21(T2, H1, T1, Diff).').
text_line(1357, '').
text_line(1358, '').
text_line(1359, '%!  ord_union(+SetOfSets, -Union) is det.').
text_line(1360, '%').
text_line(1361, '%   True if Union is the  union  of   all  elements  in the superset').
text_line(1362, '%   SetOfSets. Each member of SetOfSets must  be an ordered set, the').
text_line(1363, '%   sets need not be ordered in any way.').
text_line(1364, '%').
text_line(1365, '%   @author Copied from YAP, probably originally by Richard O\'Keefe.').
text_line(1366, '').
text_line(1367, 'ord_union([], Union) =>').
text_line(1368, '    Union = [].').
text_line(1369, 'ord_union([Set|Sets], Union) =>').
text_line(1370, '    length([Set|Sets], NumberOfSets),').
text_line(1371, '    ord_union_all(NumberOfSets, [Set|Sets], Union, []).').
text_line(1372, '').
text_line(1373, 'ord_union_all(N, Sets0, Union, Sets) =>').
text_line(1374, '    (   N =:= 1').
text_line(1375, '    ->  Sets0 = [Union|Sets]').
text_line(1376, '    ;   N =:= 2').
text_line(1377, '    ->  Sets0 = [Set1,Set2|Sets],').
text_line(1378, '        ord_union(Set1,Set2,Union)').
text_line(1379, '    ;   A is N>>1,').
text_line(1380, '        Z is N-A,').
text_line(1381, '        ord_union_all(A, Sets0, X, Sets1),').
text_line(1382, '        ord_union_all(Z, Sets1, Y, Sets),').
text_line(1383, '        ord_union(X, Y, Union)').
text_line(1384, '    ).').
text_line(1385, '').
text_line(1386, '').
text_line(1387, '%!  ord_union(+Set1, +Set2, -Union) is det.').
text_line(1388, '%').
text_line(1389, '%   Union is the union of Set1 and Set2').
text_line(1390, '').
text_line(1391, 'ord_union([], Set2, Union) =>').
text_line(1392, '    Union = Set2.').
text_line(1393, 'ord_union([H1|T1], L2, Union) =>').
text_line(1394, '    union2(L2, H1, T1, Union).').
text_line(1395, '').
text_line(1396, 'union2([], H1, T1, Union) =>').
text_line(1397, '    Union = [H1|T1].').
text_line(1398, 'union2([H2|T2], H1, T1, Union) =>').
text_line(1399, '    compare(Order, H1, H2),').
text_line(1400, '    union3(Order, H1, T1, H2, T2, Union).').
text_line(1401, '').
text_line(1402, 'union3(<, H1, T1,  H2, T2, Union) =>').
text_line(1403, '    Union = [H1|Union0],').
text_line(1404, '    union2(T1, H2, T2, Union0).').
text_line(1405, 'union3(=, H1, T1, _H2, T2, Union) =>').
text_line(1406, '    Union = [H1|Union0],').
text_line(1407, '    ord_union(T1, T2, Union0).').
text_line(1408, 'union3(>, H1, T1,  H2, T2, Union) =>').
text_line(1409, '    Union = [H2|Union0],').
text_line(1410, '    union2(T2, H1, T1, Union0).').
text_line(1411, '').
text_line(1412, '%!  ord_union(+Set1, +Set2, -Union, -New) is det.').
text_line(1413, '%').
text_line(1414, '%   True iff ord_union(Set1, Set2, Union) and').
text_line(1415, '%   ord_subtract(Set2, Set1, New).').
text_line(1416, '').
text_line(1417, 'ord_union([], Set2, Set2, Set2).').
text_line(1418, 'ord_union([H|T], Set2, Union, New) :-').
text_line(1419, '    ord_union_1(Set2, H, T, Union, New).').
text_line(1420, '').
text_line(1421, 'ord_union_1([], H, T, [H|T], []).').
text_line(1422, 'ord_union_1([H2|T2], H, T, Union, New) :-').
text_line(1423, '    compare(Order, H, H2),').
text_line(1424, '    ord_union(Order, H, T, H2, T2, Union, New).').
text_line(1425, '').
text_line(1426, 'ord_union(<, H, T, H2, T2, [H|Union], New) :-').
text_line(1427, '    ord_union_2(T, H2, T2, Union, New).').
text_line(1428, 'ord_union(>, H, T, H2, T2, [H2|Union], [H2|New]) :-').
text_line(1429, '    ord_union_1(T2, H, T, Union, New).').
text_line(1430, 'ord_union(=, H, T, _, T2, [H|Union], New) :-').
text_line(1431, '    ord_union(T, T2, Union, New).').
text_line(1432, '').
text_line(1433, 'ord_union_2([], H2, T2, [H2|T2], [H2|T2]).').
text_line(1434, 'ord_union_2([H|T], H2, T2, Union, New) :-').
text_line(1435, '    compare(Order, H, H2),').
text_line(1436, '    ord_union(Order, H, T, H2, T2, Union, New).').
text_line(1437, '').
text_line(1438, '').
text_line(1439, '%!  ord_symdiff(+Set1, +Set2, ?Difference) is det.').
text_line(1440, '%').
text_line(1441, '%   Is true when Difference is the  symmetric difference of Set1 and').
text_line(1442, '%   Set2. I.e., Difference contains all elements that are not in the').
text_line(1443, '%   intersection of Set1 and Set2. The semantics  is the same as the').
text_line(1444, '%   sequence below (but the actual   implementation  requires only a').
text_line(1445, '%   single scan).').
text_line(1446, '%').
text_line(1447, '%     ==').
text_line(1448, '%           ord_union(Set1, Set2, Union),').
text_line(1449, '%           ord_intersection(Set1, Set2, Intersection),').
text_line(1450, '%           ord_subtract(Union, Intersection, Difference).').
text_line(1451, '%     ==').
text_line(1452, '%').
text_line(1453, '%   For example:').
text_line(1454, '%').
text_line(1455, '%     ==').
text_line(1456, '%     ?- ord_symdiff([1,2], [2,3], X).').
text_line(1457, '%     X = [1,3].').
text_line(1458, '%     ==').
text_line(1459, '').
text_line(1460, 'ord_symdiff([], Set2, Set2).').
text_line(1461, 'ord_symdiff([H1|T1], Set2, Difference) :-').
text_line(1462, '    ord_symdiff(Set2, H1, T1, Difference).').
text_line(1463, '').
text_line(1464, 'ord_symdiff([], H1, T1, [H1|T1]).').
text_line(1465, 'ord_symdiff([H2|T2], H1, T1, Difference) :-').
text_line(1466, '    compare(Order, H1, H2),').
text_line(1467, '    ord_symdiff(Order, H1, T1, H2, T2, Difference).').
text_line(1468, '').
text_line(1469, 'ord_symdiff(<, H1, Set1, H2, T2, [H1|Difference]) :-').
text_line(1470, '    ord_symdiff(Set1, H2, T2, Difference).').
text_line(1471, 'ord_symdiff(=, _, T1, _, T2, Difference) :-').
text_line(1472, '    ord_symdiff(T1, T2, Difference).').
text_line(1473, 'ord_symdiff(>, H1, T1, H2, Set2, [H2|Difference]) :-').
text_line(1474, '    ord_symdiff(Set2, H1, T1, Difference).').
text_line(1475, '').
text_line(1476, '/*  Part of SWI-Prolog').
text_line(1477, '').
text_line(1478, '    Author:        R.A.O\'Keefe, L.Damas, V.S.Costa, Glenn Burgess,').
text_line(1479, '                   Jiri Spitz and Jan Wielemaker').
text_line(1480, '    E-mail:        J.Wielemaker@vu.nl').
text_line(1481, '    WWW:           http://www.swi-prolog.org').
text_line(1482, '    Copyright (c)  2004-2018, various people and institutions').
text_line(1483, '    All rights reserved.').
text_line(1484, '').
text_line(1485, '    Redistribution and use in source and binary forms, with or without').
text_line(1486, '    modification, are permitted provided that the following conditions').
text_line(1487, '    are met:').
text_line(1488, '').
text_line(1489, '    1. Redistributions of source code must retain the above copyright').
text_line(1490, '       notice, this list of conditions and the following disclaimer.').
text_line(1491, '').
text_line(1492, '    2. Redistributions in binary form must reproduce the above copyright').
text_line(1493, '       notice, this list of conditions and the following disclaimer in').
text_line(1494, '       the documentation and/or other materials provided with the').
text_line(1495, '       distribution.').
text_line(1496, '').
text_line(1497, '    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS').
text_line(1498, '    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT').
text_line(1499, '    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS').
text_line(1500, '    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE').
text_line(1501, '    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,').
text_line(1502, '    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,').
text_line(1503, '    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;').
text_line(1504, '    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER').
text_line(1505, '    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT').
text_line(1506, '    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN').
text_line(1507, '    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE').
text_line(1508, '    POSSIBILITY OF SUCH DAMAGE.').
text_line(1509, */).
text_line(1510, '').
text_line(1511, ':- module(assoc,').
text_line(1512, '          [ empty_assoc/1,              % -Assoc').
text_line(1513, '            is_assoc/1,                 % +Assoc').
text_line(1514, '            assoc_to_list/2,            % +Assoc, -Pairs').
text_line(1515, '            assoc_to_keys/2,            % +Assoc, -List').
text_line(1516, '            assoc_to_values/2,          % +Assoc, -List').
text_line(1517, '            gen_assoc/3,                % ?Key, +Assoc, ?Value').
text_line(1518, '            get_assoc/3,                % +Key, +Assoc, ?Value').
text_line(1519, '            get_assoc/5,                % +Key, +Assoc0, ?Val0, ?Assoc, ?Val').
text_line(1520, '            list_to_assoc/2,            % +List, ?Assoc').
text_line(1521, '            map_assoc/2,                % :Goal, +Assoc').
text_line(1522, '            map_assoc/3,                % :Goal, +Assoc0, ?Assoc').
text_line(1523, '            max_assoc/3,                % +Assoc, ?Key, ?Value').
text_line(1524, '            min_assoc/3,                % +Assoc, ?Key, ?Value').
text_line(1525, '            ord_list_to_assoc/2,        % +List, ?Assoc').
text_line(1526, '            put_assoc/4,                % +Key, +Assoc0, +Value, ?Assoc').
text_line(1527, '            del_assoc/4,                % +Key, +Assoc0, ?Value, ?Assoc').
text_line(1528, '            del_min_assoc/4,            % +Assoc0, ?Key, ?Value, ?Assoc').
text_line(1529, '            del_max_assoc/4             % +Assoc0, ?Key, ?Value, ?Assoc').
text_line(1530, '          ]).').
text_line(1531, ':- autoload(library(error),[domain_error/2]).').
text_line(1532, '').
text_line(1533, '').
text_line(1534, '/** <module> Binary associations').
text_line(1535, '').
text_line(1536, 'Assocs are Key-Value associations implemented as  a balanced binary tree').
text_line(1537, '(AVL tree).').
text_line(1538, '').
text_line(1539, '__Warning: instantiation of keys__').
text_line(1540, '').
text_line(1541, 'AVL  trees  depend  on    the   Prolog   _standard  order  of  terms_ to').
text_line(1542, 'organize the keys as a (balanced)  binary   tree.  This implies that any').
text_line(1543, 'term may be used as a key. The   tree may produce wrong results, such as').
text_line(1544, 'not being able to find a key, if  the ordering of keys changes after the').
text_line(1545, 'key has been inserted into the tree.   The user is responsible to ensure').
text_line(1546, 'that variables used as keys or appearing in  a term used as key that may').
text_line(1547, 'affect ordering are not  unified,  with   the  exception  of unification').
text_line(1548, 'against new fresh variables. For this   reason,  _ground_ terms are safe').
text_line(1549, 'keys. When using non-ground terms, either make sure the variables appear').
text_line(1550, 'in places that do not affect the   standard order relative to other keys').
text_line(1551, 'in the tree or make sure to not unify against these variables as long as').
text_line(1552, 'the tree is being used.').
text_line(1553, '').
text_line(1554, '@see            library(pairs), library(rbtrees)').
text_line(1555, '@author         R.A.O\'Keefe, L.Damas, V.S.Costa and Jan Wielemaker').
text_line(1556, */).
text_line(1557, '').
text_line(1558, ':- meta_predicate').
text_line(1559, '    map_assoc(1, ?),').
text_line(1560, '    map_assoc(2, ?, ?).').
text_line(1561, '').
text_line(1562, '%!  empty_assoc(?Assoc) is semidet.').
text_line(1563, '%').
text_line(1564, '%   Is true if Assoc is the empty association list.').
text_line(1565, '').
text_line(1566, 'empty_assoc(t).').
text_line(1567, '').
text_line(1568, '%!  assoc_to_list(+Assoc, -Pairs) is det.').
text_line(1569, '%').
text_line(1570, '%   Translate Assoc to a list Pairs  of   Key-Value  pairs.  The keys in').
text_line(1571, '%   Pairs are sorted in ascending order.').
text_line(1572, '').
text_line(1573, 'assoc_to_list(Assoc, List) :-').
text_line(1574, '    assoc_to_list(Assoc, List, []).').
text_line(1575, '').
text_line(1576, 'assoc_to_list(t(Key,Val,_,L,R), List, Rest) :-').
text_line(1577, '    assoc_to_list(L, List, [Key-Val|More]),').
text_line(1578, '    assoc_to_list(R, More, Rest).').
text_line(1579, 'assoc_to_list(t, List, List).').
text_line(1580, '').
text_line(1581, '').
text_line(1582, '%!  assoc_to_keys(+Assoc, -Keys) is det.').
text_line(1583, '%').
text_line(1584, '%   True if Keys is the list of keys   in  Assoc. The keys are sorted in').
text_line(1585, '%   ascending order.').
text_line(1586, '').
text_line(1587, 'assoc_to_keys(Assoc, List) :-').
text_line(1588, '    assoc_to_keys(Assoc, List, []).').
text_line(1589, '').
text_line(1590, 'assoc_to_keys(t(Key,_,_,L,R), List, Rest) :-').
text_line(1591, '    assoc_to_keys(L, List, [Key|More]),').
text_line(1592, '    assoc_to_keys(R, More, Rest).').
text_line(1593, 'assoc_to_keys(t, List, List).').
text_line(1594, '').
text_line(1595, '').
text_line(1596, '%!  assoc_to_values(+Assoc, -Values) is det.').
text_line(1597, '%').
text_line(1598, '%   True if Values is the list of values in Assoc. Values are ordered in').
text_line(1599, '%   ascending order of the key to which they were associated. Values may').
text_line(1600, '%   contain duplicates.').
text_line(1601, '').
text_line(1602, 'assoc_to_values(Assoc, List) :-').
text_line(1603, '    assoc_to_values(Assoc, List, []).').
text_line(1604, '').
text_line(1605, 'assoc_to_values(t(_,Value,_,L,R), List, Rest) :-').
text_line(1606, '    assoc_to_values(L, List, [Value|More]),').
text_line(1607, '    assoc_to_values(R, More, Rest).').
text_line(1608, 'assoc_to_values(t, List, List).').
text_line(1609, '').
text_line(1610, '%!  is_assoc(+Assoc) is semidet.').
text_line(1611, '%').
text_line(1612, '%   True if Assoc is an association list. This predicate checks that the').
text_line(1613, '%   structure is valid, elements are in order,   and tree is balanced to').
text_line(1614, '%   the extent guaranteed by AVL trees.   I.e., branches of each subtree').
text_line(1615, '%   differ in depth by at most  1.   Does  _not_  validate that keys are').
text_line(1616, '%   sufficiently instantiated to ensure the tree  remains valid if a key').
text_line(1617, '%   is further instantiated.').
text_line(1618, '').
text_line(1619, 'is_assoc(Assoc) :-').
text_line(1620, '    nonvar(Assoc),').
text_line(1621, '    is_assoc(Assoc, _Min, _Max, _Depth).').
text_line(1622, '').
text_line(1623, 'is_assoc(t,X,X,0) :- !.').
text_line(1624, 'is_assoc(t(K,_,-,t,t),K,K,1) :- !.').
text_line(1625, 'is_assoc(t(K,_,>,t,t(RK,_,-,t,t)),K,RK,2) :-').
text_line(1626, '    !, K @< RK.').
text_line(1627, 'is_assoc(t(K,_,<,t(LK,_,-,t,t),t),LK,K,2) :-').
text_line(1628, '    !, LK @< K.').
text_line(1629, 'is_assoc(t(K,_,B,L,R),Min,Max,Depth) :-').
text_line(1630, '    is_assoc(L,Min,LMax,LDepth),').
text_line(1631, '    is_assoc(R,RMin,Max,RDepth),').
text_line(1632, '    % Ensure Balance matches depth').
text_line(1633, '    compare(Rel,RDepth,LDepth),').
text_line(1634, '    balance(Rel,B),').
text_line(1635, '    % Ensure ordering').
text_line(1636, '    LMax @< K,').
text_line(1637, '    K @< RMin,').
text_line(1638, '    Depth is max(LDepth, RDepth)+1.').
text_line(1639, '').
text_line(1640, 'balance(=,-).').
text_line(1641, 'balance(<,<).').
text_line(1642, 'balance(>,>).').
text_line(1643, '').
text_line(1644, '').
text_line(1645, '%!  gen_assoc(?Key, +Assoc, ?Value) is nondet.').
text_line(1646, '%').
text_line(1647, '%   True if Key-Value is an  association   in  Assoc. Enumerates keys in').
text_line(1648, '%   ascending order on backtracking.').
text_line(1649, '%').
text_line(1650, '%   @see get_assoc/3.').
text_line(1651, '').
text_line(1652, 'gen_assoc(Key, Assoc, Value) :-').
text_line(1653, '    (   ground(Key)').
text_line(1654, '    ->  get_assoc(Key, Assoc, Value)').
text_line(1655, '    ;   gen_assoc_(Key, Assoc, Value)').
text_line(1656, '    ).').
text_line(1657, '').
text_line(1658, 'gen_assoc_(Key, t(Key0,Val0,_,L,R), Val) =>').
text_line(1659, '    gen_assoc_(Key, Key0,Val0,L,R, Val).').
text_line(1660, 'gen_assoc_(_Key, t, _Val) =>').
text_line(1661, '    fail.').
text_line(1662, '').
text_line(1663, 'gen_assoc_(Key, _,_,L,_, Val) :-').
text_line(1664, '    gen_assoc_(Key, L, Val).').
text_line(1665, 'gen_assoc_(Key, Key,Val0,_,_, Val) :-').
text_line(1666, '    Val = Val0.').
text_line(1667, 'gen_assoc_(Key, _,_,_,R, Val) :-').
text_line(1668, '    gen_assoc_(Key, R, Val).').
text_line(1669, '').
text_line(1670, '').
text_line(1671, '%!  get_assoc(+Key, +Assoc, -Value) is semidet.').
text_line(1672, '%').
text_line(1673, '%   True if Key-Value is an association in Assoc.').
text_line(1674, '').
text_line(1675, ':- if(current_predicate(\'$btree_avl_get\'/3)).').
text_line(1676, 'get_assoc(Key, Tree, Val) :-').
text_line(1677, '    \'$btree_avl_get\'(Key, Tree, Val).').
text_line(1678, ':- else.').
text_line(1679, 'get_assoc(Key, t(K,V,_,L,R), Val) =>').
text_line(1680, '    compare(Rel, Key, K),').
text_line(1681, '    get_assoc(Rel, Key, V, L, R, Val).').
text_line(1682, 'get_assoc(_, t, _) =>').
text_line(1683, '    fail.').
text_line(1684, '').
text_line(1685, 'get_assoc(=, _, Val, _, _, Val).').
text_line(1686, 'get_assoc(<, Key, _, Tree, _, Val) :-').
text_line(1687, '    get_assoc(Key, Tree, Val).').
text_line(1688, 'get_assoc(>, Key, _, _, Tree, Val) :-').
text_line(1689, '    get_assoc(Key, Tree, Val).').
text_line(1690, ':- endif.').
text_line(1691, '').
text_line(1692, '').
text_line(1693, '%!  get_assoc(+Key, +Assoc0, ?Val0, ?Assoc, ?Val) is semidet.').
text_line(1694, '%').
text_line(1695, '%   True if Key-Val0 is in Assoc0 and Key-Val is in Assoc.').
text_line(1696, '').
text_line(1697, 'get_assoc(Key, t(K,V,B,L,R), Val, Assoc, NVal) =>').
text_line(1698, '    Assoc = t(K,NV,B,NL,NR),').
text_line(1699, '    compare(Rel, Key, K),').
text_line(1700, '    get_assoc(Rel, Key, V, L, R, Val, NV, NL, NR, NVal).').
text_line(1701, 'get_assoc(_Key, t, _Val, _, _) =>').
text_line(1702, '    fail.').
text_line(1703, '').
text_line(1704, 'get_assoc(=, _, Val, L, R, Val, NVal, L, R, NVal).').
text_line(1705, 'get_assoc(<, Key, V, L, R, Val, V, NL, R, NVal) :-').
text_line(1706, '    get_assoc(Key, L, Val, NL, NVal).').
text_line(1707, 'get_assoc(>, Key, V, L, R, Val, V, L, NR, NVal) :-').
text_line(1708, '    get_assoc(Key, R, Val, NR, NVal).').
text_line(1709, '').
text_line(1710, '').
text_line(1711, '%!  list_to_assoc(+Pairs, -Assoc) is det.').
text_line(1712, '%').
text_line(1713, '%   Create an association from a  list   Pairs  of Key-Value pairs. List').
text_line(1714, '%   must not contain duplicate keys.').
text_line(1715, '%').
text_line(1716, '%   @error domain_error(unique_key_pairs, List) if List contains duplicate keys').
text_line(1717, '').
text_line(1718, 'list_to_assoc(List, Assoc) :-').
text_line(1719, '    (   List == []').
text_line(1720, '    ->  Assoc = t').
text_line(1721, '    ;   keysort(List, Sorted),').
text_line(1722, '        (  ord_pairs(Sorted)').
text_line(1723, '        -> length(Sorted, N),').
text_line(1724, '           list_to_assoc(N, Sorted, [], _, Assoc)').
text_line(1725, '        ;  domain_error(unique_key_pairs, List)').
text_line(1726, '        )').
text_line(1727, '    ).').
text_line(1728, '').
text_line(1729, 'list_to_assoc(1, [K-V|More], More, 1, t(K,V,-,t,t)) :- !.').
text_line(1730, 'list_to_assoc(2, [K1-V1,K2-V2|More], More, 2, t(K2,V2,<,t(K1,V1,-,t,t),t)) :- !.').
text_line(1731, 'list_to_assoc(N, List, More, Depth, t(K,V,Balance,L,R)) :-').
text_line(1732, '    N0 is N - 1,').
text_line(1733, '    RN is N0 div 2,').
text_line(1734, '    Rem is N0 mod 2,').
text_line(1735, '    LN is RN + Rem,').
text_line(1736, '    list_to_assoc(LN, List, [K-V|Upper], LDepth, L),').
text_line(1737, '    list_to_assoc(RN, Upper, More, RDepth, R),').
text_line(1738, '    Depth is LDepth + 1,').
text_line(1739, '    compare(B, RDepth, LDepth), balance(B, Balance).').
text_line(1740, '').
text_line(1741, '%!  ord_list_to_assoc(+Pairs, -Assoc) is det.').
text_line(1742, '%').
text_line(1743, '%   Assoc is created from an ordered list  Pairs of Key-Value pairs. The').
text_line(1744, '%   pairs must occur in strictly ascending order of their keys.').
text_line(1745, '%').
text_line(1746, '%   @error domain_error(key_ordered_pairs, List) if pairs are not ordered.').
text_line(1747, '').
text_line(1748, 'ord_list_to_assoc(Sorted, Assoc) :-').
text_line(1749, '    (   Sorted == []').
text_line(1750, '    ->  Assoc = t').
text_line(1751, '    ;   (  ord_pairs(Sorted)').
text_line(1752, '        -> length(Sorted, N),').
text_line(1753, '           list_to_assoc(N, Sorted, [], _, Assoc)').
text_line(1754, '        ;  domain_error(key_ordered_pairs, Sorted)').
text_line(1755, '        )').
text_line(1756, '    ).').
text_line(1757, '').
text_line(1758, '%!  ord_pairs(+Pairs) is semidet').
text_line(1759, '%').
text_line(1760, '%   True if Pairs is a list of Key-Val pairs strictly ordered by key.').
text_line(1761, '').
text_line(1762, 'ord_pairs([K-_V|Rest]) :-').
text_line(1763, '    ord_pairs(Rest, K).').
text_line(1764, 'ord_pairs([], _K).').
text_line(1765, 'ord_pairs([K-_V|Rest], K0) :-').
text_line(1766, '    K0 @< K,').
text_line(1767, '    ord_pairs(Rest, K).').
text_line(1768, '').
text_line(1769, '%!  map_assoc(:Pred, +Assoc) is semidet.').
text_line(1770, '%').
text_line(1771, '%   True if Pred(Value) is true for all values in Assoc.').
text_line(1772, '').
text_line(1773, 'map_assoc(Pred, T) :-').
text_line(1774, '    map_assoc_(T, Pred).').
text_line(1775, '').
text_line(1776, 'map_assoc_(t, _) =>').
text_line(1777, '    true.').
text_line(1778, 'map_assoc_(t(_,Val,_,L,R), Pred) =>').
text_line(1779, '    map_assoc_(L, Pred),').
text_line(1780, '    call(Pred, Val),').
text_line(1781, '    map_assoc_(R, Pred).').
text_line(1782, '').
text_line(1783, '%!  map_assoc(:Pred, +Assoc0, ?Assoc) is semidet.').
text_line(1784, '%').
text_line(1785, '%   Map corresponding values. True if Assoc  is Assoc0 with Pred applied').
text_line(1786, '%   to all corresponding pairs of of values.').
text_line(1787, '').
text_line(1788, 'map_assoc(Pred, T0, T) :-').
text_line(1789, '    map_assoc_(T0, Pred, T).').
text_line(1790, '').
text_line(1791, 'map_assoc_(t, _, Assoc) =>').
text_line(1792, '    Assoc = t.').
text_line(1793, 'map_assoc_(t(Key,Val,B,L0,R0), Pred, Assoc) =>').
text_line(1794, '    Assoc = t(Key,Ans,B,L1,R1),').
text_line(1795, '    map_assoc_(L0, Pred, L1),').
text_line(1796, '    call(Pred, Val, Ans),').
text_line(1797, '    map_assoc_(R0, Pred, R1).').
text_line(1798, '').
text_line(1799, '').
text_line(1800, '%!  max_assoc(+Assoc, -Key, -Value) is semidet.').
text_line(1801, '%').
text_line(1802, '%   True if Key-Value is in Assoc and Key is the largest key.').
text_line(1803, '').
text_line(1804, 'max_assoc(t(K,V,_,_,R), Key, Val) =>').
text_line(1805, '    max_assoc(R, K, V, Key, Val).').
text_line(1806, 'max_assoc(t, _, _) =>').
text_line(1807, '    fail.').
text_line(1808, '').
text_line(1809, 'max_assoc(t, K, V, K, V).').
text_line(1810, 'max_assoc(t(K,V,_,_,R), _, _, Key, Val) :-').
text_line(1811, '    max_assoc(R, K, V, Key, Val).').
text_line(1812, '').
text_line(1813, '').
text_line(1814, '%!  min_assoc(+Assoc, -Key, -Value) is semidet.').
text_line(1815, '%').
text_line(1816, '%   True if Key-Value is in assoc and Key is the smallest key.').
text_line(1817, '').
text_line(1818, 'min_assoc(t(K,V,_,L,_), Key, Val) =>').
text_line(1819, '    min_assoc(L, K, V, Key, Val).').
text_line(1820, 'min_assoc(t, _, _) =>').
text_line(1821, '    fail.').
text_line(1822, '').
text_line(1823, 'min_assoc(t, K, V, K, V).').
text_line(1824, 'min_assoc(t(K,V,_,L,_), _, _, Key, Val) :-').
text_line(1825, '    min_assoc(L, K, V, Key, Val).').
text_line(1826, '').
text_line(1827, '').
text_line(1828, '%!  put_assoc(+Key, +Assoc0, +Value, -Assoc) is det.').
text_line(1829, '%').
text_line(1830, '%   Assoc is Assoc0, except that Key is  associated with Value. This can').
text_line(1831, '%   be used to insert and change associations.').
text_line(1832, '').
text_line(1833, '% \'$btree_avl_put\'/4 does the common case in C. It fails if it finds').
text_line(1834, '% anything it does not handle, which we leave to the Prolog definition.').
text_line(1835, 'put_assoc(Key, A0, Value, A) :-').
text_line(1836, '    (   \'$btree_avl_put\'(Key, A0, Value, A)').
text_line(1837, '    ->  true').
text_line(1838, '    ;   insert(A0, Key, Value, A, _)').
text_line(1839, '    ).').
text_line(1840, '').
text_line(1841, 'insert(t, Key, Val, Assoc, Changed) =>').
text_line(1842, '    Assoc = t(Key,Val,-,t,t),').
text_line(1843, '    Changed = yes.').
text_line(1844, 'insert(t(Key,Val,B,L,R), K, V, NewTree, WhatHasChanged) =>').
text_line(1845, '    compare(Rel, K, Key),').
text_line(1846, '    insert(Rel, t(Key,Val,B,L,R), K, V, NewTree, WhatHasChanged).').
text_line(1847, '').
text_line(1848, 'insert(=, t(Key,_,B,L,R), _, V, t(Key,V,B,L,R), no).').
text_line(1849, 'insert(<, t(Key,Val,B,L,R), K, V, NewTree, WhatHasChanged) :-').
text_line(1850, '    insert(L, K, V, NewL, LeftHasChanged),').
text_line(1851, '    adjust(LeftHasChanged, t(Key,Val,B,NewL,R), left, NewTree, WhatHasChanged).').
text_line(1852, 'insert(>, t(Key,Val,B,L,R), K, V, NewTree, WhatHasChanged) :-').
text_line(1853, '    insert(R, K, V, NewR, RightHasChanged),').
text_line(1854, '    adjust(RightHasChanged, t(Key,Val,B,L,NewR), right, NewTree, WhatHasChanged).').
text_line(1855, '').
text_line(1856, 'adjust(no, Oldree, _, Oldree, no).').
text_line(1857, 'adjust(yes, t(Key,Val,B0,L,R), LoR, NewTree, WhatHasChanged) :-').
text_line(1858, '    table(B0, LoR, B1, WhatHasChanged, ToBeRebalanced),').
text_line(1859, '    rebalance(ToBeRebalanced, t(Key,Val,B0,L,R), B1, NewTree, _, _).').
text_line(1860, '').
text_line(1861, '%     balance  where     balance  whole tree  to be').
text_line(1862, '%     before   inserted  after    increased   rebalanced').
text_line(1863, 'table(-      , left    , <      , yes       , no    ) :- !.').
text_line(1864, 'table(-      , right   , >      , yes       , no    ) :- !.').
text_line(1865, 'table(<      , left    , -      , no        , yes   ) :- !.').
text_line(1866, 'table(<      , right   , -      , no        , no    ) :- !.').
text_line(1867, 'table(>      , left    , -      , no        , no    ) :- !.').
text_line(1868, 'table(>      , right   , -      , no        , yes   ) :- !.').
text_line(1869, '').
text_line(1870, '%!  del_min_assoc(+Assoc0, ?Key, ?Val, -Assoc) is semidet.').
text_line(1871, '%').
text_line(1872, '%   True if Key-Value is in Assoc0 and Key is the smallest key. Assoc is').
text_line(1873, '%   Assoc0 with Key-Value removed. Warning: This  will succeed with _no_').
text_line(1874, '%   bindings for Key or Val if Assoc0 is empty.').
text_line(1875, '').
text_line(1876, 'del_min_assoc(Tree, Key, Val, NewTree) :-').
text_line(1877, '    del_min_assoc(Tree, Key, Val, NewTree, _DepthChanged).').
text_line(1878, '').
text_line(1879, 'del_min_assoc(t(Key,Val,_B,t,R), Key, Val, R, yes) :- !.').
text_line(1880, 'del_min_assoc(t(K,V,B,L,R), Key, Val, NewTree, Changed) :-').
text_line(1881, '    del_min_assoc(L, Key, Val, NewL, LeftChanged),').
text_line(1882, '    deladjust(LeftChanged, t(K,V,B,NewL,R), left, NewTree, Changed).').
text_line(1883, '').
text_line(1884, '%!  del_max_assoc(+Assoc0, ?Key, ?Val, -Assoc) is semidet.').
text_line(1885, '%').
text_line(1886, '%   True if Key-Value is in Assoc0 and Key is the greatest key. Assoc is').
text_line(1887, '%   Assoc0 with Key-Value removed. Warning: This  will succeed with _no_').
text_line(1888, '%   bindings for Key or Val if Assoc0 is empty.').
text_line(1889, '').
text_line(1890, 'del_max_assoc(Tree, Key, Val, NewTree) :-').
text_line(1891, '    del_max_assoc(Tree, Key, Val, NewTree, _DepthChanged).').
text_line(1892, '').
text_line(1893, 'del_max_assoc(t(Key,Val,_B,L,t), Key, Val, L, yes) :- !.').
text_line(1894, 'del_max_assoc(t(K,V,B,L,R), Key, Val, NewTree, Changed) :-').
text_line(1895, '    del_max_assoc(R, Key, Val, NewR, RightChanged),').
text_line(1896, '    deladjust(RightChanged, t(K,V,B,L,NewR), right, NewTree, Changed).').
text_line(1897, '').
text_line(1898, '%!  del_assoc(+Key, +Assoc0, ?Value, -Assoc) is semidet.').
text_line(1899, '%').
text_line(1900, '%   True if Key-Value is  in  Assoc0.   Assoc  is  Assoc0 with').
text_line(1901, '%   Key-Value removed.').
text_line(1902, '').
text_line(1903, 'del_assoc(Key, A0, Value, A) :-').
text_line(1904, '    delete(A0, Key, Value, A, _).').
text_line(1905, '').
text_line(1906, '% delete(+Subtree, +SearchedKey, ?SearchedValue, ?SubtreeOut, ?WhatHasChanged)').
text_line(1907, 'delete(t(Key,Val,B,L,R), K, V, NewTree, WhatHasChanged) =>').
text_line(1908, '    compare(Rel, K, Key),').
text_line(1909, '    delete(Rel, t(Key,Val,B,L,R), K, V, NewTree, WhatHasChanged).').
text_line(1910, 'delete(t, _, _, _, _) =>').
text_line(1911, '    fail.').
text_line(1912, '').
text_line(1913, '% delete(+KeySide, +Subtree, +SearchedKey, ?SearchedValue, ?SubtreeOut, ?WhatHasChanged)').
text_line(1914, '% KeySide is an operator {<,=,>} indicating which branch should be searched for the key.').
text_line(1915, '% WhatHasChanged {yes,no} indicates whether the NewTree has changed in depth.').
text_line(1916, 'delete(=, t(Key,Val,_B,t,R), Key, Val, R, yes) :- !.').
text_line(1917, 'delete(=, t(Key,Val,_B,L,t), Key, Val, L, yes) :- !.').
text_line(1918, 'delete(=, t(Key,Val,>,L,R), Key, Val, NewTree, WhatHasChanged) :-').
text_line(1919, '    % Rh tree is deeper, so rotate from R to L').
text_line(1920, '    del_min_assoc(R, K, V, NewR, RightHasChanged),').
text_line(1921, '    deladjust(RightHasChanged, t(K,V,>,L,NewR), right, NewTree, WhatHasChanged),').
text_line(1922, '    !.').
text_line(1923, 'delete(=, t(Key,Val,B,L,R), Key, Val, NewTree, WhatHasChanged) :-').
text_line(1924, '    % Rh tree is not deeper, so rotate from L to R').
text_line(1925, '    del_max_assoc(L, K, V, NewL, LeftHasChanged),').
text_line(1926, '    deladjust(LeftHasChanged, t(K,V,B,NewL,R), left, NewTree, WhatHasChanged),').
text_line(1927, '    !.').
text_line(1928, '').
text_line(1929, 'delete(<, t(Key,Val,B,L,R), K, V, NewTree, WhatHasChanged) :-').
text_line(1930, '    delete(L, K, V, NewL, LeftHasChanged),').
text_line(1931, '    deladjust(LeftHasChanged, t(Key,Val,B,NewL,R), left, NewTree, WhatHasChanged).').
text_line(1932, 'delete(>, t(Key,Val,B,L,R), K, V, NewTree, WhatHasChanged) :-').
text_line(1933, '    delete(R, K, V, NewR, RightHasChanged),').
text_line(1934, '    deladjust(RightHasChanged, t(Key,Val,B,L,NewR), right, NewTree, WhatHasChanged).').
text_line(1935, '').
text_line(1936, 'deladjust(no, OldTree, _, OldTree, no).').
text_line(1937, 'deladjust(yes, t(Key,Val,B0,L,R), LoR, NewTree, RealChange) :-').
text_line(1938, '    deltable(B0, LoR, B1, WhatHasChanged, ToBeRebalanced),').
text_line(1939, '    rebalance(ToBeRebalanced, t(Key,Val,B0,L,R), B1, NewTree, WhatHasChanged, RealChange).').
text_line(1940, '').
text_line(1941, '%     balance  where     balance  whole tree  to be').
text_line(1942, '%     before   deleted   after    changed   rebalanced').
text_line(1943, 'deltable(-      , right   , <      , no        , no    ) :- !.').
text_line(1944, 'deltable(-      , left    , >      , no        , no    ) :- !.').
text_line(1945, 'deltable(<      , right   , -      , yes       , yes   ) :- !.').
text_line(1946, 'deltable(<      , left    , -      , yes       , no    ) :- !.').
text_line(1947, 'deltable(>      , right   , -      , yes       , no    ) :- !.').
text_line(1948, 'deltable(>      , left    , -      , yes       , yes   ) :- !.').
text_line(1949, '% It depends on the tree pattern in avl_geq whether it really decreases.').
text_line(1950, '').
text_line(1951, '% Single and double tree rotations - these are common for insert and delete.').
text_line(1952, '/* The patterns (>)-(>), (>)-( <), ( <)-( <) and ( <)-(>) on the LHS').
text_line(1953, '   always change the tree height and these are the only patterns which can').
text_line(1954, '   happen after an insertion. That\'s the reason why we can use a table only to').
text_line(1955, '   decide the needed changes.').
text_line(1956, '').
text_line(1957, '   The patterns (>)-( -) and ( <)-( -) do not change the tree height. After a').
text_line(1958, '   deletion any pattern can occur and so we return yes or no as a flag of a').
text_line(1959, '   height change.  */').
text_line(1960, '').
text_line(1961, '').
text_line(1962, 'rebalance(no, t(K,V,_,L,R), B, t(K,V,B,L,R), Changed, Changed).').
text_line(1963, 'rebalance(yes, OldTree, _, NewTree, _, RealChange) :-').
text_line(1964, '    avl_geq(OldTree, NewTree, RealChange).').
text_line(1965, '').
text_line(1966, 'avl_geq(t(A,VA,>,Alpha,t(B,VB,>,Beta,Gamma)),').
text_line(1967, '        t(B,VB,-,t(A,VA,-,Alpha,Beta),Gamma), yes) :- !.').
text_line(1968, 'avl_geq(t(A,VA,>,Alpha,t(B,VB,-,Beta,Gamma)),').
text_line(1969, '        t(B,VB,<,t(A,VA,>,Alpha,Beta),Gamma), no) :- !.').
text_line(1970, 'avl_geq(t(B,VB,<,t(A,VA,<,Alpha,Beta),Gamma),').
text_line(1971, '        t(A,VA,-,Alpha,t(B,VB,-,Beta,Gamma)), yes) :- !.').
text_line(1972, 'avl_geq(t(B,VB,<,t(A,VA,-,Alpha,Beta),Gamma),').
text_line(1973, '        t(A,VA,>,Alpha,t(B,VB,<,Beta,Gamma)), no) :- !.').
text_line(1974, 'avl_geq(t(A,VA,>,Alpha,t(B,VB,<,t(X,VX,B1,Beta,Gamma),Delta)),').
text_line(1975, '        t(X,VX,-,t(A,VA,B2,Alpha,Beta),t(B,VB,B3,Gamma,Delta)), yes) :-').
text_line(1976, '    !,').
text_line(1977, '    table2(B1, B2, B3).').
text_line(1978, 'avl_geq(t(B,VB,<,t(A,VA,>,Alpha,t(X,VX,B1,Beta,Gamma)),Delta),').
text_line(1979, '        t(X,VX,-,t(A,VA,B2,Alpha,Beta),t(B,VB,B3,Gamma,Delta)), yes) :-').
text_line(1980, '    !,').
text_line(1981, '    table2(B1, B2, B3).').
text_line(1982, '').
text_line(1983, 'table2(< ,- ,> ).').
text_line(1984, 'table2(> ,< ,- ).').
text_line(1985, 'table2(- ,- ,- ).').
text_line(1986, '').
text_line(1987, '').
text_line(1988, '                 /*******************************').
text_line(1989, '                 *            ERRORS            *').
text_line(1990, '                 *******************************/').
text_line(1991, '').
text_line(1992, ':- multifile').
text_line(1993, '    error:has_type/2.').
text_line(1994, '').
text_line(1995, 'error:has_type(assoc, X) :-').
text_line(1996, '    (   X == t').
text_line(1997, '    ->  true').
text_line(1998, '    ;   compound(X),').
text_line(1999, '        compound_name_arity(X, t, 5)').
text_line(2000, '    ).').
text_line(2001, '/*  Part of SWI-Prolog').
text_line(2002, '').
text_line(2003, '    Author:        Jan Wielemaker').
text_line(2004, '    E-mail:        J.Wielemaker@vu.nl').
text_line(2005, '    WWW:           http://www.swi-prolog.org').
text_line(2006, '    Copyright (c)  2006-2024, University of Amsterdam').
text_line(2007, '                              VU University Amsterdam').
text_line(2008, '                              SWI-Prolog Solutions b.v.').
text_line(2009, '    All rights reserved.').
text_line(2010, '').
text_line(2011, '    Redistribution and use in source and binary forms, with or without').
text_line(2012, '    modification, are permitted provided that the following conditions').
text_line(2013, '    are met:').
text_line(2014, '').
text_line(2015, '    1. Redistributions of source code must retain the above copyright').
text_line(2016, '       notice, this list of conditions and the following disclaimer.').
text_line(2017, '').
text_line(2018, '    2. Redistributions in binary form must reproduce the above copyright').
text_line(2019, '       notice, this list of conditions and the following disclaimer in').
text_line(2020, '       the documentation and/or other materials provided with the').
text_line(2021, '       distribution.').
text_line(2022, '').
text_line(2023, '    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS').
text_line(2024, '    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT').
text_line(2025, '    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS').
text_line(2026, '    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE').
text_line(2027, '    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,').
text_line(2028, '    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,').
text_line(2029, '    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;').
text_line(2030, '    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER').
text_line(2031, '    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT').
text_line(2032, '    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN').
text_line(2033, '    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE').
text_line(2034, '    POSSIBILITY OF SUCH DAMAGE.').
text_line(2035, */).
text_line(2036, '').
text_line(2037, ':- module(pairs,').
text_line(2038, '          [ pairs_keys_values/3,').
text_line(2039, '            pairs_values/2,').
text_line(2040, '            pairs_keys/2,').
text_line(2041, '            group_pairs_by_key/2,').
text_line(2042, '            transpose_pairs/2,').
text_line(2043, '            map_list_to_pairs/3').
text_line(2044, '          ]).').
text_line(2045, '').
text_line(2046, ':- meta_predicate').
text_line(2047, '    map_list_to_pairs(2, +, -).').
text_line(2048, '').
text_line(2049, '/** <module> Operations on key-value lists').
text_line(2050, '').
text_line(2051, 'This module implements common operations on  Key-Value lists, also known').
text_line(2052, 'as  _Pairs_.  Pairs  have  great  practical  value,  especially  due  to').
text_line(2053, 'keysort/2 and the library(assoc).').
text_line(2054, '').
text_line(2055, 'This library is based  on  discussion  in  the  SWI-Prolog  mailinglist,').
text_line(2056, 'including specifications from Quintus and a  library proposal by Richard').
text_line(2057, 'O\'Keefe.').
text_line(2058, '').
text_line(2059, '@see    keysort/2, library(assoc)').
text_line(2060, */).
text_line(2061, '').
text_line(2062, '%!  pairs_keys_values(?Pairs, ?Keys, ?Values) is det.').
text_line(2063, '%').
text_line(2064, '%   True if Keys holds the keys of Pairs and Values the values.').
text_line(2065, '%').
text_line(2066, '%   Deterministic if any argument is instantiated   to a finite list').
text_line(2067, '%   and the others are either free or  finite lists. All three lists').
text_line(2068, '%   are in the same order.').
text_line(2069, '%').
text_line(2070, '%   @see pairs_values/2 and pairs_keys/2.').
text_line(2071, '').
text_line(2072, 'pairs_keys_values(Pairs, Keys, Values) :-').
text_line(2073, '    (   nonvar(Pairs)').
text_line(2074, '    ->  pairs_keys_values_(Pairs, Keys, Values)').
text_line(2075, '    ;   nonvar(Keys)').
text_line(2076, '    ->  keys_values_pairs(Keys, Values, Pairs)').
text_line(2077, '    ;   values_keys_pairs(Values, Keys, Pairs)').
text_line(2078, '    ).').
text_line(2079, '').
text_line(2080, 'pairs_keys_values_([], [], []).').
text_line(2081, 'pairs_keys_values_([K-V|Pairs], [K|Keys], [V|Values]) :-').
text_line(2082, '    pairs_keys_values_(Pairs, Keys, Values).').
text_line(2083, '').
text_line(2084, 'keys_values_pairs([], [], []).').
text_line(2085, 'keys_values_pairs([K|Ks], [V|Vs], [K-V|Pairs]) :-').
text_line(2086, '    keys_values_pairs(Ks, Vs, Pairs).').
text_line(2087, '').
text_line(2088, 'values_keys_pairs([], [], []).').
text_line(2089, 'values_keys_pairs([V|Vs], [K|Ks], [K-V|Pairs]) :-').
text_line(2090, '    values_keys_pairs(Vs, Ks, Pairs).').
text_line(2091, '').
text_line(2092, '%!  pairs_values(+Pairs, -Values) is det.').
text_line(2093, '%').
text_line(2094, '%   Remove the keys  from  a  list   of  Key-Value  pairs.  Same  as').
text_line(2095, '%   pairs_keys_values(Pairs, _, Values)').
text_line(2096, '').
text_line(2097, 'pairs_values([], []).').
text_line(2098, 'pairs_values([_-V|T0], [V|T]) :-').
text_line(2099, '    pairs_values(T0, T).').
text_line(2100, '').
text_line(2101, '').
text_line(2102, '%!  pairs_keys(+Pairs, -Keys) is det.').
text_line(2103, '%').
text_line(2104, '%   Remove the values  from  a  list   of  Key-Value  pairs.  Same  as').
text_line(2105, '%   pairs_keys_values(Pairs, Keys, _)').
text_line(2106, '').
text_line(2107, 'pairs_keys([], []).').
text_line(2108, 'pairs_keys([K-_|T0], [K|T]) :-').
text_line(2109, '    pairs_keys(T0, T).').
text_line(2110, '').
text_line(2111, '').
text_line(2112, '%!  group_pairs_by_key(+Pairs, -Joined:list(Key-Values)) is det.').
text_line(2113, '%').
text_line(2114, '%   Group  values  with  equivalent  (==/2)  consecutive  keys.  For').
text_line(2115, '%   example:').
text_line(2116, '%').
text_line(2117, '%   ```').
text_line(2118, '%   ?- group_pairs_by_key([a-2, a-1, b-4, a-3], X).').
text_line(2119, '%').
text_line(2120, '%   X = [a-[2,1], b-[4], a-[3]]').
text_line(2121, '%   ```').
text_line(2122, '%').
text_line(2123, '%   Sorting the list of pairs before grouping   can be used to group').
text_line(2124, '%   _all_ values associated with a  key.   For  example, finding all').
text_line(2125, '%   values associated with the largest key:').
text_line(2126, '%').
text_line(2127, '%   ```').
text_line(2128, '%   ?- sort(1, @>=, [a-1, b-2, c-3, a-4, a-5, c-6], Ps),').
text_line(2129, '%      group_pairs_by_key(Ps, [K-Vs|_]).').
text_line(2130, '%   K = c,').
text_line(2131, '%   Vs = [3, 6].').
text_line(2132, '%   ```').
text_line(2133, '%').
text_line(2134, '%   In this example, sorting by key   only (first argument of sort/4').
text_line(2135, '%   is 1) ensures that the order of  the values in the original list').
text_line(2136, '%   of pairs is maintained.').
text_line(2137, '%').
text_line(2138, '%   @arg  Pairs   Key-Value list').
text_line(2139, '%   @arg  Joined  List of Key-Group, where Group is the').
text_line(2140, '%                 list of Values associated with equivalent').
text_line(2141, '%                 consecutive Keys in the same order as they').
text_line(2142, '%                 appear in Pairs.').
text_line(2143, '').
text_line(2144, 'group_pairs_by_key([], []).').
text_line(2145, 'group_pairs_by_key([M-N|T0], [M-[N|TN]|T]) :-').
text_line(2146, '    same_key(M, T0, TN, T1),').
text_line(2147, '    group_pairs_by_key(T1, T).').
text_line(2148, '').
text_line(2149, 'same_key(M0, [M-N|T0], [N|TN], T) :-').
text_line(2150, '    M0 == M,').
text_line(2151, '    !,').
text_line(2152, '    same_key(M, T0, TN, T).').
text_line(2153, 'same_key(_, L, [], L).').
text_line(2154, '').
text_line(2155, '').
text_line(2156, '%!  transpose_pairs(+Pairs, -Transposed) is det.').
text_line(2157, '%').
text_line(2158, '%   Swap Key-Value to Value-Key. The resulting  list is sorted using').
text_line(2159, '%   keysort/2 on the new key.').
text_line(2160, '').
text_line(2161, 'transpose_pairs(Pairs, Transposed) :-').
text_line(2162, '    flip_pairs(Pairs, Flipped),').
text_line(2163, '    keysort(Flipped, Transposed).').
text_line(2164, '').
text_line(2165, 'flip_pairs([], []).').
text_line(2166, 'flip_pairs([Key-Val|Pairs], [Val-Key|Flipped]) :-').
text_line(2167, '    flip_pairs(Pairs, Flipped).').
text_line(2168, '').
text_line(2169, '').
text_line(2170, '%!  map_list_to_pairs(:Function, +List, -Keyed) is det.').
text_line(2171, '%').
text_line(2172, '%   Create a Key-Value list by mapping each element of List.').
text_line(2173, '%   For example, if we have a list of lists we can create a').
text_line(2174, '%   list of Length-List using').
text_line(2175, '%').
text_line(2176, '%   ```').
text_line(2177, '%       map_list_to_pairs(length, ListOfLists, Pairs),').
text_line(2178, '%   ```').
text_line(2179, '').
text_line(2180, 'map_list_to_pairs(Function, List, Pairs) :-').
text_line(2181, '    map_list_to_pairs2(List, Function, Pairs).').
text_line(2182, '').
text_line(2183, 'map_list_to_pairs2([], _, []).').
text_line(2184, 'map_list_to_pairs2([H|T0], Pred, [K-H|T]) :-').
text_line(2185, '    call(Pred, H, K),').
text_line(2186, '    map_list_to_pairs2(T0, Pred, T).').
text_line(2187, '').
text_line(2188, '/*  Part of SWI-Prolog').
text_line(2189, '').
text_line(2190, '    Author:        Jan Wielemaker').
text_line(2191, '    E-mail:        J.Wielemaker@vu.nl').
text_line(2192, '    WWW:           http://www.swi-prolog.org').
text_line(2193, '    Copyright (c)  2001-2020, University of Amsterdam').
text_line(2194, '                              SWI-Prolog Solutions b.v.').
text_line(2195, '    All rights reserved.').
text_line(2196, '').
text_line(2197, '    Redistribution and use in source and binary forms, with or without').
text_line(2198, '    modification, are permitted provided that the following conditions').
text_line(2199, '    are met:').
text_line(2200, '').
text_line(2201, '    1. Redistributions of source code must retain the above copyright').
text_line(2202, '       notice, this list of conditions and the following disclaimer.').
text_line(2203, '').
text_line(2204, '    2. Redistributions in binary form must reproduce the above copyright').
text_line(2205, '       notice, this list of conditions and the following disclaimer in').
text_line(2206, '       the documentation and/or other materials provided with the').
text_line(2207, '       distribution.').
text_line(2208, '').
text_line(2209, '    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS').
text_line(2210, '    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT').
text_line(2211, '    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS').
text_line(2212, '    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE').
text_line(2213, '    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,').
text_line(2214, '    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,').
text_line(2215, '    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;').
text_line(2216, '    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER').
text_line(2217, '    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT').
text_line(2218, '    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN').
text_line(2219, '    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE').
text_line(2220, '    POSSIBILITY OF SUCH DAMAGE.').
text_line(2221, */).
text_line(2222, '').
text_line(2223, ':- module(occurs,').
text_line(2224, '          [ contains_term/2,            % +SubTerm, +Term').
text_line(2225, '            contains_var/2,             % +SubTerm, +Term').
text_line(2226, '            free_of_term/2,             % +SubTerm, +Term').
text_line(2227, '            free_of_var/2,              % +SubTerm, +Term').
text_line(2228, '            occurrences_of_term/3,      % +SubTerm, +Term, ?Tally').
text_line(2229, '            occurrences_of_var/3,       % +SubTerm, +Term, ?Tally').
text_line(2230, '            sub_term/2,                 % -SubTerm, +Term').
text_line(2231, '            sub_var/2,                  % -SubTerm, +Term (SWI extra)').
text_line(2232, '            sub_term_shared_variables/3 % +Sub, +Term, -Vars').
text_line(2233, '          ]).').
text_line(2234, '').
text_line(2235, '/** <module> Finding and counting sub-terms').
text_line(2236, '').
text_line(2237, 'This  is  a  SWI-Prolog  implementation  of  the  corresponding  Quintus').
text_line(2238, 'library, based on the generalised arg/3 predicate of SWI-Prolog.').
text_line(2239, '').
text_line(2240, '@see library(terms) provides similar predicates and is probably').
text_line(2241, '     more wide-spread than this library.').
text_line(2242, */).
text_line(2243, '').
text_line(2244, '%!  contains_term(+Sub, +Term) is semidet.').
text_line(2245, '%').
text_line(2246, '%   Succeeds if Sub is contained in Term (=, deterministically)').
text_line(2247, '').
text_line(2248, 'contains_term(X, X) :- !.').
text_line(2249, 'contains_term(X, Term) :-').
text_line(2250, '    compound(Term),').
text_line(2251, '    arg(_, Term, Arg),').
text_line(2252, '    contains_term(X, Arg),').
text_line(2253, '    !.').
text_line(2254, '').
text_line(2255, '').
text_line(2256, '%!  contains_var(+Sub, +Term) is semidet.').
text_line(2257, '%').
text_line(2258, '%   Succeeds if Sub is contained in Term (==, deterministically)').
text_line(2259, '').
text_line(2260, 'contains_var(X0, X1) :-').
text_line(2261, '    X0 == X1,').
text_line(2262, '    !.').
text_line(2263, 'contains_var(X, Term) :-').
text_line(2264, '    compound(Term),').
text_line(2265, '    arg(_, Term, Arg),').
text_line(2266, '    contains_var(X, Arg),').
text_line(2267, '    !.').
text_line(2268, '').
text_line(2269, '%!  free_of_term(+Sub, +Term) is semidet.').
text_line(2270, '%').
text_line(2271, '%   Succeeds of Sub does not unify to any subterm of Term').
text_line(2272, '').
text_line(2273, 'free_of_term(Sub, Term) :-').
text_line(2274, '    \\+ contains_term(Sub, Term).').
text_line(2275, '').
text_line(2276, '%!  free_of_var(+Sub, +Term) is semidet.').
text_line(2277, '%').
text_line(2278, '%   Succeeds of Sub is not equal (==) to any subterm of Term').
text_line(2279, '').
text_line(2280, 'free_of_var(Sub, Term) :-').
text_line(2281, '    \\+ contains_var(Sub, Term).').
text_line(2282, '').
text_line(2283, '%!  occurrences_of_term(@SubTerm, @Term, ?Count) is det.').
text_line(2284, '%').
text_line(2285, '%   Count the number of SubTerms in Term   that _unify_ with SubTerm. As').
text_line(2286, '%   this predicate is implemented using   backtracking, SubTerm and Term').
text_line(2287, '%   are not further instantiated. Possible constraints are enforced. For').
text_line(2288, '%   example, we can count the integers in Term using').
text_line(2289, '%').
text_line(2290, '%       ?- freeze(S, integer(S)), occurrences_of_term(S, f(1,2,a), C).').
text_line(2291, '%       C = 2,').
text_line(2292, '%       freeze(S, integer(S)).').
text_line(2293, '%').
text_line(2294, '%   @see occurrences_of_var/3 for an equality (==/2) based variant.').
text_line(2295, '').
text_line(2296, 'occurrences_of_term(Sub, Term, Count) :-').
text_line(2297, '    count(sub_term(Sub, Term), Count).').
text_line(2298, '').
text_line(2299, '%!  occurrences_of_var(@SubTerm, @Term, ?Count) is det.').
text_line(2300, '%').
text_line(2301, '%   Count the number of SubTerms in Term   that  are _equal_ to SubTerm.').
text_line(2302, '%   Equality is tested using ==/2. Can be  used to count the occurrences').
text_line(2303, '%   of a particular variable in Term.').
text_line(2304, '%').
text_line(2305, '%   @see occurrences_of_term/3 for a unification (=/2) based variant.').
text_line(2306, '').
text_line(2307, 'occurrences_of_var(Sub, Term, Count) :-').
text_line(2308, '    count(sub_var(Sub, Term), Count).').
text_line(2309, '').
text_line(2310, '%!  sub_term(-Sub, +Term)').
text_line(2311, '%').
text_line(2312, '%   Generates (on backtracking) all subterms of Term.').
text_line(2313, '').
text_line(2314, 'sub_term(X, X).').
text_line(2315, 'sub_term(X, Term) :-').
text_line(2316, '    compound(Term),').
text_line(2317, '    arg(_, Term, Arg),').
text_line(2318, '    sub_term(X, Arg).').
text_line(2319, '').
text_line(2320, '%!  sub_var(-Sub, +Term)').
text_line(2321, '%').
text_line(2322, '%   Generates (on backtracking) all subterms (==) of Term.').
text_line(2323, '').
text_line(2324, 'sub_var(X0, X1) :-').
text_line(2325, '    X0 == X1.').
text_line(2326, 'sub_var(X, Term) :-').
text_line(2327, '    compound(Term),').
text_line(2328, '    arg(_, Term, Arg),').
text_line(2329, '    sub_var(X, Arg).').
text_line(2330, '').
text_line(2331, '').
text_line(2332, '%!  sub_term_shared_variables(+Sub, +Term, -Vars) is det.').
text_line(2333, '%').
text_line(2334, '%   If Sub is a sub term of Term, Vars is bound to the list of variables').
text_line(2335, '%   in Sub that also appear  outside  Sub   in  Term.  Note  that if Sub').
text_line(2336, '%   appears twice in Term, its variables are all considered shared.').
text_line(2337, '%').
text_line(2338, '%   An  example  use-case  is  refactoring  a    large  clause  body  by').
text_line(2339, '%   introducing intermediate predicates. This predicate   can be used to').
text_line(2340, '%   find the arguments that must be passed to the new predicate.').
text_line(2341, '').
text_line(2342, 'sub_term_shared_variables(Sub, Term, Vars) :-').
text_line(2343, '    term_replace_first(Term, Sub, true, Term2),').
text_line(2344, '    term_variables(Term2, AllVars),').
text_line(2345, '    term_variables(Sub, SubVars),').
text_line(2346, '    intersection_eq(SubVars, AllVars, Vars).').
text_line(2347, '').
text_line(2348, 'term_replace_first(TermIn, From, To, TermOut) :-').
text_line(2349, '    term_replace_(TermIn, From, To, TermOut, done(_)).').
text_line(2350, '').
text_line(2351, '%term_replace(TermIn, From, To, TermOut) :-').
text_line(2352, '%    term_replace_(TermIn, From, To, TermOut, all).').
text_line(2353, '').
text_line(2354, '%!  term_replace_(+From, +To, +TermIn, -TermOut, +Done)').
text_line(2355, '%').
text_line(2356, '%   Replace instances (==/2) of From inside TermIn by To.').
text_line(2357, '').
text_line(2358, 'term_replace_(TermIn, _From, _To, TermOut, done(Done)) :-').
text_line(2359, '    Done == true,').
text_line(2360, '    !,').
text_line(2361, '    TermOut = TermIn.').
text_line(2362, 'term_replace_(TermIn, From, To, TermOut, Done) :-').
text_line(2363, '    From == TermIn,').
text_line(2364, '    !,').
text_line(2365, '    TermOut = To,').
text_line(2366, '    (   Done = done(Var)').
text_line(2367, '    ->  Var = true').
text_line(2368, '    ;   true').
text_line(2369, '    ).').
text_line(2370, 'term_replace_(TermIn, From, To, TermOut, Done) :-').
text_line(2371, '    compound(TermIn),').
text_line(2372, '    compound_name_arity(TermIn, Name, Arity),').
text_line(2373, '    Arity > 0,').
text_line(2374, '    !,').
text_line(2375, '    compound_name_arity(TermOut, Name, Arity),').
text_line(2376, '    term_replace_compound(1, Arity, TermIn, From, To, TermOut, Done).').
text_line(2377, 'term_replace_(Term, _, _, Term, _).').
text_line(2378, '').
text_line(2379, 'term_replace_compound(I, Arity, TermIn, From, To, TermOut, Done) :-').
text_line(2380, '    I =< Arity,').
text_line(2381, '    !,').
text_line(2382, '    arg(I, TermIn, A1),').
text_line(2383, '    arg(I, TermOut, A2),').
text_line(2384, '    term_replace_(A1, From, To, A2, Done),').
text_line(2385, '    I2 is I+1,').
text_line(2386, '    term_replace_compound(I2, Arity, TermIn, From, To, TermOut, Done).').
text_line(2387, 'term_replace_compound(_I, _Arity, _TermIn, _From, _To, _TermOut, _).').
text_line(2388, '').
text_line(2389, '%!  intersection_eq(+Small, +Big, -Shared) is det.').
text_line(2390, '%').
text_line(2391, '%   Shared are the variables in Small that   also appear in Big. The').
text_line(2392, '%   variables in Shared are in the same order as Small.').
text_line(2393, '').
text_line(2394, 'intersection_eq([], _, []).').
text_line(2395, 'intersection_eq([H|T0], L, List) :-').
text_line(2396, '    (   member_eq(H, L)').
text_line(2397, '    ->  List = [H|T],').
text_line(2398, '        intersection_eq(T0, L, T)').
text_line(2399, '    ;   intersection_eq(T0, L, List)').
text_line(2400, '    ).').
text_line(2401, '').
text_line(2402, 'member_eq(E, [H|T]) :-').
text_line(2403, '    (   E == H').
text_line(2404, '    ->  true').
text_line(2405, '    ;   member_eq(E, T)').
text_line(2406, '    ).').
text_line(2407, '').
text_line(2408, '').
text_line(2409, '                 /*******************************').
text_line(2410, '                 *              UTIL            *').
text_line(2411, '                 *******************************/').
text_line(2412, '').
text_line(2413, '%!  count(:Goal, -Count)').
text_line(2414, '%').
text_line(2415, '%   Count number of times Goal succeeds.').
text_line(2416, '').
text_line(2417, ':- meta_predicate count(0,-).').
text_line(2418, '').
text_line(2419, 'count(Goal, Count) :-').
text_line(2420, '    State = count(0),').
text_line(2421, '    (   Goal,').
text_line(2422, '        arg(1, State, N0),').
text_line(2423, '        N is N0 + 1,').
text_line(2424, '        nb_setarg(1, State, N),').
text_line(2425, '        fail').
text_line(2426, '    ;   arg(1, State, Count)').
text_line(2427, '    ).').
text_line(2428, '').
text_line(2429, '%   File   : WRITE.PL').
text_line(2430, '%   Author : Richard A. O\'Keefe.').
text_line(2431, '%   Updated: 22 October 1984').
text_line(2432, '%   Purpose: Portable definition of write/1 and friends.').
text_line(2433, '').
text_line(2434, ':- public').
text_line(2435, '\tportable_display/1,').
text_line(2436, '\tportable_listing/0,').
text_line(2437, '\tportable_listing/1,').
text_line(2438, '\tportable_print/1,').
text_line(2439, '\tportable_write/1,').
text_line(2440, '\tportable_writeq/1,').
text_line(2441, '\told_portray_clause/1.').
text_line(2442, '\t').
text_line(2443, ':- mode').
text_line(2444, '\tclassify_name(+, -),').
text_line(2445, '\tclassify_alpha_tail(+),').
text_line(2446, '\tclassify_other_tail(+),').
text_line(2447, '\t\'functor spec\'(+, -, -, -),').
text_line(2448, '\t\'list clauses\'(+, +, +, +),').
text_line(2449, '\t\'list magic\'(+, +),').
text_line(2450, '\t\'list magic\'(+, +, +),').
text_line(2451, '\t\'list magic\'(+, +, +, +),').
text_line(2452, '\tmaybe_paren(+, +, +, +, -),').
text_line(2453, '\tmaybe_space(+, +),').
text_line(2454, '\told_portray_clause(+),').
text_line(2455, '\tput_string(+),').
text_line(2456, '\tput_string(+, +),').
text_line(2457, '\twrite_args(+, +, +, +, +),').
text_line(2458, '\twrite_atom(+, +, +, -),').
text_line(2459, '\twrite_oper(+, +, +, +, -),').
text_line(2460, '\twrite_out(+, +, +, +, -),').
text_line(2461, '\twrite_out(+, +, +, +, +, +, -),').
text_line(2462, '\twrite_tail(+, +),').
text_line(2463, '\twrite_VAR(+, +, +, -),').
text_line(2464, '\twrite_variable(?).').
text_line(2465, '').
text_line(2466, '/*  WARNING!').
text_line(2467, '    This file was written to assist portability and to help people').
text_line(2468, '    get a decent set of output routines off the ground fast.  It is').
text_line(2469, '    not particularly efficient.  Information about atom names and').
text_line(2470, '    properties should be precomputed and fetched as directly as').
text_line(2471, '    possible, and strings should not be created as lists!').
text_line(2472, '').
text_line(2473, '    The four output routines differ in the following respects:').
text_line(2474, '    [a] display doesn\'t use operator information or handle {X} or').
text_line(2475, '\t[H|T] specially.  The others do.').
text_line(2476, '    [b] print calls portray/1 to give the user a chance to do').
text_line(2477, '\tsomething different.  The others don\'t.').
text_line(2478, '    [c] writeq puts quotes around atoms that can\'t be read back.').
text_line(2479, '\tThe others don\'t.').
text_line(2480, '    Since they have such a lot in common, we just pass around a').
text_line(2481, '    single Style argument to say what to do.').
text_line(2482, '').
text_line(2483, '    In a Prolog which supports strings;').
text_line(2484, '\twrite(<string>) should just write the text of the string, this so').
text_line(2485, '\tthat write("Beware bandersnatch") can be used.  The other output').
text_line(2486, '\tcommands should quote the string.').
text_line(2487, '').
text_line(2488, '    listing(Preds) is supposed to write the predicates out so that they').
text_line(2489, '    can be read back in exactly as they are now, provided the operator').
text_line(2490, '    declarations haven\'t changed.  So it has to use writeq.  $VAR(X)').
text_line(2491, '    will write the atom X without quotes, this so that you can write').
text_line(2492, '    out a clause in a readable way by binding each input variable to').
text_line(2493, '    its name.').
text_line(2494, */).
text_line(2495, '').
text_line(2496, '').
text_line(2497, 'portable_display(Term) :-').
text_line(2498, '\twrite_out(Term, display, 1200, punct, _).').
text_line(2499, '').
text_line(2500, '').
text_line(2501, 'portable_print(Term) :-').
text_line(2502, '\twrite_out(Term, print, 1200, punct, _).').
text_line(2503, '').
text_line(2504, '').
text_line(2505, 'portable_write(Term) :-').
text_line(2506, '\twrite_out(Term, write, 1200, punct, _).').
text_line(2507, '').
text_line(2508, '').
text_line(2509, 'portable_writeq(Term) :-').
text_line(2510, '\twrite_out(Term, writeq, 1200, punct, _).').
text_line(2511, '').
text_line(2512, '').
text_line(2513, '').
text_line(2514, '%   maybe_paren(P, Prio, Char, Ci, Co)').
text_line(2515, '%   writes a parenthesis if the context demands it.').
text_line(2516, '').
text_line(2517, 'maybe_paren(P, Prio, Char, _, punct) :-').
text_line(2518, '\tP > Prio,').
text_line(2519, '\t!,').
text_line(2520, '\tput(Char).').
text_line(2521, 'maybe_paren(_, _, _, C, C).').
text_line(2522, '').
text_line(2523, '').
text_line(2524, '').
text_line(2525, '%   maybe_space(LeftContext, TypeOfToken)').
text_line(2526, '%   generates spaces as needed to ensure that two successive').
text_line(2527, '%   tokens won\'t run into each other.').
text_line(2528, '').
text_line(2529, 'maybe_space(punct, _) :- !.').
text_line(2530, 'maybe_space(X, X) :- !,').
text_line(2531, '\tput(32).').
text_line(2532, 'maybe_space(quote, alpha) :- !,').
text_line(2533, '\tput(32).').
text_line(2534, 'maybe_space(_, _).').
text_line(2535, '').
text_line(2536, '').
text_line(2537, '').
text_line(2538, '%   put_string(S)').
text_line(2539, '%   writes a list of character codes.').
text_line(2540, '').
text_line(2541, 'put_string([]).').
text_line(2542, 'put_string([H|T]) :-').
text_line(2543, '\tput(H),').
text_line(2544, '\tput_string(T).').
text_line(2545, '').
text_line(2546, '').
text_line(2547, '%   put_string(S, Q)').
text_line(2548, '%   writes a quoted list of character codes, where the first').
text_line(2549, '%   quote has already been written.  Instances of Q in S are doubled.').
text_line(2550, '').
text_line(2551, 'put_string([], Q) :-').
text_line(2552, '\tput(Q).').
text_line(2553, 'put_string([Q|T], Q) :- !,').
text_line(2554, '\tput(Q), put(Q),').
text_line(2555, '\tput_string(T, Q).').
text_line(2556, 'put_string([H|T], Q) :-').
text_line(2557, '\tput(H),').
text_line(2558, '\tput_string(T, Q).').
text_line(2559, '').
text_line(2560, '').
text_line(2561, '').
text_line(2562, '%   write_variable(V)').
text_line(2563, '%   is system dependent.  This just uses whatever Prolog supplies.').
text_line(2564, '').
text_line(2565, 'write_variable(V) :-').
text_line(2566, '\twrite(V).').
text_line(2567, '').
text_line(2568, '').
text_line(2569, '').
text_line(2570, '%   write_out(Term, Style, Priority, Ci, Co)').
text_line(2571, '%   writes out a Term in a given Style (display,write,writeq,print)').
text_line(2572, '%   in a context of priority Priority (that is, operators with').
text_line(2573, '%   greater priority have to be quoted), where the last token to be').
text_line(2574, '%   written was of type Ci, and reports that the last token it wrote').
text_line(2575, '%   was of type Co.').
text_line(2576, '').
text_line(2577, 'write_out(Term, _, _, Ci, alpha) :-').
text_line(2578, '\tvar(Term),').
text_line(2579, '\t!,').
text_line(2580, '\tmaybe_space(Ci, alpha),').
text_line(2581, '\twrite_variable(Term).').
text_line(2582, 'write_out(\'$VAR\'(N), Style, _, Ci, Co) :- !,').
text_line(2583, '\twrite_VAR(N, Style, Ci, Co).').
text_line(2584, 'write_out(N, _, _, Ci, alpha) :-').
text_line(2585, '\tinteger(N),').
text_line(2586, '\t(   N < 0, maybe_space(Ci, other)').
text_line(2587, '\t;   maybe_space(Ci, alpha)').
text_line(2588, '\t),  !,').
text_line(2589, '\tname(N, String),').
text_line(2590, '\tput_string(String).').
text_line(2591, 'write_out(Term, print, _, Ci, alpha) :-').
text_line(2592, '\tportray(Term),').
text_line(2593, '\t!.').
text_line(2594, 'write_out(Atom, Style, Prio, _, punct) :-').
text_line(2595, '\tatom(Atom),').
text_line(2596, '\tcurrent_op(P, _, Atom),').
text_line(2597, '\tP > Prio,').
text_line(2598, '\t!,').
text_line(2599, '\tput(40),').
text_line(2600, '\t(   Style = writeq, write_atom(Atom, Style, punct, _)').
text_line(2601, '\t;   name(Atom, String), put_string(String)').
text_line(2602, '\t),  !,').
text_line(2603, '\tput(41).').
text_line(2604, 'write_out(Atom, Style, _, Ci, Co) :-').
text_line(2605, '\tatom(Atom),').
text_line(2606, '\t!,').
text_line(2607, '\twrite_atom(Atom, Style, Ci, Co).').
text_line(2608, 'write_out(Term, display, _, Ci, punct) :- !,').
text_line(2609, '\tfunctor(Term, Fsymbol, Arity),').
text_line(2610, '\twrite_atom(Fsymbol, display, Ci, _),').
text_line(2611, '\twrite_args(0, Arity, Term, 40, display).').
text_line(2612, 'write_out({Term}, Style, _, _, punct) :- !,').
text_line(2613, '\tput(123),').
text_line(2614, '\twrite_out(Term, Style, 1200, punct, _),').
text_line(2615, '\tput(125).').
text_line(2616, 'write_out([Head|Tail], Style, _, _, punct) :- !,').
text_line(2617, '\tput(91),').
text_line(2618, '\twrite_out(Head, Style, 999, punct, _),').
text_line(2619, '\twrite_tail(Tail, Style).').
text_line(2620, 'write_out((A,B), Style, Prio, Ci, Co) :- !,').
text_line(2621, '\t%  This clause stops writeq quoting commas.').
text_line(2622, '\tmaybe_paren(1000, Prio, 40, Ci, C1),').
text_line(2623, '\twrite_out(A, Style, 999, C1, _),').
text_line(2624, '\tput(44),').
text_line(2625, '\twrite_out(B, Style, 1000, punct, C2),').
text_line(2626, '\tmaybe_paren(1000, Prio, 41, C2, Co).').
text_line(2627, 'write_out(Term, Style, Prio, Ci, Co) :-').
text_line(2628, '\tfunctor(Term, F, N),').
text_line(2629, '\twrite_out(N, F, Term, Style, Prio, Ci, Co).').
text_line(2630, '').
text_line(2631, '').
text_line(2632, 'write_out(1, F, Term, Style, Prio, Ci, Co) :-').
text_line(2633, '\t(   current_op(O, fx, F), P is O-1').
text_line(2634, '\t;   current_op(O, fy, F), P = O').
text_line(2635, '\t),  !,').
text_line(2636, '\tmaybe_paren(O, Prio, 40, Ci, C1),').
text_line(2637, '\twrite_atom(F, Style, C1, C2),').
text_line(2638, '\targ(1, Term, A),').
text_line(2639, '\twrite_out(A, Style, P, C2, C3),').
text_line(2640, '\tmaybe_paren(O, Prio, 41, C3, Co).').
text_line(2641, 'write_out(1, F, Term, Style, Prio, Ci, Co) :-').
text_line(2642, '\t(   current_op(O, xf, F), P is O-1').
text_line(2643, '\t;   current_op(O, yf, F), P = O').
text_line(2644, '\t),  !,').
text_line(2645, '\tmaybe_paren(O, Prio, 40, Ci, C1),').
text_line(2646, '\targ(1, Term, A),').
text_line(2647, '\twrite_out(A, Style, P, C1, C2),').
text_line(2648, '\twrite_atom(F, Style, C2, C3),').
text_line(2649, '\tmaybe_paren(O, Prio, 41, C3, Co).').
text_line(2650, 'write_out(2, F, Term, Style, Prio, Ci, Co) :-').
text_line(2651, '\t(   current_op(O, xfy, F), P is O-1, Q = O').
text_line(2652, '\t;   current_op(O, xfx, F), P is O-1, Q = P').
text_line(2653, '\t;   current_op(O, yfx, F), Q is O-1, P = O').
text_line(2654, '\t),  !,').
text_line(2655, '\tmaybe_paren(O, Prio, 40, Ci, C1),').
text_line(2656, '\targ(1, Term, A),').
text_line(2657, '\twrite_out(A, Style, P, C1, C2),').
text_line(2658, '\twrite_oper(F, O, Style, C2, C3),').
text_line(2659, '\targ(2, Term, B),').
text_line(2660, '\twrite_out(B, Style, Q, C3, C4),').
text_line(2661, '\tmaybe_paren(O, Prio, 41, C4, Co).').
text_line(2662, 'write_out(N, F, Term, Style, Prio, Ci, punct) :-').
text_line(2663, '\twrite_atom(F, Style, Ci, _),').
text_line(2664, '\twrite_args(0, N, Term, 40, Style).').
text_line(2665, '').
text_line(2666, '').
text_line(2667, 'write_oper(Op, Prio, Style, Ci, Co) :-').
text_line(2668, '\tPrio < 700, !,').
text_line(2669, '\twrite_atom(Op, Style, Ci, Co).').
text_line(2670, 'write_oper(Op, _, Style, Ci, punct) :-').
text_line(2671, '\tput(32),').
text_line(2672, '\twrite_atom(Op, Style, punct, _),').
text_line(2673, '\tput(32).').
text_line(2674, '').
text_line(2675, '').
text_line(2676, 'write_VAR(N, Style, Ci, alpha) :-').
text_line(2677, '\tinteger(N), N >= 0, !,').
text_line(2678, '\tmaybe_space(Ci, alpha),').
text_line(2679, '\tLetter is N mod 26 + 65,').
text_line(2680, '\tput(Letter),').
text_line(2681, '\t(   N < 26').
text_line(2682, '\t;   Rest is N/26, name(Rest, String),').
text_line(2683, '\t    put_string(String)').
text_line(2684, '\t), !.').
text_line(2685, 'write_VAR(A, Style, Ci, Co) :-').
text_line(2686, '\tatom(A), !,').
text_line(2687, '\twrite_atom(A, write, Ci, Co).').
text_line(2688, 'write_VAR(X, Style, Ci, punct) :-').
text_line(2689, '\twrite_atom(\'$VAR\', Style, Ci, _),').
text_line(2690, '\twrite_args(0, 1, \'$VAR\'(X), 40, Style).').
text_line(2691, '').
text_line(2692, '').
text_line(2693, 'write_atom((\'!\'), _, _, punct) :- !,').
text_line(2694, '\tput(33).').
text_line(2695, 'write_atom((\';\'), _, _, punct) :- !,').
text_line(2696, '\tput(59).').
text_line(2697, 'write_atom([], _, _, punct) :- !,').
text_line(2698, '\tput(91), put(93).').
text_line(2699, 'write_atom({}, _, _, punct) :- !,').
text_line(2700, '\tput(123), put(125).').
text_line(2701, 'write_atom(Atom, Style, Ci, Co) :-').
text_line(2702, '\tname(Atom, String),').
text_line(2703, '\t(   classify_name(String, Co),').
text_line(2704, '\t    maybe_space(Ci, Co),').
text_line(2705, '\t    put_string(String)').
text_line(2706, '\t;   Style = writeq, Co = quote,').
text_line(2707, '\t    maybe_space(Ci, Co),').
text_line(2708, '\t    put(39), put_string(String, 39)').
text_line(2709, '\t;   Co = alpha,').
text_line(2710, '\t    put_string(String)').
text_line(2711, '\t),  !.').
text_line(2712, '').
text_line(2713, '%   classify_name(String, Co)').
text_line(2714, '%   says whether a String is an alphabetic identifier starting').
text_line(2715, '%   with a lower case letter (Co=alpha) or a string of symbol characters').
text_line(2716, '%   like ++/=? (Co=other).  If it is neither of these, it fails.  That').
text_line(2717, '%   means that the name needs quoting.  The special atoms ! ; [] {} are').
text_line(2718, '%   handled directly in write_atom.  In a basic Prolog system with no').
text_line(2719, '%   way of changing the character classes this information can be').
text_line(2720, '%   calculated when an atom is created, and just looked up.  This has to').
text_line(2721, '%   be as fast as you can make it.').
text_line(2722, '').
text_line(2723, 'classify_name([H|T], alpha) :-').
text_line(2724, '\tH >= 97, H =< 122,').
text_line(2725, '\t!,').
text_line(2726, '\tclassify_alpha_tail(T).').
text_line(2727, 'classify_name([H|T], other) :-').
text_line(2728, '\tmemberchk(H, "#$&=-~^\\`@+*:<>./?"),').
text_line(2729, '\tclassify_other_tail(T).').
text_line(2730, '').
text_line(2731, 'classify_alpha_tail([]).').
text_line(2732, 'classify_alpha_tail([H|T]) :-').
text_line(2733, '\t(  H >= 97, H =< 122').
text_line(2734, '\t;  H >= 65, H =< 90').
text_line(2735, '\t;  H >= 48, H =< 57').
text_line(2736, '\t;  H =:= 95').
text_line(2737, '\t), !,').
text_line(2738, '\tclassify_alpha_tail(T).').
text_line(2739, '').
text_line(2740, 'classify_other_tail([]).').
text_line(2741, 'classify_other_tail([H|T]) :-').
text_line(2742, '\tmemberchk(H, "#$&=-~^\\`@+*:<>./?"),').
text_line(2743, '\tclassify_other_tail(T).').
text_line(2744, '').
text_line(2745, '').
text_line(2746, '').
text_line(2747, '%   write_args(DoneSoFar, Arity, Term, Separator, Style)').
text_line(2748, '%   writes the remaining arguments of a Term with Arity arguments').
text_line(2749, '%   all told in Style, given that DoneSoFar have already been written.').
text_line(2750, '%   Separator is 0\'( initially and later 0\', .').
text_line(2751, '').
text_line(2752, 'write_args(N, N, _, _, _) :- !,').
text_line(2753, '\tput(41).').
text_line(2754, 'write_args(I, N, Term, C, Style) :-').
text_line(2755, '\tput(C),').
text_line(2756, '\tJ is I+1,').
text_line(2757, '\targ(J, Term, A),').
text_line(2758, '\twrite_out(A, Style, 999, punct, _),').
text_line(2759, '\twrite_args(J, N, Term, 44, Style).').
text_line(2760, '').
text_line(2761, '').
text_line(2762, '').
text_line(2763, '%   write_tail(Tail, Style)').
text_line(2764, '%   writes the tail of a list of a given style.').
text_line(2765, '').
text_line(2766, 'write_tail(Var, _) :-\t\t\t%  |var]').
text_line(2767, '\tvar(Var),').
text_line(2768, '\t!,').
text_line(2769, '\tput(124),').
text_line(2770, '\twrite_variable(Var),').
text_line(2771, '\tput(93).').
text_line(2772, 'write_tail([], _) :- !,\t\t\t%  ]').
text_line(2773, '\tput(93).').
text_line(2774, 'write_tail([Head|Tail], Style) :- !,\t%  ,Head tail').
text_line(2775, '\tput(44),').
text_line(2776, '\twrite_out(Head, Style, 999, punct, _),').
text_line(2777, '\twrite_tail(Tail, Style).').
text_line(2778, 'write_tail(Other, Style) :-\t\t%  |junk]').
text_line(2779, '\tput(124),').
text_line(2780, '\twrite_out(Other, Style, 999, punct, _),').
text_line(2781, '\tput(93).').
text_line(2782, '').
text_line(2783, '').
text_line(2784, '/*  The listing/0 and listing/1 commands are based on the Dec-10').
text_line(2785, '    commands, but the format they generate is based on the "pp" command.').
text_line(2786, '    The idea of old_portray_clause/1 came from PDP-11 Prolog.').
text_line(2787, '').
text_line(2788, '    BUG: the arguments of goals are not separated by comma-space but by').
text_line(2789, '    just comma.  This should be fixed, but I haven\'t the time right not.').
text_line(2790, '    Run the output through COMMA.EM if you really care.').
text_line(2791, '').
text_line(2792, '    An irritating fact is that we can\'t guess reliably which clauses').
text_line(2793, '    were grammar rules, so we can\'t print them out in grammar rule form.').
text_line(2794, '').
text_line(2795, '    We need a proper pretty-printer that takes the line width into').
text_line(2796, '    acount, but it really isn\'t all that feasible in Dec-10 Prolog.').
text_line(2797, '    Perhaps we could use some ideas from NIL?').
text_line(2798, */).
text_line(2799, '').
text_line(2800, 'portable_listing :-').
text_line(2801, '\tcurrent_predicate(_, Pred),').
text_line(2802, '\tnl,').
text_line(2803, '\tclause(Pred, Body),').
text_line(2804, '\told_portray_clause((Pred:-Body)),').
text_line(2805, '\tfail.').
text_line(2806, 'portable_listing.').
text_line(2807, '').
text_line(2808, '').
text_line(2809, '%   listing(PredSpecs)').
text_line(2810, '').
text_line(2811, '%   Takes a predicate specifier F/N, a partial specifier F, or a').
text_line(2812, '%   list of such things, and lists each current_predicate Pred').
text_line(2813, '%   matching one of these specifications.').
text_line(2814, '').
text_line(2815, 'portable_listing(V) :-').
text_line(2816, '\tvar(V), !.       % ignore variables').
text_line(2817, 'portable_listing([]) :- !.').
text_line(2818, 'portable_listing([X|Rest]) :- !,').
text_line(2819, '        portable_listing(X),').
text_line(2820, '        portable_listing(Rest).').
text_line(2821, 'portable_listing(X) :-').
text_line(2822, '\t\'functor spec\'(X, Name, Low, High),').
text_line(2823, '\tcurrent_predicate(Name, Pred),').
text_line(2824, '\tfunctor(Pred, _, N),').
text_line(2825, '\tN >= Low, N =< High,').
text_line(2826, '\tnl, ').
text_line(2827, '\tclause(Pred, Body),').
text_line(2828, '\told_portray_clause((Pred:-Body)),').
text_line(2829, '\tfail.').
text_line(2830, 'portable_listing(_).').
text_line(2831, '').
text_line(2832, '').
text_line(2833, '\'functor spec\'(Name/Low-High, Name, Low, High) :- !.').
text_line(2834, '\'functor spec\'(Name/Arity, Name, Arity, Arity) :- !.').
text_line(2835, '\'functor spec\'(Name, Name, 0, 255).').
text_line(2836, '').
text_line(2837, '').
text_line(2838, 'old_portray_clause(:-(Command)) :-').
text_line(2839, '\t(   Command = public(Body), Key = (public)').
text_line(2840, '\t;   Command = mode(Body),   Key = (mode)').
text_line(2841, '\t;   Command = type(Body),   Key = (type)').
text_line(2842, '\t;   Command = pred(Body),   Key = (pred)').
text_line(2843, '\t;   Command = Body,\t    Key = \'\'').
text_line(2844, '\t),  !,').
text_line(2845, '\tnl,').
text_line(2846, '\tnumbervars(Body, 0, _),').
text_line(2847, '\t\'list clauses\'(Body, Key, 2, 8).').
text_line(2848, 'old_portray_clause((Pred:-Body)) :-').
text_line(2849, '\tnumbervars(Pred+Body, 0, _),').
text_line(2850, '\tportable_writeq(Pred),').
text_line(2851, '\t\'list clauses\'(Body, 0, 2, 8), !.').
text_line(2852, 'old_portray_clause((Pred)) :-').
text_line(2853, '\told_portray_clause((Pred:-true)).').
text_line(2854, '').
text_line(2855, '').
text_line(2856, '\'list clauses\'((A,B), L, R, D) :- !,').
text_line(2857, '\t\'list clauses\'(A, L, 1, D), !,').
text_line(2858, '\t\'list clauses\'(B, 1, R, D).').
text_line(2859, '\'list clauses\'(true, L, 2, D) :- !,').
text_line(2860, '\tput(0), nl.').
text_line(2861, '\'list clauses\'((A;B), L, R, D) :- !,').
text_line(2862, '\t\'list magic\'(fail, L, D),').
text_line(2863, '\t\'list magic\'((A;B), 0, 2, D),').
text_line(2864, '\t\'list magic\'(R, \'.').
text_line(2865, '\').').
text_line(2866, '\'list clauses\'((A->B), L, R, D) :- !,').
text_line(2867, '\t\'list clauses\'(A, L, 5, D), !,').
text_line(2868, '\t\'list clauses\'(B, 5, R, D).').
text_line(2869, '\'list clauses\'(Goal, L, R, D) :-').
text_line(2870, '\t\'list magic\'(Goal, L, D),').
text_line(2871, '\tportable_writeq(Goal),').
text_line(2872, '\t\'list magic\'(R, \'.').
text_line(2873, '\').').
text_line(2874, '').
text_line(2875, '\'list magic\'(!,    0, D) :- !,').
text_line(2876, '\twrite(\' :- \').').
text_line(2877, '\'list magic\'(!,    1, D) :- !,').
text_line(2878, '\twrite(\',  \').').
text_line(2879, '\'list magic\'(Goal, 0, D) :- !,').
text_line(2880, '\twrite(\' :- \'),').
text_line(2881, '\tnl, tab(D).').
text_line(2882, '\'list magic\'(Goal, 1, D) :- !,').
text_line(2883, '\tput(0),').
text_line(2884, '\tnl, tab(D).').
text_line(2885, '\'list magic\'(Goal, 3, D) :- !,').
text_line(2886, '\twrite(\'(   \').').
text_line(2887, '\'list magic\'(Goal, 4, D) :- !,').
text_line(2888, '\twrite(\';   \').').
text_line(2889, '\'list magic\'(Goal, 5, D) :- !,').
text_line(2890, '\twrite(\' ->\'),').
text_line(2891, '\tnl, tab(D).').
text_line(2892, '\'list magic\'(Goal, Key, D) :-').
text_line(2893, '\tatom(Key),').
text_line(2894, '\twrite(\':- \'), write(Key),').
text_line(2895, '\tnl, tab(D).').
text_line(2896, '').
text_line(2897, '').
text_line(2898, '\'list magic\'(2, C) :- !, write(C).').
text_line(2899, '\'list magic\'(_, _).').
text_line(2900, '').
text_line(2901, '').
text_line(2902, '\'list magic\'((A;B), L, R, D) :- !,').
text_line(2903, '\t\'list magic\'(A, L, 1, D), !,').
text_line(2904, '\t\'list magic\'(B, 1, R, D).').
text_line(2905, '\'list magic\'(Conj,  L, R, D) :-').
text_line(2906, '\tE is D+8,').
text_line(2907, '\tM is L+3,').
text_line(2908, '\t\'list clauses\'(Conj, M, 1, E),').
text_line(2909, '\tnl, tab(D),').
text_line(2910, '\t\'list magic\'(R, \')\').').
text_line(2911, '').
text_line(2912, '').
text_line(2913, '/*\tTest code for old_portray_clause.').
text_line(2914, '\tIf it works, test_old_portray_clause(File) should write out the').
text_line(2915, '\tcontents of File in a more or less readable fashion.').
text_line(2916, '').
text_line(2917, 'test_old_portray_clause(File) :-').
text_line(2918, '\tsee(File),').
text_line(2919, '\trepeat,').
text_line(2920, '\t    read(Clause, Vars),').
text_line(2921, '\t    (   Clause = end_of_file').
text_line(2922, '\t    ;   test_bind(Vars), old_portray_clause(Clause), fail').
text_line(2923, '\t    ),').
text_line(2924, '\t!,').
text_line(2925, '\tseen.').
text_line(2926, '').
text_line(2927, 'test_bind([]) :- !.').
text_line(2928, 'test_bind([X=\'$VAR\'(X)|L]) :-').
text_line(2929, '\ttest_bind(L).').
text_line(2930, ':-public test_old_portray_clause/1.').
text_line(2931, */).
text_line(2932, '').
text_line(2933, '%   File   : READ.PL').
text_line(2934, '%   Author : D.H.D.Warren + Richard O\'Keefe').
text_line(2935, '%   Updated: 5 July 1984').
text_line(2936, '%   Purpose: Read Prolog terms in Dec-10 syntax.').
text_line(2937, '/*').
text_line(2938, '    Modified by Alan Mycroft to regularise the functor modes.').
text_line(2939, '    This is both easier to understand (there are no more \'?\'s),').
text_line(2940, '    and also fixes bugs concerning the curious interaction of cut with').
text_line(2941, '    the state of parameter instantiation.').
text_line(2942, '').
text_line(2943, '    Since this file doesn\'t provide "metaread", it is considerably').
text_line(2944, '    simplified.  The token list format has been changed somewhat, see').
text_line(2945, '    the comments in the RDTOK file.').
text_line(2946, '').
text_line(2947, '    I have added the rule X(...) -> apply(X,[...]) for Alan Mycroft.').
text_line(2948, */).
text_line(2949, '').
text_line(2950, ':- public').
text_line(2951, '\tread/2.').
text_line(2952, '').
text_line(2953, ':- mode').
text_line(2954, '\tafter_prefix_op(+, +, +, +, +, -, -),').
text_line(2955, '\tambigop(+, -, -, -, -, -),').
text_line(2956, '\tcant_follow_expr(+, -),').
text_line(2957, '\texpect(+, +, -),').
text_line(2958, '\texprtl(+, +, +, +, -, -),').
text_line(2959, '\texprtl0(+, +, +, -, -),').
text_line(2960, '\tinfixop(+, -, -, -),').
text_line(2961, '\tpostfixop(+, -, -),').
text_line(2962, '\tprefixop(+, -, -),').
text_line(2963, '\tprefix_is_atom(+, +),').
text_line(2964, '\tread(?, ?),').
text_line(2965, '\tread(+, +, -, -),').
text_line(2966, '\tread(+, +, +, -, -),').
text_line(2967, '\tread_args(+, -, -),').
text_line(2968, '\tread_list(+, -, -),').
text_line(2969, '\tsyntax_error(+),').
text_line(2970, '\tsyntax_error(+, +).').
text_line(2971, '').
text_line(2972, '').
text_line(2973, '%   read(?Answer, ?Variables)').
text_line(2974, '%   reads a term from the current input stream and unifies it with').
text_line(2975, '%   Answer.  Variables is bound to a list of [Atom=Variable] pairs.').
text_line(2976, '').
text_line(2977, 'read(Answer, Variables) :-').
text_line(2978, '\trepeat,').
text_line(2979, '\t    read_tokens(Tokens, Variables),').
text_line(2980, '\t    (   read(Tokens, 1200, Term, LeftOver), all_read(LeftOver)').
text_line(2981, '\t    ;   syntax_error(Tokens)').
text_line(2982, '\t    ),').
text_line(2983, '\t!,').
text_line(2984, '\tAnswer = Term.').
text_line(2985, '').
text_line(2986, '').
text_line(2987, '%   all_read(+Tokens)').
text_line(2988, '%   checks that there are no unparsed tokens left over.').
text_line(2989, '').
text_line(2990, 'all_read([]) :- !.').
text_line(2991, 'all_read(S) :-').
text_line(2992, '\tsyntax_error([operator,expected,after,expression], S).').
text_line(2993, '').
text_line(2994, '').
text_line(2995, '%   expect(Token, TokensIn, TokensOut)').
text_line(2996, '%   reads the next token, checking that it is the one expected, and').
text_line(2997, '%   giving an error message if it is not.  It is used to look for').
text_line(2998, '%   right brackets of various sorts, as they\'re all we can be sure of.').
text_line(2999, '').
text_line(3000, 'expect(Token, [Token|Rest], Rest) :- !.').
text_line(3001, 'expect(Token, S0, _) :-').
text_line(3002, '\tsyntax_error([Token,or,operator,expected], S0).').
text_line(3003, '').
text_line(3004, '').
text_line(3005, '%   I want to experiment with having the operator information held as').
text_line(3006, '%   ordinary Prolog facts.  For the moment the following predicates').
text_line(3007, '%   remain as interfaces to current_op.').
text_line(3008, '%   prefixop(O -> Self, Rarg)').
text_line(3009, '%   postfixop(O -> Larg, Self)').
text_line(3010, '%   infixop(O -> Larg, Self, Rarg)').
text_line(3011, '').
text_line(3012, '').
text_line(3013, 'prefixop(Op, Prec, Prec) :-').
text_line(3014, '\tcurrent_op(Prec, fy, Op), !.').
text_line(3015, 'prefixop(Op, Prec, Less) :-').
text_line(3016, '\tcurrent_op(Prec, fx, Op), !,').
text_line(3017, '\tLess is Prec-1.').
text_line(3018, '').
text_line(3019, '').
text_line(3020, 'postfixop(Op, Prec, Prec) :-').
text_line(3021, '\tcurrent_op(Prec, yf, Op), !.').
text_line(3022, 'postfixop(Op, Less, Prec) :-').
text_line(3023, '\tcurrent_op(Prec, xf, Op), !, Less is Prec-1.').
text_line(3024, '').
text_line(3025, '').
text_line(3026, 'infixop(Op, Less, Prec, Less) :-').
text_line(3027, '\tcurrent_op(Prec, xfx, Op), !, Less is Prec-1.').
text_line(3028, 'infixop(Op, Less, Prec, Prec) :-').
text_line(3029, '\tcurrent_op(Prec, xfy, Op), !, Less is Prec-1.').
text_line(3030, 'infixop(Op, Prec, Prec, Less) :-').
text_line(3031, '\tcurrent_op(Prec, yfx, Op), !, Less is Prec-1.').
text_line(3032, '').
text_line(3033, '').
text_line(3034, 'ambigop(F, L1, O1, R1, L2, O2) :-').
text_line(3035, '\tpostfixop(F, L2, O2),').
text_line(3036, '\tinfixop(F, L1, O1, R1), !.').
text_line(3037, '').
text_line(3038, '').
text_line(3039, '%   read(+TokenList, +Precedence, -Term, -LeftOver)').
text_line(3040, '%   parses a Token List in a context of given Precedence,').
text_line(3041, '%   returning a Term and the unread Left Over tokens.').
text_line(3042, '').
text_line(3043, 'read([Token|RestTokens], Precedence, Term, LeftOver) :-').
text_line(3044, '\tread(Token, RestTokens, Precedence, Term, LeftOver).').
text_line(3045, 'read([], _, _, _) :-').
text_line(3046, '\tsyntax_error([expression,expected], []).').
text_line(3047, '').
text_line(3048, '').
text_line(3049, '%   read(+Token, +RestTokens, +Precedence, -Term, -LeftOver)').
text_line(3050, '').
text_line(3051, 'read(var(Variable,_), [\'(\'|S1], Precedence, Answer, S) :- !,').
text_line(3052, '\tread(S1, 999, Arg1, S2),').
text_line(3053, '\tread_args(S2, RestArgs, S3), !,').
text_line(3054, '\texprtl0(S3, apply(Variable,[Arg1|RestArgs]), Precedence, Answer, S).').
text_line(3055, '').
text_line(3056, 'read(var(Variable,_), S0, Precedence, Answer, S) :- !,').
text_line(3057, '\texprtl0(S0, Variable, Precedence, Answer, S).').
text_line(3058, '').
text_line(3059, 'read(atom(-), [integer(Integer)|S1], Precedence, Answer, S) :-').
text_line(3060, '\tNegative is -Integer, !,').
text_line(3061, '\texprtl0(S1, Negative, Precedence, Answer, S).').
text_line(3062, '').
text_line(3063, 'read(atom(Functor), [\'(\'|S1], Precedence, Answer, S) :- !,').
text_line(3064, '\tread(S1, 999, Arg1, S2),').
text_line(3065, '\tread_args(S2, RestArgs, S3),').
text_line(3066, '\tTerm =.. [Functor,Arg1|RestArgs], !,').
text_line(3067, '\texprtl0(S3, Term, Precedence, Answer, S).').
text_line(3068, '').
text_line(3069, 'read(atom(Functor), S0, Precedence, Answer, S) :-').
text_line(3070, '\tprefixop(Functor, Prec, Right), !,').
text_line(3071, '\tafter_prefix_op(Functor, Prec, Right, S0, Precedence, Answer, S).').
text_line(3072, '').
text_line(3073, 'read(atom(Atom), S0, Precedence, Answer, S) :- !,').
text_line(3074, '\texprtl0(S0, Atom, Precedence, Answer, S).').
text_line(3075, '').
text_line(3076, 'read(integer(Integer), S0, Precedence, Answer, S) :- !,').
text_line(3077, '\texprtl0(S0, Integer, Precedence, Answer, S).').
text_line(3078, '').
text_line(3079, 'read(\'[\', [\']\'|S1], Precedence, Answer, S) :- !,').
text_line(3080, '\texprtl0(S1, [], Precedence, Answer, S).').
text_line(3081, '').
text_line(3082, 'read(\'[\', S1, Precedence, Answer, S) :- !,').
text_line(3083, '\tread(S1, 999, Arg1, S2),').
text_line(3084, '\tread_list(S2, RestArgs, S3), !,').
text_line(3085, '\texprtl0(S3, [Arg1|RestArgs], Precedence, Answer, S).').
text_line(3086, '').
text_line(3087, 'read(\'(\', S1, Precedence, Answer, S) :- !,').
text_line(3088, '\tread(S1, 1200, Term, S2),').
text_line(3089, '\texpect(\')\', S2, S3), !,').
text_line(3090, '\texprtl0(S3, Term, Precedence, Answer, S).').
text_line(3091, '').
text_line(3092, 'read(\' (\', S1, Precedence, Answer, S) :- !,').
text_line(3093, '\tread(S1, 1200, Term, S2),').
text_line(3094, '\texpect(\')\', S2, S3), !,').
text_line(3095, '\texprtl0(S3, Term, Precedence, Answer, S).').
text_line(3096, '').
text_line(3097, 'read(\'{\', [\'}\'|S1], Precedence, Answer, S) :- !,').
text_line(3098, '\texprtl0(S1, \'{}\', Precedence, Answer, S).').
text_line(3099, '').
text_line(3100, 'read(\'{\', S1, Precedence, Answer, S) :- !,').
text_line(3101, '\tread(S1, 1200, Term, S2),').
text_line(3102, '\texpect(\'}\', S2, S3), !,').
text_line(3103, '\texprtl0(S3, \'{}\'(Term), Precedence, Answer, S).').
text_line(3104, '').
text_line(3105, 'read(string(List), S0, Precedence, Answer, S) :- !,').
text_line(3106, '\texprtl0(S0, List, Precedence, Answer, S).').
text_line(3107, '').
text_line(3108, 'read(Token, S0, _, _, _) :-').
text_line(3109, '\tsyntax_error([Token,cannot,start,an,expression], S0).').
text_line(3110, '').
text_line(3111, '').
text_line(3112, '%   read_args(+Tokens, -TermList, -LeftOver)').
text_line(3113, '%   parses {\',\' expr(999)} \')\' and returns a list of terms.').
text_line(3114, '').
text_line(3115, 'read_args([\',\'|S1], [Term|Rest], S) :- !,').
text_line(3116, '\tread(S1, 999, Term, S2), !,').
text_line(3117, '\tread_args(S2, Rest, S).').
text_line(3118, 'read_args([\')\'|S], [], S) :- !.').
text_line(3119, 'read_args(S, _, _) :-').
text_line(3120, '\tsyntax_error([\', or )\',expected,in,arguments], S).').
text_line(3121, '').
text_line(3122, '').
text_line(3123, '%   read_list(+Tokens, -TermList, -LeftOver)').
text_line(3124, '%   parses {\',\' expr(999)} [\'|\' expr(999)] \']\' and returns a list of terms.').
text_line(3125, '').
text_line(3126, 'read_list([\',\'|S1], [Term|Rest], S) :- !,').
text_line(3127, '\tread(S1, 999, Term, S2), !,').
text_line(3128, '\tread_list(S2, Rest, S).').
text_line(3129, 'read_list([\'|\'|S1], Rest, S) :- !,').
text_line(3130, '\tread(S1, 999, Rest, S2), !,').
text_line(3131, '\texpect(\']\', S2, S).').
text_line(3132, 'read_list([\']\'|S], [], S) :- !.').
text_line(3133, 'read_list(S, _, _) :-').
text_line(3134, '\tsyntax_error([\', | or ]\',expected,in,list], S).').
text_line(3135, '').
text_line(3136, '').
text_line(3137, '%   after_prefix_op(+Op, +Prec, +ArgPrec, +Rest, +Precedence, -Ans, -LeftOver)').
text_line(3138, '').
text_line(3139, 'after_prefix_op(Op, Oprec, Aprec, S0, Precedence, _, _) :-').
text_line(3140, '\tPrecedence < Oprec, !,').
text_line(3141, '\tsyntax_error([prefix,operator,Op,in,context,').
text_line(3142, '\t\twith,precedence,Precedence], S0).').
text_line(3143, '').
text_line(3144, 'after_prefix_op(Op, Oprec, Aprec, S0, Precedence, Answer, S) :-').
text_line(3145, '\tpeepop(S0, S1),').
text_line(3146, '\tprefix_is_atom(S1, Oprec), % can\'t cut but would like to').
text_line(3147, '\texprtl(S1, Oprec, Op, Precedence, Answer, S).').
text_line(3148, '').
text_line(3149, 'after_prefix_op(Op, Oprec, Aprec, S1, Precedence, Answer, S) :-').
text_line(3150, '\tread(S1, Aprec, Arg, S2),').
text_line(3151, '\tTerm =.. [Op,Arg], !,').
text_line(3152, '\texprtl(S2, Oprec, Term, Precedence, Answer, S).').
text_line(3153, '').
text_line(3154, '').
text_line(3155, '%   The next clause fixes a bug concerning "mop dop(1,2)" where').
text_line(3156, '%   mop is monadic and dop dyadic with higher Prolog priority.').
text_line(3157, '').
text_line(3158, 'peepop([atom(F),\'(\'|S1], [atom(F),\'(\'|S1]) :- !.').
text_line(3159, 'peepop([atom(F)|S1], [infixop(F,L,P,R)|S1]) :- infixop(F, L, P, R).').
text_line(3160, 'peepop([atom(F)|S1], [postfixop(F,L,P)|S1]) :- postfixop(F, L, P).').
text_line(3161, 'peepop(S0, S0).').
text_line(3162, '').
text_line(3163, '').
text_line(3164, '%   prefix_is_atom(+TokenList, +Precedence)').
text_line(3165, '%   is true when the right context TokenList of a prefix operator').
text_line(3166, '%   of result precedence Precedence forces it to be treated as an').
text_line(3167, '%   atom, e.g. (- = X), p(-), [+], and so on.').
text_line(3168, '').
text_line(3169, 'prefix_is_atom([Token|_], Precedence) :-').
text_line(3170, '\tprefix_is_atom(Token, Precedence).').
text_line(3171, '').
text_line(3172, 'prefix_is_atom(infixop(_,L,_,_), P) :- L >= P.').
text_line(3173, 'prefix_is_atom(postfixop(_,L,_), P) :- L >= P.').
text_line(3174, 'prefix_is_atom(\')\', _).').
text_line(3175, 'prefix_is_atom(\']\', _).').
text_line(3176, 'prefix_is_atom(\'}\', _).').
text_line(3177, 'prefix_is_atom(\'|\', P) :- 1100 >= P.').
text_line(3178, 'prefix_is_atom(\',\', P) :- 1000 >= P.').
text_line(3179, 'prefix_is_atom([],  _).').
text_line(3180, '').
text_line(3181, '').
text_line(3182, '%   exprtl0(+Tokens, +Term, +Prec, -Answer, -LeftOver)').
text_line(3183, '%   is called by read/4 after it has read a primary (the Term).').
text_line(3184, '%   It checks for following postfix or infix operators.').
text_line(3185, '').
text_line(3186, 'exprtl0([atom(F)|S1], Term, Precedence, Answer, S) :-').
text_line(3187, '\tambigop(F, L1, O1, R1, L2, O2), !,').
text_line(3188, '\t(   exprtl([infixop(F,L1,O1,R1)|S1], 0, Term, Precedence, Answer, S)').
text_line(3189, '\t;   exprtl([postfixop(F,L2,O2) |S1], 0, Term, Precedence, Answer, S)').
text_line(3190, '\t).').
text_line(3191, 'exprtl0([atom(F)|S1], Term, Precedence, Answer, S) :-').
text_line(3192, '\tinfixop(F, L1, O1, R1), !,').
text_line(3193, '\texprtl([infixop(F,L1,O1,R1)|S1], 0, Term, Precedence, Answer, S).').
text_line(3194, 'exprtl0([atom(F)|S1], Term, Precedence, Answer, S) :-').
text_line(3195, '\tpostfixop(F, L2, O2), !,').
text_line(3196, '\texprtl([postfixop(F,L2,O2) |S1], 0, Term, Precedence, Answer, S).').
text_line(3197, '').
text_line(3198, 'exprtl0([\',\'|S1], Term, Precedence, Answer, S) :-').
text_line(3199, '\tPrecedence >= 1000, !,').
text_line(3200, '\tread(S1, 1000, Next, S2), !,').
text_line(3201, '\texprtl(S2, 1000, (Term,Next), Precedence, Answer, S).').
text_line(3202, '').
text_line(3203, 'exprtl0([\'|\'|S1], Term, Precedence, Answer, S) :-').
text_line(3204, '\tPrecedence >= 1100, !,').
text_line(3205, '\tread(S1, 1100, Next, S2), !,').
text_line(3206, '\texprtl(S2, 1100, (Term;Next), Precedence, Answer, S).').
text_line(3207, '').
text_line(3208, 'exprtl0([Thing|S1], _, _, _, _) :-').
text_line(3209, '\tcant_follow_expr(Thing, Culprit), !,').
text_line(3210, '\tsyntax_error([Culprit,follows,expression], [Thing|S1]).').
text_line(3211, '').
text_line(3212, 'exprtl0(S, Term, _, Term, S).').
text_line(3213, '').
text_line(3214, '').
text_line(3215, 'cant_follow_expr(atom(_),\tatom).').
text_line(3216, 'cant_follow_expr(var(_,_),\tvariable).').
text_line(3217, 'cant_follow_expr(integer(_),\tinteger).').
text_line(3218, 'cant_follow_expr(string(_),\tstring).').
text_line(3219, 'cant_follow_expr(\' (\',\t\tbracket).').
text_line(3220, 'cant_follow_expr(\'(\',\t\tbracket).').
text_line(3221, 'cant_follow_expr(\'[\',\t\tbracket).').
text_line(3222, 'cant_follow_expr(\'{\',\t\tbracket).').
text_line(3223, '').
text_line(3224, '').
text_line(3225, '').
text_line(3226, 'exprtl([infixop(F,L,O,R)|S1], C, Term, Precedence, Answer, S) :-').
text_line(3227, '\tPrecedence >= O, C =< L, !,').
text_line(3228, '\tread(S1, R, Other, S2),').
text_line(3229, '\tExpr =.. [F,Term,Other], /*!,*/').
text_line(3230, '\texprtl(S2, O, Expr, Precedence, Answer, S).').
text_line(3231, '').
text_line(3232, 'exprtl([postfixop(F,L,O)|S1], C, Term, Precedence, Answer, S) :-').
text_line(3233, '\tPrecedence >= O, C =< L, !,').
text_line(3234, '\tExpr =.. [F,Term],').
text_line(3235, '\tpeepop(S1, S2),').
text_line(3236, '\texprtl(S2, O, Expr, Precedence, Answer, S).').
text_line(3237, '').
text_line(3238, 'exprtl([\',\'|S1], C, Term, Precedence, Answer, S) :-').
text_line(3239, '\tPrecedence >= 1000, C < 1000, !,').
text_line(3240, '\tread(S1, 1000, Next, S2), /*!,*/').
text_line(3241, '\texprtl(S2, 1000, (Term,Next), Precedence, Answer, S).').
text_line(3242, '').
text_line(3243, 'exprtl([\'|\'|S1], C, Term, Precedence, Answer, S) :-').
text_line(3244, '\tPrecedence >= 1100, C < 1100, !,').
text_line(3245, '\tread(S1, 1100, Next, S2), /*!,*/').
text_line(3246, '\texprtl(S2, 1100, (Term;Next), Precedence, Answer, S).').
text_line(3247, '').
text_line(3248, 'exprtl(S, _, Term, _, Term, S).').
text_line(3249, '').
text_line(3250, '').
text_line(3251, '%   This business of syntax errors is tricky.  When an error is detected,').
text_line(3252, '%   we have to write out a message.  We also have to note how far it was').
text_line(3253, '%   to the end of the input, and for this we are obliged to use the data-').
text_line(3254, '%   base.  Then we fail all the way back to read(), and that prints the').
text_line(3255, '%   input list with a marker where the error was noticed.  If subgoal_of').
text_line(3256, '%   were available in compiled code we could use that to find the input').
text_line(3257, '%   list without hacking the data base.  The really hairy thing is that').
text_line(3258, '%   the original code noted a possible error and backtracked on, so that').
text_line(3259, '%   what looked at first sight like an error sometimes turned out to be').
text_line(3260, '%   a wrong decision by the parser.  This version of the parser makes').
text_line(3261, '%   fewer wrong decisions, and my goal was to get it to do no backtracking').
text_line(3262, '%   at all.  This goal has not yet been met, and it will still occasionally').
text_line(3263, '%   report an error message and then decide that it is happy with the input').
text_line(3264, '%   after all.  Sorry about that.').
text_line(3265, '').
text_line(3266, '').
text_line(3267, 'syntax_error(Message, List) :-').
text_line(3268, '\tttynl, display(\'**\'),').
text_line(3269, '\tdisplay_list(Message),').
text_line(3270, '\tlength(List, Length),').
text_line(3271, '\trecorda(syntax_error, length(Length), _), !,').
text_line(3272, '\tfail.').
text_line(3273, '').
text_line(3274, 'display_list([Head|Tail]) :-').
text_line(3275, '\tttyput(32),').
text_line(3276, '\tdisplay_token(Head), !,').
text_line(3277, '\tdisplay_list(Tail).').
text_line(3278, 'display_list([]) :-').
text_line(3279, '\tttynl.').
text_line(3280, '').
text_line(3281, 'syntax_error(List) :-').
text_line(3282, '\trecorded(syntax_error, length(AfterError), Ref),').
text_line(3283, '\terase(Ref),').
text_line(3284, '\tlength(List, Length),').
text_line(3285, '\tBeforeError is Length-AfterError,').
text_line(3286, '\tdisplay_list(List, BeforeError), !,').
text_line(3287, '\tfail.').
text_line(3288, '').
text_line(3289, 'display_list(X, 0) :-').
text_line(3290, '\tdisplay(\'<<here>> \'), !,').
text_line(3291, '\tdisplay_list(X, 99999).').
text_line(3292, 'display_list([Head|Tail], BeforeError) :-').
text_line(3293, '\tdisplay_token(Head),').
text_line(3294, '\tttyput(32),').
text_line(3295, '\tLeft is BeforeError-1, !,').
text_line(3296, '\tdisplay_list(Tail, Left).').
text_line(3297, 'display_list([], _) :-').
text_line(3298, '\tttynl.').
text_line(3299, '').
text_line(3300, 'display_token(atom(X))\t  :- !,\tdisplay(X).').
text_line(3301, 'display_token(var(V,X))\t  :- !,\tdisplay(X).').
text_line(3302, 'display_token(integer(X)) :- !,\tdisplay(X).').
text_line(3303, 'display_token(string(X))  :- !,\tdisplay(X).').
text_line(3304, 'display_token(X)\t  :-\tdisplay(X).').
text_line(3305, '').
text_line(3306, '%   File   : IXREF.PL').
text_line(3307, '%   Author : R.A.O\'Keefe').
text_line(3308, '%   Updated: 28 May 1984').
text_line(3309, '%   Purpose: Interactive Cross-Reference module for PP.').
text_line(3310, '').
text_line(3311, '%   Note: this program is completely parasitic on PP.Pl.  It only provides').
text_line(3312, '%   a way of building the database and a few methods for accessing it; the').
text_line(3313, '%   general pattern-matching stuff comes from PP, and the access method is').
text_line(3314, '%   called from it.  It also depends on Helper for try_hard_to_see.').
text_line(3315, '').
text_line(3316, ':- public').
text_line(3317, '\tixref/1,\t%  inspect some files').
text_line(3318, '\tixref_path/3,\t%  for \'setof\'').
text_line(3319, '\t(ct)/0, (ct)/1,\t%  calling tree').
text_line(3320, '\t(sf)/0, (sf)/1, (sf)/2,').
text_line(3321, '\t(sp)/1, (sp)/2.\t%  show paths').
text_line(3322, '').
text_line(3323, ':- mode').
text_line(3324, '    ixref(+),\t\t%  read a list of files and update the database').
text_line(3325, '\tget_from(+,+),').
text_line(3326, '\t    start_ixref(+,+),').
text_line(3327, '\t    ixref_process(+,+,+),').
text_line(3328, '\t\tixref_command(+),').
text_line(3329, '\t\t    ixref_declaration(+),').
text_line(3330, '\t\tixref_head(+,+,+,-,-),').
text_line(3331, '\t\tixref_goal(+,-,-),').
text_line(3332, '\tixref_Current(+, -, -),').
text_line(3333, '\tixref_Pattern(+),').
text_line(3334, '    cassert(+),\t\t%  put something in DataBase if not already there').
text_line(3335, '    ct, ct(+),').
text_line(3336, '\tct(+,+,+),').
text_line(3337, '\t    ct(+,+,+,+,-,+,-),').
text_line(3338, '\t\tct_prefix(+,-,+,+,+),').
text_line(3339, '\t\tct(+,+,+,-,+,-),').
text_line(3340, '    sf, sf(+), sf(+,-),').
text_line(3341, '    sp(+), sp(+,-),').
text_line(3342, '\tixref_path(+, +, -),').
text_line(3343, '\t    ixref_path(+, ?, -, +),').
text_line(3344, '\t\tmemberchk(+, +).').
text_line(3345, '    ').
text_line(3346, ':-\top(900,  fx, [ct,sf,sp]).').
text_line(3347, '').
text_line(3348, '').
text_line(3349, 'ixref(Files) :-').
text_line(3350, '\tnofileerrors,').
text_line(3351, '\t(   call(\'$seen\'(\'util:ixref.def\'))').
text_line(3352, '\t;   get_from(\'util:ixref.def\', +)').
text_line(3353, '\t),  !,').
text_line(3354, '\tget_from(Files, +),').
text_line(3355, '\tfileerrors.').
text_line(3356, '').
text_line(3357, '').
text_line(3358, 'get_from([Head|Tail], Flag) :-').
text_line(3359, '\t!, get_from(Head, Flag),').
text_line(3360, '\t!, get_from(Tail, Flag).').
text_line(3361, 'get_from([],\t      Flag) :- !.').
text_line(3362, 'get_from(erase(File), Flag) :- !,').
text_line(3363, '\tstart_ixref(File, erase).').
text_line(3364, 'get_from(-File,       Flag) :- !,').
text_line(3365, '\tget_from(File, -).').
text_line(3366, 'get_from(File, Flag) :-').
text_line(3367, '\tseeing(OldFile),').
text_line(3368, '\ttry_hard_to_see(File, [press,extras,mec,util,pll], [pl,def]),').
text_line(3369, '\tseeing(NewFile),').
text_line(3370, '\tstart_ixref(NewFile, Flag),').
text_line(3371, '\trepeat,').
text_line(3372, '\t    read(Term),').
text_line(3373, '\t    expand_term(Term, Form),').
text_line(3374, '\t    ixref_process(Form, NewFile, Flag),').
text_line(3375, '\t    Form = end_of_file,').
text_line(3376, '\t!,').
text_line(3377, '\tseen,').
text_line(3378, '\tsee(OldFile).').
text_line(3379, '').
text_line(3380, '').
text_line(3381, '\tstart_ixref(File, Flag) :-').
text_line(3382, '\t\tretract(\'$seen\'(File)),\t\t\t%   File has been seen before').
text_line(3383, '\t\tretract(\'$defn\'(Fn,Ar, File)),\t\t%   Fn/Ar is defined in File').
text_line(3384, '\t\tretract(\'$call\'(Fn,Ar, _,_)),\t\t%   forget all its calls').
text_line(3385, '\t\tretract(\'$call\'(Fn,Ar, _)),\t\t%   forget what it applies').
text_line(3386, '\t\tfail.\t\t\t\t\t%   failure-driven LOOP').
text_line(3387, '\tstart_ixref(File, erase) :- !.').
text_line(3388, '\tstart_ixref(File, Flag) :-').
text_line(3389, '\t\tassertz(\'$seen\'(File)).').
text_line(3390, '').
text_line(3391, '').
text_line(3392, '\tixref_process(end_of_file,    File, Flag) :- !.').
text_line(3393, '\tixref_process((Head :- Body), File, Flag) :- !,').
text_line(3394, '\t\tixref_head(Head, File, Flag, HeadFn,HeadAr),').
text_line(3395, '\t\tixref_goal(Body, GoalFn,GoalAr),').
text_line(3396, '\t\tcassert(\'$seen\'(GoalFn,GoalAr)),').
text_line(3397, '\t\tcassert(\'$call\'(HeadFn,HeadAr, GoalFn,GoalAr)).').
text_line(3398, '\tixref_process((:- Commands),  File, Flag) :- !,').
text_line(3399, '\t\tixref_command(Commands).').
text_line(3400, '\tixref_process((?- Question),  File, Flag) :- !.').
text_line(3401, '\tixref_process(system(Head),\tFile, Flag) :- !,').
text_line(3402, '\t\tixref_head(Head, utility, Flag, HeadFn,HeadAr).').
text_line(3403, '\tixref_process(known(Head, F), File, Flag) :- !,').
text_line(3404, '\t\tixref_head(Head, F, Flag, HeadFn,HeadAr).').
text_line(3405, '\tixref_process(op(P, T, O),\tFile, Flag) :- !,').
text_line(3406, '\t\top(P, T, O).').
text_line(3407, '\tixref_process(applies(G, A),\tFile, Flag) :-').
text_line(3408, '\t\tvar(A), !,').
text_line(3409, '\t\tcassert(\'$call\'(G, A, 0)).').
text_line(3410, '\tixref_process(applies(G, A+N),File, Flag) :- !.').
text_line(3411, '\t\tcassert(\'$call\'(G, A, N)).').
text_line(3412, '\tixref_process(Fact,\t \tFile, Flag) :- !,').
text_line(3413, '\t\tixref_head(Fact, File, Flag, HeadFn,HeadAr).').
text_line(3414, '').
text_line(3415, '').
text_line(3416, '\tixref_command((A,B)) :-').
text_line(3417, '\t\tixref_command(A), !,').
text_line(3418, '\t\tixref_command(B).').
text_line(3419, '\tixref_command(op(P, T, O)) :- !,').
text_line(3420, '\t\top(P, T, O).').
text_line(3421, '\tixref_command([X|Y]) :- !,').
text_line(3422, '\t\tget_from([X|Y], +).').
text_line(3423, '\tixref_command(consult(Files)) :- !,').
text_line(3424, '\t\tget_from(Files, +).').
text_line(3425, '\tixref_command(reconsult(Files)) :- !,').
text_line(3426, '\t\tget_from(Files, -).').
text_line(3427, '\tixref_command(compile(Files)) :- !,').
text_line(3428, '\t\tget_from(Files, -).').
text_line(3429, '\tixref_command((public Public)) :- !,').
text_line(3430, '\t\tixref_declaration(Public).').
text_line(3431, '\tixref_command((mode Mode)) :- !,').
text_line(3432, '\t\tixref_declaration(Mode).').
text_line(3433, '\tixref_command(_).').
text_line(3434, '').
text_line(3435, '\t%   handle :- public and :- mode declarations.  The information').
text_line(3436, '\t%   should be stored somewhere for the sake of MEDIC, but until').
text_line(3437, '\t%   all these tools are properly fitted together it doesn\'t matter.').
text_line(3438, '').
text_line(3439, '\t\tixref_declaration((A,B)) :-').
text_line(3440, '\t\t\tixref_declaration(A), !,').
text_line(3441, '\t\t\tixref_declaration(B).').
text_line(3442, '\t\tixref_declaration(Functor/Arity) :- !,').
text_line(3443, '\t\t\tcassert(\'$seen\'(Functor, Arity)).').
text_line(3444, '\t\tixref_declaration(Term) :-').
text_line(3445, '\t\t\tfunctor(Term, Functor, Arity),').
text_line(3446, '\t\t\tcassert(\'$seen\'(Functor, Arity)).').
text_line(3447, '').
text_line(3448, '').
text_line(3449, '\tixref_head(Head, File, Flag, Functor, Arity) :-').
text_line(3450, '\t\tfunctor(Head, Functor, Arity),').
text_line(3451, '\t\tcall(\'$defn\'(Functor, Arity, File)), !.').
text_line(3452, '\tixref_head(Head, File, Flag, Functor, Arity) :-').
text_line(3453, '\t\tfunctor(Head, Functor, Arity),').
text_line(3454, '\t\t(   call(\'$defn\'(Functor, Arity, OtherFile)),').
text_line(3455, '\t\t\tOtherFile \\== File,').
text_line(3456, '\t\t\t(Flag == - ; OtherFile = utility),').
text_line(3457, '\t\t\tdisplay(\'** \'), display(File),').
text_line(3458, '\t\t\tdisplay(\' redefines \'), display(Functor),').
text_line(3459, '\t\t\tdisplay(/), display(Arity),').
text_line(3460, '\t\t\tdisplay(\' which belongs to \'),').
text_line(3461, '\t\t\tdisplay(OtherFile), ttynl').
text_line(3462, '\t\t;   true').
text_line(3463, '\t\t),  !,').
text_line(3464, '\t\tcassert(\'$seen\'(Functor, Arity)),').
text_line(3465, '\t\tcassert(\'$defn\'(Functor, Arity, File)).').
text_line(3466, '').
text_line(3467, '').
text_line(3468, '\tixref_goal(Goal,    Fn,Ar) :-').
text_line(3469, '\t\tvar(Goal), !,').
text_line(3470, '\t\tfail.').
text_line(3471, '\tixref_goal((G1,G2), Fn,Ar) :-').
text_line(3472, '\t\tixref_goal(G1, Fn,Ar).').
text_line(3473, '\tixref_goal((G1,G2), Fn,Ar) :- !,').
text_line(3474, '\t\tixref_goal(G2, Fn,Ar).').
text_line(3475, '\tixref_goal((G1;G2), Fn,Ar) :-').
text_line(3476, '\t\tixref_goal(G1, Fn,Ar).').
text_line(3477, '\tixref_goal((G1;G2), Fn,Ar) :- !,').
text_line(3478, '\t\tixref_goal(G2, Fn,Ar).').
text_line(3479, '\tixref_goal(Goal,    Fn,Ar) :-').
text_line(3480, '\t\tcall(\'$call\'(Goal, Argument, Extra)),').
text_line(3481, '\t\tnonvar(Argument),').
text_line(3482, '\t\tfunctor(Argument, Fn, Small),').
text_line(3483, '\t\tAr is Small+Extra.').
text_line(3484, '\tixref_goal(Goal,    Fn,Ar) :-').
text_line(3485, '\t\tfunctor(Goal, Fn,Ar),').
text_line(3486, '\t\tcall(\'$defn\'(Fn,Ar, utility)),').
text_line(3487, '\t\t!, fail.').
text_line(3488, '\tixref_goal(Goal,    Fn,Ar) :-').
text_line(3489, '\t\tfunctor(Goal, Fn,Ar).').
text_line(3490, '').
text_line(3491, '').
text_line(3492, 'cassert(Fact) :-').
text_line(3493, '\tcall(Fact), !.').
text_line(3494, 'cassert(Fact) :-').
text_line(3495, '\tassertz(Fact).').
text_line(3496, '').
text_line(3497, '').
text_line(3498, '%   The following predicate accesses the IXREF data-base.').
text_line(3499, '%\tfrom(-)\t\t-- called but not defined').
text_line(3500, '%\tfrom(F)\t\t-- defined in file F').
text_line(3501, '%\ttops(F)\t\t-- defined in file F, not called in file F').
text_line(3502, '%\t>(-)\t\t-- defined but calling nothing').
text_line(3503, '%\t>(Pattern)\t-- calling something matching Pattern').
text_line(3504, '%\t<(-)\t\t-- defined but not called').
text_line(3505, '%\t<(Pattern)\t-- called by something matching Pattern').
text_line(3506, '%\t@>(Pattern)\t-- calling Pattern = closure of >').
text_line(3507, '%\t@<(Pattern)\t-- called by Pattern = closure of <').
text_line(3508, '').
text_line(3509, 'ixref_Pattern(from(_)).').
text_line(3510, 'ixref_Pattern(tops(_)).').
text_line(3511, 'ixref_Pattern(>(_)).').
text_line(3512, 'ixref_Pattern(<(_)).').
text_line(3513, 'ixref_Pattern(@>(_)).').
text_line(3514, 'ixref_Pattern(@<(_)).').
text_line(3515, '').
text_line(3516, '').
text_line(3517, 'ixref_Current(from(-), Functor, Arity) :- !,').
text_line(3518, '\tcall(\'$seen\'(Functor, Arity)),').
text_line(3519, '\t\\+ call(\'$defn\'(Functor, Arity, File)).').
text_line(3520, 'ixref_Current(from(File), Functor, Arity) :- !,').
text_line(3521, '\tcall(\'$defn\'(Functor, Arity, File)).').
text_line(3522, 'ixref_Current(tops(File), Functor, Arity) :- !,').
text_line(3523, '\tcall(\'$defn\'(Functor, Arity, File)),').
text_line(3524, '\tFile \\== utility,').
text_line(3525, '\t\\+ ( \'$call\'(F, N, Functor, Arity), \'$defn\'(F, N, File) ).').
text_line(3526, 'ixref_Current(>(-), Functor, Arity) :- !,').
text_line(3527, '\tcall(\'$defn\'(Functor, Arity, _)),').
text_line(3528, '\t\\+ call(\'$call\'(Functor, Arity, _, _)).').
text_line(3529, 'ixref_Current(>(Pattern), Functor, Arity) :- !,').
text_line(3530, '\tisCurrent(Pattern, sp, G/B),').
text_line(3531, '\tcall(\'$call\'(Functor, Arity, G, B)).').
text_line(3532, 'ixref_Current(<(-), Functor, Arity) :- !,').
text_line(3533, '\tcall(\'$defn\'(Functor, Arity, File)),').
text_line(3534, '\tFile \\== utility,').
text_line(3535, '\t\\+ call(\'$call\'(_, _, Functor, Arity)).').
text_line(3536, 'ixref_Current(<(Pattern), Functor, Arity) :- !,').
text_line(3537, '\tisCurrent(Pattern, sp, G/B),').
text_line(3538, '\tcall(\'$call\'(G, B, Functor, Arity)).').
text_line(3539, 'ixref_Current(@>(Pattern), Functor, Arity) :- !,').
text_line(3540, '\tixref_path(Functor/Arity, Pattern, _).').
text_line(3541, 'ixref_Current(@<(Pattern), Functor, Arity) :- !,').
text_line(3542, '\tixref_path(Pattern, Functor/Arity, _).').
text_line(3543, '').
text_line(3544, '').
text_line(3545, '/*----------------------------------------------------------------------+').
text_line(3546, '|\t\t\t\t\t\t\t\t\t|').
text_line(3547, '|\t\t\t   Seen File ?\t\t\t\t\t|').
text_line(3548, '|\t\t\t\t\t\t\t\t\t|').
text_line(3549, '|   The predicates provided to the user are\t\t\t\t|').
text_line(3550, '|\tsf(Pattern, Files)\t\t-- return selected filenames\t|').
text_line(3551, '|\tsf(Pattern)\t\t\t-- display selected filenames\t|').
text_line(3552, '|\tsf\t\t\t\t-- display all file names\t|').
text_line(3553, '|\t\t\t\t\t\t\t\t\t|').
text_line(3554, '|   Once again, there are two sorts of patterns, and keeping them apart\t|').
text_line(3555, '|   is confusing.  If the pattern is a string, the user is told which\t|').
text_line(3556, '|   files have been seen whose names match the pattern.  Otherwise, he\t|').
text_line(3557, '|   is told which files have been seen that defined predicates matching\t|').
text_line(3558, '|   the pattern.  E.g. sf "fre*" might locate a file \'fred.pl\', while\t|').
text_line(3559, '|   sf ["fre*"] will locate files defining predicates fred...\t\t|').
text_line(3560, '|\t\t\t\t\t\t\t\t\t|').
text_line(3561, +----------------------------------------------------------------------*/).
text_line(3562, '').
text_line(3563, 'sf :-').
text_line(3564, '\tsf("*").').
text_line(3565, '').
text_line(3566, 'sf(Pattern) :-').
text_line(3567, '\tsf(Pattern, Files),').
text_line(3568, '\tanswer_List(Files, 32).').
text_line(3569, '').
text_line(3570, 'sf([Head|Tail], Files) :-').
text_line(3571, '\tinteger(Head), !,').
text_line(3572, '\tsetof(File, (\'$seen\'(File), isCurrent([Head|Tail], File)), Files).').
text_line(3573, 'sf(Pattern, Files) :-').
text_line(3574, '\tsetof(File, (\'$defn\'(F,A,File), isCurrent(Pattern, cf, F/A)), Files).').
text_line(3575, '').
text_line(3576, '').
text_line(3577, '/*----------------------------------------------------------------------+\t').
text_line(3578, '|\t\t\t\t\t\t\t\t\t|').
text_line(3579, '|\t\t\t      Show Paths\t\t\t\t|').
text_line(3580, '|\t\t\t\t\t\t\t\t\t|').
text_line(3581, '|   The predicates provided for the user are\t\t\t\t|').
text_line(3582, '|\tsp(Limits, Paths)\t\t-- return paths\t\t\t|').
text_line(3583, '|\tsp(Limits)\t\t\t-- display paths\t\t|').
text_line(3584, '|   Note that there is no sp/0, as the complete list of paths is as\t|').
text_line(3585, '|   long as it is boring.\t\t\t\t\t\t|').
text_line(3586, '|\tA path is a list [F0/N0, ..., Fk/Nk] where each entry names\t|').
text_line(3587, '|   a predicate, and Fi/Ni calls Fi+1/Ni+1, and no entry appears more\t|').
text_line(3588, '|   than once.  It describes in detail how F0/N0 may call Fk/Nk.  For\t|').
text_line(3589, '|   my convenience, this is the scheme used to implement @> and @<.\t|').
text_line(3590, '|   The Limits are\t\t\t\t\t\t\t|').
text_line(3591, '|\tFirstCaller - LastCalled\t\t\t\t\t|').
text_line(3592, '|\t- LastCalled\t\t\t\t\t\t\t|').
text_line(3593, '|\tFirstCaller\t\t\t\t\t\t\t|').
text_line(3594, '|   where FirstCaller, LastCalled are TermPatterns.\t\t\t|').
text_line(3595, '|\t\t\t\t\t\t\t\t\t|').
text_line(3596, +----------------------------------------------------------------------*/).
text_line(3597, '').
text_line(3598, 'sp(Limits) :-').
text_line(3599, '\tsp(Limits, Paths),').
text_line(3600, '\tanswer_List(Paths, 31).').
text_line(3601, '').
text_line(3602, 'sp(FirstCaller-LastCalled, Paths) :- !,').
text_line(3603, '\tsetof(Path, ixref_path(FirstCaller, LastCalled, Path), Paths).').
text_line(3604, 'sp(-LastCalled, Paths) :- !,').
text_line(3605, '\tsp("*"-LastCalled, Paths).').
text_line(3606, 'sp(FirstCaller, Paths) :-').
text_line(3607, '\tsp(FirstCaller-"*", Paths).').
text_line(3608, '').
text_line(3609, '').
text_line(3610, 'ixref_path(First, Last, [FirstSpec|Path]) :-').
text_line(3611, '\tisCurrent(First, sp, FirstSpec),').
text_line(3612, '\tixref_path(FirstSpec, LastSpec, Path, [FirstSpec]),').
text_line(3613, '\tisCurrent(Last, sp, LastSpec).').
text_line(3614, '').
text_line(3615, '\t\tixref_path(F/A, G/B, [H/C|Path], Forbidden) :-').
text_line(3616, '\t\t\tcall(\'$call\'(F, A, H, C)),').
text_line(3617, '\t\t\t\\+ memberchk(H/C, Forbidden),').
text_line(3618, '\t\t\tixref_path(H/C, G/B, Path, [H/C|Forbidden]).').
text_line(3619, '\t\tixref_path(F/A, F/A, [], _).').
text_line(3620, '').
text_line(3621, '\t\t\tmemberchk(H, [H|_]) :- !.').
text_line(3622, '\t\t\tmemberchk(X, [_|T]) :- memberchk(X, T).').
text_line(3623, '').
text_line(3624, '').
text_line(3625, '/*----------------------------------------------------------------------+\t').
text_line(3626, '|\t\t\t\t\t\t\t\t\t|').
text_line(3627, '|\t\t\t      Call Tree\t\t\t\t\t|').
text_line(3628, '|\t\t\t\t\t\t\t\t\t|').
text_line(3629, '|   The predicates provided for the user are\t\t\t\t|').
text_line(3630, '|\tct\t\t\t\t-- call tree for all top preds\t|').
text_line(3631, '|\tct(Pattern)\t\t\t-- call tree for each match\t|').
text_line(3632, '|   A call tree is a way of displaying who calls whom in a compact and\t|').
text_line(3633, '|   readable table.  DOCUMENT THIS FURTHER.\t\t\t\t|').
text_line(3634, '|\t\t\t\t\t\t\t\t\t|').
text_line(3635, +----------------------------------------------------------------------*/).
text_line(3636, '').
text_line(3637, '').
text_line(3638, 'ct :-').
text_line(3639, '\tct(tops(_)).').
text_line(3640, '').
text_line(3641, '').
text_line(3642, 'ct(Pattern) :-').
text_line(3643, '\tcf(Pattern, Predicates),').
text_line(3644, '\tct(Predicates, 0, []).').
text_line(3645, '').
text_line(3646, '').
text_line(3647, 'ct([], _, _) :- !.').
text_line(3648, 'ct([Functor/Arity|Predicates], LinesSoFar, UsedSoFar) :-').
text_line(3649, '\tcall(\'$defn\'(Functor, Arity, File)),').
text_line(3650, '\tFile \\== utility,').
text_line(3651, '\t!,').
text_line(3652, '\tct(Functor, Arity, 0, LinesSoFar, Lines, UsedSoFar, Used),').
text_line(3653, '\tnl,').
text_line(3654, '\tct(Predicates, Lines, Used).').
text_line(3655, 'ct([_|Predicates], Lines, Used) :-').
text_line(3656, '\tct(Predicates, Lines, Used).').
text_line(3657, '').
text_line(3658, '').
text_line(3659, 'ct_prefix(Line0, Line, Depth, Functor, Arity) :-').
text_line(3660, '\tLine is Line0+1,').
text_line(3661, '\t(   Line < 10,  put(32), put(32)').
text_line(3662, '\t;   Line < 100, put(32)').
text_line(3663, '\t;   true').
text_line(3664, '\t),  !,').
text_line(3665, '\twrite(Line), put(32),').
text_line(3666, '\ttab(Depth),').
text_line(3667, '\twrite(Functor), put(47), write(Arity).').
text_line(3668, '').
text_line(3669, '').
text_line(3670, 'ct(Functor, Arity, Depth, L0, L, Used, Used) :-').
text_line(3671, '\tmemberchk(f(Functor,Arity,Line), Used),').
text_line(3672, '\t!,').
text_line(3673, '\tct_prefix(L0, L, Depth, Functor, Arity),').
text_line(3674, '\twrite(\'  % see \'), write(Line), nl.').
text_line(3675, 'ct(Functor, Arity, Depth, L0, L, U0, Used) :-').
text_line(3676, '\t\'$defn\'(Functor, Arity, File),').
text_line(3677, '\t!,').
text_line(3678, '\tct_prefix(L0, L1, Depth, Functor, Arity),').
text_line(3679, '\twrite(\'  % from \'), write(File), nl,').
text_line(3680, '\tNewDepth is Depth+3,').
text_line(3681, '\tfindall(F/A, \'$call\'(Functor,Arity,F,A), Children),').
text_line(3682, '\tct(Children, NewDepth, L1, L, [f(Functor,Arity,L1)|U0], Used).').
text_line(3683, 'ct(Functor, Arity, Depth, L0, L, Used, Used) :-').
text_line(3684, '\tct_prefix(L0, L, Depth, Functor, Arity),').
text_line(3685, '\twrite(\'  % UNDEFINED\'), nl.').
text_line(3686, '').
text_line(3687, '').
text_line(3688, 'ct([], _, L, L, U, U) :- !.').
text_line(3689, 'ct([F/A|Ch], D, L0, L, U0, U) :-').
text_line(3690, '\tct(F, A, D, L0, L1, U0, U1),').
text_line(3691, '\tct(Ch, D, L1, L, U1, U).').
text_line(3692, '').
text_line(3693, '').
text_line(3694, '%   File   : ORDSET.PL').
text_line(3695, '%   Author : R.A.O\'Keefe').
text_line(3696, '%   Updated: 22 May 1983').
text_line(3697, '%   Purpose: Ordered set manipulation utilities').
text_line(3698, '').
text_line(3699, '%   In this module, sets are represented by ordered lists with no').
text_line(3700, '%   duplicates.  Thus {c,r,a,f,t} would be [a,c,f,r,t].  The ordering').
text_line(3701, '%   is defined by the @< family of term comparison predicates, which').
text_line(3702, '%   is the ordering used by sort/2 and setof/3.').
text_line(3703, '').
text_line(3704, '%   The benefit of the ordered representation is that the elementary').
text_line(3705, '%   set operations can be done in time proportional to the Sum of the').
text_line(3706, '%   argument sizes rather than their Product.  Some of the unordered').
text_line(3707, '%   set routines, such as member/2, length/2,, select/3 can be used').
text_line(3708, '%   unchanged.  The main difficulty with the ordered representation is').
text_line(3709, '%   remembering to use it!').
text_line(3710, '').
text_line(3711, ':- public').
text_line(3712, '\tlist_to_ord_set/2,\t%  List -> Set').
text_line(3713, '\tmerge/3,\t\t%  OrdList x OrdList -> OrdList').
text_line(3714, '\tord_disjoint/2,\t\t%  Set x Set ->').
text_line(3715, '\tord_insert/3,\t\t%  Set x Elem -> Set').
text_line(3716, '\tord_intersect/2,\t%  Set x Set ->').
text_line(3717, '\tord_intersect/3,\t%  Set x Set -> Set').
text_line(3718, '\tord_seteq/2,\t\t%  Set x Set ->').
text_line(3719, '\tord_subset/2,\t\t%  Set x Set ->').
text_line(3720, '\tord_subtract/3,\t\t%  Set x Set -> Set').
text_line(3721, '\tord_symdiff/3,\t\t%  Set x Set -> Set').
text_line(3722, '\tord_union/3.\t\t%  Set x Set -> Set').
text_line(3723, '').
text_line(3724, ':- mode').
text_line(3725, '\tlist_to_ord_set(+, ?),').
text_line(3726, '\tmerge(+, +, -),').
text_line(3727, '\tord_disjoint(+, +),').
text_line(3728, '\t    ord_disjoint(+, +, +, +, +),').
text_line(3729, '\tord_insert(+, +, ?),').
text_line(3730, '\t    ord_insert(+, +, +, +, ?),').
text_line(3731, '\tord_intersect(+, +),').
text_line(3732, '\t    ord_intersect(+, +, +, +, +),').
text_line(3733, '\tord_intersect(+, +, ?),').
text_line(3734, '\t    ord_intersect(+, +, +, +, +, ?),').
text_line(3735, '\tord_seteq(+, +),').
text_line(3736, '\tord_subset(+, +),').
text_line(3737, '\t    ord_subset(+, +, +, +, +),').
text_line(3738, '\tord_subtract(+, +, ?), ').
text_line(3739, '\t    ord_subtract(+, +, +, +, +, ?),').
text_line(3740, '\tord_symdiff(+, +, ?),').
text_line(3741, '\t    ord_symdiff(+, +, +, +, +, ?),').
text_line(3742, '\tord_union(+, +, ?),').
text_line(3743, '\t    ord_union(+, +, +, +, +, ?).').
text_line(3744, '').
text_line(3745, '').
text_line(3746, '').
text_line(3747, '%   list_to_ord_set(+List, ?Set)').
text_line(3748, '%   is true when Set is the ordered representation of the set represented').
text_line(3749, '%   by the unordered representation List.  The only reason for giving it').
text_line(3750, '%   a name at all is that you may not have realised that sort/2 could be').
text_line(3751, '%   used this way.').
text_line(3752, '').
text_line(3753, 'list_to_ord_set(List, Set) :-').
text_line(3754, '\tsort(List, Set).').
text_line(3755, '').
text_line(3756, '').
text_line(3757, '%   merge(+List1, +List2, -Merged)').
text_line(3758, '%   is true when Merged is the stable merge of the two given lists.').
text_line(3759, '%   If the two lists are not ordered, the merge doesn\'t mean a great').
text_line(3760, '%   deal.  Merging is perfectly well defined when the inputs contain').
text_line(3761, '%   duplicates, and all copies of an element are preserved in the').
text_line(3762, '%   output, e.g. merge("122357", "34568", "12233455678").  Study this').
text_line(3763, '%   routine carefully, as it is the basis for all the rest.').
text_line(3764, '').
text_line(3765, 'merge([Head1|Tail1], [Head2|Tail2], [Head2|Merged]) :-').
text_line(3766, '\tHead1 @> Head2, !,').
text_line(3767, '\tmerge([Head1|Tail1], Tail2, Merged).').
text_line(3768, 'merge([Head1|Tail1], List2, [Head1|Merged]) :-').
text_line(3769, '\tList2 \\== [], !,').
text_line(3770, '\tmerge(Tail1, List2, Merged).').
text_line(3771, 'merge([], List2, List2) :- !.').
text_line(3772, 'merge(List1, [], List1).').
text_line(3773, '').
text_line(3774, '').
text_line(3775, '').
text_line(3776, '%   ord_disjoint(+Set1, +Set2)').
text_line(3777, '%   is true when the two ordered sets have no element in common.  If the').
text_line(3778, '%   arguments are not ordered, I have no idea what happens.').
text_line(3779, '').
text_line(3780, 'ord_disjoint([], _) :- !.').
text_line(3781, 'ord_disjoint(_, []) :- !.').
text_line(3782, 'ord_disjoint([Head1|Tail1], [Head2|Tail2]) :-').
text_line(3783, '\tcompare(Order, Head1, Head2),').
text_line(3784, '\tord_disjoint(Order, Head1, Tail1, Head2, Tail2).').
text_line(3785, '').
text_line(3786, 'ord_disjoint(<, _, Tail1, Head2, Tail2) :-').
text_line(3787, '\tord_disjoint(Tail1, [Head2|Tail2]).').
text_line(3788, 'ord_disjoint(>, Head1, Tail1, _, Tail2) :-').
text_line(3789, '\tord_disjoint([Head1|Tail1], Tail2).').
text_line(3790, '').
text_line(3791, '').
text_line(3792, '').
text_line(3793, '%   ord_insert(+Set1, +Element, ?Set2)').
text_line(3794, '%   is the equivalent of add_element for ordered sets.  It should give').
text_line(3795, '%   exactly the same result as merge(Set1, [Element], Set2), but a bit').
text_line(3796, '%   faster, and certainly more clearly.').
text_line(3797, '').
text_line(3798, 'ord_insert([], Element, [Element]).').
text_line(3799, 'ord_insert([Head|Tail], Element, Set) :-').
text_line(3800, '\tcompare(Order, Head, Element),').
text_line(3801, '\tord_insert(Order, Head, Tail, Element, Set).').
text_line(3802, '').
text_line(3803, '').
text_line(3804, 'ord_insert(<, Head, Tail, Element, [Head|Set]) :-').
text_line(3805, '\tord_insert(Tail, Element, Set).').
text_line(3806, 'ord_insert(=, Head, Tail, _, [Head|Tail]).').
text_line(3807, 'ord_insert(>, Head, Tail, Element, [Element,Head|Tail]).').
text_line(3808, '').
text_line(3809, '').
text_line(3810, '').
text_line(3811, '%   ord_intersect(+Set1, +Set2)').
text_line(3812, '%   is true when the two ordered sets have at least one element in common.').
text_line(3813, '%   Note that the test is == rather than = .').
text_line(3814, '').
text_line(3815, 'ord_intersect([Head1|Tail1], [Head2|Tail2]) :-').
text_line(3816, '\tcompare(Order, Head1, Head2),').
text_line(3817, '\tord_intersect(Order, Head1, Tail1, Head2, Tail2).').
text_line(3818, '').
text_line(3819, 'ord_intersect(=, _, _, _, _).').
text_line(3820, 'ord_intersect(<, _, Tail1, Head2, Tail2) :-').
text_line(3821, '\tord_intersect(Tail1, [Head2|Tail2]).').
text_line(3822, 'ord_intersect(>, Head1, Tail1, _, Tail2) :-').
text_line(3823, '\tord_intersect([Head1|Tail1], Tail2).').
text_line(3824, '').
text_line(3825, '').
text_line(3826, '').
text_line(3827, '%   ord_intersect(+Set1, +Set2, ?Intersection)').
text_line(3828, '%   is true when Intersection is the ordered representation of Set1').
text_line(3829, '%   and Set2, provided that Set1 and Set2 are ordered sets.').
text_line(3830, '').
text_line(3831, 'ord_intersect(_, [], []) :- !.').
text_line(3832, 'ord_intersect([], _, []) :- !.').
text_line(3833, 'ord_intersect([Head1|Tail1], [Head2|Tail2], Intersection) :-').
text_line(3834, '\tcompare(Order, Head1, Head2),').
text_line(3835, '\tord_intersect(Order, Head1, Tail1, Head2, Tail2, Intersection).').
text_line(3836, '').
text_line(3837, 'ord_intersect(=, Head,  Tail1, _,     Tail2, [Head|Intersection]) :-').
text_line(3838, '\tord_intersect(Tail1, Tail2, Intersection).').
text_line(3839, 'ord_intersect(<, _,     Tail1, Head2, Tail2, Intersection) :-').
text_line(3840, '\tord_intersect(Tail1, [Head2|Tail2], Intersection).').
text_line(3841, 'ord_intersect(>, Head1, Tail1, _,     Tail2, Intersection) :-').
text_line(3842, '\tord_intersect([Head1|Tail1], Tail2, Intersection).').
text_line(3843, '').
text_line(3844, '').
text_line(3845, '').
text_line(3846, '%   ord_seteq(+Set1, +Set2)').
text_line(3847, '%   is true when the two arguments represent the same set.  Since they').
text_line(3848, '%   are assumed to be ordered representations, they must be identical.').
text_line(3849, '').
text_line(3850, '').
text_line(3851, 'ord_seteq(Set1, Set2) :-').
text_line(3852, '\tSet1 == Set2.').
text_line(3853, '').
text_line(3854, '').
text_line(3855, '').
text_line(3856, '%   ord_subset(+Set1, +Set2)').
text_line(3857, '%   is true when every element of the ordered set Set1 appears in the').
text_line(3858, '%   ordered set Set2.').
text_line(3859, '').
text_line(3860, 'ord_subset([], _) :- !.').
text_line(3861, 'ord_subset([Head1|Tail1], [Head2|Tail2]) :-').
text_line(3862, '\tcompare(Order, Head1, Head2),').
text_line(3863, '\tord_subset(Order, Head1, Tail1, Head2, Tail2).').
text_line(3864, '').
text_line(3865, 'ord_subset(=, _, Tail1, _, Tail2) :-').
text_line(3866, '\tord_subset(Tail1, Tail2).').
text_line(3867, 'ord_subset(>, Head1, Tail1, _, Tail2) :-').
text_line(3868, '\tord_subset([Head1|Tail1], Tail2).').
text_line(3869, '').
text_line(3870, '').
text_line(3871, '').
text_line(3872, '%   ord_subtract(+Set1, +Set2, ?Difference)').
text_line(3873, '%   is true when Difference contains all and only the elements of Set1').
text_line(3874, '%   which are not also in Set2.').
text_line(3875, '').
text_line(3876, '').
text_line(3877, 'ord_subtract(Set1, [], Set1) :- !.').
text_line(3878, 'ord_subtract([], _, []) :- !.').
text_line(3879, 'ord_subtract([Head1|Tail1], [Head2|Tail2], Difference) :-').
text_line(3880, '\tcompare(Order, Head1, Head2),').
text_line(3881, '\tord_subtract(Order, Head1, Tail1, Head2, Tail2, Difference).').
text_line(3882, '').
text_line(3883, 'ord_subtract(=, _,     Tail1, _,     Tail2, Difference) :-').
text_line(3884, '\tord_subtract(Tail1, Tail2, Difference).').
text_line(3885, 'ord_subtract(<, Head1, Tail1, Head2, Tail2, [Head1|Difference]) :-').
text_line(3886, '\tord_subtract(Tail1, [Head2|Tail2], Difference).').
text_line(3887, 'ord_subtract(>, Head1, Tail1, _,     Tail2, Difference) :-').
text_line(3888, '\tord_subtract([Head1|Tail1], Tail2, Difference).').
text_line(3889, '').
text_line(3890, '').
text_line(3891, '').
text_line(3892, '%   ord_symdiff(+Set1, +Set2, ?Difference)').
text_line(3893, '%   is true when Difference is the symmetric difference of Set1 and Set2.').
text_line(3894, '').
text_line(3895, 'ord_symdiff(Set1, [], Set1) :- !.').
text_line(3896, 'ord_symdiff([], Set2, Set2) :- !.').
text_line(3897, 'ord_symdiff([Head1|Tail1], [Head2|Tail2], Difference) :-').
text_line(3898, '\tcompare(Order, Head1, Head2),').
text_line(3899, '\tord_symdiff(Order, Head1, Tail1, Head2, Tail2, Difference).').
text_line(3900, '').
text_line(3901, 'ord_symdiff(=, _,     Tail1, _,     Tail2, Difference) :-').
text_line(3902, '\tord_symdiff(Tail1, Tail2, Difference).').
text_line(3903, 'ord_symdiff(<, Head1, Tail1, Head2, Tail2, [Head1|Difference]) :-').
text_line(3904, '\tord_symdiff(Tail1, [Head2|Tail2], Difference).').
text_line(3905, 'ord_symdiff(>, Head1, Tail1, Head2, Tail2, [Head2|Difference]) :-').
text_line(3906, '\tord_symdiff([Head1|Tail1], Tail2, Difference).').
text_line(3907, '').
text_line(3908, '').
text_line(3909, '').
text_line(3910, '%   ord_union(+Set1, +Set2, ?Union)').
text_line(3911, '%   is true when Union is the union of Set1 and Set2.  Note that when').
text_line(3912, '%   something occurs in both sets, we want to retain only one copy.').
text_line(3913, '').
text_line(3914, 'ord_union(Set1, [], Set1) :- !.').
text_line(3915, 'ord_union([], Set2, Set2) :- !.').
text_line(3916, 'ord_union([Head1|Tail1], [Head2|Tail2], Union) :-').
text_line(3917, '\tcompare(Order, Head1, Head2),').
text_line(3918, '\tord_union(Order, Head1, Tail1, Head2, Tail2, Union).').
text_line(3919, '').
text_line(3920, 'ord_union(=, Head,  Tail1, _,     Tail2, [Head|Union]) :-').
text_line(3921, '\tord_union(Tail1, Tail2, Union).').
text_line(3922, 'ord_union(<, Head1, Tail1, Head2, Tail2, [Head1|Union]) :-').
text_line(3923, '\tord_union(Tail1, [Head2|Tail2], Union).').
text_line(3924, 'ord_union(>, Head1, Tail1, Head2, Tail2, [Head2|Union]) :-').
text_line(3925, '\tord_union([Head1|Tail1], Tail2, Union).').
text_line(3926, '').
text_line(3927, '').
text_line(3928, '').
text_line(3929, '').
