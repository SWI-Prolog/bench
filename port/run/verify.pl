/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2026, SWI-Prolog Solutions b.v.
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

%   Verify the answers of the programs for the ports.  This file is
%   included by the drivers in this directory.  The driver must define
%   run_verify(+Program), calling the verify/0 predicate of Program.
%   verify_all/0 prints a line `Program,Result` for each program, where
%   Result is `passed` or `failed`.

verify_all :-
    write('program,result'), nl,
    (   program(Program, _),
        has_program(Program),
        verify_program(Program, Result),
        write(Program), write(','), write(Result), nl,
        flush_output,
        fail
    ;   true
    ).

%   We do not use catch/3 because GNU Prolog runs goals called through
%   call/1 much slower and, lacking GC, may run out of stack.  Programs
%   that raise an error are already rejected when preparing the ports.
%   If an error is raised anyway, the output is flushed after each
%   program, so the driver only loses the remaining results.

verify_program(Program, Result) :-
    (   run_verify(Program)
    ->  Result = passed
    ;   Result = failed
    ).
