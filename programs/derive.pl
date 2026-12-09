% generated: 25 October 1989
% option(s):
%
%   (deriv) ops8
%
%   David H. D. Warren
%   Copyright: Public domain
%
%   symbolic derivative of (x+1)*((^(x,2)+2)*(^(x,3)+3))

top:-ops8,log10,divide10.

ops8 :- d((x+1)*((^(x,2)+2)*(^(x,3)+3)),x,_).
log10 :- d(log(log(log(log(log(log(log(log(log(log(x)))))))))),x,_).
divide10 :- d(((((((((x/x)/x)/x)/x)/x)/x)/x)/x)/x,x,_).

%   verify/0 checks the answer of the benchmark.

verify :-
    verify_ops8,
    verify_log10,
    verify_divide10.

verify_ops8 :-
    d((x+1)*((^(x,2)+2)*(^(x,3)+3)),x,D),
    !,
    D == (1+0)*((x^2+2)*(x^3+3)) +
         (x+1)*((1*2*x^1+0)*(x^3+3)+(x^2+2)*(1*3*x^2+0)).

verify_log10 :-
    d(log(log(log(log(log(log(log(log(log(log(x)))))))))),x,D),
    !,
    D == 1/x/log(x)/log(log(x))/log(log(log(x)))/
         log(log(log(log(x))))/log(log(log(log(log(x)))))/
         log(log(log(log(log(log(x))))))/
         log(log(log(log(log(log(log(x)))))))/
         log(log(log(log(log(log(log(log(x))))))))/
         log(log(log(log(log(log(log(log(log(x))))))))).

verify_divide10 :-
    d(((((((((x/x)/x)/x)/x)/x)/x)/x)/x)/x,x,D),
    !,
    D == (((((((((1*x-x*1)/x^2*x-x/x*1)/x^2*x-x/x/x*1)/x^2*x-
         x/x/x/x*1)/x^2*x-x/x/x/x/x*1)/x^2*x-x/x/x/x/x/x*1)/x^2*x-
         x/x/x/x/x/x/x*1)/x^2*x-x/x/x/x/x/x/x/x*1)/x^2*x-
         x/x/x/x/x/x/x/x/x*1)/x^2.

d(U+V,X,DU+DV) :- !,
    d(U,X,DU),
    d(V,X,DV).
d(U-V,X,DU-DV) :- !,
    d(U,X,DU),
    d(V,X,DV).
d(U*V,X,DU*V+U*DV) :- !,
    d(U,X,DU),
    d(V,X,DV).
d(U/V,X,(DU*V-U*DV)/(^(V,2))) :- !,
    d(U,X,DU),
    d(V,X,DV).
d(^(U,N),X,DU*N*(^(U,N1))) :- !,
    integer(N),
    N1 is N-1,
    d(U,X,DU).
d(-U,X,-DU) :- !,
    d(U,X,DU).
d(exp(U),X,exp(U)*DU) :- !,
    d(U,X,DU).
d(log(U),X,DU/U) :- !,
    d(U,X,DU).
d(X,X,1) :- !.
d(_,_,0).
