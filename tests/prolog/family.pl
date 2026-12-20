:- module(family, [ancestor/2]).
:- dynamic parent/2.

parent(tom, bob).
parent(bob, "ann").

ancestor(X, Y) :- parent(X, Y).
ancestor(X, Y) :-
    parent(X, Z),
    (   ancestor(Z, Y)
    ->  true
    ;   fail
    ),
    !.

count(N) :- findall(X, ancestor(tom, X), L), length(L, N), N >= 1.
pair(X-Y) :- member(X-Y, [1-2, 3-4]), X is Y * 2.5.
