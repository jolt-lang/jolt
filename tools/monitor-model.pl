% monitor-model.pl — explicit-state model of the object monitor's owner word
% (host/chez/java/concurrency.ss, "the owner word").
%
%   swipl -q -g main -t halt tools/monitor-model.pl     (or `make monitormodel`)
%
% Every interleaving of N contexts entering and leaving one monitor, each step of
% the protocol one atomic transition:
%
%   idle      fast enter: CAS free -> own(T), else go take bk
%   lock      take bk
%   check     (bk held) free -> claim it (as cont(T) if others wait or are
%             signalled); own(X) -> mark cont(X) and wait;
%             cont(X) -> wait; mine -> reentrant (not modelled: owner-only)
%   waitnow   condition-wait: join the wait set and release bk atomically
%   woken     after the signal, take bk and decide again
%   crit      fast exit: CAS own(T) -> free; a contended word, or any release
%             that is not the fast one (Object.wait, a dead fiber's monitor,
%             a weak CAS that failed spuriously) takes the slow exit
%   exitslow  (bk held) free the word, signal ONE waiter (any), release bk
%   quick     monitor-quick (host/chez/locks.ss): CAS free -> tok, which names no
%             context, one short stretch of work, CAS tok -> free; where either
%             fails it is the ordinary enter or the slow exit. On a monitor that a
%             close has passed it does no work (quickno)
%   beside    a stream's close that will not wait for the call that has the stream
%             (monitor-pass!): bk, the owner's mark, as a waiter makes it, then the
%             slot that says so; and it runs without the monitor. Where nobody has
%             the word, or a quick section does, it tries again
%
% There are no spurious wakeups, so a lost wakeup shows up as a context stuck in
% `waiting` rather than being rescued by a retry. A weak CAS that fails spuriously
% only moves a context onto its slow path, which the model allows everywhere.
%
% Checked: mutual exclusion, no deadlock, every waiter can always leave its wait,
% every waiter is covered by the contended mark or a pending signal,
% only a context on its way out ever holds a word it is not running under, no quick
% section runs beside a close, and
% (with two contexts) each context can always get back into the critical section.
% Four mutants must be caught (a model that passes its mutant proves nothing): one
% frees a CONTENDED word on the fast exit, one does so at the end of a quick section,
% one claims a free word unmarked while others still wait, so no later exit
% signals them, and in one a close does not mark the word of the owner it passes.

:- dynamic mutant/0.
:- dynamic mutant_quick/0.
:- dynamic mutant_claim/0.
:- dynamic mutant_pass/0.
:- dynamic nthreads/1.

threads(Ts) :- nthreads(N), numlist(1, N, Ts).
init(s(free, none, [], Ps, no)) :- nthreads(N), length(Ps, N), maplist(=(idle), Ps).

pc(s(_,_,_,Ps,_), T, P) :- nth1(T, Ps, P).
setpc(s(W,M,C,Ps,F), T, P, s(W,M,C,Ps2,F)) :- setnth(Ps, T, P, Ps2).
setnth([_|Xs], 1, Y, [Y|Xs]) :- !.
setnth([X|Xs], N, Y, [X|Ys]) :- N1 is N-1, setnth(Xs, N1, Y, Ys).

step(S, T, S2) :- pc(S,T,idle), S = s(free,M,C,Ps,F), setpc(s(own(T),M,C,Ps,F), T, crit, S2).
step(S, T, S2) :- pc(S,T,idle), S = s(W,_,_,_,_), W \== free, setpc(S, T, lock, S2).
step(S, T, S2) :- pc(S,T,lock), S = s(W,none,C,Ps,F), setpc(s(W,T,C,Ps,F), T, check, S2).
step(S, T, S2) :- pc(S,T,check), S = s(free,T,C,Ps,F), claim_word(S, T, Wd), setpc(s(Wd,T,C,Ps,F), T, acquired, S2).
step(S, T, S2) :- pc(S,T,check), S = s(own(X),T,C,Ps,F), X \== T, setpc(s(cont(X),T,C,Ps,F), T, waitnow, S2).
step(S, T, S2) :- pc(S,T,check), S = s(cont(X),T,_,_,_), X \== T, setpc(S, T, waitnow, S2).
step(S, T, S2) :- pc(S,T,waitnow), S = s(W,T,C,Ps,F), ord_add_element(C, T, C2), setpc(s(W,none,C2,Ps,F), T, waiting, S2).
step(S, T, S2) :- pc(S,T,woken), S = s(W,none,C,Ps,F), setpc(s(W,T,C,Ps,F), T, check, S2).
step(S, T, S2) :- pc(S,T,acquired), S = s(W,T,C,Ps,F), setpc(s(W,none,C,Ps,F), T, crit, S2).
step(S, T, S2) :- pc(S,T,crit), S = s(own(T),M,C,Ps,F), setpc(s(free,M,C,Ps,F), T, idle, S2).
step(S, T, S2) :- pc(S,T,crit), S = s(cont(T),M,C,Ps,F), mutant, setpc(s(free,M,C,Ps,F), T, idle, S2).
step(S, T, S2) :- pc(S,T,crit), S = s(cont(T),_,_,_,_), \+ mutant, setpc(S, T, exitlock, S2).
step(S, T, S2) :- pc(S,T,crit), S = s(own(T),_,_,_,_), setpc(S, T, exitlock, S2).
step(S, T, S2) :- pc(S,T,idle), S = s(free,M,C,Ps,F), ( F == no -> P = quick ; P = quickno ), setpc(s(own(tok),M,C,Ps,F), T, P, S2).
step(S, T, S2) :- in_quick(S,T), S = s(own(tok),M,C,Ps,F), setpc(s(free,M,C,Ps,F), T, idle, S2).
step(S, T, S2) :- in_quick(S,T), S = s(cont(tok),M,C,Ps,F), mutant_quick, setpc(s(free,M,C,Ps,F), T, idle, S2).
step(S, T, S2) :- in_quick(S,T), S = s(W,_,_,_,_), ( W = own(_) -> true ; \+ mutant_quick ), setpc(S, T, exitlock, S2).
step(S, T, S2) :- pc(S,T,idle), S = s(W,_,_,_,_), W \== free, setpc(S, T, passlock, S2).
step(S, T, S2) :- pc(S,T,passlock), S = s(W,none,C,Ps,F), setpc(s(W,T,C,Ps,F), T, passcheck, S2).
step(S, T, S2) :- pc(S,T,passcheck), S = s(W,T,C,Ps,F), memberchk(W, [free,own(tok),cont(tok)]), setpc(s(W,none,C,Ps,F), T, idle, S2).
step(S, T, S2) :- pc(S,T,passcheck), S = s(own(X),T,C,Ps,F), X \== tok, pass_word(X, W), setpc(s(W,T,C,Ps,F), T, passset, S2).
step(S, T, S2) :- pc(S,T,passcheck), S = s(cont(X),T,_,_,_), X \== tok, setpc(S, T, passset, S2).
step(S, T, S2) :- pc(S,T,passset), S = s(W,T,C,Ps,_), setpc(s(W,none,C,Ps,yes), T, beside, S2).
step(S, T, S2) :- pc(S,T,beside), setpc(S, T, idle, S2).
step(S, T, S2) :- pc(S,T,exitlock), S = s(W,none,C,Ps,F), setpc(s(W,T,C,Ps,F), T, exitslow, S2).
step(S, T, S2) :- pc(S,T,exitslow), S = s(_,T,[],Ps,F), setpc(s(free,none,[],Ps,F), T, idle, S2).
step(S, T, S2) :- pc(S,T,exitslow), S = s(_,T,C,Ps,F), C \== [], member(X, C), ord_del_element(C, X, C1),
                  setnth(Ps, X, woken, Ps1), setpc(s(free,none,C1,Ps1,F), T, idle, S2).

in_quick(S, T) :- pc(S, T, P), memberchk(P, [quick, quickno]).
pass_word(X, W) :- ( mutant_pass -> W = own(X) ; W = cont(X) ).

% The slow claim marks the word when another context waits or is signalled and
% hasn't retaken bk (the runtime's cv thread count covers both).
claim_word(s(_,_,C,Ps,_), T, cont(T)) :- \+ mutant_claim, others_waiting(C, Ps, T), !.
claim_word(_, T, own(T)).
others_waiting(C, _, _) :- C \== [], !.
others_waiting(_, Ps, T) :- nth1(X, Ps, woken), X \== T, !.

next(S, S2) :- threads(Ts), member(T, Ts), step(S, T, S2).
succs(S, L) :- findall(S2, next(S, S2), L0), sort(L0, L).

bfs([], Seen, Seen).
bfs([S|Q], Seen, Out) :- succs(S, N0), ord_subtract(N0, Seen, N), ord_union(Seen, N, Seen2), append(Q, N, Q2), bfs(Q2, Seen2, Out).
reachable(R) :- init(I), bfs([I], [I], R).

% backward closure: the states of R from which some state in Good is reachable
closure(R, Good, Final) :-
    findall(S, (member(S, R), \+ ord_memberchk(S, Good), succs(S, L), member(S2, L), ord_memberchk(S2, Good)), N0),
    sort(N0, New),
    ( New == [] -> Final = Good ; ord_union(Good, New, G2), closure(R, G2, Final) ).

in_crit(S, T) :- threads(Ts), member(T, Ts), pc(S, T, P), memberchk(P, [crit, quick]).
exiting(S, tok) :- !, threads(Ts), member(T, Ts), pc(S, T, P), memberchk(P, [quick, quickno, exitlock, exitslow]), !.
exiting(S, X) :- pc(S, X, P), memberchk(P, [crit, acquired, exitlock, exitslow]).

mutex_violation(R) :- member(S, R), in_crit(S, A), in_crit(S, B), A < B.
quick_beside(R) :- member(S, R), in_quick_work(S), threads(Ts), member(T, Ts), pc(S, T, beside).
in_quick_work(S) :- threads(Ts), member(T, Ts), pc(S, T, quick).
deadlock(R) :- member(S, R), \+ next(S, _).
wrong_owner(R) :- member(S, R), S = s(W,_,_,_,_), (W = own(X) ; W = cont(X)), \+ exiting(S, X).
% Every waiter is covered: while the wait set is non-empty the word is marked
% contended, or a slow exit (which will signal) is under way, or a signalled or
% deciding context is about to mark it. A waiter
% outside that is one whose wake depends on luck — some later context happening
% to release through the slow path — which is what a lost wakeup is.
uncovered_waiter(R) :-
    member(S, R), S = s(W,_,C,_,_), C \== [], \+ W = cont(_),
    \+ (threads(Ts), member(X, Ts), pc(S, X, P), memberchk(P, [exitlock, exitslow, woken])),
    \+ (S = s(_,M,_,_,_), M \== none, pc(S, M, check)).
% T is stuck: in `waiting`, and no continuation lets it out
stuck_waiter(R, T) :-
    threads(Ts), member(T, Ts),
    findall(S, (member(S, R), \+ pc(S, T, waiting)), G0), sort(G0, G),
    closure(R, G, CanLeave),
    member(S, R), pc(S, T, waiting), \+ ord_memberchk(S, CanLeave), !.
starvable(R, T) :-
    threads(Ts), member(T, Ts),
    findall(S, (member(S, R), pc(S, T, crit)), G0), sort(G0, G),
    closure(R, G, CanEnter),
    member(S, R), \+ ord_memberchk(S, CanEnter), !.

check(Name, Goal) :-
    ( call(Goal) -> format("  FAIL ~w~n", [Name]), nb_setval(failed, true)
    ; format("  ok   ~w~n", [Name]) ).

run(N, Checks) :-
    retractall(nthreads(_)), assertz(nthreads(N)),
    reachable(R), length(R, Count),
    format("~w contexts, ~w reachable states~n", [N, Count]),
    forall(member(Name-G, Checks), check(Name, call(G, R))).

main :-
    nb_setval(failed, false),
    run(3, ['mutual exclusion'-mutex_violation, 'no deadlock'-deadlock,
            'no stuck waiter'-[R]>>stuck_waiter(R, _), 'every waiter covered by the mark'-uncovered_waiter,
            'word held only by its owner'-wrong_owner,
            'no quick section beside a close'-quick_beside]),
    run(2, ['every context can re-enter'-[R]>>starvable(R, _)]),
    assertz(mutant),
    retractall(nthreads(_)), assertz(nthreads(3)), reachable(MR),
    ( uncovered_waiter(MR) -> format("  ok   mutant (fast exit frees a contended word) is caught~n")
    ; format("  FAIL mutant was not caught: the model cannot see a lost wakeup~n"), nb_setval(failed, true) ),
    retract(mutant),
    assertz(mutant_quick), reachable(QR),
    ( uncovered_waiter(QR) -> format("  ok   mutant (a quick section frees a contended word) is caught~n")
    ; format("  FAIL quick mutant was not caught~n"), nb_setval(failed, true) ),
    retract(mutant_quick),
    assertz(mutant_claim), reachable(CR),
    ( uncovered_waiter(CR) -> format("  ok   mutant (slow claim leaves the word unmarked) is caught~n")
    ; format("  FAIL claim mutant was not caught~n"), nb_setval(failed, true) ),
    retract(mutant_claim),
    assertz(mutant_pass), reachable(PR),
    ( quick_beside(PR) -> format("  ok   mutant (a close leaves the word unmarked) is caught~n")
    ; format("  FAIL pass mutant was not caught~n"), nb_setval(failed, true) ),
    retract(mutant_pass),
    nb_getval(failed, F),
    ( F == true -> halt(1) ; true ).
