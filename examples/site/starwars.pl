% Star Wars — Jedi Master Lineage
% Try: ?- trained(yoda, X).
%      ?- trained_by_fallen(X).
%      ?- :tree trained(yoda, ahsoka).

master(yoda, dooku).
master(dooku, qui_gon).
master(qui_gon, obi_wan).
master(obi_wan, anakin).
master(anakin, ahsoka).
master(obi_wan, luke).
master(yoda, luke).

sith_fall(dooku).
sith_fall(anakin).

trained(M, P) :- master(M, P).
trained(M, P) :- master(M, X), trained(X, P).

trained_by_fallen(P) :-
  master(M, P),
  sith_fall(M).