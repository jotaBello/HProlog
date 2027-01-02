% Mansion Mystery — Pure Logical Deduction
% Try: ?- culprit(X).
%      ?- :tree culprit(X).

suspect(scarlett).
suspect(mustard).
suspect(plum).
suspect(peacock).

motive(scarlett, inheritance).
motive(plum, blackmail).
motive(mustard, debt).

access(scarlett, library).
access(plum, library).
access(peacock, library).

owns(plum, candlestick).
owns(mustard, wrench).
owns(scarlett, rope).

clue_room(library).
clue_weapon(candlestick).

culprit(X) :-
  suspect(X),
  motive(X, _),
  clue_room(R), access(X, R),
  clue_weapon(W), owns(X, W).