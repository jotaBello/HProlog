% Westeros Routes — Shortest Path with BFS
% Try: ?- :bfs
%      ?- journey(winterfell, dragonstone, Path).

road(winterfell, twins).
road(twins, riverrun).
road(twins, eyrie).
road(riverrun, kings_landing).
road(eyrie, kings_landing).
road(kings_landing, dragonstone).
road(riverrun, highgarden).
road(highgarden, kings_landing).

connected(A, B) :- road(A, B).
connected(A, B) :- road(B, A).

journey(Goal, Goal, [Goal]).
journey(From, Goal, [From | Rest]) :-
  connected(From, Next),
  journey(Next, Goal, Rest).