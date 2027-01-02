% Alchemy — Recursive Crafting Plans
% Try: ?- craftable(storm).
%      ?- plan(obsidian, Tree).

have(fire).
have(water).
have(earth).
have(air).

recipe(steam, water, fire).
recipe(mud, water, earth).
recipe(lava, earth, fire).
recipe(cloud, air, steam).
recipe(obsidian, lava, water).
recipe(storm, cloud, fire).

craftable(X) :- have(X).
craftable(X) :- recipe(X, A, B), craftable(A), craftable(B).

plan(X, base(X)) :- have(X).
plan(X, mix(PA, PB)) :-
  recipe(X, A, B),
  plan(A, PA),
  plan(B, PB).