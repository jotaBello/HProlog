% --- Aritmética de Peano ---
%
% Consultas sugeridas:
%   ?- suma(s(cero), s(s(cero)), R).
%   ?- suma(X, Y, s(s(cero))).
%   ?- resta(s(s(s(cero))), s(cero), R).
%   ?- producto(s(s(cero)), s(s(s(cero))), R).
%   ?- menor(s(cero), s(s(cero))).
%   ?- par(s(s(cero))).
%   ?- :bfs
%   ?- peano(N).

% Números naturales de Peano.
peano(cero).
peano(s(N)) :-
  peano(N).

% Suma: X + Y = Z.
suma(cero, Y, Y).
suma(s(X), Y, s(Z)) :-
  suma(X, Y, Z).

% Resta: X - Y = Z (definida en términos de suma).
resta(X, Y, Z) :-
  suma(Y, Z, X).

% Producto: X * Y = Z.
producto(cero, _, cero).
producto(s(X), Y, Z) :-
  producto(X, Y, W),
  suma(W, Y, Z).

% Orden estricto y no estricto: X < Y y X <= Y.
menor(cero, s(_)).
menor(s(X), s(Y)) :-
  menor(X, Y).

menor_igual(cero, _).
menor_igual(s(X), s(Y)) :-
  menor_igual(X, Y).

% Paridad: par(X) e impar(X).
par(cero).
par(s(s(X))) :-
  par(X).

impar(s(X)) :-
  par(X).