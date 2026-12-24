% --- Acertijo del lobo, la cabra y la col (planificacion con BFS) ---
%
% Demuestra la diferencia entre DFS y BFS en HProlog:
%   - En :dfs entra en bucle infinito porque puede cruzar de ida y vuelta.
%   - En :bfs encuentra directamente los planes optimos de 7 pasos.
%
% Estado: estado(Granjero, Lobo, Cabra, Col), cada uno en izq o der.
%
% Uso recomendado:
%   ?- :bfs
%   ?- resolver(Plan).

opuesto(izq, der).
opuesto(der, izq).

% Un estado es seguro si:
%   1) la cabra esta con el granjero, o
%   2) el lobo y la col estan ambos con el granjero (lejos de la cabra).
seguro(estado(G, _, G, _)).
seguro(estado(G, G, C, G)) :-
  opuesto(G, C).

% Movimientos validos del bote (el granjero solo o con un pasajero de su orilla).
mover(estado(G, L, C, Col), solo, estado(G2, L, C, Col)) :-
  opuesto(G, G2),
  seguro(estado(G2, L, C, Col)).
mover(estado(G, G, C, Col), lobo, estado(G2, G2, C, Col)) :-
  opuesto(G, G2),
  seguro(estado(G2, G2, C, Col)).
mover(estado(G, L, G, Col), cabra, estado(G2, L, G2, Col)) :-
  opuesto(G, G2),
  seguro(estado(G2, L, G2, Col)).
mover(estado(G, L, C, G), col, estado(G2, L, C, G2)) :-
  opuesto(G, G2),
  seguro(estado(G2, L, C, G2)).

% Busqueda pura de una secuencia de acciones desde Actual hasta Meta.
camino(Meta, Meta, []).
camino(Actual, Meta, [Accion | Resto]) :-
  mover(Actual, Accion, Siguiente),
  camino(Siguiente, Meta, Resto).

resolver(Plan) :-
  camino(estado(izq, izq, izq, izq), estado(der, der, der, der), Plan).
