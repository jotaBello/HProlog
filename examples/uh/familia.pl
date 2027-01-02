% --- Relaciones familiares ---
%
% Consultas sugeridas:
%   ?- abueloDe(X, Y).
%   ?- hermanos(X, Y).
%   ?- ancestro(X, jose).
%   ?- :tree ancestro(pedro, jose)

hombre(juan).
hombre(jose).
hombre(pedro).

mujer(maria).
mujer(ana).

progenitor(juan, jose).
progenitor(maria, jose).
progenitor(maria, ana).
progenitor(pedro, juan).

% Desigualdad en cláusulas de Horn puras (HProlog no incluye dif/2).
dif(X, Y) :- dif_par(X, Y).
dif(X, Y) :- dif_par(Y, X).

dif_par(juan, jose).
dif_par(juan, pedro).
dif_par(juan, maria).
dif_par(juan, ana).
dif_par(jose, pedro).
dif_par(jose, maria).
dif_par(jose, ana).
dif_par(pedro, maria).
dif_par(pedro, ana).
dif_par(maria, ana).
%

esMadre(X) :- mujer(X),progenitor(X,_).
esPadre(X) :- hombre(X),progenitor(X,_).
hijoDe(X,Y) :- progenitor(Y,X).
hermanaDe(X,Y) :- mujer(X),hijoDe(X,Z),hijoDe(Y,Z),dif(X,Y).
abueloDe(X,Y) :- hombre(X),progenitor(X,Z),progenitor(Z,Y).
hermanos(X,Y) :- hijoDe(X,Z),hijoDe(Y,Z),dif(X,Y).
tia(X,Y) :- hermanaDe(X,Z),progenitor(Z,Y).

ancestro(X,X).
ancestro(X,Y) :- progenitor(X,Z),ancestro(Z,Y).