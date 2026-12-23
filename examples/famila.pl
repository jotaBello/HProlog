hombre(juan).
hombre(jose).
hombre(pedro).

mujer(maria).
mujer(ana).

progenitor(juan, jose).
progenitor(maria, jose).
progenitor(maria, ana).
progenitor(pedro, juan).

esMadre(X) :- mujer(X),progenitor(X,_).
esPadre(X) :- hombre(X),progenitor(X,_).
hijoDe(X,Y) :- progenitor(Y,X).
hermanaDe(X,Y) :- mujer(X),hijoDe(X,Z),hijoDe(Y,Z),dif(X,Y).
abueloDe(X,Y) :- hombre(X),progenitor(X,Z),progenitor(Z,Y).
hermanos(X,Y) :- dif(X,Y),hijoDe(X,Z),hijoDe(Y,Z).
tia(X,Y) :- hermanaDe(X,Z),progenitor(Z,Y).

ancestro(X,X).
ancestro(X,Y) :- progenitor(X,Z),ancestro(Z,Y).