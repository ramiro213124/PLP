
vector([1,2,3,4,3,5]).

% sinRepetidosConsecutivos(+L1,-L2)
sinRepetidosConsecutivos([], []).
sinRepetidosConsecutivos([X], [X]).
sinRepetidosConsecutivos([X,X|XS], L2) :- sinRepetidosConsecutivos([X|XS],L2).
sinRepetidosConsecutivos([X,Y|XS], [X|L2]) :- X \= Y, sinRepetidosConsecutivos([Y|XS],L2).


notas([(juan,plp,3),(juan,plp,9),(maria,tlen,2)]).
estudiante(juan).
estudiante(maria).
estudiante(roberto).

% tieneMateriaAprobada(+E,+M)
tieneMateriaAprobada(E,M) :- estudiante(E),notas(XS), member((E,M,N),XS), N >4.

% eliminarAplazos(+NS,-L)
eliminarAplazos([],[]).
eliminarAplazos([(E,M,N)|XS], L) :- N < 4, tieneMateriaAprobada(E,M), eliminarAplazos(XS,L).
eliminarAplazos([(E,M,N)|XS], [(E,M,N)|L]) :- N < 4, not(tieneMateriaAprobada(E,M)), eliminarAplazos(XS,L).
eliminarAplazos([(E,M,N)|XS], [(E,M,N)|L]) :- N > 4, eliminarAplazos(XS,L).

% promedio(+E,-P)
promedio(E,P) :- estudiante(E), notas(L1), eliminarAplazos(L1,L2), notasA(E,L2,L3), sumlist(L3,S), length(L3,Long), P is S / Long.

% notasA(+E,+L1,-L2)
notasA(_,[],[]).
notasA(E,[(E,M,N)|XS],[N|L]) :- notasA(E,XS,L).
notasA(E,[(E2,M,N)|XS], L) :- E \= E2, notasA(E,XS,L).


% mejorEstudiante(-E)
mejorEstudiante(E) :- promedio(E,N1), not(hayPromedioSuperior(N1)).

hayPromedioSuperior(N1) :- promedio(E,N), N>N1.