% ****************** Clase practica 1 *******************
% Representacion de naturales:
natural(cero).
natural(suc(N)) :- natural(N).

% Escribir suma/3 que indique si su tercer armgumento es la suma entre los otros 2 como naturales.

% suma/3 
suma(X,cero,X) :- natural(X).
suma(X,suc(Y),suc(Z)) :- suma(X, Y, Z).
%    x + y+1 = z+1
% si x + y = z

% resta/3
resta(X,Y,Z) :- suma(Y,Z,X).
% x - y = z 
% si y + z = x

% long(+L,-Res) long([a,b,c],Res). -> Res = suc(suc(suc(cero))
long([],cero).
long([_|XS], suc(Rec)) :- long(XS,Rec).

% Reescribir long(+L, -N) para que ahora relacione una lista con un valor numerico.
% a is b + 1 evalua aritmenticamente e iguala a a
long2([],0).
long2([_|XS], N) :- long2(XS,Rec), N is Rec + 1.

% Definir el predicado sinRepetidosConsecutivos(+L1, -L2) que dada una lista
% elimina elementos repetidos consecutivos. Por ejemplo:
% ?- sinRepetidosConsecutivos([1,2,3,4,4,4,5,4,6,6,7], L).
% L = [1, 2, 3, 4, 5, 4, 6, 7]

sinRepetidosConsecutivos([], []).
sinRepetidosConsecutivos([X], [X]).
sinRepetidosConsecutivos([X, X | XS], Rec) :- sinRepetidosConsecutivos([X | XS], Rec).
sinRepetidosConsecutivos([X, Y | XS], [X|Rec]) :- X \= Y,sinRepetidosConsecutivos([Y | XS], Rec).

% prefijo(+Lista,?Pref) que tiene exito si Pref es un prefijo de Lista
prefijo(L,L1) :- append(L,_,L1).

% sufijo(+Lista,?Sufi)
sufijo(L,L1) :- append(_,L,L1).

% sublista(+Lista,?Subl)
sublista(_, []).
sublista(L, [S|SS]) :- prefijo(L, X), sufijo(X, [S|SS]).

% insertar(?X,+L,?LconX), que tiene exito si LconX puede obtenerse insertando a X en alguna posicion dentro de L.
% Ejemplo: insertar(3,[1,2,4],[1,2,3,4]). true
insertar(X, L, LConX) :- append(L1, L2, L), append(L1, [X|L2], LConX).

% Clase de Gabi:
preorder(nil,[]).
preorder(bin(I,R,D),[R|L]) :- append(LI,LD,L), preorder(I,LI), preorder(D,LD).



% ************************ Clase Practica 2 *******************************

%iesimo(+I,+L,-X)
%?- iesimo(2,[1,4,5,7],X).
%X = 5.

iesimo(0,[L|_],L).
iesimo(I,[_|LS],X) :- I > 0, I2 is I-1, iesimo(I2,LS,X).


%iesimo2(?I,+L,-X)
%?- iesimo2(I,[1,4,5,7],X).
%I = 0, X = 1;
%I = 1, X = 4;
%I = 2, X = 5;
%I = 3, X = 7.

iesimo2(I,L,X) :- length(L,Long), Long2 is Long-1, between(0,Long2,I), iesimo(I,L,X).

%desde(+X,-Y)
desde(X,X).
desde(X,Y) :- N is X+1, desde(N,Y).

/*
- nonvar(A) tiene exito si A no es una variable libre (esta instanciado)
- var(A) tiene exito si A es una variable libre (no esta instanciado)7
- ground(A) tiene exito si A no contiene variables libres (puede ser semi-instanciado)
*/

%desde2(+X,?Y)
desde2(X,X).
desde2(X,Y) :- nonvar(Y), Y > X.
desde2(X,Y) :- var(Y), desde(X,Y).

% pmq (+X,-Y) genera todos los pares menores o iguales a X
%?- pmq(5,Y).
% Y = 0;
% Y = 2;
% Y = 4.

%pmq(+X, -Y)
pmq(X,Y) :- between(0,X,Y), par(Y).

%par(+X)
par(X) :- X mod 2 =:= 0.

% Ejemplo de generacion infinita clave:
%coprimos(-X,-Y)
coprimos(X,Y) :- armarPares(X,Y), gcd(X,Y) =:= 1.
%armarPares(-X,-Y)
armarPares(X,Y) :- desde(1,S), between(0,S,X), Y is S-X.

altaMateria(plp).
altaMateria(aa).
altaMateria(metnum).
liviana(plp).
liviana(aa).
liviana(eci).
obligatoria(plp).
obligatoria(metnum).
leGusta(M) :- altaMateria(M).
leGusta(M) :- liviana(M).
hacer(M) :- leGusta(M), obligatoria(M).

%setof(-X,+p(X),-L)
hacer2(M) :- setof(X,leGusta(X),S), member(M,S), obligatoria(M).
%hacer3(M) :- setof(X,hacer(X),S), member(M,S).

%corteMasParejo(+L,-L1,-L2)
corteMasParejo(L,L1,L2) :- unCorte(L,L1,L2,D), not(hayCorteMejor(L,D)).

unCorte(L,L1,L2,D) :- append(L1,L2,L), sumlist(L1,S1), sumlist(L2,S2), D is abs(S1-S2).

hayCorteMejor(L,D) :- unCorte(L,_,_,D2), D2 < D.

esTriangulo(tri(A,B,C)) :- valido(A,B,C), valido(B,C,A), valido(C,A,B).

valido(A,B,C) :- A < B+C, A > abs(B-C).

%perimetro(?T,?P)
perimetro(tri(A,B,C),P) :- ground(tri(A,B,C)), esTriangulo(tri(A,B,C)), P is A+B+C.
perimetro(tri(A,B,C),P) :- not(ground(tri(A,B,C))), desde2(3,P), between(1,P,A), P2 is P-A, between(1,P2,B), C is P2-B, esTriangulo(tri(A,B,C)).

%triangulo(-T)
triangulo(T) :- perimetro(T,_).


longitud([],0).
longitud([_|XS],Rec) :- longitud(XS,M), Rec is M+1.

% nub(+L2,-L1) SIN REPETIDOS CONSECUTIVOS ES ESTO
nub([],[]).
nub([X],[X]).
nub([X,X|XS],[X|LS]):- nub([X|XS],[X|LS]).
nub([X,Y|XS], [X,Y|LS]) :- X \= Y, nub([Y|XS],[Y|LS]).    

partes([],[]).
partes([X|XS],[X|L]) :- partes(XS,L).
partes([_|XS],L) :- partes(XS,L).

prefijo(L,P) :- append(P,_,L).

insertar(X,L,LX) :- append(I,D,L),append(I,[X|D],LX).

permutacion([],[]).
permutacion([X|XS],P) :- permutacion(XS,L), insertar(X,L,P).

% Clase Pre-Parcial

sublistaMasLargaDePrimos(L,P) :- sublistaDePrimosDeLong(L,P,Long), not((sublistaDePrimosDeLong(L,_,Long2), Long2 > Long)).

sublistaDePrimosDeLong(L,P,Long) :- sublista(L,P), soloPrimos(P), length(P,Long).

sublista(_,[]).
sublista(L,S) :- append(P,_,L), append(_,S,P), S \= [].

soloPrimos(L) :- not((member(X,L), not(esPrimo(X)))).

% esPrimo(+P)
esPrimo(P) :- P \= 1, P2 is P-1, not((between(2,P2,D), mod(P,D) =:= 0)).


/*
Trabajaremos con arboles binarios, usando nil y bin(I, N, D) para
representarlos en Prolog. Definir el predicado listaDeArboles(-L)
que instancia en L todas las listas de arboles no vacios (que no sean
nil), con variables libres en sus nodos. Por ejemplo:

?- listaDeÁrboles(L).
L = [];														
L = [bin(nil,_,nil)]; ---> [1]
L = [bin(nil,_,nil), bin(nil,_,nil)]; ---> [1,1]
L = [bin(nil,_, bin(nil,_,nil))];  ---> [2]
L = [bin(bin(nil _,nil),_,nil)];   ---> [2]
L = [bin(nil,_,nil), bin(nil,_,nil), bin(nil,_,nil)]; --> [1,1,1]
---> [1,2]
---> [1,2]
---> [2,1]
---> [2,1]
---> [3]
*/

% listaDeArboles(-L)
listaDeArboles(L) :- desde(0,S), listaAcotadaDeArboles(S,L).

% listaAcotadaDeArbole(?L) Este si es reversible.
listaAcotadaDeArboles(0,[]).
% Na = # nodos del arbol
listaAcotadaDeArboles(S,[X|XS]) :- between(1,S,Na), arbolDeN(Na,X), S2 is S-Na, listaAcotadaDeArboles(S2,XS).

arbolDeN(0,nil).
arbolDeN(N,bin(I,_,D)) :- N > 0, N2 is N-1, paresQueSuman(N2,NI,ND), arbolDeN(NI,I), arbolDeN(ND,D).

paresQueSuman(S,X,Y) :- between(0,S,X), Y is S-X.

% listaDeArboles no es reversible en L por el desde. Si se le da una lista valida unificara con listaAcotadaDeArboles
% y dara true, pero si se piden mas soluciones con ; el desde va a seguir buscando soluciones y se cuelga. 
% Si se le da una lista no valida directamente se cuelga de entrada.

% Funciones para testear:

% tambArbol(+0,+Arbol) devuelve la cantidad de nodos (sin contar nil) que tiene el arbol
tamArbol(0,nil).
tamArbol(N,bin(I,_,D)) :- tamArbol(NI,I), tamArbol(ND,D), N is 1+NI+ND.

calcularTamanios(AS,TS) :- maplist(tamArbol,TS,AS).