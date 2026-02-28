% ----------------------     Guia de Ejercicios ----------------------------------

% ------ Ex 1 -------
padre(juan, carlos).
padre(juan, luis).
padre(carlos, daniel).
padre(carlos, diego).
padre(luis, pablo).
padre(luis, manuel).
padre(luis, ramiro).
abuelo(X,Y) :- padre(X,Z), padre(Z,Y).

% abuelo(X, manuel). -> juan

% definir hijo hermano y descendiente a partir de padre
hijo(X,Y) :- padre(Y,X).
hermano(X,Y) :- padre(Z,X), padre(Z,Y), X \= Y.
descendiente(X,Y) :- padre(Y,X); padre(Z,X), padre(Y,Z).

% todos los nietos de juan -> abuelo(juan,X).
% todos los hermanos de pablo -> hermano(pablo,X).
ancestro(X,X).
ancestro(X,Y) :- padre(X,Z), ancestro(Z,Y).

% ------ Ex 2 -------
%vecino(X, Y, [X|[Y|Ls]]).
%vecino(X, Y, [W|Ls]) :- vecino(X, Y, Ls).

% ------ Ex 3 -------
natural(cero).
natural(suc(X)) :- natural(X).

menorOIgual(X,X) :- natural(X).
menorOIgual(X, suc(Y)) :- menorOIgual(X, Y).

mayorOIgual(X,X) :- natural(X).
mayorOIgual(suc(X),Y) :- mayorOIgual(X,Y).

% ------ Ex 4 -------
/*
Definir el predicado juntar(?Lista1,?Lista2,?Lista3), que tiene éxito si Lista3 es la concatenación de
Lista1 y Lista2. Por ejemplo:
?- juntar([a,b,c], [d,e], [a,b,c,d,e]). → true.
?- juntar([a,b,c], [d,e], L). → L = [a,b,c,d,e].
?- juntar([a,b,c], L, [a,b,c,d,e]). → L = [d,e].
?- juntar(L, [d,e], [a,b,c,d,e]). → L = [a,b,c].
?- juntar(L1, L2, [1,2,3]). → L1 = [], L2 = [1, 2, 3]; L1 = [1], L2 = [2, 3];
L1 = [1,2], L2 = [3]; L1 = [1,2,3], L2 = [].
Al igual que la mayoría de los predicados, puede dar false después de agotar los resultados.
Nota: este predicado ya está definido en prolog con el nombre append.
*/
%juntar(L,[],L). No hace falta
juntar([],L,L).
juntar([X|L1],L2,[X|L3]) :- juntar(L1,L2,L3).

% ------ Ex 5 -------

% Definir los siguientes predicados sobre listas usando append:

% last(?L, ?U), donde U es el último elemento de la lista L.
ultimo([X],X).
ultimo([_|L],U) :- ultimo(L,U).

ultimo2(L,U) :- append(_, [U], L).

% reverse(+L, -L1), donde L1 contiene los mismos elementos que L, pero en orden inverso.
% Ejemplo: reverse([a,b,c], [c,b,a]).
% Mostrar el árbol de búsqueda para el ejemplo dado.

reverso([],[]).
reverso([X|L],U) :- reverso(L, L1), append(L1,[X],U).

% prefijo(?P, +L), donde P es prefijo de la lista L.
prefijo(X,L) :- append(X,_,L).

% sufijo(?S, +L), donde S es sufijo de la lista L.
sufijo(X,L) :- append(_,X,L).

% sublista(?S, +L), donde S es sublista de L.
sublista([],_).
sublista([S|SS],L) :- sufijo(X,L), prefijo([S|SS],X).

%  pertenece(?X, +L), que es verdadero sii el elemento X se encuentra en la lista L. (Este predicado ya viene definido en Prolog y se llama member).
pertenece(X,[X|_]).
pertenece(X,[_|LS]) :- pertenece(X,LS).

% ------ Ex 6 -------
/*
Definir el predicado aplanar(+Xs, -Ys), que es verdadero sii Ys contiene los elementos de todos los niveles de
Xs, en el mismo orden de aparición. Los elementos de Xs son enteros, átomos o nuevamente listas, de modo que
Xs puede tener una profundidad arbitraria. Por el contrario, Ys es una lista de un solo nivel de profundidad.
Ejemplos:
?- aplanar([a, [3, b, []], [2]], L).→ L=[a, 3, b, 2]
?- aplanar([[1, [2, 3], [a]], [[[]]]], L).→ L=[1, 2, 3, a]
Nota: este predicado ya está definido en prolog con el nombre flatten.
*/
% aplanar(+Xs, -Ys)
aplanar([],[]).
aplanar([[]|T], Res) :- aplanar(T, Res).
aplanar([[X|T1]|T], Res) :- aplanar([X|T1],Y), aplanar(T,RecT), append(Y,RecT,Res).
aplanar([X|T], [X|Res]) :- not(is_list(X)), aplanar(T,Res).

% ------ Ex 7 -------
% Definir los siguientes predicados, usando append:

% palindromo([a,b,c], [a,b,c,c,b,a]) --> true
% L1 es un palindoromo cuya primera mitad es L.

% palindromo(+L,?L1)
palindromo(L,L1) :- reverse(L,L2), append(L,L2,L1).

% iesimo(?I,+L,-X), donde X es el I-esimo elemento de L
iesimo(0,[X|_],X).
iesimo(I,[_|XS], Y) :- I \= 0, I2 is I-1, iesimo(I2,XS,Y).

% Usando append:
iesimo2(I,L,X) :- append(L1,[X|_],L), length(L1,I).


% ------ Ex 8 -------
% Definir los siguientes predicados usando member y/o append.

% interseccion(+L1,+L2,-L3)
interseccion(L1, L2, L3) :- interseccionAux(L1, L2, [], L3).

%interseccionAux(+L1, +L2, +L3, -L4)
interseccionAux([], _, _, []).
interseccionAux([ X | T ], L2, Usados, Resultado) :- not(member(X, L2)), interseccionAux(T, L2, Usados, Resultado).
interseccionAux([ X | T ], L2, Usados, [ X | L4 ]) :- member(X, L2), not(member(X, Usados)), interseccionAux(T, L2, [ X | Usados], L4).
interseccionAux([ X | T ], L2, Usados, L4 ) :- member(X, Usados), interseccionAux(T, L2, Usados, L4).


% borrar(+ListaOriginal,+X,-ListaSinXs)
borrar([],_,[]).
borrar([X|T],X,Res) :- borrar(T,X,Res).
borrar([Y|T],X,[Y|Res]) :- X \= Y, borrar(T,X,Res).

% sacarDuplicados(+L1, -L2), que saca todos los elementos duplicados de la lista L1.
sacarDuplicados([], []).
sacarDuplicados([X|T], [X|Res]) :-  borrar(T, X, NuevaT),sacarDuplicados(NuevaT, Res).

% interseccion(+L1,+L2,-L3)
interseccion2(L1,L2,L3) :- append(L1,L2,L2), sacarDuplicados(L2,L3).

% partir(N, L, L1, L2), donde L1 tiene los N primeros elementos de L, y L2 el resto. Si L tiene menos de N
% elementos el predicado debe fallar. ¿Cuán reversible es este predicado? Es decir, ¿qué parámetros pueden
% estar indefinidos al momento de la invocación?

% partir(+N, +L, -L1, -L2)
partir(N, L, L1, L2) :- length(L,X), N =< X, append(L1,L2,L), length(L1,Y), length(L2,Z), Y =:= N, Z =:= X-N.

% insertar(+X,+L,-LX)
insertar(X,L,LX) :- append(I,D,L), append(I,[X|D],LX).

% permutación(+L1, ?L2), que tiene éxito cuando L2 es permutación de L1. ¿Hay una manera más eficiente
% de definir este predicado para cuando L2 está instanciada?
permutacion([],[]).
permutacion([X|XS], P) :- permutacion(XS,L), insertar(X,L,P).

% reparto(+L, +N, -LListas) que tenga éxito si LListas es una lista de N listas (N ≥ 1) de cualquier
% longitud - incluso vacías - tales que al concatenarlas se obtiene la lista L.

reparto(L, N, LListas) :- length(LListas,N), todosSusMiembrosSonSublista(LListas,L), append(LListas,L).

%todosSusMiembrosSonSublitas(+LListas, +L)
todosSusMiembrosSonSublista([], _).
todosSusMiembrosSonSublista([X|XS], L) :-sublista(X, L),todosSusMiembrosSonSublista(XS, L).

% repartoSinVacías(+L, -LListas)
repartoSinVacias(L, LListas) :-length(L, N), between(1, N, X), reparto(L, X, LListas), not(member([], LListas)).

% ------ Ex 9 -------
% elementosTomadosEnOrden(+L,+N,-Elementos), N >= 0
% Ej elementosTomadosEnOrden([1,4,0,2,5],3,X). --> X = [1,4,5], X = [0,2,5]
elementosTomadosEnOrden(L,N,Elementos) :- length(Elementos,N), tomadosEnOrden(L,Elementos).

% tomadosEnOrden(+L1,-L2)
tomadosEnOrden([],[]).
tomadosEnOrden([X|XS], [X|YS]) :- tomadosEnOrden(XS, YS).
tomadosEnOrden([_|XS], YS) :- tomadosEnOrden(XS, YS).

% ------ Ex 10 -------
%desde(+X, -Y)
desde(X, X).
desde(X, Y) :- desde(X, Z), Y is Z + 1.

/*
Si X no está instanciada, desde(X,Y) va a arrojar el resultado Y = X, y luego al entrar en la segunda 
cláusula va a arrojar un error al intentar realizar una operación aritmética sobre Z sin instanciar.
Si Y está instanciada, va a tener éxito si Y >= X, pero luego (o siempre, si Y < X) se va a colgar porque 
va a seguir generando infinitos valores para Z y comparando sus sucesores con Y, lo cual nunca va a tener éxito.
*/

%desde2(+X,?Y)
desde2(X,X).
desde2(X,Y) :- nonvar(Y), X < Y.
desde2(X,Y) :- var(Y), desde2(X,Z), Y is Z + 1.
/*
X debe estar instanciada por el mismo motivo que en desde/2.
Si Y no está instanciada, instancia Y en X para el primer resultado, y luego entra por la tercera cláusula 
y va generando infinitos valores para Y.
Si Y está instanciada, entra por la primera cláusula si es igual a X, y por la segunda en caso contrario, 
haciendo una comparación entre dos variables ya instanciadas, lo cual funciona correctamente.
*/

% ------ Ex 11 -------

% intercalar (+L1,+L2,?L3).
intercalar(L,[],L).
intercalar([],L,L).
intercalar([X],[Y],[X,Y]).
intercalar([X|XS],[Y|YS],[X,Y|Rec]) :- intercalar(XS,YS,Rec). 

% ------ Ex 12 -------
% REPRESENTACION DE ARBOL BINARIO: 
arbol(nil).
arbol(bin(I,_,D)) :- arbol(I), arbol(D).

% Ejemplo : Arbol ---> bin(bin(bin(nil,4,nil),2,bin(nil,5,bin(nil,6,nil))), 1, bin(bin(nil,7,nil),3,nil))

% vacio(?A)
vacio(nil).

% raiz(?A,?R)
raiz(bin(_,X,_),X).

%altura(?A,-H)
altura(nil,0).
altura(bin(I,_,D),H) :- altura(I,H2), altura(D,H3), H is max(H2,H3)+ 1.

cantidadDeNodos(nil,0).
cantidadDeNodos(bin(I,_,D),H) :- cantidadDeNodos(I,H2), cantidadDeNodos(D,H3), H is H2 + H3 + 1.


% ------ Ex 13 -------
% inorder(+AB,-Lista), que tenga éxito si AB es un árbol binario y Lista la lista de sus nodos según el
% recorrido inorder.
% Ej inorder(bin(bin(bin(nil,4,nil),2,bin(nil,5,bin(nil,6,nil))), 1, bin(bin(nil,7,nil),3,nil)),X).
% X = [4, 2, 5, 6, 1, 7, 3].

% inorder(+AB,-Lista)
inorder(nil,[]).
inorder(bin(I,R,D),Rec) :-  inorder(I,L1), inorder(D,L2), append(L1,[R|L2],Rec).

% arbolConInorder(+Lista,-AB), versión inversa del predicado anterior.
arbolConInorder([],nil).
arbolConInorder(XS,bin(I,X,D)) :- reparto(XS,2,[LI,[X|LD]]), arbolConInorder(LI,I), arbolConInorder(LD,D).

% aBB(+T) será verdadero si T es un árbol binario de búsqueda.
abb(nil).
abb(bin(nil,_,nil)).
abb(bin(I,R,nil)) :- not(vacio(I)), raiz(I,R1), abb(I), R>R1.
abb(bin(nil,R,D)) :- not(vacio(D)), raiz(D,R1), abb(D), R<R1.
abb(bin(I,R,D)) :- not(vacio(I)),not(vacio(D)),abb(I), abb(D), raiz(I,R1), raiz(D,R2), R > R1,R < R2.

% aBBInsertar(+X, +T1, -T2), donde T2 resulta de insertar X en orden en el árbol T1. Este predicado ¿es
% reversible en alguno de sus parámetros? Justificar.

abbInsertar(X,nil,bin(nil,X,nil)).
abbInsertar(X,bin(AI,Y,AD),bin(_,Y,AD)) :- X =< Y, abbInsertar(X,AI,_).
abbInsertar(X,bin(AI,Y,AD),bin(AI,Y,ADM)) :- X >= Y, abbInsertar(X,AD,ADM).

% ------ Ex 14 -------

% coprimos(-X,-Y), que genera uno a uno TODOS LOS PARES de numeros naturales coprimos
% es decir que el mcd o gcd es 1, sin repetir resultados.

%coprimos(-X,-Y)
coprimos(X,Y) :- armarPares(X,Y), gcd(X,Y) =:= 1.
%armarPares(-X,-Y)
armarPares(X,Y) :- desde(1,S), between(0,S,X), Y is S-X.

% ------ Ex 15 -------

% cuadradoSemiLatino(+N,-XS) = genera todas las matrices M de N*N donde todas sus filas suman lo mismo de forma ordenada
cuadradoSemiLatino(N,XS):- length(XS,N), desde(0,S), cuadradoSemiLatinoAux(N,N,XS,S).

% cuadradoSemiLatinoAux(+Filas,+Columnas,-XS,+Suma)
cuadradoSemiLatinoAux(_,0,[],_).
cuadradoSemiLatinoAux(M,N,[X|XS],S):- N2 is N-1, listasQueSuman(X,S,M), cuadradoSemiLatinoAux(M,N2,XS,S).

% Instancia una lista XS con elementos que sumen S de longitud M
% +S = suma; M = longitud(-XS)
% listasQueSuman (-XS,+S,+M)
listasQueSuman([],0,0).
listasQueSuman([X|XS],S,Long):- between(0,S,X), Long2 is Long - 1, length(XS,Long2), S2 is S-X, listasQueSuman(XS,S2,Long2).


%ceros(0,[]).
%ceros(N,[X|XS]) :- X = 0, N3 is N-1,length(XS,N3),N2 is N-1, ceros(N2,XS).


% ------ Ex 16 -------

% esTriángulo(+T)
esTriangulo(tri(A,B,C)) :- valido(A,B,C), valido(B,C,A), valido(C,A,B).

valido(A,B,C) :- A < B+C, A > abs(B-C).

%perimetro(?T,?P)
perimetro(tri(A,B,C),P) :- ground(tri(A,B,C)), esTriangulo(tri(A,B,C)), P is A+B+C.
perimetro(tri(A,B,C),P) :- not(ground(tri(A,B,C))), desde2(3,P), between(1,P,A), P2 is P-A, between(1,P2,B), C is P2-B, esTriangulo(tri(A,B,C)).

%triangulo(-T)
triangulo(T) :- perimetro(T,_).

% ------ Ex 17 -------

% ------ Ex 18 -------

% ------ Ex 19 -------

% Definir el predicado corteMásParejo(+L,-L1,-L2) que, dada una lista de números, realiza el corte más parejo
% posible con respecto a la suma de sus elementos (puede haber más de un resultado). Por ejemplo:
% ?- corteMásParejo([1,2,3,4,2],L1,L2). → L1 = [1, 2, 3], L2 = [4, 2] ; false.
% ?- corteMásParejo([1,2,1],L1,L2). → L1 = [1], L2 = [2, 1] ; L1 = [1, 2], L2 = [1] ; false.

corteMasParejo(L,L1,L2) :- append(L1,L2,L), sumlist(L1,X), sumlist(L2,Y), D is abs(X-Y), not(hayMejorCorte(L,D)).

% hayMejorCorte(+L,+D)
hayMejorCorte(L,D) :- append(L1,L2,L), sumlist(L1,X), sumlist(L2,Y), D2 is abs(X-Y), D2<D.

% ------ Ex 20 -------
% ------ Ex 21 -------
% ------ Ex 22 -------
% ------ Ex 23 -------
% ------ Ex 24 -------

% I) ya definido en ex 12

% II) nodosEn(?A, +L)
nodosEn(nil,_).
nodosEn(bin(Left, Node, Right), L) :- member(Node, L), nodosEn(Left, L),nodosEn(Right, L). 

% III) sinRepEn(-A, +L)
/*

% Caso base: el árbol vacío siempre es una solución.
sinRepEn(nil, _).

% Caso recursivo: elegir un nodo de la lista y dividir la lista en las partes izquierda y derecha,
% luego generar subárboles izquierdo y derecho con las partes correspondientes de la lista.
sinRepEn(bin(Left, Node, Right), L) :-
    select(Node, L, Rest),
    length(Rest, N),
    between(0, N, K),
    length(LLeft, K),
    length(LRight, M),
    M is N - K,
    append(LLeft, LRight, Rest),
    sinRepEn(Left, LLeft),
    sinRepEn(Right, LRight).
*/



% -------------------  EJERCICIOS DE PARCIALES ---------------------------------
% Ejercicio Parcial
/*
Definir el predicado matrices(+LS,-L) que es verdadero cuando L
es una matriz cuadrada, formada por listas de LS (en cualquier
orden). Por ejemplo:
?- matrices([[1,1],[1,1,1],[2,2,2],[2,2],[3,3],[3,3,3]],L).
L = [[1,1],[2,2]];
L = [[2,2],[1,1]];
L = [[1,1,1],[2,2,2],[3,3,3]];
...

*/

%matrices(LS,L) :-  length(X,N), append(L1,L2,), esCuadrada(L,N).

% maxLong(+L,+MaxActual,-L2)
% Predicado auxiliar que compara la longitud de dos listas
longer_list(L1, L2) :-
    length(L1, Len1),
    length(L2, Len2),
    Len1 >= Len2.

% Predicado principal que encuentra la lista con la mayor longitud
maxLong([L], L). % Caso base: una sola lista, es la más larga
maxLong([L1, L2 | Rest], Max) :- ( longer_list(L1, L2)->  maxLong([L1 | Rest], Max);   maxLong([L2 | Rest], Max) ).

% Predicado que llama a maxLong con una lista de listas y devuelve la lista con mayor longitud
maxLong(Lists, Max) :-
    maxLong(Lists, Max).

esCuadrada([],_).
esCuadrada([X|XS],N) :- length(X,N), esCuadrada(XS,N).

% partes(+Lista,-Parte);
partes([],[]).
partes([X|XS],[X|L]) :- partes(XS,L).
partes([_|XS],L) :- partes(XS,L).

%incluido(L,L2) :- append(L,X,L2) ; append(X,L,L2).

longColumnas(C,Lista) :- length(Lista,C).

% Verifica si la lista L está contenida en la lista LL
% sublista2(+L,+LL)
sublista2([], _).
sublista2([L|Ls], LL) :-member(L, LL),sublista2(Ls, LL).
sublista2([L|Ls], LL) :-not(member(L, LL)),sublista2(Ls, LL).

% Verifica si la lista de listas LL1 está contenida en la lista de listas LL2
sublistas([], _).
sublistas([L|Ls], LL) :- sublista2(L, LL), sublistas(Ls, LL).

/*
Sea un alfabeto un conjunto de atomos cualesquiera, y sea una palabra en cierto alfabeto A una lista
finita de atomosque pertenecen a A. Implementar el predicado palabra(+A,+N,-P), que genera las
palabras en A cuya longitud es de exactamente N.
94 ?- palabra([a,b,c],3,P).
P = [a, a, a] ;
P = [a, a, b] ;
    ...
P = [c, c, b] ;
P = [c, c, c] ;
false.

*/
% palabra(+A,+N,-P)
palabra(_,0,[]).
palabra(A,N,[X|XS]) :- N>0, member(X,A), N2 is N-1, palabra(A,N2,XS).

% P es reversible. Si N es 0 y P [] va a unificar con la primer clausula.
% Si N>0, y P no es vacia va a entrar en la segunda clausula, member admite parametros instanciados
% y no tiene problema, eventualmente unificara con la primera clausula y terminara dando true
% si P es una palabra del alfabeto A.

/*
Sea una frase en cierto alfabeto A una lista finita de palabras no vacias en A. Implementar el predicado
frase(+A,-F), que genera todas las posibles frases de A
*/

% frase(+A, -F)
frase(A, F) :- desde(1, N), fraseDeLargoN(A, N, F).

% frase_de_longitud(+A, +N, -F)
fraseDeLargoN(_, 0, []).
fraseDeLargoN(A, N, [P|PS]) :- N > 0,between(1, N, L), palabra(A, L, P), N2 is N - L, fraseDeLargoN(A, N2, PS).

/*
 F no es reversible, el between se cuelga, generando infinitos valores de L.
*/



% // PARCIAL RAFA ROMANI \\

% caminoMasLargo(+A,-C)
camino(bin(nil,R,nil),[R]).
camino(bin(I,R,_),[R|LS]):-  camino(I,LS).
camino(bin(_,R,D),[R|LS]):- camino(D,LS).

% caminoMasLargo(+A,-C)
caminoMasLargo(nil,[]).
caminoMasLargo(A,C) :- camino(A,C), length(C,D1), not(hayMasLargo(A,D1)).

% caminoMasLargo(+A,-D1)
hayMasLargo(A,D1) :- camino(A,C), length(C,D2), D2>D1.

% Ex Parcial ---

% I)
sublistaMasLargaDePrimos(L,P) :- sublista(P,L), todosPrimos(P), length(P,Long), not(hayMasLarga(L,Long)).

hayMasLarga(L,Long) :- sublista(P,L), todosPrimos(P), length(P,Long2), Long2>Long.   

todosPrimos([]).
todosPrimos([X|L2]) :- esPrimo(X), todosPrimos(L2).

esPrimo(2).
esPrimo(X) :- X > 2, Z is X-1, not((between(2, Z, N), X mod N =:= 0)).
/*
 Dado el predicado simbolo(?S) que instancia en S ciertos elementos de un alfabeto, se pide definir el
 predicado clausura(-L) que es verdadero cuando L es la lista que representa la clausura de Kleene del
 lenguaje conformado por los simbolos S. 
 Ej Si a y b son los unicos simbolos que hacen verdadero a simbolo, entonces:
    46 ?- clausura(L).
    L = [] ;
    L = [a] ;
    L = [b] ;
    L = [a, a] ;
    L = [a, b] ;
    L = [b, a] ;
    L = [b, b] ;
    ...
 */
% simbolo(?S).
simbolo(a).
simbolo(b).

% clausura(-L)
clausura(L) :- desde(0,X), palabra2(X,L).

palabra2(0,[]).
palabra2(N,[X|XS]) :- N>0, simbolo(X), Z is N-1, palabra2(Z,XS).
% NO es reversible en L, se cuelga por el desde. Misma justificacion de exs de este estilo.


% Ex parcial ---

% ochoReinas(?XS)
ochoReinas(XS) :-  length(XS,8), length(L,8), todosDel1al8(L), sinRepetidos(L,XS), sinAmenazasDiagonales(XS).

% todosDel1Al8(?XS)
todosDel1al8([]).
todosDel1al8([X|XS]) :- between(1,8,X), todosDel1al8(XS).

% Predicado principal que elimina duplicados de una lista
sinRepetidos(L, R) :- sinRepetidosAux(L, [], R).

sinRepetidosAux([], _, []).
sinRepetidosAux([X|XS], Visitados, R) :- member(X, Visitados), sinRepetidosAux(XS, Visitados, R).
sinRepetidosAux([X|XS], Visitados, [X|R]) :- not(member(X, Visitados)), sinRepetidosAux(XS, [X|Visitados], R).

sinAmenazasDiagonales([]).
sinAmenazasDiagonales([Q|R]) :- sinAmenazas(Q, R, 1), sinAmenazasDiagonales(R).

% Verifica que una reina no amenace a ninguna de las restantes en la lista
sinAmenazas(_, [], _).
sinAmenazas(Q, [Q1|R], Distancia) :- Q =\= (Q1 + Distancia), Q =\= (Q1 - Distancia), NuevaDistancia is Distancia + 1, sinAmenazas(Q, R, NuevaDistancia).

/*
Dos reinas están en la misma diagonal ascendente si |fila1 - fila2| = |columna1 - columna2|.
Dos reinas están en la misma diagonal descendente si |fila1 - fila2| = |columna1 - columna2|.
*/

% Ex parcial ---

montania(L,L1,C,L2) :- append(L1,[C|L2],L),
                       not(listaVacia(L1)), 
                       not(listaVacia(L2)), 
                       creciente(L1),
                       decreciente(L2).

listaVacia([]).

creciente([]).
creciente([_]).
creciente([X,Y|XS]) :- X < Y, creciente([Y|XS]).

decreciente([]).
decreciente([_]).
decreciente([X,Y|XS]) :- X > Y, decreciente([Y|XS]).

% Ex Pacial

% I)

% masRepetido(+L,-X)
masRepetido(L,X) :- sinRepetidos(L,L2),member(X,L2), apariciones(X,L,C), not(mayorApariciones(L,C)).
 
% apariciones(+X, +L, -C)
apariciones(_, [], 0).
apariciones(X, [X|LS], C) :- apariciones(X, LS, C2), C is C2 + 1.
apariciones(X, [Y|LS], C) :- X \= Y, apariciones(X, LS, C).

mayorApariciones(L,C) :- member(X,L), apariciones(X,L,C2), C2>C.

% II)

% El predicado es verdadero cuando P es una lista con elementos de L que suman S
% partesQueSuman(+L,+S,-P).
partesQueSuman(L,S,P) :- estaEn(P,L), sumlist(P,S).

% MUY UTIL Y PODEROSO PREDICADO:
% estaEn(?L1,+L2) True cuando L1 esta en L2
estaEn([],_).                        % select definido en preludio
estaEn([X|L1],L2) :- member(X,L2), select(X,L2,ListaSinX), estaEn(L1,ListaSinX).


% Ex parcial

% I)

% Dada una Lista heterogenea que puede contener numeros enteros o listas con almenos un elemento
% debe ser verdadero cuando Peso sea el elemento mas pesado 
% Pesado: 
% en los nuemeros por su valor absoluto
% en listas por la suma suma de los pesos de sus elementos.

% pesoMaximo(+L,-P).
pesoMaximo([],0).
pesoMaximo([X|XS],P) :- peso(X,P1), pesoMaximo(XS,P2), P is max(P1,P2).

% peso(+L,-P)
peso([],0).
peso([X|XS],P) :- peso(X,P1), peso(XS,P2), P is P1+P2.
peso(X,P) :- number(X),P is abs(X).

% II)
% Definir elementoMasPesado(+Lista,-Elemento), que te de el elemento mas pesado.

elementoMasPesado(L,E) :- pesoMaximo(L,P), member(E,L), peso(E,P).

% Justificaciones de patrones de instanciacion y reversibilidad

% prefijoHasta(?X,+L,?Prefijo)
/*
2 ?- prefijoHasta(3,[1,2,3,4,5,6],X).
X = [1, 2] ;
false.

3 ?- prefijoHasta(X,[1,2,3,4,5,6],[1,2,3]). 
X = 4.

4 ?- prefijoHasta(X,[1,2,3,4,5,6],[10,11]). 
false.
*/
prefijoHasta(X,L,Prefijo) :- append(Prefijo,[X|_],L).

participantes([1,2,3,4]).


 
% MI PARCIAL 2024   

notas([(juan,plp,3),(juan,plp,9),(maria,tlen,2)]).

nota((_,_,X),X).
estudiante((E,_,_),E).
materia((_,M,_),M).

% tieneMateriaAprobada(+E,+M)
tieneMateriaAprobada(E,M) :- notas(XS), member(X,XS), materia(X,M), estudiante(X,E), nota(X,N), N >= 4.

% eliminarAplazos(+NS,-L)
eliminarAplazos([],[]). 
eliminarAplazos([(E,M,N)|XS],[(E,M,N)|L]) :- N >= 4, eliminarAplazos(XS,L).
eliminarAplazos([(E,M,N)|XS],[(E,M,N)|L]) :- N < 4, not(tieneMateriaAprobada(E,M)), eliminarAplazos(XS,L).
eliminarAplazos([(E,M,N)|XS],L) :- N < 4, tieneMateriaAprobada(E,M), eliminarAplazos(XS,L).

% notasA(-L)
% promedio(+A,-P) FUNCIONA CON -A
promedio(A,P) :- notas(XS), eliminarAplazos(XS,L), notasA(A,L,L2), sumlist(L2,S), length(L2,Long), P is S/Long.

% notasA(+A,+L,-L2)
notasA(_,[],[]).
notasA(A,[(A,_,N)|XS],[N|L]) :-  notasA(A,XS,L).
notasA(A,[(E,_,_)|XS],L) :-  A \= E, notasA(A,XS,L).

% mejorEstudiante(-A)
mejorEstudiante(A) :- promedio(A,Promedio), not(promedioMasAlto(A,Promedio)).

% promedioMasAlto (+A,+Promedio)
promedioMasAlto(A,P) :- promedio(E,Promedio2), E \= A, Promedio2 > P.

% -------------------  EJERCICIOS DE FINALES ---------------------------------

% Prolog: generarme las rotaciones de una lista. Sea L=[1, 2,3] => [[1,2,3],[2,3,1],[3,1,2]]

% rotaciones(+L, -R)
rotaciones(L, Rotaciones) :- rotaciones2(L, L, Rotaciones).

% rotaciones(+Original, +L, -Rotaciones)
rotaciones2(Original, L, [L|Rotaciones]) :-
    rotar(L, Rot),
    Rot \= Original,  
    rotaciones2(Original, Rot, Rotaciones).
rotaciones2(Original, L, [L]) :- rotar(L, Original).

% rotar(+L, -L)
rotar([H|T], Rot) :- append(T, [H], Rot).
% -----------------------------------
%  menorDifConsecutiva [4] --> Nothing
%  menorDifConsecutiva [8,3,2] --> Just(3,2)
%  menorDifConsecutiva [10,9,8] --> Just(10,9)  o  Just(9,8)

%menorDifConsecutiva(+L,-(a,b))
menorDifConsecutiva([], _) :- fail. % Una lista vacía no tiene pares consecutivos.
menorDifConsecutiva([_], _) :- fail. % Una lista con un solo elemento tampoco tiene pares consecutivos.
menorDifConsecutiva([X,Y],(X,Y)).
menorDifConsecutiva([X,Y|XS],(X,Y)) :- A is X-Y, menorDifConsecutiva([Y|XS], B), diff(B,C), A<C.
menorDifConsecutiva([X,Y|XS],B) :- menorDifConsecutiva([Y|XS], B).

diff((A,B), Diff) :- Diff is A-B.


% -------------------
a(1,2):- !.
a(1,3).
b(3).
p(X,Y) :- a(X,Y), b(Y).















