import Test.HUnit

{-- Tipos --}

import Data.Either
import Data.List

data Dirección = Norte | Sur | Este | Oeste
  deriving (Eq, Show)

type Posición = (Float, Float)

data Personaje = Personaje Posición String  -- posición inicial, nombre
  | Mueve Personaje Dirección               -- personaje que se mueve, dirección en la que se mueve
  | Muere Personaje                         -- personaje que muere
  deriving (Eq, Show)

data Objeto = Objeto Posición String        -- posición inicial, nombre
  | Tomado Objeto Personaje                 -- objeto que es tomado, personaje que lo tomó
  | EsDestruido Objeto                      -- objeto que es destruido
  deriving (Eq, Show)

type Universo = [Either Personaje Objeto]


{-- Observadores y funciones básicas de los tipos --}

siguiente_posición :: Posición -> Dirección -> Posición
siguiente_posición p Norte = (fst p, snd p + 1)
siguiente_posición p Sur = (fst p, snd p - 1)
siguiente_posición p Este = (fst p + 1, snd p)
siguiente_posición p Oeste = (fst p - 1, snd p)

posición :: Either Personaje Objeto -> Posición
posición (Left p) = posición_personaje p
posición (Right o) = posición_objeto o

posición_objeto :: Objeto -> Posición
posición_objeto = foldObjeto const (const posición_personaje) id

nombre :: Either Personaje Objeto -> String
nombre (Left p) = nombre_personaje p
nombre (Right o) = nombre_objeto o

nombre_personaje :: Personaje -> String
nombre_personaje = foldPersonaje (const id) const id

está_vivo :: Personaje -> Bool
está_vivo = foldPersonaje (const (const True)) (const (const True)) (const False)

fue_destruido :: Objeto -> Bool
fue_destruido = foldObjeto (const (const False)) const (const True)

universo_con :: [Personaje] -> [Objeto] -> [Either Personaje Objeto]
universo_con ps os = map Left ps ++ map Right os

es_un_objeto :: Either Personaje Objeto -> Bool
es_un_objeto (Left p) = False
es_un_objeto (Right o) = True

es_un_personaje :: Either Personaje Objeto -> Bool
es_un_personaje (Left p) = True
es_un_personaje (Right o) = False

-- Asume que es un personaje
personaje_de :: Either Personaje Objeto -> Personaje
personaje_de (Left p) = p

-- Asume que es un objeto
objeto_de :: Either Personaje Objeto -> Objeto
objeto_de (Right o) = o

en_posesión_de :: String -> Objeto -> Bool
en_posesión_de nombre = foldObjeto (const (const False)) (\rec p -> nombre_personaje p == nombre) (const False)

objeto_libre :: Objeto -> Bool
objeto_libre = foldObjeto (const (const True)) (const (const False)) (const False)

norma2 :: (Float, Float) -> (Float, Float) -> Float
norma2 p1 p2 = sqrt ((fst p1 - fst p2) ^ 2 + (snd p1 - snd p2) ^ 2)

cantidad_de_objetos :: Universo -> Int
cantidad_de_objetos = length . objetos_en

cantidad_de_personajes :: Universo -> Int
cantidad_de_personajes = length . personajes_en

distancia :: (Either Personaje Objeto) -> (Either Personaje Objeto) -> Float
distancia e1 e2 = norma2 (posición e1) (posición e2)

objetos_libres_en :: Universo -> [Objeto]
objetos_libres_en u = filter objeto_libre (objetos_en u)

está_el_personaje :: String -> Universo -> Bool
está_el_personaje n = foldr (\x r -> es_un_personaje x && nombre x == n && (está_vivo $ personaje_de x) || r) False

está_el_objeto :: String -> Universo -> Bool
está_el_objeto n = foldr (\x r -> es_un_objeto x && nombre x == n && not (fue_destruido $ objeto_de x) || r) False

-- Asume que el personaje está
personaje_de_nombre :: String -> Universo -> Personaje
personaje_de_nombre n u = foldr1 (\x1 x2 -> if nombre_personaje x1 == n then x1 else x2) (personajes_en u)

-- Asume que el objeto está
objeto_de_nombre :: String -> Universo -> Objeto
objeto_de_nombre n u = foldr1 (\x1 x2 -> if nombre_objeto x1 == n then x1 else x2) (objetos_en u)

es_una_gema :: Objeto -> Bool
es_una_gema o = isPrefixOf "Gema de" (nombre_objeto o)

{-Ejercicio 1-}

--                personaje                    mueve                    muere
foldPersonaje :: (Posición -> String -> b) -> (b -> Dirección -> b) -> (b -> b) -> Personaje -> b
foldPersonaje f_ini _ _ (Personaje pos n) = f_ini pos n
foldPersonaje f_ini f_mov f_rip (Mueve p dir) = f_mov (foldPersonaje f_ini f_mov f_rip p) dir
foldPersonaje f_ini f_mov f_rip (Muere p) = f_rip (foldPersonaje f_ini f_mov f_rip p)

--             objeto                       tomado                   esDestruido
foldObjeto :: (Posición -> String -> b) -> (b -> Personaje -> b) -> (b -> b) -> Objeto -> b
foldObjeto f_ini _ _ (Objeto pos n) = f_ini pos n
foldObjeto f_ini f_toma f_des (Tomado o p) = f_toma (foldObjeto f_ini f_toma f_des o) p
foldObjeto f_ini f_toma f_des (EsDestruido o) = f_des (foldObjeto f_ini f_toma f_des o)

{-Ejercicio 2-}

posición_personaje :: Personaje -> Posición
posición_personaje = foldPersonaje const (\rec dir -> siguiente_posición rec dir) id

nombre_objeto :: Objeto -> String
nombre_objeto = foldObjeto (const id) const id -- const id siempre devuelve el segundo de sus dos operandos: const id posición nombre = id nombre = nombre

{-Ejercicio 3-}

objetos_en :: Universo -> [Objeto]
objetos_en u = map objeto_de (filter es_un_objeto u) -- equivalente a foldr (\x rec -> either id (\o -> x:rec) x) []

personajes_en :: Universo -> [Personaje]
personajes_en u = map personaje_de (filter es_un_personaje u) -- equivalente a foldr (\x rec -> either (\p -> x:rec) id []

{-Ejercicio 4-}

objetos_en_posesión_de :: String -> Universo -> [Objeto]
objetos_en_posesión_de n u = filter (en_posesión_de n) (objetos_en u)

{-Ejercicio 5-}

dist :: Objeto -> Personaje -> Float
dist o p = norma2 (posición_objeto o) (posición_personaje p)

-- Asumimos no solo que hay un al menos un objeto, si no que hay al menos un objeto libre en el universo.
-- Podemos usar foldr1 gracias a esta asumpción.
objeto_libre_mas_cercano :: Personaje -> Universo -> Objeto
objeto_libre_mas_cercano p u = foldr1 (\o rec -> if dist o p < dist rec p then o else rec) (objetos_libres_en u)

{-Ejercicio 6-}

-- No es necesario chequear está_el_personaje "Thanos" u (equivalente a elem "Thanos" (map nombre_personaje (personajes_en u))), 
-- ya que si Thanos no está en el universo objetos_en_posesión_de "Thanos" u devuelve lista vacía.
-- Asumimos que existe a lo sumo un único personaje en el universo llamado Thanos.
-- También asumimos que si un objeto es poseído por un personaje, entonces no puede haber sido previamente destruído.
-- Por último, asumimos que no pueden haber más de 6 gemas en el universo.
tiene_thanos_todas_las_gemas :: Universo -> Bool
tiene_thanos_todas_las_gemas u = length (filter es_una_gema (objetos_en_posesión_de "Thanos" u)) == 6 

{-Ejercicio 7-}

-- Obs.: está_el_personaje y está_el_objeto incluyen el chequeo de que los personajes estén vivos y los objetos estén no-destruídos, respectivamente
podemos_ganarle_a_thanos u = thanos_no_está || (thanos_no_ganó && (thor && stormbreaker || wanda && visión && visión_posee_gema_mente))
  where
    thanos_no_está = not (está_el_personaje "Thanos" u) -- asumimos que si Thanos no está, entonces ya le ganamos
    thanos_no_ganó = not (tiene_thanos_todas_las_gemas u)
    thor = está_el_personaje "Thor" u
    stormbreaker = está_el_objeto "StormBreaker" u
    wanda = está_el_personaje "Wanda" u
    visión = está_el_personaje "Visión" u
    visión_posee_gema_mente = está_el_objeto "Gema de la Mente" (universo_con [] (objetos_en_posesión_de "Visión" u))

{-Demostración ej. 3-}

{-

QVQ ∀ u :: Universo . ∀ o :: Objeto . elem o (objetos_en u) ⇒ elem (Right o) u

Llamamos P(u): "elem o (objetos_en u) ⇒ elem (Right o) u"

Primero nombramos a las ecuaciones conocidas para referenciarlas en la demostración:

.... elem :: Eq a => a -> t a -> Bool
{E0} elem e [] = False
{E1} elem e (x:xs) = e == x || elem e xs

.... objetos_en :: Universo -> [Objeto]
{OU} objetos_en u = map objeto_de (filter es_un_objeto u)

.... objeto_de :: Either Personaje Objeto -> Objeto
{OD} objeto_de (Right o) = o

.... map :: (a -> b) -> [a] -> [b]
{M0} map f [] = []
{M1} map f (x : xs) = (f x):(map f xs)

.... filter :: (a -> Bool) -> [a] -> [a]
{F0} filter p [] = []
{F1} filter p (x : xs) = if p x then x:(filter p xs) else filter p xs

..... es_un_objeto :: Either Personaje Objeto -> Bool
{EOL} es_un_objeto (Left p) = False
{EOR} es_un_objeto (Right o) = True

Vamos a probar la propiedad por inducción en la lista u.

- Caso base: 
    QVQ vale P([]): "elem o (objetos_en []) ⇒ elem (Right o) []"
    
    Partiendo desde el antecedente:
    = elem o (map objeto_de (filter es_un_objeto [])) {OU}
    = elem o (map objeto_de []) {F0}
    = elem o [] {M0}
    = False {E0}

    Partiendo desde el consecuente:
    = False {E0}

    Juntando las expresiones a las que se llegó a partir de antecedente y consecuente,
    QVQ vale: "False ⇒ False"
    Esto es verdadero por definición de (⇒).

- Caso inductivo:
    QVQ vale P(xs) ⇒ P(x:xs): "(elem o (objetos_en xs) ⇒ elem (Right o) xs) ⇒ (elem o (objetos_en x:xs) ⇒ elem (Right o) x:xs)"
    Por lo tanto, nuestra hipótesis inductiva es:
    {HI} elem o (objetos_en xs) ⇒ elem (Right o) xs
    Y nuestra tésis inductiva es:
    {TI} elem o (objetos_en x:xs) ⇒ elem (Right o) x:xs

    Partiendo desde el antecedente de {TI}:
    = elem o (map objeto_de (filter es_un_objeto x:xs)) {OU}
    = elem o (map objeto_de (if es_un_objeto x then x:(filter es_un_objeto xs) else filter es_un_objeto xs)) {F1}
    Resulta conveniente separar en casos, de acuerdo al valor de es_un_objeto x:

    - Caso A1. es_un_objeto x = True (por {EOR}, esto implica (Right x') == x = True (*)):
        = elem o (map objeto_de x:(filter es_un_objeto xs)) {es_un_objeto x = True (Caso A1.)}
        = elem o (objeto_de x):(map objeto_de (filter es_un_objeto xs)) {M1}
        = elem o (objeto_de x):(objetos_en xs) {OU}
        = elem o x':(objetos_en xs) {es_un_objeto x = True ⇒ objeto_de x == x' = True (el antecedente vale por Caso A1.)}
        = (o == x') || elem o (objetos_en xs) {E1}
        Nuevamente resulta conveniente separar en casos, esta vez de acuerdo al valor de (o == x'):
        
        - Caso A1.1. (o == x') = True:
            = True {definición de ||}

        - Caso A1.2. (o == x') = False:
            = elem o (objetos_en xs) {definición de ||}

    - Caso A2. es_un_objeto x = False:
        = elem o (map objeto_de (filter es_un_objeto xs)) {es_un_objeto x = False (Caso A2.)}
        = elem o (objetos_en xs) {OU}

    Partiendo desde el consecuente de {TI}:
    = ((Right o) == x) || elem (Right o) xs {E1}
    Separando en casos de acuerdo al valor de ((Right o) == x):

    - Caso C1. ((Right o) == x) = True:
        = True {definición de ||}

    - Caso C2. ((Right o) == x) = False:
        = elem (Right o) xs {definición de ||} 

    Juntando lo analizado partiendo desde el antecedente y el consecuente de {TI},
    necesitamos ver que sea verdadera toda combinación de casos no contradictoria:

        - Caso A1.1 && C1. es_un_objeto x = True && (o == x') = True && ((Right o) == x) = True:
            QVQ bajo este caso vale: "True ⇒ True"
            Esto es verdadero por definición de (⇒).

        - Caso A1.1 && C2. es_un_objeto x = True && (o == x') = True && ((Right o) == x) = False:
            Esta combinación de casos es contradictoria. Partiendo de (o == x') = True:
            = ((Right o) == (Right x')) = True {aplicar cualquier función mantiene la igualdad}
            = ((Right o) == x) = True {(Right x') == x}
            Esto es contradictorio con la condición ((Right o) == x) = False,
            proveniente del caso C2. Esta combinación de casos por lo tanto es imposible,
            y en consecuencia queda descartada.

        - Caso A1.2. && C1. es_un_objeto x = True && (o == x') = False && ((Right o) == x) = True:
            Esta combinación de casos es contradictoria.
            La justificación es idéntica a la dada para la combinación de casos A1.1 && C2.

        - Caso A1.2. && C2. es_un_objeto x = True && (o == x') = False && ((Right o) == x) = False:
            QVQ bajo este caso vale: "elem o (objetos_en xs) ⇒ elem (Right o) xs"
            Esta expresión es exactamente nuestra {HI}, verdadera por supuesto.

		- Caso A2. && C1. es_un_objeto x = False && ((Right o) == x) = True:
			Esta combinación de casos es contradictoria. Analizando es_un_objeto x = False:
			es_un_objeto x = False <=> x == (Left x'') = True {EOL (**)}
			Es decir, por {EOL} esta condición se cumple sii x'' es un personaje.
			Reemplazando x por (Left x'') en ((Right o) == x) = True se obtiene:
		    ((Right o) == (Left x'')) = True
			Esto es una contradicción, (Right o) == (Left x'') no puede ser verdadero,
			visto que o es un objeto y x'' un personaje.

		- Caso A2. && C2. es_un_objeto x = False && ((Right o) == x) = False:
			QVQ bajo este caso vale: "elem o (objetos_en xs) ⇒ elem (Right o) xs"
            Esta expresión es exactamente nuestra {HI}, verdadera por supuesto.

    Dado que la propiedad vale en todas las combinaciones de casos no contradictorias,
    vale en el caso inductivo en general. Como además se demostró que vale en el caso base,
    queda demostrado por inducción que vale ∀ u :: Universo . ∀ o :: Objeto,
    como se quería probar.

    (*)  Aclaración: x' :: Objeto es el resultado de objeto_de x cuando se sabe a priori que x' es un objeto
		 Por la tanto, en los casos donde se usa x' vale que (Right x') == x = True
         Lo llamamos así para no confundirlo con x :: Either Personaje Objeto
	
	(**) De la misma manera, x'' :: Personaje es el resultado de personaje_de x cuando se sabe a priori que x'' es un personaje
		 Por la tanto, en los casos donde se usa x'' vale que (Left x'') == x = True

-}

{-Tests-}

main :: IO Counts
main = do runTestTT allTests

allTests = test [
  "ejercicio1" ~: testsEj1,
  "ejercicio2" ~: testsEj2,
  "ejercicio3" ~: testsEj3,
  "ejercicio4" ~: testsEj4,
  "ejercicio5" ~: testsEj5,
  "ejercicio6" ~: testsEj6,
  "ejercicio7" ~: testsEj7]

testsEj1 = test [
  foldPersonaje (\pos nombre -> nombre) const id (Personaje (0,0) "Visión") -- Caso base
	~=? "Visión",

	foldPersonaje (\pos nombre -> 0) (\r d -> 2) (\r -> r+1) (Muere (Personaje (0,0) "Thor")) -- Caso recursivo 1, 0 + 1 = 1
	~=? 1,

	foldPersonaje (\_ _ -> 0) (\d _ -> d + 1) id (Mueve (Mueve (Mueve (Mueve (Personaje (1,3) "Wanda") Sur) Oeste) Norte) Este) -- Caso recursivo 2, 0 + 1 + 1 + 1 + 1 = 4
	~=? 4,
  
	foldObjeto (\pos nombre -> nombre ++ " en " ++ show pos) const id (Objeto (1, 2) "Escudo Capitan America") -- Caso base
	~?= "Escudo Capitan America en (1.0,2.0)",

	foldObjeto (\_ nombre -> nombre) (\rec p -> rec ++ " tomado por " ++ nombre_personaje p) id (Tomado (Objeto (1, 2) "Escudo Capitan America") (Personaje (1,2) "Thor")) -- Caso recursivo 1
	~?= "Escudo Capitan America tomado por Thor",

	foldObjeto (\pos nombre -> nombre ++ " en " ++ show pos) const (\rec -> "Objeto " ++ rec ++ " destruido") (EsDestruido (Objeto (1, 2) "Escudo Capitan America")) -- Caso recursivo 2
    ~?= "Objeto Escudo Capitan America en (1.0,2.0) destruido"]


testsEj2 = test [
	posición_personaje (Personaje (0,0) "Thor") -- Caso base
	~=? (0,0),

	posición_personaje (Mueve (Personaje (0,0) "Thor") Norte) -- Test de movimiento (Norte)
	~=? (0,1),

	posición_personaje (Mueve (Personaje (0,0) "Thor") Sur) -- Test de movimiento (Sur)
	~=? (0,-1),

	posición_personaje (Mueve (Personaje (0,0) "Thor") Este) -- Test de movimiento (Este)
	~=? (1,0),

	posición_personaje (Mueve (Personaje (0,0) "Thor") Oeste) -- Test de movimiento (Oeste)
	~=? (-1,0),

	posición_personaje (Mueve (Mueve (Mueve (Mueve (Mueve (Mueve (Mueve (Mueve (Personaje (0,0) "Thor") Oeste) Norte) Este) Sur) Este) Sur) Oeste) Norte) -- 8
	~=? (0,0),

	posición_personaje (Muere (Mueve (Personaje (0,0) "Thor") Norte)) -- Mueve y muere
	~=? (0,1),

	nombre_objeto (Objeto (1, 2) "Traje de Ironman") -- Caso base
	~=? "Traje de Ironman",

	nombre_objeto (Tomado (Objeto (1, 2) "Martillo de Thor") (Personaje (0,0) "Thor")) -- Caso recursivo 1
	~=? "Martillo de Thor",

	nombre_objeto (EsDestruido (Objeto (1, 2) "Traje de Spiderman")) -- Caso recursivo 2
	~=? "Traje de Spiderman"]
  

testsEj3 = test [
	objetos_en [] -- Universo vacío
	~=? [],

	personajes_en [] -- Universo vacío
	~=? [],

	objetos_en [Left (Personaje (5, 6) "Hulk"),
			    Left (Personaje (3, 6) "Batman")] -- Sólo personajes
	~=? [],

	personajes_en [Left (Personaje (5, 6) "Hulk"),
				   Left (Personaje (3, 6) "Batman")] -- Sólo personajes
	~=? [Personaje (5, 6) "Hulk",Personaje (3, 6) "Batman"],

	objetos_en [Right (Objeto (1, 2) "Gema del infinito"),
                Right (Objeto (12, 2) "Anillo")] -- Sólo objetos
	~=? [Objeto (1, 2) "Gema del infinito", Objeto (12, 2) "Anillo"],

	personajes_en [Right (Objeto (1, 2) "Gema del infinito"),
                   Right (Objeto (12, 2) "Anillo")] -- Sólo objetos
	~=? [],

	objetos_en [Left (Personaje (5, 6) "Hulk"), 
				Right (Objeto (1, 2) "Gema del infinito"), 
				Left (Personaje (3, 6) "Batman"), 
				Right (Objeto (12, 2) "Anillo")] -- Objetos y personajes mezclados
	~=? [Objeto (1, 2) "Gema del infinito", Objeto (12, 2) "Anillo"],

	personajes_en [Left (Personaje (5, 6) "Hulk"), 
                   Right (Objeto (1, 2) "Gema del infinito"), 
                   Left (Personaje (3, 6) "Batman"), 
                   Right (Objeto (12, 2) "Anillo")] -- Objetos y personajes mezclados
	~=? [Personaje (5, 6) "Hulk",Personaje (3, 6) "Batman"]]


testsEj4 = test [
	objetos_en_posesión_de "Thor" [Left (Personaje (0, 0) "Thor")] -- Universo sin objetos
	~=? [],

	objetos_en_posesión_de "Thor" [Left (Personaje (0, 0) "Thor"), 
                                   Right (Objeto (1, 2) "Espada"), 
								   Right (Tomado (Objeto (0, 0) "Martillo") (Personaje (0, 0) "Thor")),
								   Right (Tomado (Objeto (5, 6) "Escudo") (Personaje (3, 4) "Capitán América"))] -- Universo con objetos tomados por Thor    
	~=? [Tomado (Objeto (0, 0) "Martillo") (Personaje (0, 0) "Thor")],

	objetos_en_posesión_de "AcuaMan" [Left (Personaje (0,0) "AcuaMan"), 
                                      Right (Objeto (1, 2) "Espada"), 
									  Right (Tomado (Objeto (3, 4) "Martillo") (Personaje (1, 2) "Thor")),
									  Right (Tomado (Objeto (5, 6) "Escudo") (Personaje (3, 4) "Capitán América"))] -- Universo con objetos no tomados por AcuaMan 
	~=? [],

	objetos_en_posesión_de "Capitán América" [Left (Personaje (0,0) "Capitán América"), 
                                              Right (Objeto (1, 2) "Espada"), 
											  Right (Tomado (Objeto (0, 0) "Petróleo") (Personaje (0, 0) "Capitán América")),
											  Right (Tomado (Objeto (3, 4) "Martillo") (Personaje (1, 2) "Thor")),
											  Right (Tomado (Objeto (0, 0) "Escudo") (Personaje (0, 0) "Capitán América"))] -- Universo con múltiples objetos tomados por Capitán América
	~=? [Tomado (Objeto (0, 0) "Petróleo") (Personaje (0, 0) "Capitán América"), Tomado (Objeto (0, 0) "Escudo") (Personaje (0, 0) "Capitán América")]]


testsEj5 = test [
	objeto_libre_mas_cercano (Personaje (0,0) "Thor") [Left (Personaje (0,0) "Thor"), 
                                                       Right (Objeto (2,2) "Mjölnir")] -- Único objeto
	~=? (Objeto (2,2) "Mjölnir"),

	objeto_libre_mas_cercano (Personaje (0,0) "Thor") [Left (Personaje (0,0) "Thor"), 
                                                       Right (Objeto (1, 1) "Espada"), 
                                                       Right (Objeto (3, 3) "Escudo")] -- El objeto libre más cercano a Thor es la Espada
	~=? Objeto (1, 1) "Espada",

	objeto_libre_mas_cercano (Personaje (0,0) "Thor") [Left (Personaje (0,0) "Thor"),
                                                       Left (Personaje (1,1) "Wanda"),
                                                       Right (Tomado (Objeto (1, 1) "Espada") (Personaje (1,1) "Wanda")), 
                                                       Right (Objeto (3, 3) "Escudo"),
                                                       Right (Objeto (4, 4) "StormBreaker")] -- El objeto libre más cercano a Thor es el Escudo
	~=? Objeto (3, 3) "Escudo"]


testsEj6 = test [
	tiene_thanos_todas_las_gemas [Left (Personaje (0, 0) "Thor")] -- Thanos nisiquiera existe en este universo
	~=? False,

	tiene_thanos_todas_las_gemas [Left (Personaje (0, 0) "Thanos"), 
                              	  Right (Tomado (Objeto (0, 0) "Gema de la Mente") (Personaje (0,0) "Thanos")), 
                              	  Right (Tomado (Objeto (0, 0) "Gema del Alma") (Personaje (0,0) "Thanos")), 
                              	  Right (Tomado (Objeto (0, 0) "Gema del Espacio") (Personaje (0,0) "Thanos")), 
                              	  Right (Tomado (Objeto (0, 0) "Gema del Poder") (Personaje (0,0) "Thanos")), 
                              	  Right (Tomado (Objeto (0, 0) "Gema del Tiempo") (Personaje (0,0) "Thanos")), 
                              	  Right (Tomado (Objeto (0, 0) "Gema de la Juventud") (Personaje (0,0) "Thanos"))] -- Tiene todas las gemas
	~=? True,

	tiene_thanos_todas_las_gemas [Left (Personaje (0, 0) "Thanos"), 
                                  Right (Objeto (0, 0) "Gema de la Mente"),
                                  Right (Objeto (0, 0) "Gema del Espacio"), 
                                  Right (Objeto (0, 0) "Gema del Poder"),
                                  Right (Objeto (0, 0) "Gema del Tiempo"), 
                                  Right (Objeto (0, 0) "Gema de la Realidad")] -- Le falta una gema
	~?= False]


testsEj7 = test [
	podemos_ganarle_a_thanos [Left (Personaje (0, 0) "Thor")] -- Universo sin Thanos 
	~=? True,

    podemos_ganarle_a_thanos [Left (Personaje (0, 0) "Thanos")] -- Thanos no tiene las 6 gemas, pero no hay quien lo pare
	~?= False,

	podemos_ganarle_a_thanos [Left (Personaje (0, 0) "Thanos"), 
                              Left (Personaje (0, 0) "Thor"), 
                              Right (Objeto (0, 0) "StormBreaker")] -- Thanos no tiene las 6 gemas, y están Thor y StormBreaker
    ~?= True,

	podemos_ganarle_a_thanos [Left (Personaje (0, 0) "Thanos"), 
                              Right (Tomado (Objeto (0, 0) "Gema de la Mente") (Personaje (0,0) "Thanos")), 
                              Right (Tomado (Objeto (0, 0) "Gema del Alma") (Personaje (0,0) "Thanos")), 
                              Right (Tomado (Objeto (0, 0) "Gema del Espacio") (Personaje (0,0) "Thanos")), 
                              Right (Tomado (Objeto (0, 0) "Gema del Poder") (Personaje (0,0) "Thanos")), 
                              Right (Tomado (Objeto (0, 0) "Gema del Tiempo") (Personaje (0,0) "Thanos")), 
                              Right (Tomado (Objeto (0, 0) "Gema de la Juventud") (Personaje (0,0) "Thanos")),
                              Left (Personaje (0, 0) "Thor"), 
                              Right (Objeto (0, 0) "StormBreaker")] -- A pesar de la presencia de Thor y StormBreaker, Thanos ya tiene las 6 gemas
    ~?= False,

	podemos_ganarle_a_thanos [Left (Personaje (0, 0) "Thanos"),
                              Right (Tomado (Objeto (0, 0) "Gema de la Juventud") (Personaje (0,0) "Thanos")), 
                              Right (Tomado (Objeto (0, 0) "Gema del Alma") (Personaje (0,0) "Thanos")), 
                              Right (Tomado (Objeto (0, 0) "Gema del Espacio") (Personaje (0,0) "Thanos")), 
                              Right (Tomado (Objeto (0, 0) "Gema del Poder") (Personaje (0,0) "Thanos")), 
                              Right (Tomado (Objeto (0, 0) "Gema del Tiempo") (Personaje (0,0) "Thanos")), 
                           	  Left (Personaje (0, 0) "Wanda"), 
                           	  Left (Personaje (0, 0) "Visión"), 
                           	  Right (Tomado (Objeto (0, 0) "Gema de la Mente") (Personaje (0,0) "Visión"))] -- Thanos no llegó a las 6 gemas, Wanda y Visión viven, y Visión tiene la gema de la mente
	~?= True]
