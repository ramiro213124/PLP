import Data.List
import Data.Foldable (Foldable(fold))
max2 :: (Float, Float) -> Float
max2 (x, y) | x >= y = x
            | otherwise = y


normaVectorial :: (Float, Float) -> Float
normaVectorial (x, y) = sqrt (x^2 + y^2)


--subtract :: Float -> Float -> Float
--subtract = flip (-)

predecesor :: Float -> Float
predecesor = subtract 1


evaluarEnCero :: (Float-> Float) -> Float
evaluarEnCero = \f -> f 0

dosVeces :: (Float -> Float) -> Float -> Float
dosVeces = \f -> f . f

flipAll :: [a -> b -> c] -> [b->a->c]
flipAll = map flip

-- flipRaro :: (a -> b -> c) -> b -> a -> c
--flipRaro = flip flip


-- Ex 2 ********************************************************************************************************************************
-- Definir la función curry, que dada una función de dos argumentos, devuelve su equivalente currificada
curry2 :: ((a,b) -> c) -> a -> b -> c
curry2 f a b = f (a,b)

-- Definir la función uncurry, que dada una función currificada de dos argumentos, devuelve su versión no
-- currificada equivalente. Es la inversa de la anterior.

uncurry2 :: (a->b->c) -> (a,b) -> c
uncurry2 f (a,b) = f a b

-- Repaso (diapos animadas)
todosPares :: [Int] -> Bool
todosPares = all even

concatenate :: [[a]] -> [a]
concatenate = foldr1 (++)

-- Exs clase 1 ********************************************************************************************************************************
{-
Dada una lista de strings, devuelve una lista con cada string dado vuelta y la lista completa dada vuelta. Por ejemplo:
reverseAnidado ["quedate", "en", "casa"] devuelve ["asac", "ne", "etadeuq"].
Ayuda: ya existe la funci´on reverse que invierte una lista.
-}
reverseAnidado :: [String] -> [String]
reverseAnidado = reverse . map reverse

{-
Dada una lista de enteros, devuelve una lista con los cuadrados de los numeros
pares, y los impares sin modificar
-}
paresCuadrados :: [Int] -> [Int]
paresCuadrados = map (\x -> if even x then x*x else x)

-- Definir una expresion equivalente a las siguiente utilizando map y filter:

listaComp :: (t -> a) -> [t] -> (t -> Bool) -> [a]
listaComp f xs p = [f x | x <- xs, p x]
-- Nota: concatMap = concat . map
listaComp' :: (a->b) -> [a] -> (a->Bool) -> [b]
listaComp' f xs p = map f  (filter p xs)

-- FALTA EXS DE AEB, OTRA ESTRUCTURA Y ROSETREE


-- Ex 3 ********************************************************************************************************************************

sum' :: Num a => [a] -> a
sum' = foldr (+) 0

elem' :: Int -> [Int] -> Bool
elem' a = foldr ((||) . (==a)) False

concatena :: [a] -> [a] -> [a]
concatena xs ys = foldr (:) ys xs

filter' :: (a->Bool) -> [a] -> [a]
filter' f = foldr (\x lista -> if f x then x: lista else lista) [] 

map' :: (a->b) -> [a] -> [b]
map' f = foldr (\x lista -> f x : lista) []

mejorSegun :: (a -> a -> Bool) -> [a] -> a
mejorSegun f = foldr1 (\x y -> if f x y then x else y)

sumasParciales :: Num a => [a] -> [a]
sumasParciales  = scanl1 (+)

sumaAlt :: [Int] -> Int
sumaAlt = foldr (-) 0
-- sumaAlt [1,2,3,4] = 1-2+3-4+0 =-2

-- Ex 4 ********************************************************************************************************************************

permutaciones :: Eq a=>[a]->[[a]]
permutaciones [] = [[]]
permutaciones xs = [x:xs2 | x<-xs, xs2<-(permutaciones (sacarUna x xs))] 

sacarUna :: Eq a => a -> [a] -> [a]
sacarUna _ [] = []
sacarUna y (x:xs)
    | y == x = xs
    | otherwise = x : sacarUna y xs
-- permutaciones[0,1,2] = [[0,1,2], [0,2,1], [1,0,2], [1,2,0], [2,0,1], [2,1,0]]

prefijos :: [a] -> [[a]]
prefijos = foldl (\pref x -> pref ++ [(pref !! (length pref -1)) ++ [x]]) [[]]


-- Ex 5 ********************************************************************************************************************************
-- No es estructural
elementosEnPosicionesPares :: [a] -> [a]
elementosEnPosicionesPares [] = []
elementosEnPosicionesPares (x:xs) = if null xs then [x] else x : elementosEnPosicionesPares (tail xs)
-- Si es estructural, lo pruebo haciendola con foldr
entrelazar :: [a] -> [a] -> [a]
entrelazar [] ys= []
entrelazar xs ys = foldr (\x rec l2 -> if null l2 then x : rec [] else x : head l2 : rec (tail l2)) id xs ys
-- entrelazar (x:xs) ys =  if null ys then x : entrelazar xs [] else x : head ys : entrelazar xs (tail ys)

-- Ex 6 Recursion Primitiva (recr) ******************************************************************************************************

recr :: (a -> [a] -> b -> b) -> b -> [a] -> b
recr _ z [] = z
recr f z (x : xs) = f x xs (recr f z xs)

sumar :: Num a => [a] -> a
sumar = recr (\x _ acc -> x + acc) 0

sacarUna' :: Eq a => a -> [a] -> [a]
sacarUna' a = recr(\x xs rec -> if x==a then xs else x:rec) []
--sacarUna' a = recr(\x _ rec -> if x==a then acc else x:rec) [] Esto esta mal porque saca todas las apariciones 
--sacarUna' a = foldr(\x rec -> if x==a then rec else x:rec) [] Esto esta mal porque saca todas las apariciones

insertarOrdenado :: Ord a => a -> [a] -> [a]
insertarOrdenado a = recr(\x xs rec -> if a < x then a:x:xs else x:rec) []
--insertarOrdenado a xs = concat [takeWhile (<a) xs,[a], dropWhile (<a) xs]
 
-- Ex 7 ********************************************************************************************************************************
--genLista :: a -> (a -> a) -> Integer -> [a]
--genLista a f y = [x | x ->x+1] 

-- Ex 8 ********************************************************************************************************************************

{-
mapPares, una versión de map que toma una función currificada de dos argumentos y una lista de pares
de valores, y devuelve la lista de aplicaciones de la función a cada par. Pista: recordar curry y uncurry.
-}

mapPares :: (a->b->c) -> [(a,b)] -> [c]
mapPares f = map (uncurry f)

-- mapPares (+) [(1,2),(3,4)] ---> [3,7]
-- zip = armarPares

armarPares :: [a] -> [b] -> [(a,b)] 
armarPares  = foldr (\x rec -> \ys -> if null ys then [] else (x,head ys) : rec (tail ys)) (const []) 


-- zipWith 

mapDoble :: (a->b->c) -> [a] -> [b] ->[c]
mapDoble f = foldr(\x rec -> \ys -> if null ys then [] else f x (head ys):rec (tail ys) ) (const [])


-- Ex 10 ********************************************************************************************************************************
-- Predicado para detener la generación cuando el último elemento es mayor o igual a 10
stop :: [Int] -> Bool
stop xs = not (null xs) && last xs >= 100

-- Función para generar el siguiente número par
next :: [Int] -> Int
next [] = 0
next xs = last xs + 2

next2 :: Int -> Int 
next2 x = x + 2

-- Generar la lista de números pares menores que 10
paresMenoresQue100 :: [Int]
paresMenoresQue100 = generate stop next
------------------------------------------------------------
generate :: ([a] -> Bool) -> ([a] -> a) -> [a]
generate stop next = generateFrom stop next []

generateFrom:: ([a] -> Bool) -> ([a] -> a) -> [a] -> [a]
generateFrom stop next xs | stop xs = init xs
                          | otherwise = generateFrom stop next (xs ++ [next xs])

generateBase::([a] -> Bool) -> a -> (a -> a) -> [a]
generateBase stop a next =  generate stop (\xs -> if null xs then a else next(last xs))
-- generateBase (\l->not (null l) && (last l > 256)) 1 (*2) es la lista las potencias de 2 menores o iguales que 256.

factoriales::Int ->[Int]
factoriales n =  generate ((==n).length) (\xs -> if null xs then 1 else last xs * length xs)

iterateN :: Int -> (a -> a) -> a -> [a]
iterateN n f m = generateBase ((==n+1).length) m f

generateFrom2 :: ([a] -> Bool) -> ([a] -> a) -> [a] -> [[a]]
generateFrom2 stop next  = takeWhile (not.stop). iterate (\ys -> ys ++ [next ys])

stopCondition :: [Int] -> Bool
stopCondition xs = sum xs > 20

nextElement :: [Int] -> Int
nextElement [] = 0  -- Devuelve 0 si la lista está vacía
nextElement xs = last xs + 2

-- ([a] -> Bool) -> ([a] -> a)
-- takeWhile :: (a -> Bool) -> [a] -> [a]

-- Ex 11 ********************************************************************************************************************************

data Nat = Zero| Succ Nat
-- Constructores:
--Zero :: Nat
--Succ :: Nat -> Nat

foldNat :: b -> (b -> b) -> Integer -> b
foldNat c _ 0 = c
foldNat c f n = f (foldNat c f (n-1)) 


sumaNat :: Integer -> Integer
sumaNat  = foldNat 0 (+1) 

potencia :: Integer -> Integer -> Integer
potencia n m =  foldNat 1 (\rec -> n*rec) m
--potencia n m = n * (foldNat 1 ((*) n)  (m-1))

-- potencia 2 4 = 16 = 2*2*2*2

foldr2 :: (a -> b -> b) -> b -> [a] -> b
foldr2 _ z [] = z
foldr2 f z (x:xs) = f x (foldr2 f z xs)

-- Ex 13 ********************************************************************************************************************************

data AB a = Nil | Bin (AB a) a (AB a)

foldAB :: (b-> a -> b -> b) -> b -> AB a -> b
foldAB _ z Nil = z
foldAB f z (Bin izq a der) = f (foldAB f z izq) a (foldAB f z der)

esNil :: AB a -> Bool
esNil a = case a of
    Nil -> True
    Bin _ _ _-> False 

altura :: AB a -> Int
altura = foldAB (\recIzq a recDer -> 1 + max recIzq recDer) 0

cantNodos :: AB a -> Int
cantNodos = foldAB (\recIzq a recDer -> 1 + recIzq + recDer) 0

-- Función auxiliar que (creo) recomienda el ejercicio
recAB1 :: (AB a -> a -> AB a -> a -> a -> a) -> AB a -> a
recAB1 _ (Bin Nil nodo Nil) = nodo
recAB1 fBin (Bin izq nodo der) = fBin izq nodo der (recAB1 fBin izq) (recAB1 fBin der)

-- Función que pedía el ejercicio
mejorSegúnAB :: (a -> a -> Bool) -> AB a -> a
mejorSegúnAB comp = recAB1 (\izq nodo der recIzq recDer ->
        case (esNil izq, esNil der) of
          (True, True) -> nodo
          (True, False) -> if comp nodo recDer then nodo else recDer
          (False, True) -> if comp nodo recIzq then nodo else recIzq
          (False, False) -> if comp nodo recIzq && comp nodo recDer then nodo else (if comp recIzq recDer then recIzq else recDer)
    )

raiz :: AB a -> a
raiz (Bin _ nodo _) = nodo

máx :: Ord a => AB a -> a
máx = mejorSegúnAB (>)

mín :: Ord a => AB a -> a
mín = mejorSegúnAB (<)

{- esABB :: Ord a => AB a -> Bool
esABB = recAB (\izq nodo der recIzq recDer ->
        case (esNil izq, esNil der) of
          (True, True) -> True
          (True, False) -> if caminoVálidoDer nodo der then recDer else False -- Ídem: caminoVálidoDer nodo der && recDer
          (False, True) -> if caminoVálidoIzq nodo izq then recIzq else False
          (False, False) -> if caminoVálidoIzq nodo izq && caminoVálidoDer nodo der then (recIzq && recDer) else False
    )
    True
  where
    caminoVálidoIzq nodo árbol = nodo >= raiz árbol && nodo >= máx árbol
    caminoVálidoDer nodo árbol = nodo < raiz árbol && nodo < mín árbol -}




-- Elimina la primera a paricion de un elemento en la lista
sacar :: Eq a => a -> [a] -> [a]
sacar a = recr(\x xs rec -> if x == a then xs else x:rec) []



ponerAlFinal :: a -> [a] -> [a]
ponerAlFinal x = foldr (\x rec -> x:rec)  (x:[])

ponerAlFinal2 :: a -> [a] -> [a]
ponerAlFinal2 x xs = xs ++ [x]

consti :: a -> b -> a
consti x y = (\x y -> x) x y


