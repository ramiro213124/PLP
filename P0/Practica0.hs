import Data.List
import Data.Maybe
import Data.Ord
import Text.Read (Lexeme(String))
-- Practica 0 Pre Funcional

-- 1) Dar el tipo y describir el comportamiento de las siguientes funciones del módulo Prelude de Haskell:

-- null head tail init last take drop (++) concat (!!) elem


-- 2) Definir las siguiente funciones:

-- valorAbsoluto :: Float → Float, que dado un número devuelve su valor absoluto

valorAbsoluto :: Float -> Float
valorAbsoluto x | x < 0 = -x
                | otherwise = x

valorAbsoluto2 :: Float -> Float
valorAbsoluto2 = abs


-- bisiesto :: Int → Bool, que dado un número que representa un año, indica si el mismo es bisiesto.

    -- Un año es bisiesto si cumple con alguna de estas 2 condiciones:
    -- Es divisible por 4 pero no es divisible por 100.
    -- Es divisible por 400.

bisiesto :: Int -> Bool
bisiesto x = (mod x 4 == 0)  && (mod x 100 /= 0) || mod x 400 == 0
           

-- factorial :: Int → Int, definida únicamente para enteros positivos, que computa el factorial.

factorial :: Int -> Int
factorial 0 = 1
factorial x = x * factorial(x-1)

-- cantDivisoresPrimos :: Int → Int, que dado un entero positivo devuelve la cantidad de divisores primos.

cantDivisores :: Int -> Int -> Int
cantDivisores _ 0 = 0
cantDivisores x y | mod x y == 0 = 1 + cantDivisores x (y-1)
                  | otherwise = cantDivisores x (y-1)

esPrimo:: Int -> Bool
esPrimo x = cantDivisores x x == 2

cantDivisoresPrimosAux :: Int -> Int -> Int
cantDivisoresPrimosAux x 0 = 0
cantDivisoresPrimosAux x y | esPrimo y && mod x y == 0 = 1 + cantDivisoresPrimosAux x (y-1)
                           | otherwise = cantDivisoresPrimosAux x (y-1)

cantDivisoresPrimos :: Int -> Int
cantDivisoresPrimos x = cantDivisoresPrimosAux x x

-- 3)
-- Definir la función inverso :: Float → Maybe Float que dado un número devuelve su inverso multiplicativo
-- si está definido, o Nothing en caso contrario.

inverso :: Float -> Maybe Float
inverso 0 = Nothing
inverso x = Just (1/x)

-- Definir la función aEntero :: Either Int Bool → Int que convierte a entero una expresión que puede ser
-- booleana o entera. En el caso de los booleanos, el entero que corresponde es 0 para False y 1 para True.

aEntero :: Either Int Bool -> Int
aEntero (Left n) = n
aEntero (Right True) = 1
aEntero (Right False) = 0

-- 4) Definir las siguientes funciones sobre listas:

-- limpiar :: String → String → String, que elimina todas las apariciones de cualquier carácter de la primera
-- cadena en la segunda. Por ejemplo, limpiar ``susto'' ``puerta'' evalúa a ``pera''. Nota: String es un
-- renombre de [Char]. La notación ``hola'' es equivalente a [`h',`o',`l',`a'] y a `h':`o':`l':`a':[].

sinRepetidos :: [Int] -> [Int]
sinRepetidos [] = []
sinRepetidos (x:xs)  | x `notElem` xs = x: sinRepetidos xs
                     | otherwise = sinRepetidos xs 
                     
limpiar :: String -> String -> String
limpiar xs ys = filter (\y -> y `notElem` xs) ys

-- difPromedio :: [Float] → [Float] que dada una lista de números devuelve la diferencia de cada uno con el
-- promedio general. Por ejemplo, difPromedio [2, 3, 4] evalúa a [-1, 0, 1].

difPromedio :: [Float] -> [Float]
difPromedio xs = map (\ x -> x - ((sum xs)/fromIntegral((length xs)))) xs

-- todosIguales :: [Int] → Bool que indica si una lista de enteros tiene todos sus elementos iguales.
todosIguales :: [Int] -> Bool
todosIguales [] = False
todosIguales xs = length ( filter(/= head xs) xs) == 0

-- 5) 
-- Dado el siguiente modelo para árboles binarios:
-- data AB a = Nil | Bin (AB a) a (AB a) definir:
-- vacioAB :: AB a → Bool que indica si un árbol es vacío (i.e. no tiene nodos).
data AB a = Nil | Bin (AB a) a (AB a)

vacioAB :: AB a -> Bool
vacioAB Nil = True
vacioAB _ = False

--  negacionAB :: AB Bool → AB Bool que dado un árbol de booleanos construye otro formado por la negación
--  de cada uno de los nodos.

negacionAB :: AB Bool -> AB Bool
negacionAB Nil = Nil
negacionAB (Bin izq x der) = Bin (negacionAB izq) (not x) (negacionAB der)


-- productoAB :: AB Int → Int que calcula el producto de todos los nodos del árbol.

productoAB :: AB Int -> Int
productoAB Nil = 1
productoAB (Bin izq x der) = x * productoAB(izq) * productoAB(der)



-- EX FINAL 
-- Dada una lista en orden DECRECIENTE, hacer en haskell una función que devuelva Nothing
-- si tiene menos de 2 elementos y Just (x,y) con (x,y) el par de elementos consecutivos
-- con menor diferencia. En caso de empate elegir cualquier par. No usar recursion explicita
--  funcion [4] --> Nothing
--  funcion [8,3,2] --> Just(3,2)
--  funcion [10,9,8] --> Just(10,9)  o  Just(9,8)

-- RECURSION EXPLICITA

menorDifConsecutiva :: [Int] -> Maybe (Int, Int)
menorDifConsecutiva xs 
        | length xs < 2 = Nothing
        | otherwise = Just (buscarMenor xs)

buscarMenor :: [Int] -> (Int,Int)
buscarMenor [x,y] = (x,y)
buscarMenor (x:y:xs) = if x-y < fst (buscarMenor (y:xs)) - snd (buscarMenor(y:xs)) then (x,y) else buscarMenor(y:xs)

-- USANDO RECR

recr :: (a -> [a] -> b -> b) -> b -> [a] -> b
recr _ z [] = z
recr f z (x : xs) = f x xs (recr f z xs)


menorDifConsecutiva2 :: [Int] -> Maybe (Int, Int)
menorDifConsecutiva2 xs 
        | length xs < 2 = Nothing
        | otherwise = Just (buscarMenor2 xs)

buscarMenor2 :: [Int] -> (Int,Int)
buscarMenor2 (x:y:xs) = recr ( \x xs rec -> if null xs 
                                               then rec 
                                            else 
                                            if x - head xs < fst rec - snd rec then (x,head xs) 
                                            else
                                            rec) (x,y) (x:y:xs)
