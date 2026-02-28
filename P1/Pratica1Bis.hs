

-- Ex 1
subtract2 :: Num a => a -> a -> a
subtract2 = flip (-)

predecesor :: Num a => a -> a
predecesor = subtract2 1

evaluarEnCero :: Num a => (a->a) -> a
evaluarEnCero = \f -> f 0

dosVeces ::(a->a) -> a->a
dosVeces  = \f -> f . f

flipAll :: [a ->b->c] -> [b -> a -> c]
flipAll = map flip

originalFuncs :: [Int -> Int -> Int]
originalFuncs = [(-), (-), (*)]

flippedFuncs :: [Int -> Int -> Int]
flippedFuncs = flipAll originalFuncs


-- Ex 2
curry2 :: ((a,b)-> c) -> a -> b -> c
curry2 f a b =  f (a,b)

uncurry2 :: (a -> b -> c) -> (a,b) -> c
uncurry2 f (a,b) = f a b 

-- Ex 3
sum2 :: [Int] -> Int
sum2 = foldr (\x rec -> x + rec) 0

elem2 :: Int -> [Int] -> Bool
elem2 a = foldr (\x rec -> if x == a then True else rec) False

concat2 :: [a] -> [a] -> [a]
concat2 xs ys = foldr(\x rec -> x:rec ) ys xs

filter2 :: (a -> Bool) -> [a] -> [a]
filter2 f xs = foldr(\x rec -> if f x then x:rec else rec) [] xs

map2 :: (a -> b) -> [a] -> [b]
map2 f xs = foldr (\x rec -> f x : rec) [] xs 

mejorSegun :: (a -> a -> Bool) -> [a] -> a
mejorSegun f = foldr1 (\x rec -> if f x rec then x else rec)

{- sumasParciales :: Num a => [a] -> [a]
-- sumasParciales xs = tail(scanl (+) 0 xs)
sumasParciales xs = scanl (\rec x  -> rec : last rec + x ) [] xs -}

take2 :: Int -> [a] -> [a]
--take2 a = foldr (\x rec -> if length rec == a then rec else  ) []
take2 _ [] = []
take2 n (x:xs) = if n == 0 then [] else x : take2 (n-1) xs

flipTake :: [a] -> Int -> [a]
flipTake = foldr(\x rec n -> if n == 0 then [] else x:rec (n-1)) (\n -> [])

entrelazar :: [a] -> [a] -> [a]
entrelazar [] = id
entrelazar (x:xs) = \ys -> if null ys then x: entrelazar xs [] else x:head ys: entrelazar xs (tail ys)

entrelazar2 :: [a] -> [a] -> [a]
entrelazar2 = foldr (\x rec -> \ys -> if null ys then x:rec [] else x:head ys:rec (tail ys)) (const[])
{- entrelazar _ [] = []
entrelazar (x:xs) ys | null ys = (x:xs)
                     | otherwise = x:head ys : entrelazar xs (tail ys) -}

{- entrelazar2 :: [a] -> [a] -> [a]
entrelazar2 = foldr(\x rec -> \ys -> if null ys then x: rec else x:head ys: rec (tail ys)) (const []) -}


armarPares :: [a] -> [a] -> [(a,a)] 
armarPares  = foldr (\a rec -> \ys -> if null ys then [] else (a,head ys) : rec (tail ys)) (const [])

sumaAlt :: [Int] -> Int
sumaAlt = foldr (-) 0

-- [1,2,3,4] = 1-2+3-4+0 = -2


-- Ex recu parcial

data Arbol a = Hoja a | Bin (Arbol a) a (Arbol a) deriving Show
miArbol = Bin (Hoja 3) 5 (Bin (Hoja 7) 8 (Hoja 1))

foldAB :: (a -> b) -> (b->a->b->b) -> Arbol a -> b
foldAB f g (Hoja n) = f n
foldAB f g (Bin t1 n t2) = g (foldAB f g t1) n (foldAB f g t2)

--  mi´Arbol = Bin (Hoja 3) 5 (Bin (Hoja 7) 8 (Hoja 1))
-- : hojas mi´Arbol devuelve [3, 7, 1]
hojas :: Arbol a ->[a]
hojas = foldAB (\x->[x]) (\recIzq a recDer -> recIzq ++ recDer) 

{-
Usando foldAB, definir una funci´on espejo :: ´Arbol a ->´Arbol a, que devuelva el ´arbol
que resulte de invertir en todos los niveles el sub´arbol izquierdo por el derecho.
Ejemplo: espejo mi´Arbol devuelve el ´arbol Bin (Bin (Hoja 1) 8 (Hoja 7)) 5 (Hoja 3)
-}

espejo :: Arbol a -> Arbol a
espejo = foldAB (\x->(Hoja x)) (\recIzq a recDer -> (Bin recDer a recIzq))

{-
 Usando foldAB, definir una funci´on ramas :: ´Arbol a -> [[a]], que devuelva la lista de
ramas de un ´arbol.
Ejemplo: ramas mi´Arbol devuelve [[5,3],[5,8,7],[5,8,1]]

-}
esHoja:: Arbol a -> Bool
esHoja a = case a of
    Hoja _ -> True
    Bin _ _ _ -> False


ramas:: Arbol a -> [[a]]
ramas = foldAB (\x->[[x]]) (\recIzq a recDer -> map (a:) (recIzq ++ recDer))

data Arbol' a = Rose(a, [Arbol' a])

g :: a -> (a -> [a]) -> Arbol' a
g a f = Rose(a, map (flip g f) (f a))

foldr2 :: (a -> b -> c -> c) -> c -> [a] -> [b] -> c
foldr2 _ z [] [] = z
foldr2 f z (x:xs) (y:ys) = f x y (foldr2 f z xs ys)


-- foldr2 (\x y b -> (x,y):b) [] [1,2,3] [‘a’,‘b’,‘c’] 
-- [(1,‘a’),(2,‘b’),(3,‘c’)]

type Matriz a = [[a]]

{- (<*>) :: Matriz a -> Matriz a -> Matriz a
(<*>) = foldr2(\x y rec -> x*y) [[]]
 -}
col :: Int -> Matriz a -> [a]
col i = map (!!i)


cols :: [[a]] -> [[a]]
cols m = [col z m | z <- [0..((length (m!!0)) - 1)]]
