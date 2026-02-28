import Main (mejorSegun)
{-
Dada una lista de enteros, devuelve una lista con los cuadrados de los numeros
pares, y los impares sin modificar
-}

enterosCuadrados :: [Int] -> [Int]
enterosCuadrados = map (\x -> if even x then x^2 else x)

mejorSegun :: (a -> a -> Bool) -> [a] -> a
mejorSegun f = foldr (\x xs -> ) [] 