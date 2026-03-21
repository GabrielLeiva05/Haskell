--  Por comprensión y recursión (sin funciones de orden superior ni funciones predefinidas)

-- Ejercicio 3.19. Definir las siguientes funciones:

-- A. sumaElementos: suma todos los elementos de una lista de números.

sumaElementos :: [Int] -> Int
sumaElementos [] = 0
sumaElementos (x:xs) = x + sumaElementos xs

-- B. soloPares: devuelve la lista de números pares hasta el valor n.

esPar :: Int -> Bool
esPar x
    | x == 0 = True
    | x == 1 = False
    | otherwise = esPar (x - 2)

soloPares :: Int -> [Int]
soloPares n = [p | p <- [1..n], esPar p]

-- C. todosVerdaderos: devuelve True si todos los booleanos de una lista son True.

todosVerdaderos :: [Bool] -> Bool
todosVerdaderos [True] = True
todosVerdaderos (x:xs)
    | x == True = todosVerdaderos xs
    | otherwise = False

-- D. incrementar: incrementa todos los elementos de una lista de enteros.

incrementar :: [Int] -> [Int]
incrementar [x] = [x+1]
incrementar (x:xs) = [x+1] ++ incrementar xs

-- E. cuadrados: devuelve la lista de cuadrados de una lista dada.

cuadrados :: [Int] -> [Int]
cuadrados [x] = [x^2]
cuadrados (x:xs) = [x^2] ++ cuadrados xs

-- F. divisores: lista de divisores del número ingresado

esDivisor :: Int -> Int -> Bool
esDivisor n d
    | n == 0 = True
    | n < 0 = False
    | otherwise = esDivisor (n-d) d

divisores :: Int -> [Int]
divisores n = [d | d <- [1..n], esDivisor n d]

-- G. sumaParesDesde:dados n y m, generar pares hasta n,pero solo los mayores que m.

sumaParesDesde :: Int -> Int -> [Int]
sumaParesDesde n m = [p | p <- [1..n], p > m, esPar p]

-- H. sumaDeCuadrados:
-- 1 ghci> sumaDeCuadrados 4
-- 2 30

sumaDeCuadrados :: Int -> Int
sumaDeCuadrados 1 = 1
sumaDeCuadrados n = n^2 + sumaDeCuadrados (n-1)

-- I. sumaDeCuadradosPares(según enunciado):
-- 1 ghci> sumaDeCuadradosPares 4
-- 2 84

sumaDeCuadradosPares :: Int -> Int
sumaDeCuadradosPares 0 = (2*1)^2
sumaDeCuadradosPares n = (2*n)^2 + sumaDeCuadradosPares (n-2)

-- J. productoEscalar:
-- 1 ghci> productoEscalar [1,3,5] [2,4,6]
-- 2 44

productoEscalar :: [Int] -> [Int] -> Int
productoEscalar [x] [y] = x*y
productoEscalar (x:xs) (y:ys) = x*y + productoEscalar xs ys

-- K. masDe:devuelve las sublistas con longitud mayor que n.

longitud :: [a] -> Int
longitud [x] = 1
longitud (x:xs) = 1 + longitud xs

masDe :: Ord a => Int -> [[a]] -> [[a]]
masDe _ [] = []
masDe n (x:xs)
    | longitud x > n = [x] ++ masDe n xs
    | otherwise = masDe n xs

-- L. posicionEnLista:posición inicial de una sublista en una lista:
-- 1 ghci> posicionEnLista [1] [4,5,1,2,5,1]
-- 2 2
-- 3 ghci> posicionEnLista [7] [4,5,1,2,5,1]
-- 4 Nothing

empiezaCon :: Eq a => [a] -> [a] -> Bool
empiezaCon [] _ = True
empiezaCon _ [] = False
empiezaCon [x] (y:ys) = x == y
empiezaCon (x:xs) (y:ys)
    | x == y = empiezaCon xs ys
    | otherwise = False

posicionEnLista :: Eq a => [a] -> [a] -> Maybe Int
posicionEnLista _ [] = Nothing
posicionEnLista [] _ = Nothing
posicionEnLista subLista lista@(y:ys)
    | empiezaCon subLista lista = Just 0
    | otherwise = case posicionEnLista subLista ys of
        Nothing -> Nothing
        Just n -> Just (n+1)

-- M. buscaCrucigrama:
-- 1 buscaCrucigrama ::Char->Int->Int->[String]->[String]
-- 2
-- 3 ghci> buscaCrucigrama 'c' 1 7 ["ocaso","acabado", "ocupado"]
-- 4 ["acabado","ocupado"]

posicionString :: Char -> String -> Int
posicionString _ [] = -1
posicionString c (x:xs)
    | c == x = 0
    | otherwise = 1 + posicionString c xs

-- estaEnString :: Char -> String -> Bool
-- estaEnString c [] = False
-- estaEnString c (x:xs)
--    | c == x = True
--    | otherwise = estaEnString c xs

buscaCrucigrama :: Char -> Int -> Int -> [String] -> [String]
buscaCrucigrama _ _ _ [] = []
buscaCrucigrama c val1 val2 (x:xs)
    | posicionString c x >= val1 && posicionString c x <= val2 && longitud x == val2 = x : buscaCrucigrama c val1 val2 xs
    | otherwise = buscaCrucigrama c val1 val2 xs