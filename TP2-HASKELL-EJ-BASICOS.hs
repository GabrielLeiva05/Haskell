-- Ejercicio 2.21. Calcular la media aritmética de tres valores numéricos
media3 :: Fractional a => a -> a -> a -> a
media3 x y z = (x + y + z) / 3

-- Ejercicio 2.22. Calcular el máximo entre 3 números (puede utilizar la función predefinida max).
max3 :: Ord a => a -> a -> a -> a
max3 x y z = max (max x y) z

--  Definir una función tal que reciba un par (x, y) y retorne el cuadrante. El par no está sobre los ejes x ni y.
cuadrante :: (Ord a, Num a) => (a, a) -> Int
cuadrante (x, y) 
    | x > 0 && y > 0 = 1
    | x < 0 && y > 0 = 2
    | x < 0 && y < 0 = 3
    | otherwise = 4

-- Ejercicio 2.24. Definir la función igualesTres que verifica que tres elementos x, y, z son iguales.
igualesTres :: Eq a => a -> a -> a -> Bool
igualesTres x y z = x == y && y == z

-- Ejercicio 2.25. Definir la función diferentesTres que verifica que tres elementos x, y, z son diferentes.
diferentesTres :: Eq a => a -> a -> a -> Bool
diferentesTres x y z = x /= y && y /= z && x /= z

-- Ejercicio 2.26. Definir la función esPar que verifica si un número es par.
esPar :: (Integral a, Eq a )=> a -> Bool
esPar x = (x `mod` 2) == 0

-- Ejercicio 2.27. Definir la función esPrimo que verifica si un número es primo.
esPrimo :: (Integral a, Eq a, Ord a) => a -> Bool
esPrimo x = x > 1 && null [divisor | divisor <- [2..x-1], x `mod` divisor == 0]

-- Ejercicio 2.28. Definir la función esBisiesto que verifica si un año es bisiesto.
esBisiesto :: Integral a => a -> Bool
esBisiesto anio = (anio `mod` 4 == 0 && anio `mod` 100 /= 0) || anio `mod` 400 == 0

