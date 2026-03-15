-- Seccion Ejercicios Faciles

-- Definir una funcion signo que devuelva 1 si si el numero es positivo, -1 si es negativo o 0 si es cero
signo :: (Ord a, Num a) => a -> Int
signo num
    | num > 0 = 1
    | num < 0 = -1
    | otherwise = 0

-- Definir una función recursiva que calcule la suma de una lista.
sumaRecursiva :: [Int] -> Int
sumaRecursiva [] = 0
sumaRecursiva [x] = x
sumaRecursiva (x:xs) = x + sumaRecursiva xs

-- Definir una funcion que calcule la cantidad de elementos de una lista usando recursión.
cantElementos :: Ord a => [a] -> Int
cantElementos [] = 0
cantElementos [x] = 1
cantElementos (x:xs) = 1 + cantElementos xs

-- Definir una funcion que indique si todos los elementos de la lista son pares.
elemPares :: Integral a => [a] -> Bool
elemPares [] = True
elemPares (x:xs)
    | (x `mod` 2) == 0 = elemPares xs
    | otherwise = False

-- Definir una funcion que multiplique cada elemento por 2.
elemPorDos :: [Int] -> [Int]
elemPorDos [x] = [x*2]
elemPorDos (x:xs) = [x*2] ++ elemPorDos xs

-- Nivel Medio

--