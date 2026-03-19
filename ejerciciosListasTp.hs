-- Ejercicio 3.10. Definir la función divisores tal que divisores x es la lista de los divisores de x.

divisores :: Int -> [Int]
divisores x = [d | d <- [1..x], x `mod` d == 0]

-- Ejercicio 3.11. Dada una cantidad de segundos, devolver la cantidad equivalente de horas, minutos y segundos.

segundos :: Int -> [Int]
segundos s = [horas, minutos, segundos]
    where
        horas = s `div` 3600
        restoHoras = s `mod` 60
        minutos = restoHoras `div` 60
        segundos = restoHoras `mod` 60


-- Ejercicio 3.12. Definir una función que devuelva una lista de números primos hasta un valor N.
esPrimo :: Int -> Bool
esPrimo p = p > 1 && null [divisores | divisores <- [2..p-1], p `mod` divisores == 0]

numPrimos :: Int -> [Int]
numPrimos n = [p | p <- [1..n], (esPrimo p)]

-- Ejercicio 3.13. Definir la función que convierte un número decimal en su correspondiente número binario. Los binarios deben almacenarse como una lista.
binario :: Int -> [Int]
binario 0 = []
binario n = binario (n `div` 2) ++ [n `mod` 2]

-- Ejercicio 3.14. Crear una función ocurrencias que tome un elemento y una lista, y devuelva el número de ocurrencias del elemento en la lista.
ocurrencias :: Ord a => a -> [a] -> Int
ocurrencias elem li = length [ocurr | ocurr <- li, ocurr == elem]

-- Ejercicio 3.15. Crear la función filtrarPositivos que, dada una lista de enteros, devuelva una lista con los elementos positivos.
filtrarPositivos :: [Int] -> [Int]
filtrarPositivos li = [elemPos | elemPos <- li, elemPos > 0]

-- Ejercicio 3.16. Crear la función reversa que, dada una lista de enteros, devuelva la lista con los mismos elementos de atrás para adelante.
reversa :: [Int] -> [Int]
reversa [x] = [x]
reversa (x:xs) = reversa xs ++ [x]

-- Ejercicio 3.17. Definir la función sumaPar que, dada una lista de pares, devuelva una nueva lista en la que cada elemento sea la suma de los elementos de cada par.
sumaPar :: [(Int, Int)] -> [Int]
sumaPar [(a1,b1)] = [a1+b1]
sumaPar ((a1,b1) : xs) = [a1+b1] ++ sumaPar xs

-- Ejercicio 3.18. Definir una función zipSort que, dadas dos listas de enteros de igual longitud, devuelva
-- una lista de pares (min, max), donde min y max son el mínimo y el máximo entre los elementos de ambas listas en la misma posición.

zipSort :: [Int] -> [Int] -> [(Int, Int)]
zipSort [a1] [b1] = [(min a1 b1 , max a1 b1)]
zipSort (x1 : xs) (y1: ys) = [(min x1 y1 , max x1 y1)] ++ zipSort xs ys