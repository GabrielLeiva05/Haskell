-- Seccion Ejercicios Faciles

-- Definir una funcion signo que devuelva 1 si si el numero es positivo, -1 si es negativo o 0 si es cero
signo :: (Ord a, Num a) => a -> Int
signo num
    | num > 0 = 1
    | num < 0 = -1
    | otherwise = 0

-- Definir una función recursiva que calcule la suma de una lista.
sumaRecursiva :: Num a => [a] -> a
sumaRecursiva [] = 0
sumaRecursiva [x] = x
sumaRecursiva (x:xs) = x + sumaRecursiva xs

-- Definir una funcion que calcule la cantidad de elementos de una lista usando recursión.
cantElementos :: [a] -> Int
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

-- Definir el tipo de datos Color con Rojo, Amarillo, Azul y una funcion mezclar en donde se deben mezclar los colores primarios para obtener los secundarios.
-- Si la mezcla es de dos colores iguales devolver el color.

data Color = Rojo | Amarillo | Azul | Naranja | Verde | Violeta deriving Show

mezclar :: Color -> Color -> Color
mezclar Rojo Amarillo = Naranja
mezclar Amarillo Rojo = Naranja
mezclar Amarillo Azul = Verde
mezclar Azul Amarillo = Verde
mezclar Rojo Azul = Violeta
mezclar Azul Rojo = Violeta
mezclar Rojo Rojo = Rojo
mezclar Azul Azul = Azul
mezclar Amarillo Amarillo = Amarillo

-- Definir el tipo Persona con atributos nombre y edad e indicar si la persona es mayor de edad

data Persona = Persona{
    nombre :: String
    , edad :: Int
} deriving Show

mayorEdad :: Persona -> Bool
mayorEdad (Persona _ edad)
    | edad >= 18 = True
    | otherwise = False

-- Definir una funcion que devuelva la lista de edades de las personas.
-- data Persona escrito en linea 54

listaEdades :: [Persona] -> [Int]
listaEdades [] = []
listaEdades [(Persona _ edad)] = [edad]
listaEdades ((Persona _ edad):xs) = [edad] ++ listaEdades xs

-- Definir una funcion que devuelva la lista de edades de las personas que solamente son mayores de edad.
-- data Persona escrito en linea 54

listaMayores :: [Persona] -> [Int]
listaMayores [] = []
listaMayores ((Persona _ edad):xs)
    | edad >= 18 = [edad] ++ listaMayores xs
    | otherwise = listaMayores xs

-- Definir una función que calcule el promedio de una lista de numeros
-- sumaRecursiva definida en linea 11
-- cantElementos definida en linea 17

promedio :: Fractional a => [a] -> a
promedio [] = 0
promedio (x:xs) = suma/ fromIntegral longitud 
                    where 
                    suma = x + sumaRecursiva xs
                    longitud = 1 + cantElementos xs