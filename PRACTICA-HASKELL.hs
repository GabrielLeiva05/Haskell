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

-- Nivel Dificil

-- Definir el tipo de dato Producto con atributos nombre, precio y stock y definir una funcion hayStock que indique si el producto tiene stock

data Producto = Producto{
    nombreProducto :: String
    , precio :: Float
    , stock :: Int
} deriving Show

hayStock :: Producto -> Bool
hayStock (Producto _ _ stock)
    | stock >= 1 = True
    | otherwise = False

-- Definir una funcion valorInventario que calcule el valor total del inventario

valorInventario :: [Producto] -> Float
valorInventario [] = 0
valorInventario ((Producto _ precio _):xs)
    | precio >= 0 = precio + valorInventario xs
    | otherwise = valorInventario xs

-- Definir una funcion productosCaros que devuelva los productos cuyo precio sea mayor al valor dado.
productosCaros :: Float -> [Producto] -> [Producto]
productosCaros _ [] = []
productosCaros valor ((Producto nombreProducto precio stock):xs)
    | precio > valor = [(Producto nombreProducto precio stock)] ++ productosCaros valor xs
    | otherwise = productosCaros valor xs

-- Definir el tipo de dato Forma con Circulo y Rectangulo y definir la funcion area
data Forma = Circulo Float | Rectangulo Float Float

area :: Forma -> Float
area (Circulo radio) = pi*radio^2
area (Rectangulo base altura) = base * altura

-- Definir la funcion areaTotal que calcule el área total de una lista de formas.
areaTotal :: [Forma] -> Float
areaTotal [] = 0
areaTotal ((Circulo radio): xs) = area (Circulo radio) + areaTotal xs
areaTotal ((Rectangulo base altura): xs) = area (Rectangulo base altura) + areaTotal xs

-- Enunciado integrador estilo parcial
-- Definir el tipo de dato Alumno con argumentos: nombre, notas.
-- Implementar la funcion promedioAlumno, aprobo, aprobados, mejorAlumno

data Alumno = Alumno {
    nombreAlumno :: String
    , notas :: [Float]
} deriving Show

-- Promedio alumnos
promedioAlumno :: Fractional a => [a] -> a
promedioAlumno (x:xs) = (x + sum xs) / fromIntegral (1 + length xs)

obtenerPromedio :: Alumno -> Float
obtenerPromedio a = (promedioAlumno.notas) a

-- aprobo
aproboAlumno :: Alumno -> Bool
aproboAlumno a = (promedioAlumno.notas) a >= 6

-- aprobados
aprobados :: [Alumno] -> [Alumno]
aprobados (x:xs)= filter aproboAlumno (x:xs)

-- mejor alumno
mejorAlumno :: [Alumno] -> Alumno
mejorAlumno [a] = a
mejorAlumno (a:b:xs)
    | obtenerPromedio a >= obtenerPromedio b = mejorAlumno (a:xs)
    | otherwise = mejorAlumno (b:xs)
