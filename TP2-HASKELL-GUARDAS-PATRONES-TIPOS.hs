-- Ejercicio 2.29. Definir las siguientes funciones utilizando guardas, patrones y datos definidos por el usuario. 
-- En ningún caso, utilizar funciones predefinidas de Haskell.


-- A. Calcular la negación, la conjunción y la disyunción usando patrones con valores.

-- Negacion
negacion :: Bool -> Bool
negacion True = False
negacion False = True

-- Conjuncion
conjuncion :: Bool -> Bool -> Bool
conjuncion True True = True
conjuncion True False = False
conjuncion False True = False
conjuncion False False = False

-- Disyuncion
disyuncion :: Bool -> Bool -> Bool
disyuncion True True = True
disyuncion True False = True
disyuncion False True = True
disyuncion False False = False

-- B. Determinar si un número es par.
esPar :: (Ord a, Eq a, Num a) => a -> Bool
esPar num
    | num == 0 = True
    | num == 1 = False
    | num > 1 = esPar (num - 2)

-- C. Con base en el puntaje obtenido en un examen (0–100), se desea saber la condición del alumno (aprobado o desaprobado).
data Alumno = Aprobado | Desaprobado deriving Show
condicionAlumno :: (Ord a, Num a) => a -> Alumno
condicionAlumno puntaje
    | puntaje >= 60 = Aprobado
    | otherwise = Desaprobado

-- D. Mezcla de colores: dado el porcentaje de dos colores primarios, obtener un color secundario (y sucesivos).
data Color = Rojo Float | Amarillo Float | Azul Float | Naranja Float | Verde Float | Violeta Float deriving Show

mezclaColores :: Color -> Color -> Color 
mezclaColores (Rojo p1) (Amarillo p2) = (Naranja (p1 + p2)) 
mezclaColores (Amarillo p1) (Rojo p2) = (Naranja (p1 + p2))
mezclaColores (Rojo p1) (Azul p2) = (Violeta (p1 + p2))
mezclaColores (Azul p1) (Rojo p2) = (Violeta (p1 + p2))
mezclaColores (Amarillo p1) (Azul p2) = (Verde (p1 + p2))
mezclaColores (Azul p1) (Amarillo p2) = (Verde (p1 + p2))

-- E. Clasificar personas por edad: | Menor: <13 | Adolescente: 13 a 17 | Adulto: 18 a 69 | Anciano: > 69

data Persona = Menor | Adolescente | Adulto | Anciano deriving Show

clasifPersonaEdad :: Int -> Persona
clasifPersonaEdad edad
    | edad < 13 = Menor
    | conjuncion (edad >= 13) (edad < 18) = Adolescente
    | conjuncion (edad >= 18) (edad <= 69) = Adulto
    | otherwise = Anciano

-- F. Clasificar personas (18 o más) por nivel de estudios: primarios, secundarios o superiores.

data Estudios = Primarios | Secundarios | Superiores deriving Show

clasifPersonaEstudios :: Int -> Estudios -> Estudios
clasifPersonaEstudios edad estudios
    | edad >= 18 = estudios
    | otherwise = error "Menor de edad"

-- G. Clasificar triángulos por lados: equilátero, isósceles, escaleno o “no es triángulo” (desigualdad triangular).

data Triangulos = Equilatero Float Float Float | Isoceles Float Float Float | Escaleno Float Float Float deriving Show

clasifTriangulos :: Float -> Float -> Float -> Triangulos
clasifTriangulos lado1 lado2 lado3
    | conjuncion (lado1 == lado2) (lado2 == lado3) = Equilatero lado1 lado2 lado3 
    | disyuncion 
        (conjuncion (lado1 == lado3) (lado3 /= lado2))
        (disyuncion
            (conjuncion (lado1 == lado2) (lado2 /= lado3)) 
            (conjuncion (lado2 == lado3) (lado2 /= lado1))) = Isoceles lado1 lado2 lado3
    | conjuncion (conjuncion (lado1 /= lado2) (lado2 /= lado3)) (lado1 /= lado3) = Escaleno lado1 lado2 lado3
    | otherwise = error "No es un triangulo"

-- H. Definir el tipo Figura (círculo, rectángulo, cuadrado) y area :: Figura->Float.

data Figura = Circulo Float | Rectangulo Float Float | Cuadrado Float deriving Show

areaFigura :: Figura -> Float
areaFigura (Circulo radio) = pi * radio^2
areaFigura (Rectangulo base altura) = base * altura
areaFigura (Cuadrado lado) = lado * lado