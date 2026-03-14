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
data Color = Rojo Float | Amarillo Float | Azul Float | Naranja | Verde | Violeta  deriving Show

mezclaColores :: Color -> Color -> Color 
mezclaColores (Rojo _) (Amarillo _)= Naranja  
mezclaColores (Amarillo _) (Rojo _) = Naranja
mezclaColores (Rojo _) (Azul _)= Violeta
mezclaColores (Azul _) (Rojo _)= Violeta
mezclaColores (Amarillo _) (Azul _) = Verde
mezclaColores (Azul _) (Amarillo _) = Verde


