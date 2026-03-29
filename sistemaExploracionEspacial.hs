-- Una organización interplanetaria gestiona una flota de naves dedicadas a la exploración de distintos entornos espaciales. 
-- Cada nave posee ciertas características, capacidades operativas y recursos disponibles que determinan su desempeño en diferentes escenarios.
-- Por otro lado, las misiones presentan distintos niveles de complejidad y pueden requerir ciertas condiciones específicas para ser llevadas a cabo. 
-- Algunas de estas condiciones pueden ser obligatorias, mientras que otras pueden no estar presentes en todos los casos.
-- Se desea construir un modelo en Haskell que permita representar este sistema y analizar la relación entre las naves y las misiones disponibles.

-- A. Proponer una representación adecuada para modelar:
-- las naves
-- las misiones
-- el sistema general que las agrupa
-- Nota: Justificar brevemente las decisiones de modelado tomadas, especialmente en aquellos casos donde cierta información pueda o no estar presente.

data Nave = Nave {
    idNave :: Int --util para identificar univocamente a cada nave independiente del nombre
    , nombreNave :: String --util para identificar a cada nave (como si fuera un tipo de nave, podria repetirse)
    , caracteristicas :: [String] --puede haber una o mas de una en cada nave
    , capOperativas :: Int --lo defino como entero porque lo pienso como un nivel de capacidad
    , recursosDisponibles :: [String] --puede haber mas de un recurso disponible
} deriving Show

data Mision = Mision {
    nombreMision :: String --util para identificar la mision
    , nivelComplejidad :: Int --un numero que representa la dificultad de la mision
    , puntaje :: Int --numero que sirve como recompensa de completar mision
    , condEspecificas :: Maybe [String]
} deriving Show

data SistemaGeneral = SistemaGeneral {
    nombreSistema :: String --util para identificar al sistema 
    , naves :: [Nave] --cada sistema tendra un conjunto de naves
    , misiones :: [Mision] --cada sistema realizara misiones
} deriving Show

-- B. Definir una función que permita recuperar información sobre una nave a partir de algún identificador.

recupInfoNave :: Int -> [Nave] -> Maybe Nave
recupInfoNave _ [] = Nothing
recupInfoNave id (n:ns)
    | id == (idNave n) = Just n
    | otherwise = recupInfoNave id ns

-- C. Definir una función que determine si una nave está en condiciones de realizar una misión.
-- A tener en cuenta:
-- pueden existir múltiples criterios de validación
-- algunas condiciones pueden depender de información opcional
-- la decisión final debe ser un valor booleano

-- Defino un criterio que sea que si la mision tiene condificiones especificas en cuanto a recursos, la nave debe tenerlos obligatoriamente

poseeRecursosObligatorios :: Maybe [String] -> [String] -> Bool
poseeRecursosObligatorios Nothing _ = True
poseeRecursosObligatorios (Just condiciones@(c:cs)) recursos@(x:xs) = all (`elem` recursos) condiciones

-- Defino un criterio que indique que si las capacidades operativas de la nave son menores a la complejidad de la mision,
-- la nave no esta en condiciones de realizar la mision
verifCapOperativas :: Int -> Int -> Bool
verifCapOperativas co dif = co >= dif

-- Defino la funcion que determina si la nave esta en condiciones o no
determinarCondiciones :: Nave -> Mision -> Bool
determinarCondiciones n m = case (condEspecificas m) of
    Nothing -> verifCapOperativas (capOperativas n) (nivelComplejidad m)
    Just x -> verifCapOperativas (capOperativas n) (nivelComplejidad m)
    && poseeRecursosObligatorios (condEspecificas m) (recursosDisponibles n)

-- D. Construir una función que permita obtener, a partir de una misión, el conjunto de naves que podrían llevarla a cabo.
-- Restricción:
-- se espera el uso de funciones de orden superior
-- se recomienda el uso de composición de funciones
-- considerar la reutilización de funciones previamente definidas

navesSeleccionadasMision :: Mision -> SistemaGeneral -> [String]
navesSeleccionadasMision m = map nombreNave . filter (\x -> determinarCondiciones x m) . naves

-- E. Diseñar una función que permita analizar el rendimiento potencial de una nave considerando un conjunto de misiones disponibles.
rendimientoPotencial :: Nave -> SistemaGeneral -> Int
rendimientoPotencial n = sum . map puntaje . filter (\x -> determinarCondiciones n x) . misiones

-- (Opcional) Definir una función que permita seleccionar una misión “óptima” para una nave según algún criterio.

-- Elijo de criterio que la capacidad operativa de la nave sea mayor o igual que la dificultad

esOptima :: Nave -> Mision -> Bool
esOptima n m = verifCapOperativas (capOperativas n) (nivelComplejidad m)