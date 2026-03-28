-- En la academia de magia Arcana Major, distintos magos realizan hechizos que requieren ciertos conocimientos, energía mágica y, en algunos casos, artefactos especiales.
-- Cada mago posee un nivel de energía, una lista de habilidades mágicas y un inventario de artefactos.
-- Por otro lado, cada hechizo tiene un nivel de dificultad, una cantidad de maná requerido, una habilidad necesaria y opcionalmente un artefacto específico.
-- Se desea modelar este dominio utilizando Haskell para analizar qué magos pueden ejecutar determinados hechizos y calcular recompensas mágicas acumuladas.

-- A. Definir los siguientes tipos de datos utilizando data:
-- Mago: nombre, nivel de energía, habilidades (lista de strings), inventario (lista de strings)
-- Hechizo:nombre,dificultad,recompensa,habilidadrequerida,artefactorequerido(usarMaybe)
-- Academia: lista de magos y lista de hechizos

data Mago = Mago {
    nombreMago :: String
    , nivelEnergia :: Int
    , habilidades :: [String]
    , inventario :: [String]
} deriving (Show, Eq, Ord)

data Hechizo = Hechizo {
    nombreHechizo :: String
    , dificultad :: Int
    , recompensa :: Int
    , habilidadRequerida :: String
    , artefactoRequerido :: Maybe String
} deriving (Show, Eq, Ord)

data Academia = Academia {
    magos :: [Mago]
    , hechizos :: [Hechizo]
} deriving Show

-- B. Crear al menos 4 magos y 4 hechizos de ejemplo

mago1 :: Mago
mago1 = (Mago "nombre1"  120 ["Invisibilidad", "Fuerza"] ["Varita", "Capa de invisibilidad"])

mago2 :: Mago
mago2 = (Mago "nombre2"  78 ["Controla la mente", "Invisibilidad"] ["Varita", "Capa de invisibilidad"])

mago3 :: Mago
mago3 = (Mago "nombre3"  34 ["Invisibilidad", "Fuerza", "Controla la mente"] ["Varita", "Capa de invisibilidad", "Portal"])

mago4 :: Mago
mago4 = (Mago "nombre4"  100 ["Teletransportacion", "Fuerza", "Invisibilidad"] ["Varita", "Capa de invisibilidad", "Portal"])

hechizo1 :: Hechizo
hechizo1 = (Hechizo "hechizo1" 90 100 "Invisibilidad" (Just "Capa de invisibilidad"))

hechizo2 :: Hechizo
hechizo2 = (Hechizo "hechizo2" 34 42 "Fuerza" Nothing)

hechizo3 :: Hechizo
hechizo3 = (Hechizo "hechizo3" 99 200 "Teletransportacion" (Just "Portal"))

hechizo4 :: Hechizo
hechizo4 = (Hechizo "hechizo4" 87 146 "Controla la mente" (Just "Varita"))

academiaMagos :: Academia
academiaMagos = (Academia [mago1, mago2, mago3, mago4] [hechizo1, hechizo2, hechizo3, hechizo4])

-- C. Implementar una función: buscarMago :: String->Academia->Maybe Mago que devuelva un mago dado su nombre, o Nothing si no existe.
existeMago :: String -> [Mago] -> Maybe Mago
existeMago _ [] = Nothing
existeMago nombre (m:ms)
    | nombre == (nombreMago m) = Just m
    | otherwise = existeMago nombre ms

buscarMago :: String -> Academia -> Maybe Mago
buscarMago nombre academia = case existeMago nombre (magos academia) of
    Nothing -> Nothing
    Just m -> Just m

-- D. Implementar:
-- puedeLanzar :: Mago->Hechizo->Bool
-- Un mago puede lanzar un hechizo si:
-- su energía es suficiente para la dificultad 
-- posee la habilidad requerida
-- si el hechizo requiere artefacto, debe tenerlo en su inventario

energiaSuficiente :: Int -> Int -> Bool
energiaSuficiente enrgMago difHechizo = enrgMago >= difHechizo

poseeHabilidad :: String -> [String] -> Bool
poseeHabilidad _ [] = False
poseeHabilidad habilidad (h:hs)
    | habilidad == h = True
    | otherwise = poseeHabilidad habilidad hs

verificarArtefacto :: Maybe String -> String -> Bool
verificarArtefacto (Just a1) a2 = a1 == a2

tieneArtefacto :: Maybe String -> [String] -> Bool
tieneArtefacto Nothing _ = True
tieneArtefacto _ [] = False
tieneArtefacto (Just artef) (a:as)
    | verificarArtefacto (Just artef) a = True
    | otherwise = tieneArtefacto (Just artef) as

puedeLanzar :: Mago -> Hechizo -> Bool
puedeLanzar mago hechizo = case (artefactoRequerido hechizo) of
    Nothing -> energiaSuficiente (nivelEnergia mago) (dificultad hechizo) && poseeHabilidad (habilidadRequerida hechizo) (habilidades mago)
    Just x -> energiaSuficiente (nivelEnergia mago) (dificultad hechizo) 
    && poseeHabilidad (habilidadRequerida hechizo) (habilidades mago) 
    && tieneArtefacto (artefactoRequerido hechizo) (inventario mago)

-- E. Implementar: magosAptos :: Hechizo->Academia->[String]
-- que devuelva los nombres de los magos que pueden lanzar un hechizo.
-- Restricción: debe resolverse utilizando funciones de orden superior, composición y aplicación parcial

magosAptos :: Hechizo -> Academia -> [String]
magosAptos h = map nombreMago . filter (\y -> puedeLanzar y h).magos

-- F. Implementar: recompensaTotal :: Mago->[Hechizo]->Int
-- que calcule la suma de recompensas de los hechizos que el mago puede realizar.
-- Restricción: no utilizar funciones predefinidas de listas como map, filter, foldr, etc

recompensaTotal :: Mago -> [Hechizo] -> Int
recompensaTotal _ [] = 0
recompensaTotal mago (h:hs)
    | puedeLanzar mago h = (recompensa h) + recompensaTotal mago hs
    | otherwise = recompensaTotal mago hs