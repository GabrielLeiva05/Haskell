data Mision = Mision {
    dificultad :: Int
    , recompensa :: Int
    , objetoEspecial :: String
} deriving (Show, Eq)

data Personaje = Personaje{
    nombre :: String
    , habilidades :: [String]
    , energia :: Int
    , inventarioObjetos :: [String]
} deriving Show

data Agencia = Agencia {
    mision :: [Mision]
    , personaje :: [Personaje]
} deriving Show

escapar :: Mision
escapar = (Mision 75 45 "Zanahoria")

jugar :: Mision
jugar = (Mision 43 78 "MIP MIP")

dormir :: Mision
dormir = (Mision 50 99 "MIP MIP")

cocinar :: Mision
cocinar = (Mision 87 12 "Patnalon para tiendas")

bugsBunny :: Personaje
bugsBunny = (Personaje "bugsBunny" ["Astucia", "Gracia"] 100 ["Zanahoria", "Zanahoria"])

lolaBunny :: Personaje
lolaBunny = (Personaje "lolaBunny" ["Gracia", "Charlatana", "Amor"] 100 ["Zanahoria", "Zanahoria"])

lucas :: Personaje
lucas = (Personaje "lucas" ["Gracia", "Resolutivo"] 80 ["Pantalon para tiendas", "Pantalon para tiendas"])

correcaminos :: Personaje
correcaminos = (Personaje "correcaminos" ["Rapidez", "Resolutivo"] 100 ["MIP MIP", "MIP MIP"])

agenciaAcme :: Agencia
agenciaAcme = (Agencia [escapar, jugar, dormir, cocinar] [bugsBunny, lolaBunny, lucas, correcaminos])

-- Implementar una funcion buscarPersonaje :: String -> Agencia -> Maybe Personaje

existePersonaje :: String -> [Personaje] -> Maybe Personaje
existePersonaje _ [] = Nothing
existePersonaje s (x:xs)
    | s == nombre x = Just x
    | otherwise = existePersonaje s xs

buscarPersonaje :: String -> Agencia -> Maybe Personaje
buscarPersonaje s a = case existePersonaje s (personaje a) of
    Nothing -> Nothing
    Just x -> Just x

-- Implementar una funcion puedeRealizar :: Personaje -> Mision -> Bool
coincideMision :: Mision -> [String] -> Bool
coincideMision _ [] = False
coincideMision m (x:xs)
    | (objetoEspecial m) == x = True
    | otherwise = coincideMision m xs

puedeRealizar :: Personaje -> Mision -> Bool
puedeRealizar p m = case coincideMision m (inventarioObjetos p) of
    False -> False
    True -> True

-- IMplementar una funcion aptosParaMision :: Mision -> Agencia -> [String] utilizando funciones de orden superior, composicion y aplicacion parcial

aptosParaMision :: Mision -> Agencia -> [String]
aptosParaMision m= map nombre . filter (\x -> puedeRealizar x m) . personaje

-- Implementar una función recompensaTotalPosible :: Personaje -> [Mision] -> Int sin usar funciones predefinidas de procesamiento de listas.

recompensaTotalPosible :: Personaje -> [Mision] -> Int
recompensaTotalPosible _ [] = 0
recompensaTotalPosible p (m:ms)
    | puedeRealizar p m = recompensa m + recompensaTotalPosible p ms
    | otherwise = recompensaTotalPosible p ms