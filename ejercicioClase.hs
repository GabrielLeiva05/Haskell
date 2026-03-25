data Mision = Mision {
    dificultad :: Int
    , recompensa :: Int
    , objetoEspecial :: Bool
} deriving (Show, Eq)

data Personaje = Personaje{
    nombre :: String
    , habilidades :: [String]
    , energia :: Int
    , inventarioObjetos :: [String]
    , misionesPosibles :: [Mision]
} deriving Show

data Agencia = Agencia {
    mision :: [Mision]
    , personaje :: [Personaje]
} deriving Show

escapar :: Mision
escapar = (Mision 75 45 True)

jugar :: Mision
jugar = (Mision 43 78 True)

dormir :: Mision
dormir = (Mision 50 99 False)

cocinar :: Mision
cocinar = (Mision 87 12 True)

bugsBunny :: Personaje
bugsBunny = (Personaje "bugsBunny" ["Astucia", "Gracia"] 100 ["Zanahoria", "Zanahoria"] [escapar])

lolaBunny :: Personaje
lolaBunny = (Personaje "lolaBunny" ["Gracia", "Charlatana", "Amor"] 100 ["Zanahoria", "Zanahoria"] [escapar])

lucas :: Personaje
lucas = (Personaje "lucas" ["Gracia", "Resolutivo"] 80 ["Pantalon para tiendas", "Pantalon para tiendas"] [escapar])

correcaminos :: Personaje
correcaminos = (Personaje "correcaminos" ["Rapidez", "Resolutivo"] 100 ["MIP MIP", "MIP MIP"][escapar])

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
existeMision :: Mision -> [Mision] -> Maybe Mision
existeMision _ [] = Nothing
existeMision m (x:xs)
    | m == x = Just x
    | otherwise = existeMision m xs

puedeRealizar :: Personaje -> Mision -> Bool
puedeRealizar p m = case existeMision m (misionesPosibles p) of
    Nothing -> False
    Just x -> True

-- IMplementar una funcion aptosParaMision :: Mision -> Agencia -> [String] utilizando funciones de orden superior, composicion y aplicacion parcial
aptosParaMision :: Mision -> Agencia -> [String]
aptosParaMision 

