-- Estudiante: Gabriel Nicolás Leiva, Legajo: 14642

-- Tipos de datos
data Pajaro = Pajaro {
    nombrePajaro :: String --elijo un nombre para identificar a cada pajaro
    , nivelFuerza :: Int
    , velDesplazamiento :: Int
    , habilidades :: [String]
    , poderEspecial :: Maybe String --elijo usar maybe porque dice que ciertas aves cuentan con un poder, no todas.
} deriving Show

data Estructura = Estructura {
    matPredom :: String
    , resistencia :: Int
    , puntaje :: Int --puntaje representaria la recompensa que obtendria un pajaro al derribar una estructura
    , puntosDebiles :: Maybe [String] --elijo usar maybe porque dice posible existencia de puntos debiles o mecanismos ...
} deriving Show

data BaseOp = BaseOp {
    nombreBase :: String
    , pajaros :: [Pajaro]
    , estructuras :: [Estructura]
} deriving Show

-- Ejemplos de pajaro y estructura
pajaro1 :: Pajaro
pajaro1 = (Pajaro "nombre1" 100 78 ["Destreza", "Rapidez"] (Just "Laser"))

pajaro2 :: Pajaro
pajaro2 = (Pajaro "nombre2" 89 45 ["Romper", "Rapidez"] (Just "Martillo"))

pajaro3 :: Pajaro
pajaro3 = (Pajaro "nombre3" 34 12 ["Planeacion", "Combate"] (Just "Pico"))

pajaro4 :: Pajaro
pajaro4 = (Pajaro "nombre4" 15 100 ["Rapidez"] Nothing)

estructura1 :: Estructura
estructura1 = (Estructura "Piedra" 60 70 Nothing)

estructura2 :: Estructura
estructura2 = (Estructura "Madera" 30 38 (Just ["Laser"])) --elijo laser como punto debil porque quemaria la madera

estructura3 :: Estructura
estructura3 = (Estructura "Cuarzo" 80 95 (Just ["Martillo"]))

estructura4 :: Estructura
estructura4 = (Estructura "Concreto" 70 70 (Just ["Martillo", "Pico"]))

base1 :: BaseOp
base1 = (BaseOp "nombreBase1" [pajaro1, pajaro2, pajaro3, pajaro4] [estructura1, estructura2, estructura3, estructura4])

-- funcion buscarPajaro. Recibe un nombre particular el cual se quiere buscar, la base de operaciones donde se quiere buscar y
-- devuelve un Maybe Pajaro porque puede estar dentro de la base como puede que no.

-- Si no existe dentro de esa base, devuelve Nothing, si existe devolvemos al Pajaro.

buscarPajaroAux :: String -> [Pajaro] -> Maybe Pajaro
buscarPajaroAux _ [] = Nothing
buscarPajaroAux nombre (p:ps)
    | nombre == (nombrePajaro p) = Just p
    | otherwise = buscarPajaroAux nombre ps

buscarPajaro :: String -> BaseOp -> Maybe Pajaro
buscarPajaro nombre base = buscarPajaroAux nombre (pajaros base)

-- funcion puedeDerribar, que recibe un tipo Pajaro y Estructura y determina True o False segun si puede derribar la estructura o no.
-- Uso dos atributos de pajaro y dos de estructura para crear los criterios:
-- Criterio 1: Si el nivel de fuerza del pajaro es >= a la resistencia de la estructura, puede derribarla.
-- Criterio 2: Si el poder especial del pajaro es un punto debil de la estructura, entonces puede derribarla.
-- Deben cumplirse ambos criterios a la vez.
-- Si la estructura no tiene puntos debiles pero cumple el criterio 1, entonces puede derribarla.

fuerzaResistencia :: Int -> Int -> Bool
fuerzaResistencia nf re = nf >= re

verifPuntoDebil :: Maybe String -> Maybe [String] -> Bool
verifPuntoDebil _ Nothing = True
verifPuntoDebil _ (Just []) = False
verifPuntoDebil (Just podEsp) (Just (x:xs))
    | podEsp == x = True
    | otherwise = verifPuntoDebil (Just podEsp) (Just xs)

puedeDerribar :: Pajaro -> Estructura -> Bool
puedeDerribar pajaro estr = case (puntosDebiles estr) of
    Nothing -> fuerzaResistencia (nivelFuerza pajaro) (resistencia estr)
    Just x -> fuerzaResistencia (nivelFuerza pajaro) (resistencia estr)
    && verifPuntoDebil (poderEspecial pajaro) (puntosDebiles estr)

-- funcion pajarosQueDerriban, que recibe una estructura y una base operacional, para poder preguntar por todos los pajaros
-- que pueden derribar dicha estructura.

pajarosQueDerriban :: Estructura -> BaseOp -> [String]
pajarosQueDerriban estr = map nombrePajaro . filter (\x -> puedeDerribar x estr) . pajaros

-- funcion puntajeTotal recibe un pajaro y una lista de estructuras, segun las estructuras que el pajaro pueda derribar,
-- se recibira un puntaje.

puntajeTotal :: Pajaro -> [Estructura] -> Int
puntajeTotal _ [] = 0
puntajeTotal pajaro (e:es)
    | puedeDerribar pajaro e = (puntaje e) + puntajeTotal pajaro es
    | otherwise = puntajeTotal pajaro es

