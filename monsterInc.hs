-- La empresa necesita representar la información de sus elementos de trabajo.
-- Un grito tiene una onomatopeya, una intensidad y un indicador de si el niño mojó lacama. De un niño se conoce su nombre, su edad y su altura.
-- Modelar los tipos necesarios.

data Grito = Grito {
    onomatopeya :: String
    , intensidad :: Int
    , mojoCama :: Bool
} deriving (Show, Eq)

data Ninio = Ninio {
    nombre :: String
    , edad :: Int
    , altura :: Float
} deriving (Show, Eq)

-- Energía de un grito
-- Obtener la energía que produce un grito, que se calcula como el nivel de terror por laintensidad al cuadrado (en caso que moje la cama), si no, 
-- sólo es el triple del nivel deterror más la intensidad. El nivel de terror es equivalente al largo de la onomatopeya.
-- Modelar ambas funciones.

nivelTerror :: Grito -> Int
nivelTerror (Grito onomatopeya _ _) = length onomatopeya

energiaGrito :: (Grito -> Int) -> Grito -> Int
energiaGrito funcTerror grito
    | mojoCama grito = funcTerror grito * (intensidad grito) ^ 2
    | otherwise = 3 * funcTerror grito + intensidad grito

-- Los monstruos como funciones
-- Cada monstruo de la empresa tiene su propia forma de trabajar: recibe un niño y produce un grito. Definir un sinónimo de tipo que represente a un monstruo, y a partir de
-- él implementar los siguientes:
-- Chuck Norris
-- produce siempre todo el abecedario, con intensidad 1000 y siempre moja la cama.
-- Randall
-- produce siempre "¡Mamadera!", con intensidad igual a la cantidad de vocales en el nombre; moja la cama si la altura está entre 0,8 y 1,2.
-- Sullivan
-- produce una onomatopeya con tantas 'A' como letras tenga el nombre del niño seguidas de "GH", con intensidad 20 / edad; moja la cama si el niño tiene menos de 3 años.

type Monstruo = Ninio -> Grito

chuckNorris :: Monstruo
chuckNorris _ = Grito {
    onomatopeya = ['a'..'z']
    , intensidad = 1000
    , mojoCama = True
}

esVocal :: Char -> Bool
esVocal c = c `elem` "aeiouAEIOU"

cantVocales :: Ninio -> Int
cantVocales n = (length . filter esVocal . nombre) n

randall :: Monstruo
randall ninio = Grito {
    onomatopeya = "Mamadera"
    , intensidad = cantVocales ninio
    , mojoCama = (altura ninio) >= 0.8 && (altura ninio) <= 1.2
}

reemplazarConA :: String -> String
reemplazarConA [] = []
reemplazarConA (_:xs) = "A" ++ reemplazarConA xs

sullivan :: Monstruo
sullivan ninio = Grito {
    onomatopeya = (reemplazarConA.nombre) ninio ++ "GH"
    , intensidad = 20 `div` (edad ninio)
    , mojoCama = edad ninio < 3
}

-- 

type MonstruoMiedoso = Ninio -> Maybe Grito

sullivanCobarde :: MonstruoMiedoso
sullivanCobarde n
    | edad n < 5 = Just (sullivan n)
    | otherwise = Nothing
--

amplificar :: Int -> Grito -> Grito
amplificar x g = Grito {
   onomatopeya = onomatopeya g
   , intensidad = x * intensidad g
   , mojoCama = mojoCama g
}

duplicarIntensidad :: Grito -> Grito
duplicarIntensidad = amplificar 2

triplicarIntensidad :: Grito -> Grito
triplicarIntensidad = amplificar 3

