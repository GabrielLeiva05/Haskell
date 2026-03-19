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

-- Definir el tipo MonstruoMiedoso como una función que recibe un Nino y devuelve Maybe Grito.
-- Una vez definido el tipo, implementar un monstruo (función) llamado sullivanCobarde que solo asuste a niños menores de 5 años. 
-- Si el niño tiene 5 años o más, el monstruo no produce grito.

type MonstruoMiedoso = Ninio -> Maybe Grito

sullivanCobarde :: MonstruoMiedoso
sullivanCobarde n
    | edad n < 5 = Just (sullivan n)
    | otherwise = Nothing
-- Implementar una función amplificar que  reciba un entero (factor) y un Grito, y devuelva un nuevo grito cuya intensidad sea la original multiplicada por ese factor.
-- Luego, utilizando aplicación parcial, definir dos funciones especializadas llamadas duplicarIntensidad y triplicarIntensidad.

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

-- Implementar la función pam, que  reciba una lista de funciones y un valor, y devuelva la lista de resultados de aplicar cada función al valor recibido. 
-- La función debe ser polimórfica, de modo que funcione tanto con funciones numéricas como con monstruos.
-- Una vez implementada, utilizarla para obtener los gritos que producen sullivan, randall y chuckNorris cuando asustan al mismo niño. También verificar que funciona con funciones
-- numéricas como (*2), (*3) y (^2).

pam :: [a -> b] -> a -> [b]
pam fs x = map (\f -> f x) fs
