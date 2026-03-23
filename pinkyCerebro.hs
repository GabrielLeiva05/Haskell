-- (Pinky y Cerebro). Modelar animales de laboratorio:
-- Un animal tiene: coeficiente intelectual (número), especie (String) y capacidades ([String]).
-- Transformaciones:
-- • inteligenciaSuperior: incrementa en n su coeficiente.
-- • pinkificar: quita todas las habilidades.
-- • superpoderes: agrega habilidades nuevas. Si es elefante: agrega "no tenerle miedo a los
-- ratones". Si es ratón con CI > 100: agrega "hablar"; si no, queda igual.

-- Criterios:
-- • antropomorfico: tiene "hablar" y CI > 60.
-- • noTanCuerdo:tiene más de 2 habilidades pinkiescas.(Asumirpinkiesco :: String->Bool.)
-- Experimentos:un experimento tiene transformaciones y un criterio de éxito.Definir experimentoExitoso
-- y dar un ejemplo de consulta para el caso pedido en el enunciado

data Animal = Animal {
    ci :: Int
    , especie :: String
    , capacidades :: [String] 
} deriving Show

inteligenciaSuperior :: Animal -> Int-> Animal
inteligenciaSuperior a n = a {ci = (ci a)+ n}

pinkificar :: Animal -> Animal
pinkificar a = a {capacidades = []}

superpoderes :: Animal -> Animal
superpoderes a
    | especie a == "elefante" || especie a == "Elefante" = a {capacidades = ["no tenerle miedo a los ratones"] ++ capacidades a}
    | (especie a == "raton" || especie a == "Raton") && ci a > 100 = a {capacidades = ["hablar"] ++ capacidades a}
    | otherwise = a

habla :: [String] -> Bool
habla [] = False
habla (x:xs)
    | x == "hablar" = True
    | otherwise = habla xs

antropomorfico :: Animal -> Bool
antropomorfico a
    | ci a > 60 = (habla.capacidades) a
    | otherwise = False

contarHabilidades :: [String] -> Int
contarHabilidades [] = 0
contarHabilidades (x:xs) = 1 + contarHabilidades xs

noTanCuerdo :: Animal -> Bool
noTanCuerdo a = (contarHabilidades.capacidades) a > 2

data Experimento = Experimento {
    transformacion :: Animal -> Animal
    , critExito :: Animal -> Bool
}

experimentoExitoso :: Experimento -> Animal -> Bool
experimentoExitoso e a= (critExito e.transformacion e) a