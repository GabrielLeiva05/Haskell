-- 4.1. Ejercicios integradores

-- Ejercicio 4.2 (Edad en planetas). Si dijéramos que alguien tiene una edad de 1000000000 segundos, también podríamos decir que tiene 31.69 años terrestres. El periodo orbital equivale a:
-- Mercurio: 0.2408467 años terrestres
-- Venus: 0.61519726 años terrestres
-- Tierra: 1.0 años terrestres (365.25 días) o 31557600 segundos
-- Marte: 1.8808158 años terrestres
-- Júpiter: 11.862615 años terrestres
-- Saturno: 29.447498 años terrestres
-- Urano: 84.016846 años terrestres
-- Neptuno: 164.79132 años terrestres
-- Calcular, en base a una cantidad de segundos y un planeta, los años equivalentes:

--ghci> edad Marte 1000000000
--16.848055

data Planeta a = Planeta {
    nombre :: String
    , orbital :: a -> a
}

mercurio :: Fractional a => Planeta a 
mercurio = Planeta "Mercurio" (\x -> x / (0.2408467 * 31557600))

venus :: Fractional a => Planeta a 
venus = Planeta "Venus" (\x -> x / (0.61519726 * 31557600))

tierra :: Fractional a => Planeta a 
tierra = Planeta "Tierra" (\x -> x / 31557600)

marte :: Fractional a => Planeta a
marte = Planeta "Marte" (\x -> x / (1.8808158 * 31557600))

jupiter :: Fractional a => Planeta a
jupiter = Planeta "Jupiter" (\x -> x / (11.862615 * 31557600))

saturno :: Fractional a => Planeta a
saturno = Planeta "Saturno" (\x -> x / (29.447498 * 31557600))

urano :: Fractional a => Planeta a
urano = Planeta "Urano" (\x -> x / (84.016846 * 31557600))

neptuno :: Fractional a => Planeta a
neptuno = Planeta "Neptuno" (\x -> x / (164.79132 * 31557600))

edad :: Fractional a => Planeta a -> a -> a
edad p= (orbital p)