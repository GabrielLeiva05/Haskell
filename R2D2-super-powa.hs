--  Ayudar a evaluar el funcionamiento de un lindo R2-D2. Se necesita hacer una prueba de fábrica de robots necesita un programa para verificar los movimientos del robot.
-- Los robots tienen tres movimientos posibles: doblar a la derecha | doblar a la izquierda |avanzar

-- Los robots se colocan en una cuadrícula hipotéticamente infinita donde el inicio de los ejes es en la esquina superior oeste, con una dirección particular (Norte, Este, Sur u Oeste) en un conjunto de
-- coordenadas (x, y), por ejemplo, (3,8), con coordenadas que aumentan hacia el norte y el este.
-- Luego, el robot recibe una serie de instrucciones, momento en el cual la prueba verifica la nueva posición del robot y en qué dirección apunta.

-- Una cadena de letras "DAALAL"significa:
-- Girar a la derecha
-- Avanzar dos veces
-- Girar a la izquierda
-- Avanzar una vez
-- Gira a la izquierda una vez más

-- Un robot comienza en (7, 3) ubicado hacia el norte. Luego, ejecutando esta secuencia de instrucciones queda en (9, 4) hacia el oeste.
-- Se pide modelar un robot que se mueva desde una posición (x,y) a otro par de coordenadas mediante un conjunto de instrucciones.

data Cardinal = Norte | Sur | Este | Oeste deriving Show

data Robot = Robot {
    instrucciones :: String
    , coordInicial :: (Int, Int)
    , ubiCardinal :: Cardinal
} 

doblarDerecha, doblarIzquierda:: Cardinal -> Cardinal

doblarIzquierda Norte = Oeste
doblarIzquierda Oeste = Sur
doblarIzquierda Sur = Este
doblarIzquierda Este = Norte

doblarDerecha Norte = Este
doblarDerecha Este = Sur
doblarDerecha Sur = Oeste
doblarDerecha Oeste = Norte

avanzar :: (Int, Int) -> Cardinal -> (Int, Int)
avanzar (x,y) Norte = (x,y+1)
avanzar (x,y) Oeste = (x-1, y)
avanzar (x,y) Sur = (x, y-1)
avanzar (x,y) Este = (x+1, y)

simulacion :: Robot -> ((Int, Int), Cardinal)
simulacion (Robot [] ci uc) = (ci, uc)
simulacion (Robot (x:xs) ci uc)
    | x == 'D' = (simulacion (Robot xs ci (doblarDerecha uc)))
    | x == 'L' = (simulacion (Robot xs ci (doblarIzquierda uc)))
    | otherwise = simulacion (Robot xs (avanzar ci uc) uc)