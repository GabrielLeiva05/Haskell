--  Evaluación perezosa y ansiosa

-- Ejercicio 4.1. Evaluar el funcionamiento mediante evaluación ansiosa y perezosa:

-- eager: Antes de ejecutar la función, se evalúan todos los argumentos.
-- lazy: La función se aplica sin evaluar los argumentos primero. (evalúa solo si se necesita)


-- inf ::Int
-- inf = 1 + inf

-- Eager:
-- 1 + inf
-- 1 + (1 + inf)
-- 1 + (1 +(1 + inf))
-- Vemos que mediante evaluacion eager diverge

-- Lazy: 
-- Vemos que mediante lazy tambien diverge ya que se intentará postergar lo más posible la resolución
-- pero inf no tiene un valor base, por lo que diverge.

-- cuadrado ::Int->Int
-- cuadrado n = n * n

-- Eager:
-- si hacemos cuadrado 3 -> evalúa 3 y lo aplica y entrega 9. Converge

-- Lazy:
-- si hacemos cuadrado 3 -> aplica el argumento -> 3 * 3 -> 9. Converge

square x = x * x
--square (square (square 2))

-- Eager:
-- Evalúa el argumento square (square (square 2)) -> square (square 2) -> square 2 -> 2 * 2
-- square (square (square 2)) -> square (square 2) -> 4
-- square (square (square 2)) -> square 4
-- square (square (square 2)) -> 16
-- square 16 -> 16 * 16 -> 256 Converge

-- Lazy:
-- square (square 2) * square (square 2) -> square 2 * square 2
-- square (4) * square (4)
-- 16 * 16 -> 256 . Converge

naturalesDesde x = x : naturalesDesde (x+1)

-- Eager :
-- naturalesDesde 3 -> Evalúa el 3 y aplica.
-- Diverge porque x no tiene un valor base.

-- Lazy : 
-- naturalesDesde 3 -> Aplica el 3 en la funcion -> 3 : naturalesDesde (3+1) -> ejecuta la funcion
-- asi sucesivamente... diverge

mult(a, b) = a * a

-- Eager: 
-- mult (1,2) -> evalúa el argumento (a,b). Lee ambos valores -> aplica la funcion y ejecuta -> 1*1 = 1. Converge

-- Lazy:
-- mult (1,2) -> aplica el argumento en el cuerpo -> 1 * 1. No lee b porque no lo usa -> Ejecuta la funcion -> 1*1 = 1. Converge

foldl2 ::(b->a->b)->b->[a]->b
foldl2 _ z [] = z
foldl2 f z (x:xs) = foldl2 f (f z x) xs

-- Eager: 
-- foldl2 (+) 0 [1,2] -> evalua f z y (x:xs) -> aplica en la funcion
-- ((0 + 1) + 2) -> Converge

-- Lazy : 
-- foldl2 (+) 0 [1,2] -> aplica los argumentos en la funcion
-- foldl2 + (+ 0 1) [2] -> vuelve a aplicarse
-- foldl2 + (+ 1 2) [] -> vuelve a aplicarse
-- foldl2 _ 3 [] -> 3