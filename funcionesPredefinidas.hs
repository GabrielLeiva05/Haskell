-- 3.5. Funciones predefinidas

-- Ejercicio 3.21. Teniendo en cuenta la definición de la función predefinida foldr:
-- ghci> :t foldr
-- foldr ::Foldable t =>(a->b->b)->b->t a->b

--Redefinir (sin usar las predefinidas equivalentes):

-- A. la suma de una lista de enteros

sumaLista :: (Foldable t, Num a) => t a -> a
sumaLista = foldr (\x -> \y -> x + y) 0

-- B. el producto de una lista de enteros

productoLista :: (Foldable t, Num a) => t a -> a
productoLista = foldr (\x -> \y -> x * y) 1

-- C. la longitud de una lista

longLista :: (Foldable t, Ord a) => t a -> Int
longLista = foldr (\x -> \y -> 1 + y) 0

-- Ejercicio 3.22. Teniendo en cuenta las siguientes funciones predefinidas en Haskell:
-- map ::(a->b)->[a]->[b]
-- filter ::(a->Bool)->[a]->[a]
-- takeWhile ::(a->Bool)->[a]->[a]
-- dropWhile ::(a->Bool)->[a]->[a]
-- iterate ::(a->a)->a->[a]
-- zipWith ::(a->b->c)->[a]->[b]->[c]

-- Definir las siguientes funciones de alto orden:

-- A. Función que toma una lista y otra función, aplica la función a cada elemento y devuelve la nueva lista.

funcionAlElemento :: (a -> b) -> [a] -> [b]
funcionAlElemento f = map (\x -> f x)

-- B. Filtrar los números de una lista que sean menores que 5

menoresQueCinco :: (Ord a, Num a) => [a] -> [a]
menoresQueCinco = filter (<5)

-- C. Función que multiplique todos los elementos mayores que 0.

mulMayorCero :: (Ord a, Num a) => [a] -> a
mulMayorCero  = productoLista.filter (>0)

-- D. concatenaLL yss: concatena una lista de listas.

concatenaLL :: (Foldable t, Ord a) => t [a] -> [a]
concatenaLL = foldr (\x -> \y -> x ++ y) []

-- E. filtraUno f cond xs: aplica f a los elementos de xs que cumplen cond.

filtraUno :: (a -> b) -> (a -> Bool) -> [a] -> [b]
filtraUno f cond lista@(x:xs) = [f e | e <- lista, cond e]