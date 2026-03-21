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

