-- 3.4. Inferencia de tipos
-- Ejercicio3.20. Inferir,de ser posible, los tipos de las siguientes funciones, y explicar cómo trabaja cada una y cómo se infieren los tipos.

suma x y =x + y

-- suma trabaja con el operador (+) el cual tiene como firma: (+) :: Num a => a -> a -> a.
-- Por ende, los dos valores de entrada deben ser del mismo tipo siempre y cuando pertenezca el typeclass Num.
-- Así, inferimos que suma recibe dos argumentos del mismo tipo que pertenece a Num y devuelve un valor
-- que coincide con el tipo de los valores de entrada

impar = not. even

-- el cuerpo de impar tiene una composicion de funciones donde primero se realiza even y luego not.
-- even es una funcion la cual le ingresa un entero y determina si es par con un tipo bool. Su firma es: even :: Integral a => a -> Bool
-- not es una funcion la cual le ingresa un Bool y devuelve un Bool. Su firma es: not :: Bool -> Bool
-- Por ende podemos inferir que impar recibirá un tipo entero y devolverá un bool. impar :: Integer -> Bool

square :: Num a => a -> a
square x = x * x

modulus = sqrt. sum . map square

-- modulus es una funcion en la cual el cuerpo hay una composicion de funciones. Primero se realiza square
-- a la cual le ingresa un numero que pertenezca a la typeclass Num y retorna un tipo del mismo que ingresa. Se encarga de elevar al cuadrado un numero.
-- Su firma es: square :: Num a => a -> a.
-- luego se realiza map, la cual recibe una función y una lista y devuelve otra lista. Su firma es: map :: (a -> b) -> [a] -> [b]
-- podemos observar que si la funcion recibe un tipo a y devuelve un tipo b, el otro dato input debe ser una lista de tipos a y devolver una lista de tipos b.
-- Luego se realiza sum. Recibe una estructura contenedora con algún tipo numerico perteneciente a Num y devuelve la suma de esos elementos mediante un tipo Num a.
-- Su firma es: sum :: (Foldable t, Num a) => t a -> a.
-- Por ultimo sqrt se encarga de sacar raiz cuadrada al numero correspondiente. Ingresa un valor y devuelve otro del mismo tipo. Su firma es: sqrt :: Floating a => a -> a

factorial 0 =1
factorial n =n * factorial (n-1)

-- factorial es una funcion recursiva la cual ingresa un numero y devuelve su factorial. cuando n sea 0 devuelve 1 y empieza a resolver recursivamente el stack.
-- su firma es: factorial :: (Eq t, Num t) => t -> t

dosVeces f x= f (f x)

-- dosVeces recibe una funcion y un valor y devuelve un valor. La firma es: dosVeces :: (t -> t) -> t -> t. 
-- Vemos que se recibe una funcion que recibe y devuelve el mismo tipo, al igual que el otro input.
-- La funcion se aplica dos veces. la primera es la funcion con el valor y luego ese valor que retorna sobre la funcion de nuevo.

incLista [] =[]
incLista (x:xs) =(x + 1) : incLista xs

-- incLista es una funcion recursiva que se encarga de incrementar en uno cada valor de la lista correspondiente.
-- los valores de la lista ingresante deben pertenecer al typeclass Num y devolverá una lista del mismo tipo con los valores incrementados en 1.
-- su firma es: incLista :: Num a => [a] -> [a]

dosVecesL xs =map (*2) xs

-- dosVecesL es una funcion que recibe una lista de numeros pertenecientes al typeclass Num y devuelve otra lista que contiene el mismo tipo.
-- En el cuerpo observamos que se utiliza map que es una funcion que recibe una funcion (a->b) y un tipo a y devuelve un b.
-- En este caso cada elemento de la lista se multiplicara por 2. Retornando una lista con los elementos multiplicados por dos.
-- Por ende la firma de dosVecesL es : dosVecesL :: Num b => [b] -> [b]

sumaBis xs ys= zipWith (+) xs ys

-- sumaBis es una funcion que le ingresan dos listas con contenido numerico pertenecientes a typeclass Num. Ambas listas deben ser del mismo tipo pero pertenecientes a Num.
-- El cuerpo de la funcion se encarga de sumar los elementos del mismo indice de las dos listas y devolver una lista con esos elementos sumados.
-- zipWith recibe una funcion y dos listas y devuelve una lista. Su firma es: zipWith :: (a -> b -> c) -> [a] -> [b] -> [c].
-- vemos que en este caso (+) recibe dos valores y retorna uno por lo que coincide con la funcion que recibe zipWith y dos listas de ese tipo.
-- Por ende la firma es: sumaBis :: Num c => [c] -> [c] -> [c]

fc = \a->(\b->2 * a + b)

-- fc es una funcion a la cual le ingresan dos valores enteros  y el cuerpo de la funcion fc es una abstraccion lambda.
-- dice que resolvera 2 * el primer valor + el segundo valor ingresado. 
-- Por ende la firma es: fc :: Integer -> Integer -> Integer

f x m z =(head m) > (map (\n->n x) z)

-- f es una funcion que recibe un valor entero x, una lista de sublistas y una lista de funciones y devuelve un booleano.
-- (map (\n->n x) z) se encarga de al valor ingresado x aplicarle las funciones que se le pasan como lista en z, devolviendo
-- una lista con la cantidad de funciones de z aplicada a x.
-- Luego (head m), sabemos que m es una lista de sublistas, por lo que head agarra la primera sublista.
-- Para poder hacer una comparacion (>) sabemos que la lista m debe ser de un tipo perteneciente a typeclass ord y 
-- la lista de funciones deben devolver el mismo tipo perteneciente a ord para poder hacer las comparaciones.
-- Se hace la comparacion y se determina True o False
-- Por ende, la firma es: f :: Ord b => t -> [[b]] -> [t -> b] -> Bool.