-- Un centro de alertas climáticas recibe mediciones de estaciones (temperatura, humedad y viento). Se quiere un programa funcional en Haskell que limpie datos, combine reglas y genere un reporte
-- simple de alertas por estación/zona. No se permite usar error ni excepciones: todo debe modelarse con tipos y funciones.


-- A. Definir tipos para:

-- Zona (por ejemplo, un String o newtype).
-- Estación con id, nombre y zona.
-- Medición con estación, timestamp simple (un Int o newtype), temperatura, humedad y viento.
-- Severidad con cuatro niveles(porejemplo:SinAlerta | Preventiva | Alerta | Emergencia).
-- Motivo como tipo algebraico(por ejemplo:CalorExtremo, VientoFuerte, DatosSospechosos String).
-- Un tipo para el resultado de evaluar una medición: severidad + lista de motivos

data Zona = Zona {
    nombreZona :: String
} deriving Show

data Estacion = Estacion {
    idE :: Int
    , nombreE :: String
    , zona :: Zona
} deriving Show

data Medicion = Medicion {
    estacion :: Estacion
    , timeStamp :: Int
    , temperatura :: Float
    , humedad :: Float
    , viento :: Float
} deriving Show

data Severidad = SinAlerta | Preventiva | Alerta | Emergencia deriving (Show, Eq, Ord)

data Motivo = FrenteFrio | CalorExtremo | VientoFuerte | MuchaHumedad | LluviaFuerte | Granizo |DatosSospechosos String deriving (Show,Eq)

data EvaluarMedicion = EvaluarMedicion {
    severidad :: Severidad
    , motivos :: [Motivo]
} deriving Show

-- B. Cargar (o proponer) 8–10 mediciones de ejemplo que incluyan: mediciones duplicadas (misma estación y timestamp), humedad fuera de 0–100, viento negativo, 
-- temperatura extrema y al menos dos zonas distintas.

medicion1 :: Medicion
medicion1 = (Medicion (Estacion 01 "Estacion 1" (Zona "Zona1")) 1699027592 34.9 45.7 12.4)

medicion2 :: Medicion
medicion2 = (Medicion (Estacion 01 "Estacion 1" (Zona "Zona1")) 1699027592 34.3 45.2 12.0)

medicion3 :: Medicion
medicion3 = (Medicion (Estacion 03 "Estacion 2" (Zona "Zona3")) 1699027593 42.3 46.1 12.4)

medicion4 :: Medicion
medicion4 = (Medicion (Estacion 04 "Estacion 3" (Zona "Zona1")) 1699023592 31.9 41.0 12.3)

medicion5 :: Medicion
medicion5 = (Medicion (Estacion 05 "Estacion 4" (Zona "Zona4")) 1009027592 23.9 32.7 8.4)

medicion6 :: Medicion
medicion6 = (Medicion (Estacion 06 "Estacion 5" (Zona "Zona2")) 1699024592 31.0 29.0 14.0)

medicion7 :: Medicion
medicion7 = (Medicion (Estacion 07 "Estacion 6" (Zona "Zona3")) 1699117592 11.4 120 12.4)

medicion8 :: Medicion
medicion8 = (Medicion (Estacion 08 "Estacion 7" (Zona "Zona5")) 1699027534 5.0 13.8 (-10.0))

medicion9 :: Medicion
medicion9 = (Medicion (Estacion 09 "Estacion 8" (Zona "Zona6")) 1699088592 15.8 23.6 4.9)

-- C. Implementar una función que, dada una medición, devuelva un resultado de “validación” (sin eliminar la medición), marcando como Preventiva si hay datos sospechosos y agregando motivos
-- por cada problema detectado. Rango sugerido (configurable): temperatura entre-10 y 55, humedad 0–100, viento ≥ 0. La idea es que una medición puede ser “válida” (SinAlerta por datos) o
-- “sospechosa” (Preventiva por datos), pero siempre se conserva.

validarMedicion :: Medicion -> EvaluarMedicion
validarMedicion (Medicion _ _ temp hum viento) =
      EvaluarMedicion severidadFinal motivosFinales
    where
        motivosFinales = motivosTemp ++ motivosHum ++ motivosViento

        motivosTemp
            | temp < (-10) || temp > 55 = [DatosSospechosos "Temperatura fuera de rango"]
            | otherwise = []

        motivosHum
            | hum < 0 || hum > 100 = [DatosSospechosos "Humedad fuera de rango"]
            | otherwise = []

        motivosViento
            | viento < 0 = [DatosSospechosos "Viento fuera de rango"]
            | otherwise = []

        severidadFinal
            | null motivosFinales = SinAlerta
            | otherwise = Preventiva

-- D. Luego, implementar una función que elimine duplicados por clave (idEstacion, timestamp) quedándose
-- con la medición “más confiable”: definir y justificar un criterio (por ejemplo, la que tenga
-- menos motivos de datos sospechosos; si empatan, quedarse con la primera o la última).

masConfiable :: [Medicion] -> Medicion
masConfiable [m] = m
masConfiable (m1:m2:ms)
    | problemas m1 > problemas m2 = masConfiable (m2:ms)
    | otherwise = masConfiable (m1:ms)
    where
        problemas = length.motivos.validarMedicion 

buscarIguales :: Medicion -> [Medicion] -> [Medicion]
buscarIguales _ [] = []
buscarIguales _ [m] = [m]
buscarIguales m (m1:ms)
    | mismoGrupo m m1 = m1 : buscarIguales m ms
    | otherwise = buscarIguales m ms
    where
    mismoGrupo a b =
        idE (estacion a) == idE (estacion b) &&
        timeStamp a == timeStamp b

verificarIDTimestamp :: [Medicion] -> [Medicion]
verificarIDTimestamp [] = []
verificarIDTimestamp (m:ms) = m : buscarIguales m ms

eliminarDuplicados :: [Medicion] -> [Medicion]
eliminarDuplicados [] = []
eliminarDuplicados [x] = [x]
eliminarDuplicados listaMediciones@(x1:x2:xs) = [masConfiable (verificarIDTimestamp (listaMediciones))] ++ eliminarDuplicados xs

-- E. Definir el tipo Regla como una función que recibe una Medicion y devuelve un resultado (severidad+motivos). Implementar al menos tres reglas:
-- Regla de calor: sube la severidad según temperatura y humedad (por ejemplo: si temp≥40 y
-- hum≥40 ⇒Emergencia; si temp≥35 y hum≥35 ⇒ Alerta; si temp≥33 ⇒ Preventiva; si no ⇒
-- SinAlerta). Los umbrales pueden variar, pero deben quedar claros.

type Regla = (Medicion -> EvaluarMedicion)

reglaCalor :: Regla
reglaCalor m
    | temperatura m >= 40 && humedad m >= 40 = EvaluarMedicion Emergencia [CalorExtremo]
    | temperatura m >= 35 && humedad m >= 35 = EvaluarMedicion Alerta [MuchaHumedad]
    | temperatura m >= 33 = EvaluarMedicion Preventiva [CalorExtremo]
    | otherwise = EvaluarMedicion SinAlerta []

-- Regla de viento: sube la severidad según viento (por ejemplo: ≥ 90 Emergencia, ≥ 70 Alerta, ≥50 Preventiva).

reglaViento :: Regla
reglaViento m
    | viento m >= 90 = EvaluarMedicion Emergencia [VientoFuerte]
    | viento m >= 70 = EvaluarMedicion Alerta [VientoFuerte]
    | viento m >= 50 = EvaluarMedicion Preventiva [VientoFuerte]
    | otherwise = EvaluarMedicion SinAlerta []

-- Regla de datos: usa la validación del punto (3) para aportar Preventiva y motivos si hay inconsistencias.
reglaDatos :: Regla
reglaDatos m = validarMedicion m

-- F. Ahora, definir un combinador combinarReglas :: [Regla]->Regla que aplique todas las reglas
-- a una medición y produzca un único resultado final, eligiendo la severidad más alta y juntando
-- motivos sin repetir. Justificar el criterio para “peor severidad” y cómo se evitan duplicados en los motivos.

pertenece :: Eq a => a -> [a] -> Bool
pertenece _ [] = False
pertenece e (x:xs)
    | x == e = True
    | otherwise = pertenece e xs

eliminarRepetidos :: Eq a => [a] -> [a]
eliminarRepetidos [] = []
eliminarRepetidos (x:xs)
    | pertenece x xs = eliminarRepetidos xs
    | otherwise = x : eliminarRepetidos xs

juntarMotivos :: [EvaluarMedicion] -> [Motivo]
juntarMotivos [] = []
juntarMotivos (x:xs) = motivos x ++ juntarMotivos xs

aplicarReglas :: [Regla] -> Medicion -> [EvaluarMedicion]
aplicarReglas [] _ = []
aplicarReglas (x:xs) m = x m : aplicarReglas xs m

combinarReglas :: [Regla] -> Regla
combinarReglas reglas medicion = EvaluarMedicion peorSeveridad motivosJuntos
    where
        reglaAplicada = aplicarReglas reglas medicion

        peorSeveridad = Emergencia

        motivosJuntos = (eliminarRepetidos.juntarMotivos) reglaAplicada 

--  Definir generarReporte :: [Medicion]->Reporte (se puede definir Reporte como una lista de ítems) que:
-- deduplique las mediciones, evalúe el motor de reglas en cada medición,
-- agrupe por zona (o, al menos, incluya la zona en cada ítem), ordene el resultado por severidad descendente (Emergencia primero) y, si empatan, por id de estación,
-- incluya, para cada estación: severidad final, motivos y cuántas mediciones “sospechosas” tuvo esa estación (según la validación del punto 3) dentro del conjunto deduplicado

data ItemReporte = ItemReporte {
    estacionR :: Estacion
    , zonaR :: Zona
    , severidadR :: Severidad
    , motivosR :: [Motivo]
    , medSospechosa :: Int
} deriving Show

type Reporte = [ItemReporte]

--generarReporte :: [Medicion] -> Reporte

