{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-partial-fields #-}

module Repartix.Retrospectiva (
  DatosDeRetrospectiva (..),
  GastoDeRetrospectiva (..),
  ParteDeGasto (..),
  ItemDeRetrospectiva (..),
  ReclamoDeItem (..),
  CargaDeGasto (..),
  Lamina (..),
  Premio (..),
  laminasDeRetrospectiva,
) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (Day, LocalTime (..), TimeOfDay (..), UTCTime, diffDays, diffUTCTime, hoursToTimeZone, toGregorian, utcToLocalTime, utctDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Elm.Derive qualified as Elm

import Preludat
import Repartix.Core (Grupo (..), estaCongelado)
import Repartix.Deudas (Transferencia (..))
import Repartix.Moneda (Moneda)
import Repartix.Monto (Monto (..), inMonto)
import Repartix.Participante (Participante (..), ParticipanteId (..))
import Repartix.TasaDeCambio (TablaDeTasas, convertirMonto, factorEntre, tablaDeTasas)
import Repartix.ULID (ULID, ulidToInteger)

data GastoDeRetrospectiva = GastoDeRetrospectiva
  { id :: ULID
  , nombre :: Text
  , fecha :: Day
  , monto :: Monto
  , moneda :: Moneda
  }
  deriving (Show, Eq)

data ParteDeGasto = ParteDeGasto
  { gasto :: ULID
  , participante :: ParticipanteId
  , pagado :: Monto
  , consumido :: Monto
  , moneda :: Moneda
  }
  deriving (Show, Eq)

data ReclamoDeItem = ReclamoDeItem
  { participante :: ParticipanteId
  , cantidad :: Maybe Int
  }
  deriving (Show, Eq)

data ItemDeRetrospectiva = ItemDeRetrospectiva
  { gasto :: ULID
  , nombre :: Text
  , monto :: Monto
  , moneda :: Moneda
  , cantidad :: Int
  , reclamos :: [ReclamoDeItem]
  }
  deriving (Show, Eq)

data CargaDeGasto = CargaDeGasto
  { participante :: ParticipanteId
  , ocurridoAt :: UTCTime
  , esAlta :: Bool
  }
  deriving (Show, Eq)

data DatosDeRetrospectiva = DatosDeRetrospectiva
  { grupo :: Grupo
  , gastos :: [GastoDeRetrospectiva]
  , partes :: [ParteDeGasto]
  , items :: [ItemDeRetrospectiva]
  , noConsumieron :: [ParticipanteId]
  , transferencias :: [Transferencia]
  , cargas :: Maybe [CargaDeGasto]
  }
  deriving (Show, Eq)

data Premio
  = Mecenas {porcentaje :: Int}
  | Gloton {porcentaje :: Int}
  | Rayo {minutos :: Int}
  | Infaltable {gastos :: Int, total :: Int}
  | PagadorSerial {gastos :: Int}
  | GranGasto {gasto :: Text, porcentaje :: Int}
  | Equilibrista {porcentaje :: Int}
  | Pedidor {items :: Int}
  | Gourmet {item :: Text}
  | Abstemio {veces :: Int}
  | Fundador {fecha :: Day}
  | BienAcompanado {porcentaje :: Int}
  | LoboSolitario {porcentaje :: Int}
  | DuplaInseparable {gastos :: Int}
  | VueltaTriunfal {diasDeSilencio :: Int}
  | Administrador {cargas :: Int}
  | Noctambulo {cargas :: Int}
  deriving (Show, Eq, Generic)

data Lamina
  = LaminaDuracion {desde :: Day, hasta :: Day, dias :: Int}
  | LaminaGastos {cantidad :: Int, diasDistintos :: Int}
  | LaminaMesMasMovido {anio :: Int, mes :: Int, cantidad :: Int}
  | LaminaGranDia {dia :: Day, cantidad :: Int, porcentajeDelTotal :: Int}
  | LaminaParticipantes {cantidad :: Int, conCuenta :: Int}
  | LaminaRachaDeMeses {meses :: Int}
  | LaminaMonedas {monedas :: [Moneda]}
  | LaminaRepartijas {tickets :: Int, items :: Int}
  | LaminaTransferenciasSaldadas {cantidad :: Int}
  | LaminaPremio {premio :: Premio, ganadores :: [ParticipanteId]}
  | LaminaTodosIguales {participantes :: Int}
  | LaminaASaldar {pendientes :: Int}
  deriving (Show, Eq, Generic)

laminasDeRetrospectiva :: DatosDeRetrospectiva -> [Lamina]
laminasDeRetrospectiva datos =
  laminasDelGrupo datos
    <> premiosOTodosIguales
    <> maybeToList (laminaASaldar datos)
  where
    premios = premiosDe datos
    premiosOTodosIguales
      | null premios = [LaminaTodosIguales{participantes = length datos.grupo.participantes}]
      | otherwise = premios

laminasDelGrupo :: DatosDeRetrospectiva -> [Lamina]
laminasDelGrupo datos =
  catMaybes
    [ laminaDuracion datos
    , laminaGastos datos
    , laminaMesMasMovido datos
    , laminaGranDia datos
    , laminaParticipantes datos
    , laminaRachaDeMeses datos
    , laminaMonedas datos
    , laminaRepartijas datos
    , laminaTransferenciasSaldadas datos
    ]

premiosDe :: DatosDeRetrospectiva -> [Lamina]
premiosDe datos =
  catMaybes
    [ premioMecenas datos
    , premioInfaltable datos
    , premioPagadorSerial datos
    , premioGourmet datos
    , premioFundador datos
    , premioBienAcompanado datos
    , premioLoboSolitario datos
    , premioGloton datos
    , premioRayo datos
    , premioGranGasto datos
    , premioEquilibrista datos
    , premioPedidor datos
    , premioAbstemio datos
    , premioDuplaInseparable datos
    , premioVueltaTriunfal datos
    , premioAdministrador datos
    , premioNoctambulo datos
    ]

laminaDuracion :: DatosDeRetrospectiva -> Maybe Lamina
laminaDuracion datos = do
  fechas <- nonEmpty (fmap (.fecha) datos.gastos)
  let desde = minimum fechas
      hasta = maximum fechas
  pure LaminaDuracion{desde, hasta, dias = fromIntegral (diffDays hasta desde) + 1}

laminaGastos :: DatosDeRetrospectiva -> Maybe Lamina
laminaGastos datos = do
  guard (not (null datos.gastos))
  pure
    LaminaGastos
      { cantidad = length datos.gastos
      , diasDistintos = Set.size (Set.fromList (fmap (.fecha) datos.gastos))
      }

laminaMesMasMovido :: DatosDeRetrospectiva -> Maybe Lamina
laminaMesMasMovido datos = do
  let porMes = contar (fmap (mesDe . (.fecha)) datos.gastos)
  guard (Map.size porMes >= 3)
  ((anio, mes), cantidad) <- unicoMaximo (Map.toList porMes)
  guard (cantidad * 10 >= length datos.gastos * 3)
  pure LaminaMesMasMovido{anio = fromIntegral anio, mes, cantidad}

laminaGranDia :: DatosDeRetrospectiva -> Maybe Lamina
laminaGranDia datos = do
  let porDia = Map.fromListWith (<>) [(g.fecha, [g]) | g <- datos.gastos]
  guard (Map.size porDia >= 3)
  let puntaje gastosDelDia = (length gastosDelDia, totalDe gastosDelDia)
  (dia, gastosDelDia) <- maximoPor (puntaje . snd) (Map.toList porDia)
  let cantidad = length gastosDelDia
  guard (cantidad >= 3 && cantidad * 10 < length datos.gastos * 8)
  pure
    LaminaGranDia
      { dia
      , cantidad
      , porcentajeDelTotal = porcentajeDe (totalDe gastosDelDia) (totalDe datos.gastos)
      }
  where
    tabla = tablaDelGrupo datos
    totalDe gs = sum (mapMaybe (\g -> enMonedaDelGrupo tabla g.moneda g.monto) gs)

laminaParticipantes :: DatosDeRetrospectiva -> Maybe Lamina
laminaParticipantes datos = do
  let participantes = datos.grupo.participantes
  guard (length participantes >= 4)
  pure
    LaminaParticipantes
      { cantidad = length participantes
      , conCuenta = length (filter (\p -> isJust p.user) participantes)
      }

laminaRachaDeMeses :: DatosDeRetrospectiva -> Maybe Lamina
laminaRachaDeMeses datos = do
  let meses = Set.toAscList (Set.fromList (fmap (indiceDeMes . mesDe . (.fecha)) datos.gastos))
      racha = rachaMasLarga meses
  guard (racha >= 3)
  pure LaminaRachaDeMeses{meses = racha}
  where
    indiceDeMes (anio, mes) = anio * 12 + fromIntegral mes

laminaMonedas :: DatosDeRetrospectiva -> Maybe Lamina
laminaMonedas datos = do
  let monedas = ordNub (fmap (.moneda) datos.gastos)
  guard (length monedas >= 2)
  pure LaminaMonedas{monedas}

laminaRepartijas :: DatosDeRetrospectiva -> Maybe Lamina
laminaRepartijas datos = do
  guard (not (null datos.items))
  pure
    LaminaRepartijas
      { tickets = Set.size (Set.fromList (fmap (.gasto) datos.items))
      , items = length datos.items
      }

laminaTransferenciasSaldadas :: DatosDeRetrospectiva -> Maybe Lamina
laminaTransferenciasSaldadas datos = do
  let saldadas = filter (isJust . (.saldadaAt)) datos.transferencias
  guard (not (null saldadas))
  pure LaminaTransferenciasSaldadas{cantidad = length saldadas}

laminaASaldar :: DatosDeRetrospectiva -> Maybe Lamina
laminaASaldar datos = do
  guard (estaCongelado datos.grupo)
  let pendientes = length (filter (isNothing . (.saldadaAt)) datos.transferencias)
  guard (pendientes >= 1)
  pure LaminaASaldar{pendientes}

premioMecenas :: DatosDeRetrospectiva -> Maybe Lamina
premioMecenas datos = do
  let pagado = sumaPorParticipante datos (\p -> p.pagado) (const True)
  ganadores <- mejores Mayor datos pagado
  pure $ premio ganadores Mecenas{porcentaje = porcentajeDeGanadores ganadores pagado}

premioGloton :: DatosDeRetrospectiva -> Maybe Lamina
premioGloton datos = do
  let consumido = sumaPorParticipante datos (\p -> p.consumido) (const True)
  ganadores <- mejores Mayor datos consumido
  pure $ premio ganadores Gloton{porcentaje = porcentajeDeGanadores ganadores consumido}

premioInfaltable :: DatosDeRetrospectiva -> Maybe Lamina
premioInfaltable datos = do
  let presencias = contarPorParticipante [p.participante | p <- datos.partes, p.consumido > 0]
      total = length datos.gastos
  guard (any (< total) (Map.elems (completarConCeros datos presencias)))
  ganadores <- mejores Mayor datos (fmap fromIntegral presencias)
  pure $ premio ganadores Infaltable{gastos = maxDe ganadores presencias, total}

premioPagadorSerial :: DatosDeRetrospectiva -> Maybe Lamina
premioPagadorSerial datos = do
  let pagos = contarPorParticipante [p.participante | p <- datos.partes, p.pagado > 0]
  guard (Map.size pagos >= 2)
  ganadores <- mejores Mayor datos (fmap fromIntegral pagos)
  pure $ premio ganadores PagadorSerial{gastos = maxDe ganadores pagos}

premioGranGasto :: DatosDeRetrospectiva -> Maybe Lamina
premioGranGasto datos = do
  guard (length datos.gastos >= 5)
  let tabla = tablaDelGrupo datos
      convertidos = mapMaybe (\g -> (g,) <$> enMonedaDelGrupo tabla g.moneda g.monto) datos.gastos
  (gasto, monto) <- maximoPor snd convertidos
  let pagadores = [(p.participante, p.pagado) | p <- datos.partes, p.gasto == gasto.id, p.pagado > 0]
  (pagador, _) <- maximoPor snd pagadores
  pure
    $ premio
      [pagador]
      GranGasto
        { gasto = gasto.nombre
        , porcentaje = porcentajeDe monto (sum (fmap snd convertidos))
        }

premioEquilibrista :: DatosDeRetrospectiva -> Maybe Lamina
premioEquilibrista datos = do
  let pagado = sumaPorParticipante datos (\p -> p.pagado) (const True)
      consumido = sumaPorParticipante datos (\p -> p.consumido) (const True)
      relativas = Map.intersectionWith (\c p -> abs (p - c) / c) (Map.filter (> 0) consumido) (Map.filter (> 0) pagado)
  guard (Map.size (Map.filter (> 0) consumido) >= 3)
  ganadores <- mejores Menor datos relativas
  guard (all (\g -> maybe False (<= 1 / 5) (Map.lookup g relativas)) ganadores)
  pure $ premio ganadores Equilibrista{porcentaje = maybe 0 (round . (* 100)) (head ganadores >>= (`Map.lookup` relativas))}

premioPedidor :: DatosDeRetrospectiva -> Maybe Lamina
premioPedidor datos = do
  let reclamos = concatMap (.reclamos) datos.items
      unidades = Map.fromListWith (+) [(r.participante, fromMaybe 1 r.cantidad) | r <- reclamos]
  guard (any (\i -> length i.reclamos >= 2) datos.items)
  ganadores <- mejores Mayor datos (fmap fromIntegral unidades)
  pure $ premio ganadores Pedidor{items = maxDe ganadores unidades}

premioGourmet :: DatosDeRetrospectiva -> Maybe Lamina
premioGourmet datos = do
  let tabla = tablaDelGrupo datos
      reclamados = filter (not . null . (.reclamos)) datos.items
      precioUnitario i = (/ fromIntegral (max 1 i.cantidad)) <$> enMonedaDelGrupo tabla i.moneda i.monto
  (item, _) <- maximoPor snd (mapMaybe (\i -> (i,) <$> precioUnitario i) reclamados)
  let ganadores = ordNub (fmap (.participante) item.reclamos)
  guard (length ganadores <= 2 && not (esMasDeLaMitad datos ganadores))
  pure $ premio ganadores Gourmet{item = item.nombre}

premioAbstemio :: DatosDeRetrospectiva -> Maybe Lamina
premioAbstemio datos = do
  guard (length datos.noConsumieron >= 2)
  let veces = contarPorParticipante datos.noConsumieron
  ganadores <- mejores Mayor datos (fmap fromIntegral veces)
  pure $ premio ganadores Abstemio{veces = maxDe ganadores veces}

premioFundador :: DatosDeRetrospectiva -> Maybe Lamina
premioFundador datos = do
  participantes <- nonEmpty datos.grupo.participantes
  let alta p = momentoDe p.id
      fundador = minimumBy (comparing alta) participantes
      creacion = momentoDe datos.grupo.id
  guard (any (\p -> diffUTCTime (alta p) creacion >= 86400) participantes)
  pure $ premio [ParticipanteId fundador.id] Fundador{fecha = utctDay creacion}

premioBienAcompanado :: DatosDeRetrospectiva -> Maybe Lamina
premioBienAcompanado datos = do
  proporciones <- proporcionesCompartidas datos
  ganadores <- mejoresPorcentaje Mayor datos proporciones
  ganador <- head ganadores
  pure $ premio ganadores BienAcompanado{porcentaje = maybe 0 (round . (* 100)) (Map.lookup ganador proporciones)}

premioLoboSolitario :: DatosDeRetrospectiva -> Maybe Lamina
premioLoboSolitario datos = do
  proporciones <- proporcionesCompartidas datos
  ganadores <- mejoresPorcentaje Menor datos proporciones
  ganador <- head ganadores
  pure $ premio ganadores LoboSolitario{porcentaje = maybe 0 (\p -> round ((1 - p) * 100)) (Map.lookup ganador proporciones)}

proporcionesCompartidas :: DatosDeRetrospectiva -> Maybe (Map ParticipanteId Rational)
proporcionesCompartidas datos = do
  guard (length (itemsCompartidos datos) >= 3)
  let consumos = consumoEnItems datos
      promedio = sum (fmap fst (Map.elems consumos)) / fromIntegral (max 1 (Map.size consumos))
      candidatos = Map.filter (\(total, _) -> total > 0 && total * 2 >= promedio) consumos
  pure (fmap (\(total, compartido) -> compartido / total) candidatos)

consumoEnItems :: DatosDeRetrospectiva -> Map ParticipanteId (Rational, Rational)
consumoEnItems datos =
  Map.fromListWith
    (\(t1, c1) (t2, c2) -> (t1 + t2, c1 + c2))
    [ (r.participante, (parte, if esCompartido then parte else 0))
    | i <- datos.items
    , Just monto <- [enMonedaDelGrupo tabla i.moneda i.monto]
    , monto > 0
    , let participativos = ordNub [r.participante | r <- i.reclamos, isNothing r.cantidad]
          esCompartido = length participativos >= 2
    , r <- i.reclamos
    , let parte = case r.cantidad of
            Nothing -> monto / fromIntegral (max 1 (length participativos))
            Just unidades -> monto * fromIntegral unidades / fromIntegral (max 1 i.cantidad)
    ]
  where
    tabla = tablaDelGrupo datos

premioRayo :: DatosDeRetrospectiva -> Maybe Lamina
premioRayo datos = do
  let demoras =
        Map.fromListWith
          (<>)
          [ (t.from, [toRational (diffUTCTime saldadaAt (momentoDe t.id))])
          | t <- datos.transferencias
          , Just saldadaAt <- [t.saldadaAt]
          ]
      promedios = fmap (\ds -> sum ds / fromIntegral (length ds)) demoras
  guard (Map.size promedios >= 2)
  ganadores <- mejores Menor datos promedios
  ganador <- head ganadores
  pure $ premio ganadores Rayo{minutos = maybe 0 (\s -> round (s / 60)) (Map.lookup ganador promedios)}

premioDuplaInseparable :: DatosDeRetrospectiva -> Maybe Lamina
premioDuplaInseparable datos = do
  guard (length datos.grupo.participantes >= 4)
  let presentesPorGasto = Map.fromListWith (<>) [(p.gasto, [p.participante]) | p <- datos.partes, p.consumido > 0]
      duplas = contar [(a, b) | presentes <- Map.elems presentesPorGasto, let ps = sort (ordNub presentes), a <- ps, b <- ps, a < b]
  ((a, b), juntos) <- unicoMaximoConMargen (Map.toList duplas)
  guard (juntos * 10 >= length datos.gastos * 3)
  guard (juntos < length datos.gastos)
  pure $ premio [a, b] DuplaInseparable{gastos = juntos}

premioVueltaTriunfal :: DatosDeRetrospectiva -> Maybe Lamina
premioVueltaTriunfal datos = do
  let fechaDe = Map.fromList [(g.id, g.fecha) | g <- datos.gastos]
      fechasPor =
        Map.fromListWith
          (<>)
          [ (p.participante, [fecha])
          | p <- datos.partes
          , p.pagado > 0 || p.consumido > 0
          , Just fecha <- [Map.lookup p.gasto fechaDe]
          ]
      vuelta fechas =
        let ordenadas = Set.toAscList (Set.fromList fechas)
            saltos = [(diffDays b a, length (filter (>= b) ordenadas)) | (a, b) <- zip ordenadas (drop 1 ordenadas)]
        in maximumBy (comparing fst) <$> nonEmpty [s | s@(dias, despues) <- saltos, dias >= 30, despues >= 2]
      vueltas = Map.mapMaybe vuelta fechasPor
  ganadores <- mejores Mayor datos (fmap (fromIntegral . fst) vueltas)
  ganador <- head ganadores
  pure $ premio ganadores VueltaTriunfal{diasDeSilencio = maybe 0 (fromIntegral . fst) (Map.lookup ganador vueltas)}

premioAdministrador :: DatosDeRetrospectiva -> Maybe Lamina
premioAdministrador datos = do
  cargas <- datos.cargas
  let porParticipante = contarPorParticipante (fmap (.participante) cargas)
  guard (Map.size porParticipante >= 2)
  ganadores <- mejores Mayor datos (fmap fromIntegral porParticipante)
  pure $ premio ganadores Administrador{cargas = maxDe ganadores porParticipante}

premioNoctambulo :: DatosDeRetrospectiva -> Maybe Lamina
premioNoctambulo datos = do
  cargas <- datos.cargas
  let deMadrugada = [c.participante | c <- cargas, c.esAlta, esDeMadrugada c.ocurridoAt]
  guard (length deMadrugada >= 3)
  let porParticipante = contarPorParticipante deMadrugada
  ganadores <- mejores Mayor datos (fmap fromIntegral porParticipante)
  pure $ premio ganadores Noctambulo{cargas = maxDe ganadores porParticipante}
  where
    esDeMadrugada momento =
      let hora = todHour (localTimeOfDay (utcToLocalTime (hoursToTimeZone -3) momento))
      in hora < 6

premio :: [ParticipanteId] -> Premio -> Lamina
premio ganadores p = LaminaPremio{premio = p, ganadores}

data Orden = Mayor | Menor

mejores :: Orden -> DatosDeRetrospectiva -> Map ParticipanteId Rational -> Maybe [ParticipanteId]
mejores orden = mejoresCon orden dentroDelDiezPorciento
  where
    dentroDelDiezPorciento mejor puntaje = case orden of
      Mayor -> puntaje * 10 >= mejor * 9
      Menor -> puntaje * 10 <= mejor * 11

mejoresPorcentaje :: Orden -> DatosDeRetrospectiva -> Map ParticipanteId Rational -> Maybe [ParticipanteId]
mejoresPorcentaje orden datos proporciones =
  mejoresCon orden (==) datos (fmap (\p -> toRational (round (p * 100) :: Integer)) proporciones)

mejoresCon :: Orden -> (Rational -> Rational -> Bool) -> DatosDeRetrospectiva -> Map ParticipanteId Rational -> Maybe [ParticipanteId]
mejoresCon orden empata datos puntajes = do
  let candidatos = Map.toList puntajes
  (_, mejor) <- case orden of
    Mayor -> maximoPor snd candidatos
    Menor -> minimoPor snd candidatos
  let ganadores = fmap fst (filter (empata mejor . snd) candidatos)
  case orden of
    Mayor -> guard (mejor > 0)
    Menor -> pure ()
  guard (length ganadores <= 2)
  guard (not (esMasDeLaMitad datos ganadores))
  guard (length candidatos > length ganadores)
  pure ganadores

esMasDeLaMitad :: DatosDeRetrospectiva -> [a] -> Bool
esMasDeLaMitad datos ganadores =
  length ganadores > 1 && length ganadores * 2 > length datos.grupo.participantes

itemsCompartidos :: DatosDeRetrospectiva -> [ItemDeRetrospectiva]
itemsCompartidos datos =
  filter
    (\i -> length (ordNub [r.participante | r <- i.reclamos, isNothing r.cantidad]) >= 2)
    datos.items

sumaPorParticipante :: DatosDeRetrospectiva -> (ParteDeGasto -> Monto) -> (ParteDeGasto -> Bool) -> Map ParticipanteId Rational
sumaPorParticipante datos valor incluir =
  let tabla = tablaDelGrupo datos
  in Map.fromListWith
       (+)
       [ (p.participante, convertido)
       | p <- datos.partes
       , incluir p
       , Just convertido <- [enMonedaDelGrupo tabla p.moneda (valor p)]
       ]

porcentajeDeGanadores :: [ParticipanteId] -> Map ParticipanteId Rational -> Int
porcentajeDeGanadores ganadores valores =
  porcentajeDe
    (maybe 0 identity (head ganadores >>= (`Map.lookup` valores)))
    (sum (Map.elems valores))

porcentajeDe :: Rational -> Rational -> Int
porcentajeDe parte total
  | total <= 0 = 0
  | otherwise = round (parte * 100 / total)

maxDe :: [ParticipanteId] -> Map ParticipanteId Int -> Int
maxDe ganadores valores = fromMaybe 0 (maximumMay (mapMaybe (`Map.lookup` valores) ganadores))

contar :: (Ord k) => [k] -> Map k Int
contar ks = Map.fromListWith (+) [(k, 1) | k <- ks]

contarPorParticipante :: [ParticipanteId] -> Map ParticipanteId Int
contarPorParticipante = contar

completarConCeros :: DatosDeRetrospectiva -> Map ParticipanteId Int -> Map ParticipanteId Int
completarConCeros datos valores =
  Map.union valores (Map.fromList [(ParticipanteId p.id, 0) | p <- datos.grupo.participantes])

unicoMaximo :: (Ord v) => [(k, v)] -> Maybe (k, v)
unicoMaximo pares = do
  (k, v) <- maximoPor snd pares
  guard (length (filter ((== v) . snd) pares) == 1)
  pure (k, v)

unicoMaximoConMargen :: [(k, Int)] -> Maybe (k, Int)
unicoMaximoConMargen pares = do
  (k, v) <- maximoPor snd pares
  guard (v > 0)
  guard (length (filter (\(_, otro) -> otro * 10 >= v * 9) pares) == 1)
  pure (k, v)

maximoPor :: (Ord b) => (a -> b) -> [a] -> Maybe a
maximoPor f xs = maximumBy (comparing f) <$> nonEmpty xs

minimoPor :: (Ord b) => (a -> b) -> [a] -> Maybe a
minimoPor f xs = minimumBy (comparing f) <$> nonEmpty xs

rachaMasLarga :: [Integer] -> Int
rachaMasLarga [] = 0
rachaMasLarga (x : xs) = go 1 1 x xs
  where
    go mejor _ _ [] = mejor
    go mejor actual anterior (y : ys)
      | y == anterior + 1 = go (max mejor (actual + 1)) (actual + 1) y ys
      | otherwise = go mejor 1 y ys

mesDe :: Day -> (Integer, Int)
mesDe dia = let (anio, mes, _) = toGregorian dia in (anio, mes)

momentoDe :: ULID -> UTCTime
momentoDe ulid =
  posixSecondsToUTCTime (fromInteger (ulidToInteger ulid `shiftR` 80) / 1000)

tablaDelGrupo :: DatosDeRetrospectiva -> TablaDeTasas
tablaDelGrupo datos = tablaDeTasas datos.grupo.monedaPorDefecto datos.grupo.tasasDeCambio

enMonedaDelGrupo :: TablaDeTasas -> Moneda -> Monto -> Maybe Rational
enMonedaDelGrupo tabla moneda monto = do
  factor <- factorEntre tabla moneda
  pure (toRational (inMonto (convertirMonto factor monto)))

Elm.deriveBoth Elm.defaultOptions ''Premio
Elm.deriveBoth Elm.defaultOptions ''Lamina
