module Repartix.RetrospectivaSpec (
  spec,
) where

import Data.Time (UTCTime (..), fromGregorian)
import Protolude
import Test.Hspec

import Repartix
import Repartix.Retrospectiva

spec :: Spec
spec = describe "laminasDeRetrospectiva" $ do
  it "le da el Mecenas a quien puso claramente más plata" $
    premiosDe (datosCon [gasto 1 [(ana, 100, 25), (beto, 0, 25), (caro, 0, 25), (dani, 0, 25)], gasto 2 [(beto, 40, 10), (ana, 0, 10), (caro, 0, 10), (dani, 0, 10)]])
      `shouldContain` [LaminaPremio{premio = Mecenas{porcentaje = 71}, ganadores = [ana]}]

  it "muestra a los dos ganadores cuando quedan a menos de un 10%" $
    premiosDe (datosCon [gasto 1 [(ana, 100, 25), (beto, 0, 25), (caro, 0, 25), (dani, 0, 25)], gasto 2 [(beto, 95, 25), (ana, 0, 25), (caro, 0, 25), (dani, 0, 25)]])
      `shouldContain` [LaminaPremio{premio = Mecenas{porcentaje = 51}, ganadores = [ana, beto]}]

  it "saltea un premio cuando empata más de la mitad del grupo" $
    filter esGloton (premiosDe (datosCon [gasto 1 [(ana, 100, 25), (beto, 0, 25), (caro, 0, 25), (dani, 0, 25)]]))
      `shouldBe` []

  it "muestra Todos iguales cuando ningún premio tiene ganador" $
    laminasDeRetrospectiva (datosCon [])
      `shouldContain` [LaminaTodosIguales{participantes = 4}]

  it "pide saldar solo si el grupo está congelado y quedan transferencias pendientes" $ do
    let pendiente = Transferencia{id = ulid 50, from = beto, to = ana, monto = 10, moneda = ARS, saldadaAt = Nothing}
        abierto = (datosCon []){transferencias = [pendiente]}
        congelado = abierto{grupo = (abierto.grupo){congeladoAt = Just momento}}
    filter esASaldar (laminasDeRetrospectiva abierto) `shouldBe` []
    filter esASaldar (laminasDeRetrospectiva congelado) `shouldBe` [LaminaASaldar{pendientes = 1}]
  where
    premiosDe = filter esPremio . laminasDeRetrospectiva
    esPremio = \case
      LaminaPremio{} -> True
      _ -> False
    esGloton = \case
      LaminaPremio{premio = Gloton{}} -> True
      _ -> False
    esASaldar = \case
      LaminaASaldar{} -> True
      _ -> False

ana, beto, caro, dani :: ParticipanteId
ana = ParticipanteId (ulid 1)
beto = ParticipanteId (ulid 2)
caro = ParticipanteId (ulid 3)
dani = ParticipanteId (ulid 4)

momento :: UTCTime
momento = UTCTime (fromGregorian 2026 12 1) 0

ulid :: Integer -> ULID
ulid n = either (panic . toS) identity (ulidFromInteger ((1764547200000 + n) * 2 ^ (80 :: Integer)))

gasto :: Integer -> [(ParticipanteId, Integer, Integer)] -> (GastoDeRetrospectiva, [ParteDeGasto])
gasto n partes =
  ( GastoDeRetrospectiva
      { id = ulid (100 + n)
      , nombre = "Gasto " <> show n
      , fecha = fromGregorian 2026 12 (fromIntegral n)
      , monto = sum [fromInteger pagado | (_, pagado, _) <- partes]
      , moneda = ARS
      }
  , [ ParteDeGasto{gasto = ulid (100 + n), participante, pagado = fromInteger pagado, consumido = fromInteger consumido, moneda = ARS}
    | (participante, pagado, consumido) <- partes
    ]
  )

datosCon :: [(GastoDeRetrospectiva, [ParteDeGasto])] -> DatosDeRetrospectiva
datosCon gastos =
  DatosDeRetrospectiva
    { grupo =
        Grupo
          { id = ulid 0
          , nombre = "Viaje"
          , participantes = [Participante{id = participanteId2ULID p, nombre = show p, user = Nothing, datosDeCobro = Nothing} | p <- [ana, beto, caro, dani]]
          , congeladoAt = Nothing
          , monedaPorDefecto = ARS
          , tasasDeCambio = []
          , monedasConPagos = [ARS]
          }
    , gastos = fmap fst gastos
    , partes = concatMap snd gastos
    , items = []
    , noConsumieron = []
    , transferencias = []
    , cargas = Nothing
    }
