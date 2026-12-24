{-# LANGUAGE QuasiQuotes #-}

module Repartix.EventoSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.String.Interpolate (i)
import Data.Time (UTCTime (..), fromGregorian)
import Protolude
import Test.Hspec

import Repartix
import Repartix.Evento
import Repartix.Persistence.EventoGuardado (entidadesDeEvento, leerEvento, payloadDeEvento, tipoDeEvento)
import Repartix.TestUtils

juan :: Participante
juan = Participante{id = fakeUlid 1, nombre = "Juan", user = Nothing, datosDeCobro = Just "juan.alias"}

ana :: Participante
ana = Participante{id = fakeUlid 2, nombre = "Ana", user = Nothing, datosDeCobro = Nothing}

pago :: Pago
pago =
  Pago
    { pagoId = fakeUlid 10
    , monto = mkMonto 2 1500
    , moneda = ARS
    , nombre = "Cena"
    , fecha = fromGregorian 2026 1 1
    , pagadores = distribucionMontoEquitativo [ParticipanteId juan.id]
    , deudores = distribucionMontoEquitativo [ParticipanteId juan.id, ParticipanteId ana.id]
    }

transferencia :: Transferencia
transferencia =
  Transferencia
    { id = fakeUlid 20
    , from = ParticipanteId juan.id
    , to = ParticipanteId ana.id
    , monto = mkMonto 2 1000
    , moneda = ARS
    , saldadaAt = Nothing
    }

repartija :: Repartija
repartija =
  Repartija
    { id = fakeUlid 30
    , nombre = "Cena"
    , extra = mkMonto 2 0
    , distribucionDeSobras = SobrasNoDistribuir
    , items =
        [ RepartijaItem (fakeUlid 31) "Cerveza" (mkMonto 2 1500) 3
        , RepartijaItem (fakeUlid 32) "Papas" (mkMonto 2 1000) 1
        ]
    , claims = []
    , noConsumieron = []
    }

-- Los cambios se arman con el constructor entero y no con record update:
-- muchos de estos tipos comparten nombres de campos y el update sería ambiguo.

conPago :: Text -> Distribucion -> Distribucion -> Pago
conPago nombre pagadores deudores =
  Pago{pagoId = pago.pagoId, monto = pago.monto, moneda = pago.moneda, nombre, fecha = pago.fecha, pagadores, deudores}

conTransferencia :: ParticipanteId -> ParticipanteId -> Monto -> Maybe UTCTime -> Transferencia
conTransferencia desde hacia monto saldadaAt =
  Transferencia{id = transferencia.id, from = desde, to = hacia, monto, moneda = transferencia.moneda, saldadaAt}

ponderado :: Integer -> ULID -> Parte
ponderado n quien = Ponderado n (ParticipanteId quien)

fijo :: Integer -> ULID -> Parte
fijo unidades quien = MontoFijo (mkMonto 2 unidades) (ParticipanteId quien)

ars :: Integer -> Monto
ars = mkMonto 2

edicionDePagos :: Pago -> Pago -> Maybe EdicionDePago
edicionDePagos viejo nuevo = edicionDePago (pagoAnterior viejo) nuevo

pagoAnterior :: Pago -> PagoAnterior
pagoAnterior p =
  PagoAnterior
    { datos = datosDePago p
    , pagadores = Just (distribucionDeEvento p.pagadores)
    , deudores = Just (distribucionDeEvento p.deudores)
    }

-- | El JSON de lo que se guarda en @eventos_grupo.payload@.
debeGuardarseComo :: TipoEvento -> LByteString -> Expectation
debeGuardarseComo evento json = do
  let esperado = Aeson.decode json & fromMaybe (panic "JSON inválido en el test")
  payloadDeEvento evento `shouldBe` esperado
  leerEvento (tipoDeEvento evento) esperado `shouldBe` Right evento

spec :: Spec
spec = do
  -- Son un formato persistido: si uno de estos falla porque se renombró algo,
  -- los eventos ya guardados dejan de poder leerse.
  describe "formato guardado" $ do
    it "un evento sin payload" $
      GrupoCongelado `debeGuardarseComo` [i|{}|]

    it "un evento con un cambio y un campo que no cambió" $
      GrupoEditado (EdicionDeGrupo{nombre = cambio "Viaje" "Viaje a Bariloche", monedaPorDefecto = Nothing})
        `debeGuardarseComo` [i|{"nombre":{"antes":"Viaje","despues":"Viaje a Bariloche"},"monedaPorDefecto":null}|]

    it "un pago" $
      PagoBorrado (datosDePago pago)
        `debeGuardarseComo` [i|{"id":"0000000000000000000000000A","nombre":"Cena","monto":1500,"moneda":"ARS","fecha":"2026-01-01","pagadoYConsumido":[{"participante":"00000000000000000000000001","pagado":1500,"consumido":750},{"participante":"00000000000000000000000002","pagado":0,"consumido":750}]}|]

    it "una edición de pago con cambios en lo que pagó y consumió cada uno" $
      PagoEditado (EdicionDePago{pago = refPago pago, nombre = Nothing, monto = Nothing, moneda = Nothing, fecha = Nothing, pagadores = Nothing, deudores = Nothing, pagadoYConsumido = [CambioDePagadoYConsumido{participante = ana.id, pagado = Nothing, consumido = cambio (ars 750) (ars 0)}], participantes = [juan.id, ana.id]})
        `debeGuardarseComo` [i|{"pago":{"id":"0000000000000000000000000A","nombre":"Cena","moneda":"ARS"},"nombre":null,"monto":null,"moneda":null,"fecha":null,"pagadores":null,"deudores":null,"pagadoYConsumido":[{"participante":"00000000000000000000000002","pagado":null,"consumido":{"antes":750,"despues":0}}],"participantes":["00000000000000000000000001","00000000000000000000000002"]}|]

    it "una edición de pago con cambios en la distribución" $
      PagoEditado (EdicionDePago{pago = refPago pago, nombre = Nothing, monto = Nothing, moneda = Nothing, fecha = Nothing, pagadores = cambio DistribucionPorRepartija (DistribucionPorPartes [fijo 1500 juan.id]), deudores = Nothing, pagadoYConsumido = [], participantes = []})
        `debeGuardarseComo` [i|{"pago":{"id":"0000000000000000000000000A","nombre":"Cena","moneda":"ARS"},"nombre":null,"monto":null,"moneda":null,"fecha":null,"pagadores":{"antes":{"DistribucionPorRepartija":[]},"despues":{"DistribucionPorPartes":[{"participante":"00000000000000000000000001","montoFijo":1500,"cuota":null}]}},"deudores":null,"pagadoYConsumido":[],"participantes":[]}|]

    it "los campos Maybe que faltan se leen como Nothing" $
      (leerEvento "pago.editado.v1" =<< maybeToRight "JSON inválido" (Aeson.decode [i|{"pago":{"id":"0000000000000000000000000A","nombre":"Cena","moneda":"ARS"},"pagadoYConsumido":[],"participantes":[]}|]))
        `shouldBe` Right (PagoEditado (EdicionDePago{pago = refPago pago, nombre = Nothing, monto = Nothing, moneda = Nothing, fecha = Nothing, pagadores = Nothing, deudores = Nothing, pagadoYConsumido = [], participantes = []}))

    it "una acción de repartija" $
      RepartijaEditada (EdicionDeRepartija{pago = refPago pago, repartija = repartija.id, accion = UnidadesAgregadas (RefItem (fakeUlid 31) "Cerveza") 2, pagadoYConsumido = []})
        `debeGuardarseComo` [i|{"pago":{"id":"0000000000000000000000000A","nombre":"Cena","moneda":"ARS"},"repartija":"0000000000000000000000000Y","accion":{"UnidadesAgregadas":[{"id":"0000000000000000000000000Z","nombre":"Cerveza"},2]},"pagadoYConsumido":[]}|]

  describe "edicionDeGrupo" $ do
    it "es Nothing si no cambió nada" $ do
      let grupo = Grupo{id = fakeUlid 1, nombre = "Viaje", participantes = [], congeladoAt = Nothing, monedaPorDefecto = ARS, tasasDeCambio = [], monedasConPagos = []}
      edicionDeGrupo grupo "Viaje" ARS `shouldBe` Nothing

  describe "edicionDeParticipante" $ do
    it "es Nothing si no cambió nada" $
      edicionDeParticipante juan juan `shouldBe` Nothing

    it "marca que cambiaron los datos de cobro sin copiarlos" $
      edicionDeParticipante juan Participante{id = juan.id, nombre = juan.nombre, user = Nothing, datosDeCobro = Just "otro.alias"}
        `shouldBe` Just EdicionDeParticipante{participante = refParticipante juan, nombre = Nothing, cambiaronDatosDeCobro = True}

  describe "edicionDePago" $ do
    it "es Nothing si no cambió nada" $
      edicionDePagos pago pago `shouldBe` Nothing

    it "es Nothing si cambió el reparto pero no lo que pagó ni consumió cada uno" $ do
      let mismosMontos = distribucionMontosEspecificos [(ParticipanteId juan.id, mkMonto 2 750), (ParticipanteId ana.id, mkMonto 2 750)]
      edicionDePagos pago (conPago pago.nombre pago.pagadores mismosMontos)
        `shouldBe` Nothing

    it "lleva lo que pagó y lo que consumió antes y después cada participante al que le cambió" $
      ((.pagadoYConsumido) <$> edicionDePagos pago (conPago pago.nombre pago.pagadores (distribucionMontoEquitativo [ParticipanteId ana.id])))
        `shouldBe` Just
          [ CambioDePagadoYConsumido{participante = juan.id, pagado = Nothing, consumido = cambio (ars 750) (ars 0)}
          , CambioDePagadoYConsumido{participante = ana.id, pagado = Nothing, consumido = cambio (ars 750) (ars 1500)}
          ]

    it "no lleva a los participantes a los que no les cambió nada" $ do
      let carlos = Participante{id = fakeUlid 3, nombre = "Carlos", user = Nothing, datosDeCobro = Nothing}
          sinJuan = distribucionMontosEspecificos [(ParticipanteId ana.id, mkMonto 2 750), (ParticipanteId carlos.id, mkMonto 2 750)]
      ((.pagadoYConsumido) <$> edicionDePagos pago (conPago pago.nombre pago.pagadores sinJuan))
        `shouldBe` Just
          [ CambioDePagadoYConsumido{participante = juan.id, pagado = Nothing, consumido = cambio (ars 750) (ars 0)}
          , CambioDePagadoYConsumido{participante = carlos.id, pagado = Nothing, consumido = cambio (ars 0) (ars 750)}
          ]

    it "lleva el cambio aunque el neto quede igual" $ do
      let soloJuan = distribucionMontoEquitativo [ParticipanteId juan.id]
          soloAna = distribucionMontoEquitativo [ParticipanteId ana.id]
      ((.pagadoYConsumido) <$> edicionDePagos (conPago pago.nombre soloJuan soloJuan) (conPago pago.nombre soloAna soloAna))
        `shouldBe` Just
          [ CambioDePagadoYConsumido{participante = juan.id, pagado = cambio (ars 1500) (ars 0), consumido = cambio (ars 1500) (ars 0)}
          , CambioDePagadoYConsumido{participante = ana.id, pagado = cambio (ars 0) (ars 1500), consumido = cambio (ars 0) (ars 1500)}
          ]

    it "si cambia la moneda, a quien no pagó no le cambia lo pagado" $ do
      let enDolares = Pago{pagoId = pago.pagoId, monto = pago.monto, moneda = USD, nombre = pago.nombre, fecha = pago.fecha, pagadores = pago.pagadores, deudores = pago.deudores}
          deAna = find (\c -> c.participante == ana.id) . (.pagadoYConsumido) =<< edicionDePagos pago enDolares
      ((.pagado) =<< deAna) `shouldBe` Nothing
      ((.consumido) =<< deAna)
        `shouldBe` Just Cambio{antes = ars 750, despues = ars 750}
      ((.moneda) =<< edicionDePagos pago enDolares) `shouldBe` cambio ARS USD

    it "lleva solo lo que cambió" $
      edicionDePagos pago (conPago "Cena del sábado" pago.pagadores pago.deudores)
        `shouldBe` Just
          EdicionDePago
            { pago = RefPago{id = pago.pagoId, nombre = "Cena del sábado", moneda = ARS}
            , nombre = cambio "Cena" "Cena del sábado"
            , monto = Nothing
            , moneda = Nothing
            , fecha = Nothing
            , pagadores = Nothing
            , deudores = Nothing
            , pagadoYConsumido = []
            , participantes = [juan.id, ana.id]
            }

    it "lleva cómo se repartía antes y después" $
      ((.deudores) =<< edicionDePagos pago (conPago pago.nombre pago.pagadores (distribucionPartes [Ponderado 2 (ParticipanteId juan.id), Ponderado 1 (ParticipanteId ana.id)])))
        `shouldBe` Just
          ( Cambio
              { antes = DistribucionPorPartes [ponderado 1 juan.id, ponderado 1 ana.id]
              , despues = DistribucionPorPartes [ponderado 2 juan.id, ponderado 1 ana.id]
              }
          )

    it "no lleva cómo se repartía si no se sabe" $ do
      let anterior = pagoAnterior pago
          sinForma = PagoAnterior{datos = anterior.datos, pagadores = Nothing, deudores = Nothing}
      ((.deudores) =<< edicionDePago sinForma (conPago pago.nombre pago.pagadores (distribucionMontoEquitativo [ParticipanteId ana.id])))
        `shouldBe` Nothing

  describe "edicionDeTransferencia" $ do
    it "es Nothing si no cambió nada" $
      edicionDeTransferencia transferencia transferencia `shouldBe` Nothing

    it "no cuenta como edición que se haya saldado" $
      edicionDeTransferencia transferencia (conTransferencia transferencia.from transferencia.to transferencia.monto (Just (UTCTime (fromGregorian 2026 1 2) 0)))
        `shouldBe` Nothing

    it "lleva el monto si cambió, y la transferencia como quedó" $
      edicionDeTransferencia transferencia (conTransferencia transferencia.from transferencia.to (mkMonto 2 500) Nothing)
        `shouldBe` Just
          EdicionDeTransferencia
            { transferencia = DatosDeTransferencia{id = transferencia.id, from = juan.id, to = ana.id, monto = ars 500, moneda = ARS}
            , from = Nothing
            , to = Nothing
            , monto = cambio (ars 1000) (ars 500)
            , moneda = Nothing
            }

    it "lleva quién paga si cambió" $ do
      let otra = conTransferencia (ParticipanteId ana.id) (ParticipanteId juan.id) transferencia.monto Nothing
      ((.from) =<< edicionDeTransferencia transferencia otra)
        `shouldBe` Just Cambio{antes = juan.id, despues = ana.id}

  describe "edicionDeRepartija" $ do
    let aplicar accion = either (panic . show) identity (aplicarAccionDeRepartija (fakeUlid 33) accion repartija)
        edicion accion = (edicionDeRepartija (fakeUlid 33) pago [] repartija (aplicar accion) accion).accion

    it "busca los items existentes por nombre" $
      edicion (AgregarUnidades (fakeUlid 31) 2)
        `shouldBe` UnidadesAgregadas (RefItem (fakeUlid 31) "Cerveza") 2

    it "al separar, lleva el item nuevo con el nombre limpio" $
      edicion (SepararUnidades (fakeUlid 31) 1 "  Cerveza de Ana ")
        `shouldBe` UnidadesSeparadas (RefItem (fakeUlid 31) "Cerveza") 1 (RefItem (fakeUlid 33) "Cerveza de Ana")

    it "al repartir, lleva el item aunque ya no exista" $
      edicion (RepartirProporcionalmente (fakeUlid 32))
        `shouldBe` RepartidoProporcionalmente (RefItem (fakeUlid 32) "Papas")

    it "al unir, lleva los dos items con sus nombres de antes y el nombre nuevo" $
      edicion (UnirItems (fakeUlid 31) (fakeUlid 32) "Todo")
        `shouldBe` ItemsUnidos (RefItem (fakeUlid 31) "Cerveza") (RefItem (fakeUlid 32) "Papas") "Todo"

  describe "entidadesDeEvento" $ do
    let grupoId = fakeUlid 99
        cerveza = RefItem (fakeUlid 31) "Cerveza"
        papas = RefItem (fakeUlid 32) "Papas"

    it "lo del grupo es del grupo" $
      entidadesDeEvento grupoId GrupoCongelado `shouldBe` [grupoId]

    it "lo de una repartija es también de su gasto" $
      entidadesDeEvento grupoId (NoConsumioMarcado ReclamoDeNoConsumio{pago = refPago pago, repartija = repartija.id, participante = ana.id, pagadoYConsumido = []})
        `shouldBe` [pago.pagoId, repartija.id]

    it "lo de un item es también de su repartija y de su gasto" $
      entidadesDeEvento grupoId (ItemReclamado ReclamoDeItem{pago = refPago pago, repartija = repartija.id, item = cerveza, participante = ana.id, cantidad = Nothing, pagadoYConsumido = []})
        `shouldBe` [pago.pagoId, repartija.id, cerveza.id]

    it "una acción que toca dos items es de los dos" $
      entidadesDeEvento grupoId (RepartijaEditada EdicionDeRepartija{pago = refPago pago, repartija = repartija.id, accion = ItemsUnidos cerveza papas "Todo", pagadoYConsumido = []})
        `shouldBe` [pago.pagoId, repartija.id, cerveza.id, papas.id]

  describe "edicionDePago cuando el reparto da lo mismo" $ do
    it "es Nothing si solo cambió el orden de las partes" $ do
      let enOrden = distribucionMontoEquitativo [ParticipanteId juan.id, ParticipanteId ana.id]
          alReves = distribucionMontoEquitativo [ParticipanteId ana.id, ParticipanteId juan.id]
      edicionDePagos (conPago pago.nombre pago.pagadores enOrden) (conPago pago.nombre pago.pagadores alReves)
        `shouldBe` Nothing

    it "es Nothing si solo cambiaron los ids de la repartija y sus claims" $ do
      let conIds repartijaId claimId =
            Distribucion
              { id = fakeUlid 50
              , tipo =
                  TipoDistribucionRepartija
                    Repartija
                      { id = repartijaId
                      , nombre = repartija.nombre
                      , extra = repartija.extra
                      , distribucionDeSobras = repartija.distribucionDeSobras
                      , items = repartija.items
                      , claims = [RepartijaClaim claimId (ParticipanteId ana.id) (fakeUlid 31) Nothing]
                      , noConsumieron = []
                      }
              }
      edicionDePagos (conPago pago.nombre pago.pagadores (conIds (fakeUlid 51) (fakeUlid 52))) (conPago pago.nombre pago.pagadores (conIds (fakeUlid 53) (fakeUlid 54)))
        `shouldBe` Nothing
