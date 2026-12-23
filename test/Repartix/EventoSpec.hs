{-# LANGUAGE QuasiQuotes #-}

module Repartix.EventoSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.String.Interpolate (i)
import Data.Time (UTCTime (..), fromGregorian)
import Protolude
import Test.Hspec

import Repartix
import Repartix.Evento
import Repartix.Persistence.FormatoDeEvento (entidadDeEvento, leerEvento, payloadDeEvento, tipoDeEvento)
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

ponderado :: Int -> ULID -> ParteDeEvento
ponderado n quien = ParteDeEvento{participante = quien, montoFijo = Nothing, cuota = Just n}

fijo :: Integer -> ULID -> ParteDeEvento
fijo unidades quien = ParteDeEvento{participante = quien, montoFijo = Just (ars unidades), cuota = Nothing}

ars :: Integer -> Dinero
ars unidades = Dinero{moneda = ARS, unidades = UnidadesMinimas unidades}

edicionDePagos :: Pago -> Pago -> Maybe EdicionDePago
edicionDePagos viejo nuevo = edicionDePago (pagoAnterior viejo) nuevo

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
        `debeGuardarseComo` [i|{"id":"0000000000000000000000000A","nombre":"Cena","monto":{"moneda":"ARS","unidades":1500},"fecha":"2026-01-01","reparto":[{"participante":"00000000000000000000000001","pagado":{"moneda":"ARS","unidades":1500},"consumido":{"moneda":"ARS","unidades":750}},{"participante":"00000000000000000000000002","pagado":{"moneda":"ARS","unidades":0},"consumido":{"moneda":"ARS","unidades":750}}]}|]

    it "una edición de pago con cambios en el reparto" $
      PagoEditado (EdicionDePago{pago = refPago pago, nombre = Nothing, monto = Nothing, fecha = Nothing, pagadores = Nothing, deudores = Nothing, reparto = [CambioDeReparto{participante = ana.id, pagado = Nothing, consumido = cambio (ars 750) (ars 0)}], participantes = [juan.id, ana.id]})
        `debeGuardarseComo` [i|{"pago":{"id":"0000000000000000000000000A","nombre":"Cena"},"nombre":null,"monto":null,"fecha":null,"pagadores":null,"deudores":null,"reparto":[{"participante":"00000000000000000000000002","pagado":null,"consumido":{"antes":{"moneda":"ARS","unidades":750},"despues":{"moneda":"ARS","unidades":0}}}],"participantes":["00000000000000000000000001","00000000000000000000000002"]}|]

    it "una edición de pago con cambios en la forma de repartir" $
      PagoEditado (EdicionDePago{pago = refPago pago, nombre = Nothing, monto = Nothing, fecha = Nothing, pagadores = cambio RepartoPorRepartija (RepartoPorPartes [fijo 1500 juan.id]), deudores = Nothing, reparto = [], participantes = []})
        `debeGuardarseComo` [i|{"pago":{"id":"0000000000000000000000000A","nombre":"Cena"},"nombre":null,"monto":null,"fecha":null,"pagadores":{"antes":{"RepartoPorRepartija":[]},"despues":{"RepartoPorPartes":[{"participante":"00000000000000000000000001","montoFijo":{"moneda":"ARS","unidades":1500},"cuota":null}]}},"deudores":null,"reparto":[],"participantes":[]}|]

    it "los campos Maybe que faltan se leen como Nothing" $
      (leerEvento "pago.editado.v1" =<< maybeToRight "JSON inválido" (Aeson.decode [i|{"pago":{"id":"0000000000000000000000000A","nombre":"Cena"},"reparto":[],"participantes":[]}|]))
        `shouldBe` Right (PagoEditado (EdicionDePago{pago = refPago pago, nombre = Nothing, monto = Nothing, fecha = Nothing, pagadores = Nothing, deudores = Nothing, reparto = [], participantes = []}))

    it "una acción de repartija" $
      RepartijaEditada (EdicionDeRepartija{pago = refPago pago, repartija = repartija.id, accion = UnidadesAgregadas (RefItem (fakeUlid 31) "Cerveza") 2, reparto = []})
        `debeGuardarseComo` [i|{"pago":{"id":"0000000000000000000000000A","nombre":"Cena"},"repartija":"0000000000000000000000000Y","accion":{"UnidadesAgregadas":[{"id":"0000000000000000000000000Z","nombre":"Cerveza"},2]},"reparto":[]}|]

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
      ((.reparto) <$> edicionDePagos pago (conPago pago.nombre pago.pagadores (distribucionMontoEquitativo [ParticipanteId ana.id])))
        `shouldBe` Just
          [ CambioDeReparto{participante = juan.id, pagado = Nothing, consumido = cambio (ars 750) (ars 0)}
          , CambioDeReparto{participante = ana.id, pagado = Nothing, consumido = cambio (ars 750) (ars 1500)}
          ]

    it "no lleva a los participantes a los que no les cambió nada" $ do
      let carlos = Participante{id = fakeUlid 3, nombre = "Carlos", user = Nothing, datosDeCobro = Nothing}
          sinJuan = distribucionMontosEspecificos [(ParticipanteId ana.id, mkMonto 2 750), (ParticipanteId carlos.id, mkMonto 2 750)]
      ((.reparto) <$> edicionDePagos pago (conPago pago.nombre pago.pagadores sinJuan))
        `shouldBe` Just
          [ CambioDeReparto{participante = juan.id, pagado = Nothing, consumido = cambio (ars 750) (ars 0)}
          , CambioDeReparto{participante = carlos.id, pagado = Nothing, consumido = cambio (ars 0) (ars 750)}
          ]

    it "lleva el cambio aunque el neto quede igual" $ do
      let soloJuan = distribucionMontoEquitativo [ParticipanteId juan.id]
          soloAna = distribucionMontoEquitativo [ParticipanteId ana.id]
      ((.reparto) <$> edicionDePagos (conPago pago.nombre soloJuan soloJuan) (conPago pago.nombre soloAna soloAna))
        `shouldBe` Just
          [ CambioDeReparto{participante = juan.id, pagado = cambio (ars 1500) (ars 0), consumido = cambio (ars 1500) (ars 0)}
          , CambioDeReparto{participante = ana.id, pagado = cambio (ars 0) (ars 1500), consumido = cambio (ars 0) (ars 1500)}
          ]

    it "si cambia la moneda, a quien no pagó no le cambia lo pagado" $ do
      let enDolares = Pago{pagoId = pago.pagoId, monto = pago.monto, moneda = USD, nombre = pago.nombre, fecha = pago.fecha, pagadores = pago.pagadores, deudores = pago.deudores}
          deAna = find (\c -> c.participante == ana.id) . (.reparto) =<< edicionDePagos pago enDolares
      ((.pagado) =<< deAna) `shouldBe` Nothing
      ((.consumido) =<< deAna)
        `shouldBe` Just Cambio{antes = ars 750, despues = Dinero{moneda = USD, unidades = UnidadesMinimas 750}}

    it "lleva solo lo que cambió" $
      edicionDePagos pago (conPago "Cena del sábado" pago.pagadores pago.deudores)
        `shouldBe` Just
          EdicionDePago
            { pago = RefPago{id = pago.pagoId, nombre = "Cena del sábado"}
            , nombre = cambio "Cena" "Cena del sábado"
            , monto = Nothing
            , fecha = Nothing
            , pagadores = Nothing
            , deudores = Nothing
            , reparto = []
            , participantes = [juan.id, ana.id]
            }

    it "lleva cómo se repartía antes y después" $
      ((.deudores) =<< edicionDePagos pago (conPago pago.nombre pago.pagadores (distribucionPartes [Ponderado 2 (ParticipanteId juan.id), Ponderado 1 (ParticipanteId ana.id)])))
        `shouldBe` Just
          ( Cambio
              { antes = RepartoPorPartes [ponderado 1 juan.id, ponderado 1 ana.id]
              , despues = RepartoPorPartes [ponderado 2 juan.id, ponderado 1 ana.id]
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
            { transferencia = DatosDeTransferencia{id = transferencia.id, from = juan.id, to = ana.id, monto = ars 500}
            , from = Nothing
            , to = Nothing
            , monto = cambio (ars 1000) (ars 500)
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

  describe "entidadDeEvento" $ do
    it "lo de una repartija es del pago" $
      entidadDeEvento (NoConsumioMarcado ReclamoDeNoConsumio{pago = refPago pago, participante = ana.id, reparto = []})
        `shouldBe` Just pago.pagoId

  describe "interesados" $ do
    let carlos = Participante{id = fakeUlid 3, nombre = "Carlos", user = Nothing, datosDeCobro = Nothing}
        sinJuan = distribucionMontosEspecificos [(ParticipanteId ana.id, mkMonto 2 750), (ParticipanteId carlos.id, mkMonto 2 750)]
        editado nuevo = PagoEditado (edicionDePagos pago nuevo & fromMaybe (panic "sin edición"))

    it "lo del grupo le interesa a todo el grupo" $
      interesados GrupoCongelado `shouldBe` TodoElGrupo

    it "un gasto nuevo le interesa a los que pagaron o consumieron" $
      interesados (PagoCreado (datosDePago pago)) `shouldBe` Algunos [juan.id, ana.id]

    it "un cambio en el reparto le interesa solo a los que les cambió" $
      interesados (editado (conPago pago.nombre pago.pagadores sinJuan)) `shouldBe` Algunos [juan.id, carlos.id]

    it "un cambio en los datos del gasto le interesa a todos los que estaban antes o después" $
      interesados (editado (conPago "Cena del sábado" pago.pagadores sinJuan)) `shouldBe` Algunos [juan.id, ana.id, carlos.id]

    it "un reclamo le interesa al que reclamó y a los que les cambió el reparto" $
      interesados (ItemReclamado ReclamoDeItem{pago = refPago pago, repartija = repartija.id, item = RefItem (fakeUlid 31) "Cerveza", participante = ana.id, cantidad = Nothing, reparto = [CambioDeReparto{participante = juan.id, pagado = Nothing, consumido = cambio (ars 1500) (ars 750)}]})
        `shouldBe` Algunos [juan.id, ana.id]

    it "una transferencia editada le interesa a los de antes y a los de ahora" $ do
      let otra = conTransferencia (ParticipanteId carlos.id) transferencia.to transferencia.monto Nothing
          edicion = edicionDeTransferencia transferencia otra & fromMaybe (panic "sin edición")
      interesados (TransferenciaEditada edicion) `shouldBe` Algunos [juan.id, ana.id, carlos.id]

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
