module Repartix.Persistence.EventosDeOperacionesSpec (
  spec,
) where

import Data.Time (fromGregorian)
import Protolude
import Test.Hspec

import Repartix hiding (aplicarAccionDeRepartija)
import Repartix.Evento
import Repartix.Persistence
import Repartix.Persistence.Pg (contandoQueries)
import Repartix.Persistence.SpecHook
import Repartix.Persistence.Ubicar (enRepartija, enRepartijaDelClaim)
import Repartix.ULID (ULID, nullUlid)
import Repartix.User (User (..))

spec :: SpecWith RunDb
spec = do
  describe "grupos" $ do
    it "crear un grupo registra un solo evento, a nombre del participante que lo creó" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      let ana = unico grupo.participantes
      eventos <- runDb $ eventosDe grupo.id
      eventos
        `shouldBe` [(Actor{userId = Nothing, participante = Just ana.id}, GrupoCreado DatosDeGrupo{nombre = "Viaje", monedaPorDefecto = ARS, participantes = [AltaDeParticipante{participante = refParticipante ana, userId = Nothing}]})]

    it "crear un grupo con cuenta lo registra a nombre del usuario y su participante" $ \(RunDb runDb) -> do
      user <- runDb $ createUser "yo@example.com" "Yo"
      grupo <- runDb $ createGrupoForUser "Viaje" user
      let yo = unico grupo.participantes
          actor = Actor{userId = Just user.id, participante = Just yo.id}
      eventos <- runDb $ eventosDe grupo.id
      eventos
        `shouldBe` [(actor, GrupoCreado DatosDeGrupo{nombre = "Viaje", monedaPorDefecto = ARS, participantes = [AltaDeParticipante{participante = refParticipante yo, userId = Just user.id}]})]

    it "editar el grupo registra solo lo que cambió" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      eventos <- runDb $ loQueRegistra grupo.id $ updateGrupo actorDePrueba grupo "Viaje a Bariloche" ARS
      eventos
        `shouldBe` [(actorDePrueba, GrupoEditado EdicionDeGrupo{nombre = cambio "Viaje" "Viaje a Bariloche", monedaPorDefecto = Nothing})]

    it "guardar el grupo sin cambios no registra nada" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      eventos <- runDb $ loQueRegistra grupo.id $ updateGrupo actorDePrueba grupo "Viaje" ARS
      eventos `shouldBe` []

  describe "participantes" $ do
    it "agregar un participante" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      (juan, eventos) <-
        runDb $ conLoQueRegistra grupo.id $ addParticipante actorDePrueba grupo.id "Juan" >>= either (panic . show) pure
      eventos `shouldBe` [(actorDePrueba, ParticipanteAgregado AltaDeParticipante{participante = refParticipante juan, userId = Nothing})]

    it "sumarse a un grupo con cuenta registra un solo evento, con el usuario" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      user <- runDb $ createUser "yo@example.com" "Yo"
      (yo, eventos) <-
        runDb $ conLoQueRegistra grupo.id $ addParticipanteForUser grupo.id "Yo" user.id >>= either (panic . show) pure
      let actor = Actor{userId = Just user.id, participante = Just yo.id}
      eventos `shouldBe` [(actor, ParticipanteAgregado AltaDeParticipante{participante = refParticipante yo, userId = Just user.id})]

    it "editar un participante registra el cambio" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      let ana = unico grupo.participantes
      eventos <- runDb $ loQueRegistra grupo.id $ editarParticipante actorDePrueba grupo.id ana.id "Ana María" (Just "ana.alias")
      eventos
        `shouldBe` [
                     ( actorDePrueba
                     , ParticipanteEditado
                         EdicionDeParticipante
                           { participante = RefParticipante{id = ana.id, nombre = "Ana María"}
                           , nombre = cambio "Ana" "Ana María"
                           , cambiaronDatosDeCobro = True
                           }
                     )
                   ]

    it "guardar un participante sin cambios no registra nada" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      let ana = unico grupo.participantes
      eventos <- runDb $ loQueRegistra grupo.id $ editarParticipante actorDePrueba grupo.id ana.id "Ana" Nothing
      eventos `shouldBe` []

    it "borrar un participante registra su nombre" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      let ana = unico grupo.participantes
      eventos <- runDb $ loQueRegistra grupo.id $ deleteShallowParticipante actorDePrueba grupo.id ana.id
      eventos `shouldBe` [(actorDePrueba, ParticipanteBorrado (refParticipante ana))]

    it "borrar un participante que no es del grupo no registra nada" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      otro <- runDb $ createGrupo "Otro" "Juan"
      let juan = unico otro.participantes
      eventos <- runDb $ loQueRegistra grupo.id $ deleteShallowParticipante actorDePrueba grupo.id juan.id
      eventos `shouldBe` []

    it "reclamar y liberar registran una vez cada uno, aunque se repitan" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      user <- runDb $ createUser "ana@example.com" "Ana"
      let ana = unico grupo.participantes
          actor = Actor{userId = Just user.id, participante = Just ana.id}
          reclamo = ReclamoDeParticipante{participante = refParticipante ana, userId = user.id}
      eventos <- runDb $ loQueRegistra grupo.id $ do
        _ <- claimParticipante grupo.id ana.id user.id
        _ <- claimParticipante grupo.id ana.id user.id
        _ <- unclaimParticipante grupo.id ana.id user.id
        unclaimParticipante grupo.id ana.id user.id
      eventos
        `shouldMatchList` [ (actor, ParticipanteLiberado reclamo)
                          , (actor, ParticipanteReclamado reclamo)
                          ]

  describe "pagos" $ do
    it "crear un pago registra sus datos y a quienes toca" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      (pago, eventos) <- runDb $ conLoQueGuarda grupo.id $ savePago actorDePrueba grupo.id (gastoEntre ana juan)
      eventos `shouldBe` [(actorDePrueba, Algunos (sort [ana.id, juan.id]), PagoCreado (datosDePago pago))]

    it "editar un pago registra lo que cambió y a quienes tocaba antes y después" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      carlos <- runDb $ addParticipante sinActor grupo.id "Carlos" >>= either (panic . show) pure
      pago <- runDb $ savePago sinActor grupo.id (gastoEntre ana juan)
      let editado = conIdYNombre pago.pagoId "Cena del sábado" (gastoEntre ana carlos)
      eventos <- runDb $ snd <$> conLoQueGuarda grupo.id (savePago actorDePrueba grupo.id editado)
      eventos
        `shouldBe` [
                     ( actorDePrueba
                     , Algunos (sort [ana.id, juan.id, carlos.id])
                     , PagoEditado
                         EdicionDePago
                           { pago = RefPago{id = pago.pagoId, nombre = "Cena del sábado"}
                           , nombre = cambio "Cena" "Cena del sábado"
                           , monto = Nothing
                           , fecha = Nothing
                           , pagadores = Nothing
                           , deudores = cambio (formaDe [MontoFijo 100 (ParticipanteId juan.id)]) (formaDe [MontoFijo 100 (ParticipanteId carlos.id)])
                           , reparto =
                               sortOn
                                 (.participante)
                                 [ CambioDeReparto{participante = juan.id, pagado = Nothing, consumido = cambio (ars 10000) (ars 0)}
                                 , CambioDeReparto{participante = carlos.id, pagado = Nothing, consumido = cambio (ars 0) (ars 10000)}
                                 ]
                           , participantes = sort [ana.id, juan.id, carlos.id]
                           }
                     )
                   ]

    it "editar las partes de un pago sin cambiar sus ids registra cómo se repartía antes" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      pago <- runDb $ savePago sinActor grupo.id (gastoEntre ana juan)
      let nuevasPartes = [Ponderado 1 (ParticipanteId ana.id), Ponderado 1 (ParticipanteId juan.id)]
          deudores = case pago.deudores.tipo of
            TipoDistribucionPartes partes -> Distribucion pago.deudores.id $ TipoDistribucionPartes $ DistribucionPartes partes.id nuevasPartes
            _ -> panic "esperaba partes en deudores"
      eventos <- runDb $ loQueRegistra grupo.id $ savePago actorDePrueba grupo.id (conDeudores deudores pago)
      fmap (\(_, evento) -> deudoresDeLaEdicion evento) eventos
        `shouldBe` [cambio (formaDe [MontoFijo 100 (ParticipanteId juan.id)]) (formaDe nuevasPartes)]

    it "pasar un pago a repartija sin cambiar el id de su distribución registra cómo se repartía antes" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      pago <- runDb $ savePago sinActor grupo.id (gastoEntre ana juan)
      let repartija = (conRepartija ana).deudores.tipo
      eventos <- runDb $ loQueRegistra grupo.id $ savePago actorDePrueba grupo.id (conDeudores (Distribucion pago.deudores.id repartija) pago)
      fmap (\(_, evento) -> deudoresDeLaEdicion evento) eventos
        `shouldBe` [cambio (formaDe [MontoFijo 100 (ParticipanteId juan.id)]) RepartoPorRepartija]

    it "guardar un pago sin cambios no registra nada" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      pago <- runDb $ savePago sinActor grupo.id (gastoEntre ana juan)
      eventos <- runDb $ loQueRegistra grupo.id $ do
        _ <- savePago actorDePrueba grupo.id pago
        savePago actorDePrueba grupo.id (conIdYNombre pago.pagoId "Cena" (gastoEntre ana juan))
      eventos `shouldBe` []

    it "borrar un pago registra sus datos" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      pago <- runDb $ savePago sinActor grupo.id (gastoEntre ana juan)
      eventos <- runDb $ snd <$> conLoQueGuarda grupo.id (deletePago actorDePrueba grupo.id pago.pagoId)
      eventos `shouldBe` [(actorDePrueba, Algunos (sort [ana.id, juan.id]), PagoBorrado (datosDePago pago))]

    it "borrar un pago de otro grupo no hace nada" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      otro <- runDb $ createGrupo "Otro" "Pepe"
      pago <- runDb $ savePago sinActor grupo.id (gastoEntre ana juan)
      eventos <- runDb $ loQueRegistra grupo.id $ deletePago actorDePrueba otro.id pago.pagoId
      eventos `shouldBe` []
      runDb (fetchShallowPagos grupo.id) >>= (`shouldBe` [pago.pagoId]) . fmap (.pagoId)

  describe "repartija" $ do
    it "reclamar un item, y reclamarlo igual otra vez, registra una sola vez" $ \(RunDb runDb) -> do
      (grupo, ana, _) <- runDb grupoDeDos
      pago <- runDb $ savePago sinActor grupo.id (conRepartija ana)
      let repartija = repartijaDe pago
          item = unico repartija.items
          claim = RepartijaClaim nullUlid (ParticipanteId ana.id) item.id (Just 1)
      eventos <- runDb $ loQueRegistra grupo.id $ do
        _ <- enRepartija repartija.id $ \u -> saveRepartijaClaim actorDePrueba u claim
        enRepartija repartija.id $ \u -> saveRepartijaClaim actorDePrueba u claim
      eventos
        `shouldBe` [(actorDePrueba, ItemReclamado ReclamoDeItem{pago = refPago pago, repartija = repartija.id, item = refItem item, participante = ana.id, cantidad = Just 1, reparto = [CambioDeReparto{participante = ana.id, pagado = Nothing, consumido = cambio (ars 0) (ars 2500)}]})]

    it "quitar un reclamo" $ \(RunDb runDb) -> do
      (grupo, ana, _) <- runDb grupoDeDos
      pago <- runDb $ savePago sinActor grupo.id (conRepartija ana)
      let repartija = repartijaDe pago
          item = unico repartija.items
      conClaim <- runDb $ enRepartija repartija.id $ \u -> saveRepartijaClaim sinActor u (RepartijaClaim nullUlid (ParticipanteId ana.id) item.id Nothing)
      let claim = unico conClaim.repartija.claims
      eventos <- runDb $ loQueRegistra grupo.id $ enRepartijaDelClaim claim.id (deleteRepartijaClaim actorDePrueba)
      eventos
        `shouldBe` [(actorDePrueba, ReclamoDeItemQuitado ReclamoDeItem{pago = refPago pago, repartija = repartija.id, item = refItem item, participante = ana.id, cantidad = Nothing, reparto = [CambioDeReparto{participante = ana.id, pagado = Nothing, consumido = cambio (ars 10000) (ars 0)}]})]

    it "marcar y desmarcar que alguien no consumió registran solo cuando cambia" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      pago <- runDb $ savePago sinActor grupo.id (conRepartija ana)
      let repartija = repartijaDe pago
          reclamo = ReclamoDeNoConsumio{pago = refPago pago, participante = juan.id, reparto = []}
      eventos <- runDb $ loQueRegistra grupo.id $ do
        _ <- enRepartija repartija.id $ \u -> marcarNoConsumio actorDePrueba u (ParticipanteId juan.id)
        _ <- enRepartija repartija.id $ \u -> marcarNoConsumio actorDePrueba u (ParticipanteId juan.id)
        _ <- enRepartija repartija.id $ \u -> desmarcarNoConsumio actorDePrueba u (ParticipanteId juan.id)
        enRepartija repartija.id $ \u -> desmarcarNoConsumio actorDePrueba u (ParticipanteId juan.id)
      eventos
        `shouldMatchList` [ (actorDePrueba, NoConsumioDesmarcado reclamo)
                          , (actorDePrueba, NoConsumioMarcado reclamo)
                          ]

    it "una acción sobre la repartija registra la acción y no un pago editado" $ \(RunDb runDb) -> do
      (grupo, ana, _) <- runDb grupoDeDos
      pago <- runDb $ savePago sinActor grupo.id (conRepartija ana)
      let repartija = repartijaDe pago
          item = unico repartija.items
      eventos <- runDb $ loQueRegistra grupo.id $ do
        ubicacion <- fetchUbicacionDeRepartija repartija.id >>= maybe (panic "sin repartija") pure
        aplicarAccionDeRepartija actorDePrueba ubicacion (AgregarUnidades item.id 2)
      eventos
        `shouldBe` [(actorDePrueba, RepartijaEditada EdicionDeRepartija{pago = refPago pago, repartija = repartija.id, accion = UnidadesAgregadas (refItem item) 2, reparto = []})]

  describe "congelamiento" $ do
    it "congelar registra un solo evento aunque cree transferencias, y descongelar otro" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      _ <- runDb $ savePago sinActor grupo.id (gastoEntre ana juan)
      let actorAna = Actor{userId = Nothing, participante = Just ana.id}
      eventos <- runDb $ loQueRegistra grupo.id $ do
        _ <- congelarGrupo Actor{userId = Nothing, participante = Just ana.id} grupo.id >>= either (panic . show) pure
        unfreezeGrupo actorDePrueba grupo.id
        unfreezeGrupo actorDePrueba grupo.id
      eventos `shouldMatchList` [(actorDePrueba, GrupoDescongelado), (actorAna, GrupoCongelado)]

    it "un congelamiento rechazado no registra nada" $ \(RunDb runDb) -> do
      (grupo, ana, _) <- runDb grupoDeDos
      _ <- runDb $ savePago sinActor grupo.id (conRepartija ana)
      eventos <- runDb $ loQueRegistra grupo.id $ congelarGrupo sinActor grupo.id
      eventos `shouldBe` []

  describe "tasas de cambio" $ do
    it "guardar tasas registra las de esa moneda, y guardarlas iguales no registra nada" $ \(RunDb runDb) -> do
      grupo <- runDb $ createGrupo "Viaje" "Ana"
      let tasa = TasaDeCambio{id = nullUlid, unaMoneda = USD, otraMoneda = ARS, unMonto = 1, otroMonto = 1000}
      (guardadas, eventos) <- runDb $ conLoQueRegistra grupo.id $ do
        guardadas <- guardarTasasDeCambio actorDePrueba grupo.id ARS [tasa]
        _ <- guardarTasasDeCambio actorDePrueba grupo.id ARS [tasa]
        pure guardadas
      eventos `shouldBe` [(actorDePrueba, TasasDeCambioActualizadas (cambioDeTasas ARS guardadas))]

  describe "registrar un evento no agrega lecturas" $ do
    let mismasQueriesSalvoElEvento conEvento sinEvento =
          conEvento `shouldBe` sinEvento <> ["INSERT"]

    it "al reclamar un item" $ \(RunDb runDb) -> do
      (grupo, ana, _) <- runDb grupoDeDos
      pago <- runDb $ savePago sinActor grupo.id (conRepartija ana)
      let repartija = repartijaDe pago
          claim = RepartijaClaim nullUlid (ParticipanteId ana.id) (unico repartija.items).id (Just 1)
      (_, conEvento) <- runDb $ contandoQueries $ enRepartija repartija.id $ \u -> saveRepartijaClaim actorDePrueba u claim
      (_, sinEvento) <- runDb $ contandoQueries $ enRepartija repartija.id $ \u -> saveRepartijaClaim actorDePrueba u claim
      mismasQueriesSalvoElEvento conEvento sinEvento

    it "al editar un gasto" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      pago <- runDb $ savePago sinActor grupo.id (gastoEntre ana juan)
      let editado = conIdYNombre pago.pagoId "Cena del sábado" (gastoEntre juan ana)
      (_, conEvento) <- runDb $ contandoQueries $ savePago actorDePrueba grupo.id editado
      (_, sinEvento) <- runDb $ contandoQueries $ savePago actorDePrueba grupo.id editado
      mismasQueriesSalvoElEvento conEvento sinEvento

    it "al editar una transferencia" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      creada <- runDb $ crearTransferenciaSaldada sinActor grupo.id (ParticipanteId ana.id) (ParticipanteId juan.id) 100 ARS
      let editar = editarTransferencia actorDePrueba grupo.id creada.id (ParticipanteId juan.id) (ParticipanteId ana.id) 100 ARS
      (_, conEvento) <- runDb $ contandoQueries editar
      (_, sinEvento) <- runDb $ contandoQueries editar
      mismasQueriesSalvoElEvento conEvento sinEvento

  describe "transferencias" $ do
    it "crear, saldar dos veces, desaldar dos veces, editar y borrar" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      let datos = datosDeTransferencia
      (creada, eventos) <- runDb $ conLoQueRegistra grupo.id $ do
        creada <- crearTransferenciaSaldada actorDePrueba grupo.id (ParticipanteId ana.id) (ParticipanteId juan.id) 100 ARS
        _ <- desmarcarTransferenciaSaldada actorDePrueba grupo.id creada.id
        _ <- desmarcarTransferenciaSaldada actorDePrueba grupo.id creada.id
        _ <- marcarTransferenciaSaldada actorDePrueba grupo.id creada.id
        _ <- marcarTransferenciaSaldada actorDePrueba grupo.id creada.id
        _ <- editarTransferencia actorDePrueba grupo.id creada.id (ParticipanteId ana.id) (ParticipanteId juan.id) 100 ARS
        _ <- editarTransferencia actorDePrueba grupo.id creada.id (ParticipanteId juan.id) (ParticipanteId ana.id) 100 ARS
        borrarTransferencia actorDePrueba grupo.id creada.id
        borrarTransferencia actorDePrueba grupo.id creada.id
        pure creada
      let invertida = Transferencia{id = creada.id, from = creada.to, to = creada.from, monto = creada.monto, moneda = creada.moneda, saldadaAt = creada.saldadaAt}
      fmap snd eventos
        `shouldMatchList` [ TransferenciaBorrada (datos invertida)
                          , TransferenciaEditada
                              EdicionDeTransferencia
                                { transferencia = datos invertida
                                , from = cambio ana.id juan.id
                                , to = cambio juan.id ana.id
                                , monto = Nothing
                                }
                          , TransferenciaSaldada (datos creada)
                          , TransferenciaDesaldada (datos creada)
                          , TransferenciaCreada (datos creada)
                          ]

actorDePrueba :: Actor
actorDePrueba = Actor{userId = Nothing, participante = Just nullUlid}

unico :: [a] -> a
unico = \case
  [x] -> x
  _ -> panic "se esperaba uno solo"

eventosDe :: ULID -> Pg [(Actor, TipoEvento)]
eventosDe grupoId = fmap (\e -> (e.actor, legible e.evento)) <$> eventosRecientes grupoId

legible :: LecturaDeEvento -> TipoEvento
legible = \case
  Legible evento -> evento
  Ilegible ilegible -> panic ("evento ilegible: " <> ilegible.tipo <> " " <> ilegible.contenido)

conLoQueRegistra :: ULID -> Pg a -> Pg (a, [(Actor, TipoEvento)])
conLoQueRegistra grupoId accion =
  fmap (fmap (\(actor, _, evento) -> (actor, evento))) <$> conLoQueGuarda grupoId accion

loQueRegistra :: ULID -> Pg a -> Pg [(Actor, TipoEvento)]
loQueRegistra grupoId accion = snd <$> conLoQueRegistra grupoId accion

conLoQueGuarda :: ULID -> Pg a -> Pg (a, [(Actor, Interesados, TipoEvento)])
conLoQueGuarda grupoId accion = do
  antes <- fmap (.id) <$> eventosRecientes grupoId
  resultado <- accion
  despues <- eventosRecientes grupoId
  pure (resultado, [(e.actor, interesados (legible e.evento), legible e.evento) | e <- despues, e.id `notElem` antes])

grupoDeDos :: Pg (Grupo, Participante, Participante)
grupoDeDos = do
  grupo <- createGrupo "Viaje" "Ana"
  juan <- addParticipante sinActor grupo.id "Juan" >>= either (panic . show) pure
  pure (grupo, unico grupo.participantes, juan)

gastoEntre :: Participante -> Participante -> Pago
gastoEntre pagador deudor =
  Pago
    { pagoId = nullUlid
    , monto = 100
    , moneda = ARS
    , nombre = "Cena"
    , fecha = fromGregorian 2026 1 1
    , pagadores = distribucion [MontoFijo 100 (ParticipanteId pagador.id)]
    , deudores = distribucion [MontoFijo 100 (ParticipanteId deudor.id)]
    }
  where
    distribucion partes = Distribucion nullUlid $ TipoDistribucionPartes $ DistribucionPartes nullUlid partes

conRepartija :: Participante -> Pago
conRepartija pagador =
  Pago
    { pagoId = nullUlid
    , monto = 100
    , moneda = ARS
    , nombre = "Cena"
    , fecha = fromGregorian 2026 1 1
    , pagadores = Distribucion nullUlid $ TipoDistribucionPartes $ DistribucionPartes nullUlid [Ponderado 1 (ParticipanteId pagador.id)]
    , deudores =
        Distribucion nullUlid $
          TipoDistribucionRepartija $
            Repartija nullUlid "Cena" 0 SobrasNoDistribuir [RepartijaItem nullUlid "Pizza" 100 4] [] []
    }

repartijaDe :: Pago -> Repartija
repartijaDe pago = case pago.deudores.tipo of
  TipoDistribucionRepartija r -> r
  _ -> panic "esperaba una repartija en deudores"

conDeudores :: Distribucion -> Pago -> Pago
conDeudores deudores pago =
  Pago
    { pagoId = pago.pagoId
    , monto = pago.monto
    , moneda = pago.moneda
    , nombre = pago.nombre
    , fecha = pago.fecha
    , pagadores = pago.pagadores
    , deudores
    }

ars :: Integer -> Dinero
ars unidades = Dinero{moneda = ARS, unidades = UnidadesMinimas unidades}

formaDe :: [Parte] -> FormaDeRepartir
formaDe = formaPorPartes . fmap (parteDeEvento ARS)

deudoresDeLaEdicion :: TipoEvento -> Maybe (Cambio FormaDeRepartir)
deudoresDeLaEdicion = \case
  PagoEditado edicion -> edicion.deudores
  _ -> Nothing

conIdYNombre :: ULID -> Text -> Pago -> Pago
conIdYNombre pagoId nombre pago =
  Pago
    { pagoId = pagoId
    , monto = pago.monto
    , moneda = pago.moneda
    , nombre = nombre
    , fecha = pago.fecha
    , pagadores = pago.pagadores
    , deudores = pago.deudores
    }

eventosRecientes :: ULID -> Pg [EventoGuardado]
eventosRecientes grupoId = (.eventos) <$> fetchEventos grupoId Nothing
