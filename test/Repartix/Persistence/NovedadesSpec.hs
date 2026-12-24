module Repartix.Persistence.NovedadesSpec (
  spec,
) where

import Protolude
import Test.Hspec

import Repartix
import Repartix.Evento
import Repartix.Persistence
import Repartix.Persistence.SpecHook

spec :: SpecWith RunDb
spec = do
  describe "fetchNovedades" $ do
    it "sin marca cuenta todo lo que hicieron los demás" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      _ <- runDb $ editarParticipante (actorDe juan) grupo.id juan.id "Juan Pérez" Nothing
      novedades <- runDb $ novedadesDe grupo.id ana.id
      novedades `shouldBe` Novedades{cantidad = 2, ultimoVisto = Nothing}

    it "no cuenta lo que hizo el mismo participante" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      _ <- runDb $ marcarHastaElUltimo grupo.id ana.id
      _ <- runDb $ editarParticipante (actorDe ana) grupo.id ana.id "Ana María" Nothing
      _ <- runDb $ editarParticipante (actorDe juan) grupo.id juan.id "Juan Pérez" Nothing
      novedades <- runDb $ novedadesDe grupo.id ana.id
      novedades.cantidad `shouldBe` 1

    it "después de marcar solo cuenta lo nuevo" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      ultimo <- runDb $ marcarHastaElUltimo grupo.id ana.id
      vacio <- runDb $ novedadesDe grupo.id ana.id
      vacio `shouldBe` Novedades{cantidad = 0, ultimoVisto = Just ultimo}

      _ <- runDb $ editarParticipante (actorDe juan) grupo.id juan.id "Juan Pérez" Nothing
      novedades <- runDb $ novedadesDe grupo.id ana.id
      novedades.cantidad `shouldBe` 1

    it "no cuenta los eventos de otros grupos" $ \(RunDb runDb) -> do
      (grupo, ana, _) <- runDb grupoDeDos
      _ <- runDb $ marcarHastaElUltimo grupo.id ana.id
      (otro, _, juan) <- runDb grupoDeDos
      _ <- runDb $ editarParticipante (actorDe juan) otro.id juan.id "Juan Pérez" Nothing
      novedades <- runDb $ novedadesDe grupo.id ana.id
      novedades.cantidad `shouldBe` 0

    it "corta la cuenta en el tope" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      forM_ [1 .. topeDeNovedades + 5] $ \n ->
        runDb $ editarParticipante (actorDe juan) grupo.id juan.id ("Juan " <> show n) Nothing
      novedades <- runDb $ novedadesDe grupo.id ana.id
      novedades.cantidad `shouldBe` topeDeNovedades

    it "no trae nada si el participante es de otro grupo" $ \(RunDb runDb) -> do
      (grupo, _, _) <- runDb grupoDeDos
      (_, deOtro, _) <- runDb grupoDeDos
      runDb (fetchNovedades grupo.id deOtro.id) `shouldReturn` Nothing

  describe "fetchGruposForUser" $ do
    it "trae en cada grupo las novedades del participante del usuario, igual que fetchNovedades" $ \(RunDb runDb) -> do
      user <- runDb $ createUser "yo@example.com" "Yo"
      (sinVer, yo, juan) <- runDb $ grupoDeUsuario user
      _ <- runDb $ editarParticipante (actorDe juan) sinVer.id juan.id "Juan Pérez" Nothing
      (visto, yoEnVisto, juanEnVisto) <- runDb $ grupoDeUsuario user
      _ <- runDb $ marcarHastaElUltimo visto.id yoEnVisto.id
      _ <- runDb $ editarParticipante (actorDe juanEnVisto) visto.id juanEnVisto.id "Juan Pérez" Nothing
      grupos <- runDb $ fetchGruposForUser user.id
      esperadas <- runDb $ sequence [(sinVer.id,) . (.cantidad) <$> novedadesDe sinVer.id yo.id, (visto.id,) . (.cantidad) <$> novedadesDe visto.id yoEnVisto.id]
      sort (fmap (\g -> (g.id, g.novedades)) grupos) `shouldBe` sort esperadas
      sort (fmap snd esperadas) `shouldBe` [1, 2]

    it "corta la cuenta en el tope" $ \(RunDb runDb) -> do
      user <- runDb $ createUser "yo@example.com" "Yo"
      (grupo, _, juan) <- runDb $ grupoDeUsuario user
      forM_ [1 .. topeDeNovedadesDelDashboard + 5] $ \n ->
        runDb $ editarParticipante (actorDe juan) grupo.id juan.id ("Juan " <> show n) Nothing
      grupos <- runDb $ fetchGruposForUser user.id
      fmap (.novedades) grupos `shouldBe` [topeDeNovedadesDelDashboard]

  describe "marcarEventosVistos" $ do
    it "no vuelve atrás si se marca un evento anterior" $ \(RunDb runDb) -> do
      (grupo, ana, juan) <- runDb grupoDeDos
      primero <- runDb $ ultimoEvento grupo.id
      _ <- runDb $ editarParticipante (actorDe juan) grupo.id juan.id "Juan Pérez" Nothing
      ultimo <- runDb $ marcarHastaElUltimo grupo.id ana.id
      runDb $ marcarEventosVistos grupo.id ana.id primero
      novedades <- runDb $ novedadesDe grupo.id ana.id
      novedades `shouldBe` Novedades{cantidad = 0, ultimoVisto = Just ultimo}

    it "no marca nada si el participante es de otro grupo" $ \(RunDb runDb) -> do
      (grupo, _, _) <- runDb grupoDeDos
      (otro, deOtro, _) <- runDb grupoDeDos
      ultimo <- runDb $ ultimoEvento grupo.id
      runDb $ marcarEventosVistos grupo.id deOtro.id ultimo
      novedades <- runDb $ novedadesDe otro.id deOtro.id
      novedades.ultimoVisto `shouldBe` Nothing

    it "no impide borrar al participante" $ \(RunDb runDb) -> do
      (grupo, _, juan) <- runDb grupoDeDos
      _ <- runDb $ marcarHastaElUltimo grupo.id juan.id
      resultado <- runDb $ deleteShallowParticipante sinActor grupo.id juan.id
      resultado `shouldBe` Right ()

grupoDeDos :: Pg (Grupo, Participante, Participante)
grupoDeDos = do
  grupo <- createGrupo "Viaje" "Ana"
  juan <- addParticipante sinActor grupo.id "Juan" >>= either (panic . show) pure
  case grupo.participantes of
    [ana] -> pure (grupo, ana, juan)
    _ -> panic "se esperaba un solo participante"

actorDe :: Participante -> Actor
actorDe participante = Actor{userId = Nothing, participante = Just participante.id}

ultimoEvento :: ULID -> Pg ULID
ultimoEvento grupoId = do
  pagina <- fetchEventos grupoId Nothing
  maybe (panic "el grupo no tiene eventos") (pure . (.id)) (headMay pagina.eventos)

marcarHastaElUltimo :: ULID -> ULID -> Pg ULID
marcarHastaElUltimo grupoId participanteId = do
  ultimo <- ultimoEvento grupoId
  marcarEventosVistos grupoId participanteId ultimo
  pure ultimo

grupoDeUsuario :: User -> Pg (Grupo, Participante, Participante)
grupoDeUsuario user = do
  grupo <- createGrupoForUser "Viaje" user
  juan <- addParticipante sinActor grupo.id "Juan" >>= either (panic . show) pure
  case grupo.participantes of
    [yo] -> pure (grupo, yo, juan)
    _ -> panic "se esperaba un solo participante"

novedadesDe :: ULID -> ULID -> Pg Novedades
novedadesDe grupoId participanteId =
  fetchNovedades grupoId participanteId >>= maybe (panic "el participante no es del grupo") pure
