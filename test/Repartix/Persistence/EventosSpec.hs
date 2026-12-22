module Repartix.Persistence.EventosSpec (
  spec,
) where

import Data.Time (UTCTime (..), addUTCTime, fromGregorian, getCurrentTime)
import Database.Beam (all_, insert, insertValues, runInsert, runSelectReturningList, select)
import Database.Beam.Postgres (PgJSONB (..))
import Protolude
import Test.Hspec

import Repartix (Moneda (..))
import Repartix.Evento
import Repartix.Persistence (Pg, fetchEventos, registrarEvento)
import Repartix.Persistence.Schema (EventoGrupoT (..), GrupoT (..), PrimaryKey (GrupoId), RepartixDb (..), db)
import Repartix.Persistence.SpecHook
import Repartix.TestUtils (fakeUlid)
import Repartix.ULID (MonadGenerarULID (..), ULID)

spec :: SpecWith RunDb
spec = do
  describe "eventos_grupo" $ do
    it "guarda y devuelve las filas tal cual" $ \(RunDb runDb) -> do
      grupo <- runDb grupoSinEventos
      let conTodo =
            EventoGrupo
              { id = fakeUlid 1
              , grupo = GrupoId grupo
              , tipo = nombreDeEvento GrupoCongelado
              , entidad_id = Just (fakeUlid 2)
              , actor_user_id = Just (fakeUlid 3)
              , actor_participante_id = Just (fakeUlid 4)
              , payload = PgJSONB (ParticipanteAgregado AltaDeParticipante{participante = RefParticipante{id = fakeUlid 2, nombre = "Juan"}, userId = Nothing})
              , ocurrido_at = UTCTime (fromGregorian 2026 12 18) 3600
              }
          sinNada =
            EventoGrupo
              { id = fakeUlid 5
              , grupo = GrupoId grupo
              , tipo = nombreDeEvento GrupoCongelado
              , entidad_id = Nothing
              , actor_user_id = Nothing
              , actor_participante_id = Nothing
              , payload = PgJSONB GrupoCongelado
              , ocurrido_at = UTCTime (fromGregorian 2026 12 18) 7200
              }
      leidas <- runDb $ do
        runInsert $ insert db.eventos_grupo $ insertValues [conTodo, sinNada]
        runSelectReturningList $ select $ all_ db.eventos_grupo
      sortOn (.id) leidas `shouldBe` [conTodo, sinNada]

  describe "registrarEvento y fetchEventos" $ do
    it "devuelve el evento con su actor" $ \(RunDb runDb) -> do
      grupo <- runDb grupoSinEventos
      let ana = fakeUlid 1
          actor = Actor{userId = Just (fakeUlid 9), participante = Just ana}
          evento = ParticipanteAgregado AltaDeParticipante{participante = RefParticipante{id = fakeUlid 2, nombre = "Juan"}, userId = Nothing}
      eventos <- runDb $ do
        registrarEvento grupo actor evento
        eventosDe grupo
      fmap (\e -> (e.actor, e.evento)) eventos
        `shouldBe` [(actor, evento)]

    it "guarda cuándo ocurrió" $ \(RunDb runDb) -> do
      grupo <- runDb grupoSinEventos
      antes <- addUTCTime (-0.001) <$> getCurrentTime
      eventos <- runDb $ do
        registrarEvento grupo sinActor GrupoCongelado
        eventosDe grupo
      despues <- getCurrentTime
      fmap (\e -> e.ocurridoAt >= antes && e.ocurridoAt <= despues) eventos `shouldBe` [True]

    it "sin actor guarda el actor vacío" $ \(RunDb runDb) -> do
      grupo <- runDb grupoSinEventos
      eventos <- runDb $ do
        registrarEvento grupo sinActor GrupoCongelado
        eventosDe grupo
      fmap (\e -> (e.actor, e.evento)) eventos
        `shouldBe` [(sinActor, GrupoCongelado)]

    it "no devuelve eventos de otros grupos" $ \(RunDb runDb) -> do
      grupo <- runDb grupoSinEventos
      otro <- runDb grupoSinEventos
      eventos <- runDb $ do
        registrarEvento otro sinActor GrupoCongelado
        eventosDe grupo
      eventos `shouldBe` []

    it "pagina de a 50 siguiendo el cursor, del más nuevo al más viejo, sin repetir ni saltear" $ \(RunDb runDb) -> do
      grupo <- runDb grupoSinEventos
      (todos, paginas) <- runDb $ do
        forM_ [1 .. 120 :: Int] $ \_ -> registrarEvento grupo sinActor GrupoCongelado
        todos <- runSelectReturningList $ select $ all_ db.eventos_grupo
        primera <- fetchEventos grupo Nothing
        segunda <- fetchEventos grupo primera.siguiente
        tercera <- fetchEventos grupo segunda.siguiente
        pure (todos, [primera, segunda, tercera])
      fmap (length . (.eventos)) paginas `shouldBe` [50, 50, 20]
      fmap (isJust . (.siguiente)) paginas `shouldBe` [True, True, False]
      fmap (.id) (concatMap (.eventos) paginas) `shouldBe` sortOn Down (fmap (.id) todos)

    it "con justo 50 eventos no hay página siguiente" $ \(RunDb runDb) -> do
      grupo <- runDb grupoSinEventos
      pagina <- runDb $ do
        forM_ [1 .. 50 :: Int] $ \_ -> registrarEvento grupo sinActor GrupoCongelado
        fetchEventos grupo Nothing
      (length pagina.eventos, pagina.siguiente) `shouldBe` (50, Nothing)

eventosDe :: ULID -> Pg [EventoGuardado]
eventosDe grupo = (.eventos) <$> fetchEventos grupo Nothing

grupoSinEventos :: Pg ULID
grupoSinEventos = do
  grupoId <- generarULID
  runInsert $ insert db.grupos $ insertValues [Grupo grupoId "Viaje" ARS Nothing]
  pure grupoId
