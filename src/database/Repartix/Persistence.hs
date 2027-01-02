{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TypeApplications #-}

module Repartix.Persistence (
  MissingPGRollSchema (..),
  LoginEvent (..),
  countRecentAttempts,
  recordAttempt,
  clearAttempts,
  deleteOldLoginAttempts,
  MonadPg (..),
  Pg,
  liftPg,
  ContextoPg (..),
  EspiaDeQueries (..),
  contextoPg,
  conConexionDelPool,
  conTransaccionDeEscritura,
  conTransaccionDeLecturaRapida,
  correrEnLaTransaccionDeAfuera,
  RegistroDeQueries,
  nuevoRegistro,
  registrarStatement,
  terminarStatement,
  fallarStatement,
  taparDetalle,
  anotarQueriesEnElSpan,
  resumirQuery,
  taparValores,
  makePool,
  openConnection,
  conUnaConexion,
  runMigration,
  recomputePagos,
  addParticipante,
  addParticipanteForUser,
  aplicarAccionDeRepartija,
  editarParticipante,
  usoDeParticipante,
  claimParticipante,
  unclaimParticipante,
  createGrupo,
  createGrupoForUser,
  db,
  deletePago,
  deleteRepartijaClaim,
  deleteShallowParticipante,
  fetchGrupo,
  fetchGruposForUser,
  fetchNombresDeGrupos,
  fetchMonedasConPagos,
  fetchUserById,
  fetchUserByEmail,
  createUser,
  updateUser,
  fetchParticipantes,
  UbicacionDeRepartija (..),
  fetchUbicacionDeRepartija,
  fetchPago,
  fetchRepartija,
  ConteoDeGastos (..),
  contarGastos,
  fetchShallowPagos,
  fetchPagadoYConsumido,
  fetchTasasDeCambio,
  fetchTransferencias,
  netosDeGrupo,
  CongelamientoRechazado (..),
  congelarGrupo,
  GrupoNoEditable (..),
  withGrupoDescongelado,
  guardarTasasDeCambio,
  borrarTransferencia,
  crearTransferenciaSaldada,
  desmarcarTransferenciaSaldada,
  editarTransferencia,
  marcarTransferenciaSaldada,
  normalizarTasa,
  recalcularResumenGasto,
  savePago,
  PagoDeOtroGrupo (..),
  saveRepartija,
  saveRepartijaClaim,
  marcarNoConsumio,
  desmarcarNoConsumio,
  unfreezeGrupo,
  updateGrupo,
  registrarEvento,
  fetchEventos,
  existeGrupo,
  fetchNovedades,
  marcarEventosVistos,
  topeDeNovedades,
  topeDeNovedadesDelDashboard,
  fetchUbicacionDeClaim,
  fetchDatosDeRetrospectiva,
) where

import Conferer qualified
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Pool qualified as Pool
import Data.String (String)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Data.Vector qualified as V
import Database.Beam as Beam
import Database.Beam.Backend.SQL (BeamSqlBackendCanSerialize)
import Database.Beam.Postgres hiding (Pg)
import Database.Beam.Postgres.Full hiding (insert)
import Database.Beam.Query.Internal (QNested, rewriteThread)
import Database.PostgreSQL.Simple (Only (..), SqlError, execute, query)
import Katip (KatipContext)
import OpenTelemetry.Trace.Core qualified as Otel

import Database.Beam.Postgres.UpdateReturning (updateReturningOldAndNew)
import Preludat
import Repartix qualified as M
import Repartix.Evento qualified as E
import Repartix.FechaActual (MonadFechaActual (..))
import Repartix.Persistence.EventoGuardado (entidadesDeEvento, leerEvento, payloadDeEvento, tipoDeEvento)
import Repartix.Persistence.Migration_2026_05_26_FixDates qualified as FixDates
import Repartix.Persistence.Pg
import Repartix.Persistence.ResumenGuardado (ResumenGuardado (..))
import Repartix.Persistence.ResumenGuardado qualified as ResumenGuardado
import Repartix.Persistence.Schema
import Repartix.Persistence.UbicacionDeRepartija (UbicacionDeRepartija (..))
import Repartix.PgRoll qualified as PgRoll
import Repartix.PorParticipante qualified as PorParticipante
import Repartix.Retrospectiva qualified as R
import Repartix.Telemetry qualified as Telemetry
import Repartix.ULID (MonadGenerarULID (..), ULID, nullUlid)
import Repartix.ULID qualified as ULID

openConnection :: Conferer.Config -> IO Connection
openConnection config = do
  connString <- Conferer.fetchFromConfig "database.url" config
  schema <- PgRoll.getLatestSchema
  conn <- connectPostgreSQL connString
  _ <- execute conn "SET search_path TO ?" (Only schema)
  pure conn

conUnaConexion :: Conferer.Config -> (Connection -> IO a) -> IO a
conUnaConexion config = bracket (openConnection config) close

runMigration :: (Telemetry.MonadTelemetry m, KatipContext m, MonadPg m) => [String] -> m ()
runMigration args = do
  let nombre = Text.unwords $ fmap toS args
      correr accion =
        Telemetry.inSpan ("migration " <> nombre) $ do
          Telemetry.logInfo "migration.start" [Telemetry.logAttr "app.migration" nombre]
          void accion
          Telemetry.logInfo "migration.done" [Telemetry.logAttr "app.migration" nombre]
  case args of
    ["fix-pagos-fecha"] -> correr $ runBeamWrite $ liftPg FixDates.run
    ["recompute-pagos"] -> correr recomputePagos
    ["prune-login-attempts"] -> correr $ runBeamWrite deleteOldLoginAttempts
    _ -> do
      Telemetry.logWarn "migration.unknown" [Telemetry.logAttr "app.migration" nombre]
      liftIO exitFailure

makePool :: Conferer.Config -> IO (Pool.Pool Connection)
makePool config = do
  connString <- Conferer.fetchFromConfig "database.url" config
  schema <- PgRoll.getLatestSchema
  pool <-
    Pool.newPool
      $ Pool.defaultPoolConfig
        ( do
            conn <- connectPostgreSQL connString
            _ <- execute conn "SET search_path TO ?" (Only schema)
            pure conn
        )
        close
        60
        60
  Pool.withResource pool $ \conn -> do
    actualSchema <- query @_ @(Only Text) conn "SELECT schema_name FROM information_schema.schemata WHERE schema_name = ?;" (Only schema)
    when (length actualSchema /= 1)
      $ throwIO
      $ MissingPGRollSchema schema
  pure pool

newtype MissingPGRollSchema = MissingPGRollSchema
  { schemaName :: String
  }
  deriving stock (Show)
  deriving anyclass (Exception)

data PagoDeOtroGrupo = PagoDeOtroGrupo
  deriving stock (Show, Eq)
  deriving anyclass (Exception)

createGrupo :: Text -> Text -> Pg M.Grupo
createGrupo nombre nombreDelCreador =
  createGrupoWith nombre nombreDelCreador Nothing

createGrupoForUser :: Text -> M.User -> Pg M.Grupo
createGrupoForUser nombre cuentaDelCreador =
  createGrupoWith nombre cuentaDelCreador.nombre (Just cuentaDelCreador)

createGrupoWith :: Text -> Text -> Maybe M.User -> Pg M.Grupo
createGrupoWith nombre nombreDelCreador cuentaDelCreador = do
  newGrupoId <- generarULID
  runInsert
    $ insert db.grupos
    $ insertValues
      [ Grupo newGrupoId nombre M.ARS Nothing
      ]
  creadorId <- generarULID
  let creador =
        M.Participante
          { M.id = creadorId
          , M.nombre = nombreDelCreador
          , M.user = cuentaDelCreador
          , M.datosDeCobro = Nothing
          }
  runInsert
    $ insert db.participantes
    $ insertValues [Participante creadorId (GrupoId newGrupoId) nombreDelCreador (UserId (fmap (.id) cuentaDelCreador)) Nothing]
  registrarEvento newGrupoId E.Actor{E.userId = fmap (.id) cuentaDelCreador, E.participante = Just creadorId}
    $ E.GrupoCreado
      E.DatosDeGrupo
        { E.nombre = nombre
        , E.monedaPorDefecto = M.ARS
        , E.participantes = [E.altaDeParticipante creador]
        }
  pure
    $ M.Grupo
      { M.id = newGrupoId
      , M.nombre = nombre
      , M.participantes = [creador]
      , M.monedaPorDefecto = M.ARS
      , M.congeladoAt = Nothing
      , M.tasasDeCambio = mempty
      , M.monedasConPagos = mempty
      }

updateUser :: ULID -> Text -> Maybe Text -> Pg M.User
updateUser userId rawNombre datosDeCobro = do
  let nombre = Text.strip rawNombre
  runUpdate
    $ update
      db.users
      (\u -> mconcat [u.nombre <-. val_ nombre, u.datos_de_cobro <-. val_ datosDeCobro])
      (\u -> u.id ==. val_ userId)
  fetchUserById userId
    `orElseMay` fail ("user vanished while updating: " <> show userId)

fetchUserById :: ULID -> Pg (Maybe M.User)
fetchUserById userId = do
  existing <- runSelectReturningOne $ select $ do
    u <- all_ db.users
    guard_ (u.id ==. val_ userId)
    pure u
  pure $ fmap toModelUser existing

fetchUserByEmail :: M.Email -> Pg (Maybe M.User)
fetchUserByEmail email = do
  existing <- runSelectReturningOne $ select $ do
    u <- all_ db.users
    guard_ (u.email ==. val_ email)
    pure u
  pure $ fmap toModelUser existing

createUser :: M.Email -> Text -> Pg M.User
createUser email rawNombre = do
  let nombre = Text.strip rawNombre
  newId <- generarULID
  now <- conseguirFechaActual
  runInsert
    $ insert db.users
    $ insertValues
      [ User{id = newId, email = email, nombre = nombre, created_at = now, datos_de_cobro = Nothing}
      ]
  pure
    $ M.User
      { M.id = newId
      , M.email = email
      , M.nombre = nombre
      , M.datosDeCobro = Nothing
      }

toModelUser :: User -> M.User
toModelUser u =
  M.User
    { M.id = u.id
    , M.email = u.email
    , M.nombre = u.nombre
    , M.datosDeCobro = u.datos_de_cobro
    }

attemptWindow :: NominalDiffTime
attemptWindow = 15 * 60

countRecentAttempts :: M.Email -> Pg Int
countRecentAttempts email = do
  now <- conseguirFechaActual
  let cutoff = now & addUTCTime (negate attemptWindow)
  mCount <-
    runSelectReturningOne
      $ select
      $ aggregate_ (\_ -> as_ @Int64 countAll_)
      $ do
        a <- all_ db.login_attempts
        guard_ (a.email ==. val_ email &&. a.created_at >=. val_ cutoff)
        pure a
  pure $ maybe 0 fromIntegral mCount

recordAttempt :: M.Email -> LoginEvent -> Pg ()
recordAttempt email event = do
  newId <- generarULID
  now <- conseguirFechaActual
  runInsert
    $ insert db.login_attempts
    $ insertValues
      [LoginAttempt{id = newId, email = email, details = PgJSONB event, created_at = now}]
  let cutoff = now & addUTCTime (negate attemptWindow)
  runDelete
    $ delete
      db.login_attempts
      (\a -> a.email ==. val_ email &&. a.created_at <. val_ cutoff)

clearAttempts :: M.Email -> Pg ()
clearAttempts email = do
  runDelete
    $ delete
      db.login_attempts
      (\a -> a.email ==. val_ email)

deleteOldLoginAttempts :: Pg ()
deleteOldLoginAttempts = do
  now <- conseguirFechaActual
  let cutoff = now & addUTCTime (negate attemptWindow)
  runDelete
    $ delete
      db.login_attempts
      (\a -> a.created_at <. val_ cutoff)

fetchGrupo :: ULID -> Pg (Maybe M.Grupo)
fetchGrupo aGrupoId = do
  maybeGrupo <- runSelectReturningOne $ select $ do
    g <- all_ db.grupos
    guard_ (g.id ==. val_ aGrupoId)
    pure g

  case maybeGrupo of
    Nothing -> pure Nothing
    Just grupo -> do
      participantes <- fetchParticipantes aGrupoId
      tasasDeCambio <- fetchTasasDeCambio aGrupoId
      monedasConPagos <- fetchMonedasConPagos aGrupoId
      pure
        $ Just
        $ M.Grupo
          { M.id = grupo.id
          , M.nombre = grupo.nombre
          , M.participantes = participantes
          , M.congeladoAt = grupo.congelado_at
          , M.monedaPorDefecto = grupo.moneda_por_defecto
          , M.tasasDeCambio = tasasDeCambio
          , M.monedasConPagos = monedasConPagos
          }

-- | Los grupos donde el usuario reclamó un participante, cada uno con lo que
-- le importa de él ('M.EstadoParaUsuario').
--
-- Primero los que tuvieron actividad más reciente: el último pago cargado o,
-- si todavía no tiene pagos, la creación del grupo. Las dos cosas salen de
-- comparar ULIDs, que ordenan por fecha de creación; así un grupo recién
-- creado queda arriba en vez de al fondo con los que no tienen pagos.
fetchGruposForUser :: ULID -> Pg [M.GrupoParaUsuario]
fetchGruposForUser userId = do
  filas <- runSelectReturningList $ select $ do
    orderBy_ (\((grupoId, _, _, _), _, ultimoPago) -> desc_ (fromMaybe_ (just_ grupoId) ultimoPago))
      $ aggregate_
        ( \(grupo, participanteId, pago) ->
            (
              ( group_ grupo.id
              , group_ grupo.nombre
              , group_ grupo.moneda_por_defecto
              , group_ grupo.congelado_at
              )
            , group_ participanteId
            , max_ pago.pagoId
            )
        )
      $ do
        grupo <- all_ db.grupos
        participante <- all_ db.participantes
        guard_ (participante.grupo ==. GrupoId grupo.id)
        guard_ (participante.user ==. UserId (val_ (Just userId)))
        pago <- leftJoin_ (all_ db.pagos) (\pago -> pago.pagoGrupo ==. GrupoId grupo.id)
        pure (grupo, participante.id, pago)
  -- Lo que hace falta para el estado de cada grupo se pide una vez para todos,
  -- no una por grupo: la cantidad de queries no crece con la lista. Netos,
  -- tasas y conteos solo los usan los abiertos.
  let todos = filas & fmap (\((grupoId, _, _, _), _, _) -> grupoId)
      abiertos = filas & mapMaybe (\((grupoId, _, _, congeladoAt), _, _) -> grupoId <$ guard (isNothing congeladoAt))
  transferencias <- fetchTransferenciasDeGrupos todos
  netos <- netosDeGrupos abiertos
  tasas <- fetchTasasDeCambioDeGrupos abiertos
  conteos <- contarGastosDeGrupos abiertos
  novedades <- novedadesDeUsuario userId

  pure
    $ filas
    & fmap
      ( \((grupoId, nombre, monedaPorDefecto, congeladoAt), participanteId, _ultimoPago) ->
          let
            participante = M.ParticipanteId participanteId
            transferenciasDelGrupo = delGrupo grupoId [] transferencias
          in
            M.GrupoParaUsuario
              { M.id = grupoId
              , M.nombre = nombre
              , M.monedaPorDefecto = monedaPorDefecto
              , M.novedades = delGrupo grupoId 0 novedades
              , -- Lo mismo que muestra la página del grupo arriba de todo,
                -- recortado a un participante: abierto, su neto; congelado, lo
                -- que le falta transferir.
                M.estado = case congeladoAt of
                  Just _ ->
                    M.EnGrupoCongelado $ M.pendienteDe participante transferenciasDelGrupo
                  Nothing ->
                    let conteo = delGrupo grupoId ConteoDeGastos{total = 0, invalidos = 0} conteos
                    in M.EnGrupoAbierto
                         M.AbiertoParaUsuario
                           { M.neto =
                               M.netoConsolidadoDe
                                 participante
                                 (M.tablaDeTasas monedaPorDefecto (delGrupo grupoId [] tasas))
                                 (delGrupo grupoId mempty netos <> M.netosDeTransferencias transferenciasDelGrupo)
                           , M.cantidadPagos = conteo.total
                           , M.cantidadPagosInvalidos = conteo.invalidos
                           }
              }
      )

fetchNombresDeGrupos :: [ULID] -> Pg [(ULID, Text)]
fetchNombresDeGrupos [] = pure []
fetchNombresDeGrupos grupoIds = do
  runSelectReturningList $ select $ do
    grupo <- orderBy_ (desc_ . (.id)) (all_ db.grupos)
    guard_ (grupo.id `in_` fmap val_ grupoIds)
    pure (grupo.id, grupo.nombre)

fetchPago :: ULID -> ULID -> Pg M.Pago
fetchPago grupoId pagoId = do
  (dbPago :: Pago) <-
    fromMaybe (panic "Pago not found")
      <$> runSelectReturningOne
        ( select $ do
            pago <- all_ db.pagos
            guard_ (pago.pagoId ==. val_ pagoId)
            guard_ (pago.pagoGrupo ==. val_ (GrupoId grupoId))
            pure pago
        )

  (pagadores :: M.Distribucion) <- fromMaybe (panic "Pagadores not found") <$> fetchDistribucion dbPago.pagoMoneda (case dbPago.distribucion_pagadores of DistribucionId ulid -> ulid)
  (deudores :: M.Distribucion) <- fromMaybe (panic "deudores not found") <$> fetchDistribucion dbPago.pagoMoneda (case dbPago.distribucion_deudores of DistribucionId ulid -> ulid)

  pure
    M.Pago
      { M.pagoId = dbPago.pagoId
      , M.monto = desdeUnidadesMinimas dbPago.pagoMoneda dbPago.pagoMontoEnUnidadesMinimas
      , M.moneda = dbPago.pagoMoneda
      , M.nombre = dbPago.pagoNombre
      , M.fecha = dbPago.fecha
      , M.pagadores = pagadores
      , M.deudores = deudores
      }

-- | Cuántos gastos tiene un grupo y cuántos de ellos no están bien.
data ConteoDeGastos = ConteoDeGastos
  { total :: Int
  , invalidos :: Int
  }
  deriving stock (Show, Eq)

-- | Los dos conteos de un grupo.
--
-- Se cuenta en la base: para dos enteros no hace falta traer los gastos ni sus
-- filas de 'pagado_y_consumido_en_gasto'. Y van juntos porque salen de la misma pasada.
--
-- Qué cuenta como válido lo decide 'esValido_', al lado del decoder del blob.
contarGastos :: ULID -> Pg ConteoDeGastos
contarGastos grupoId =
  filasDeConteoDeGastos (UnGrupo grupoId) <&> \case
    -- Agrupado por grupo, el que no tiene gastos no devuelve ninguna fila.
    [] -> ConteoDeGastos{total = 0, invalidos = 0}
    (_, conteo) : _ -> conteo

-- | 'contarGastos' de varios grupos en una sola query. El grupo sin gastos no
-- aparece en el mapa.
contarGastosDeGrupos :: [ULID] -> Pg (Map ULID ConteoDeGastos)
contarGastosDeGrupos grupoIds =
  Map.fromList <$> filasDeConteoDeGastos (VariosGrupos grupoIds)

filasDeConteoDeGastos :: CualesGrupos -> Pg [(ULID, ConteoDeGastos)]
filasDeConteoDeGastos cuales = do
  filas <- runSelectReturningList $ select $ do
    aggregate_
      ( \pago ->
          ( group_ pago.pagoGrupo
          , as_ @Int32 countAll_
          , fromMaybe_ 0 $ sum_ $ ifThenElse_ (ResumenGuardado.esValido_ pago.resumen) (val_ 0) (val_ (1 :: Int32))
          )
      )
      $ do
        pago <- all_ db.pagos
        guard_ (grupoEs_ cuales pago.pagoGrupo)
        pure pago
  pure
    $ filas
    & fmap
      ( \(GrupoId grupoId, cantidad, malos) ->
          (grupoId, ConteoDeGastos{total = fromIntegral cantidad, invalidos = fromIntegral malos})
      )

-- | Qué grupos lee una query. Las lecturas por grupo se escriben una sola vez,
-- devolviendo cada fila con el grupo al que pertenece, y cada variante arma su
-- resultado: la de un grupo usa las filas tal cual, la de varios las agrupa.
data CualesGrupos
  = UnGrupo ULID
  | VariosGrupos [ULID]

-- | El filtro de 'CualesGrupos' sobre la columna del grupo. Uno solo es un
-- @=@, como siempre; sin grupos es @FALSE@ en vez de @IN ()@, que Postgres no
-- acepta.
grupoEs_ :: CualesGrupos -> PrimaryKey GrupoT (QExpr Postgres s) -> QExpr Postgres s Bool
grupoEs_ (UnGrupo grupoId) grupo = grupo ==. GrupoId (val_ grupoId)
grupoEs_ (VariosGrupos []) _ = val_ False
grupoEs_ (VariosGrupos grupoIds) (GrupoId grupo) = grupo `in_` fmap val_ grupoIds

-- | Las filas de varios grupos en una lista por grupo, cada una en el orden en
-- que vinieron.
agruparPorGrupo :: [(ULID, a)] -> Map ULID [a]
agruparPorGrupo filas =
  filas
    & fmap (\(grupoId, fila) -> (grupoId, [fila]))
    -- 'flip' porque 'fromListWith' pone adelante lo que viene después.
    & Map.fromListWith (flip (<>))

-- | Lo de un grupo dentro de lo que trajo una lectura de varios.
delGrupo :: ULID -> a -> Map ULID a -> a
delGrupo grupoId porDefecto = Map.findWithDefault porDefecto grupoId

escribirPagadoYConsumido :: ULID -> M.Pago -> M.ResumenGasto -> Pg ([PagadoYConsumidoEnGasto], [PagadoYConsumidoEnGasto])
escribirPagadoYConsumido grupoId pago resumen = do
  let pagado = M.comoPorParticipante resumen.pagado
      consumido = M.comoPorParticipante resumen.consumido
      montoDe participante = fromMaybe 0 . PorParticipante.buscar participante
      -- Un gasto inválido también deja sus filas, con lo que se sabe hasta
      -- ahora: el balance del grupo lo cuenta aunque no cierre.
      filas =
        PorParticipante.combinarCon const pagado consumido
          & PorParticipante.participantes
          & fmap
            ( \participante ->
                PagadoYConsumidoEnGasto
                  { gasto = PagoId pago.pagoId
                  , participante = participanteId2Persistent participante
                  , grupo = GrupoId grupoId
                  , moneda = pago.moneda
                  , pagado_en_unidades_minimas =
                      aUnidadesMinimas pago.moneda $ montoDe participante pagado
                  , consumido_en_unidades_minimas =
                      aUnidadesMinimas pago.moneda $ montoDe participante consumido
                  }
            )

  viejas <-
    runPgDeleteReturningList
      $ deleteReturning
        db.pagado_y_consumido_en_gasto
        (\pn -> pn.gasto ==. val_ (PagoId pago.pagoId))
        identity
  unless (null filas)
    $ runInsert
    $ insert db.pagado_y_consumido_en_gasto
    $ insertValues filas
  pure (viejas, filas)

aUnidadesMinimas :: M.Moneda -> M.Monto -> UnidadesMinimas
aUnidadesMinimas moneda monto
  | M.getLugaresDespuesDeLaComa monto > escala =
      panic
        $ "monto con más precisión que "
        <> show moneda
        <> ", que tiene "
        <> show escala
        <> " decimales: "
        <> show monto
  | otherwise = fromIntegral $ M.mantisaEn escala monto
  where
    escala = M.escalaDe moneda

aUnidadesMinimasMaybe :: M.Moneda -> Maybe M.Monto -> Maybe UnidadesMinimas
aUnidadesMinimasMaybe moneda = fmap (aUnidadesMinimas moneda)

desdeUnidadesMinimas :: M.Moneda -> UnidadesMinimas -> M.Monto
desdeUnidadesMinimas moneda unidades =
  M.mkMonto (M.escalaDe moneda) (fromIntegral unidades)

desdeUnidadesMinimasMaybe :: M.Moneda -> Maybe UnidadesMinimas -> Maybe M.Monto
desdeUnidadesMinimasMaybe moneda = fmap (desdeUnidadesMinimas moneda)

fetchDistribucionMontoEquitativoItems :: ULID -> Pg [M.ParticipanteId]
fetchDistribucionMontoEquitativoItems distribucionMontoEquitativoId = do
  items <- runSelectReturningList $ select $ do
    item <- all_ db.distribuciones_monto_equitativo_items
    guard_ (item.distribucion ==. DistribucionMontoEquitativoId (val_ distribucionMontoEquitativoId))
    pure item
  pure $ items & fmap (\item -> M.ParticipanteId $ case item.participante of ParticipanteId ulid -> ulid)

-- | Las distribuciones de montos específicos viejas se leen como partes con
-- montos fijos.
fetchDistribucionMontosEspecificosItems :: M.Moneda -> ULID -> Pg [M.Parte]
fetchDistribucionMontosEspecificosItems moneda distribucionMontosEspecificosId = do
  items <- runSelectReturningList $ select $ do
    item <- all_ db.distribuciones_montos_especificos_items
    guard_ (item.distribucion ==. DistribucionMontosEspecificosId (val_ distribucionMontosEspecificosId))
    pure item
  pure
    $ items
    & fmap
      ( \item ->
          M.MontoFijo
            (desdeUnidadesMinimas moneda item.monto_en_unidades_minimas)
            (M.ParticipanteId $ case item.participante of ParticipanteId ulid -> ulid)
      )

fetchDistribucionPartesItems :: M.Moneda -> ULID -> Pg [M.Parte]
fetchDistribucionPartesItems moneda distribucionPartesId = do
  items <- runSelectReturningList $ select $ do
    item <- all_ db.distribuciones_partes_items
    guard_ (item.distribucion ==. DistribucionPartesId (val_ distribucionPartesId))
    pure item
  pure $ fmap (parteDesdeFila moneda) items

parteDesdeFila :: M.Moneda -> DistribucionPartesItem -> M.Parte
parteDesdeFila moneda item =
  let participante = M.ParticipanteId $ case item.participante of ParticipanteId ulid -> ulid
  in case (desdeUnidadesMinimasMaybe moneda item.monto_en_unidades_minimas, item.cuota) of
       (Just monto, Just cuota) -> M.PonderadoYMontoFijo monto (fromIntegral cuota) participante
       (Just monto, Nothing) -> M.MontoFijo monto participante
       (Nothing, Just cuota) -> M.Ponderado (fromIntegral cuota) participante
       (Nothing, Nothing) -> panic $ "DistribucionPartesItem sin monto ni cuota: " <> show item.id

fetchDistribucion :: M.Moneda -> ULID -> Pg (Maybe M.Distribucion)
fetchDistribucion moneda distribucionId = do
  dbDistribucion :: Distribucion <- fmap (fromMaybe (panic "Pago not found")) $ runSelectReturningOne $ select $ do
    distribucion <- all_ db.distribuciones
    guard_ (distribucion.id ==. val_ distribucionId)
    pure distribucion

  tipo <- case dbDistribucion.tipo of
    "DistribucionMontoEquitativo" -> do
      dbDistribucionMontoEquitativo :: Maybe DistribucionMontoEquitativo <- runSelectReturningOne $ select $ do
        distribucionMontoEquitativo <- all_ db.distribuciones_monto_equitativo
        guard_ (distribucionMontoEquitativo.distribucion ==. DistribucionId (val_ distribucionId))
        pure distribucionMontoEquitativo

      case dbDistribucionMontoEquitativo of
        Nothing -> pure Nothing
        Just dbDistrib -> do
          participantes <- fetchDistribucionMontoEquitativoItems dbDistrib.id
          -- Las distribuciones equitativas viejas se leen como partes con una
          -- ponderación de 1 para cada participante.
          pure
            $ Just
            $ M.TipoDistribucionPartes
            $ M.DistribucionPartes
              { M.id = dbDistrib.id
              , M.partes = participantes & fmap (M.Ponderado 1)
              }
    "DistribucionMontosEspecificos" -> do
      dbDistribucionMontosEspecificos :: Maybe DistribucionMontosEspecifico <- runSelectReturningOne $ select $ do
        distribucionMontosEspecificos <- all_ db.distribuciones_montos_especificos
        guard_ (distribucionMontosEspecificos.distribucion ==. DistribucionId (val_ distribucionId))
        pure distribucionMontosEspecificos

      case dbDistribucionMontosEspecificos of
        Nothing -> pure Nothing
        Just dbDistrib -> do
          partes <- fetchDistribucionMontosEspecificosItems moneda dbDistrib.id
          pure
            $ Just
            $ M.TipoDistribucionPartes
            $ M.DistribucionPartes
              { M.id = dbDistrib.id
              , M.partes = partes
              }
    "Repartija" -> do
      repartijaId <- fmap (fromMaybe (panic "Repartija not found")) $ runSelectReturningOne $ select $ do
        r <- all_ db.repartijas
        guard_ (r.distribucion ==. DistribucionId (val_ dbDistribucion.id))
        pure r.id
      repartija <- fetchRepartijaExistente repartijaId
      pure $ Just $ M.TipoDistribucionRepartija repartija.repartija
    "DistribucionPartes" -> do
      dbDistribucionPartes :: Maybe DistribucionPartes <- runSelectReturningOne $ select $ do
        distribucionPartes <- all_ db.distribuciones_partes
        guard_ (distribucionPartes.distribucion ==. DistribucionId (val_ distribucionId))
        pure distribucionPartes

      case dbDistribucionPartes of
        Nothing -> pure Nothing
        Just dbDistrib -> do
          partes <- fetchDistribucionPartesItems moneda dbDistrib.id
          pure
            $ Just
            $ M.TipoDistribucionPartes
            $ M.DistribucionPartes
              { M.id = dbDistrib.id
              , M.partes = partes
              }
    _ -> pure Nothing

  case tipo of
    (Just tipoData) ->
      pure
        $ Just
        $ M.Distribucion
          { M.id = dbDistribucion.id
          , M.tipo = tipoData
          }
    _ -> pure Nothing

-- | Los gastos de un grupo con lo del resumen que es igual para todos. Lo de
-- cada participante lo trae 'fetchPagadoYConsumido'.
--
-- Leer nunca calcula: el resumen de un gasto queda escrito por la misma
-- transacción que lo modifica ('guardarResumenDeGasto'), así que acá siempre
-- tiene que estar. Si falta es que algo lo dejó a medias, y eso se arregla
-- corriendo el backfill, no disimulándolo en cada lectura.
fetchShallowPagos :: ULID -> Pg [M.ShallowPago]
fetchShallowPagos grupoId = do
  dbPagos <- runSelectReturningList $ select $ do
    pago <-
      all_ db.pagos
        & orderBy_ (desc_ . (.pagoId))
    guard_ (pago.pagoGrupo ==. GrupoId (val_ grupoId))
    pure pago
  pure $ fmap toShallowPago dbPagos

toShallowPago :: Pago -> M.ShallowPago
toShallowPago pago =
  M.ShallowPago
    { M.pagoId = pago.pagoId
    , M.resumen =
        M.ResumenGastoForFrontend
          { M.errores = pago.resumen.errores
          , M.participantesEnRepartija = pago.resumen.participantesEnRepartija
          , M.noConsumieronEnRepartija = pago.resumen.noConsumieronEnRepartija
          }
    , M.nombre = pago.pagoNombre
    , M.monto = desdeUnidadesMinimas pago.pagoMoneda pago.pagoMontoEnUnidadesMinimas
    , M.moneda = pago.pagoMoneda
    , M.fecha = pago.fecha
    }

-- | Cuánto puso y consumió un participante en cada gasto del grupo, de una
-- query sobre el cache y sin joinear 'pagos': la fila sabe de qué grupo es. Un
-- gasto donde no aparece no viene. Uno inválido viene con lo que se sabe hasta
-- ahora.
--
-- Los números salen de las filas, que un cambio de formato del jsonb del
-- resumen no toca: siguen siendo correctos aunque el resto venga en default.
fetchPagadoYConsumido :: ULID -> M.ParticipanteId -> Pg [M.PagadoYConsumido]
fetchPagadoYConsumido grupoId participanteId = do
  filas <- runSelectReturningList $ select $ do
    fila <- all_ db.pagado_y_consumido_en_gasto
    guard_ (fila.grupo ==. GrupoId (val_ grupoId))
    guard_ (fila.participante ==. ParticipanteId (val_ (M.participanteId2ULID participanteId)))
    pure fila
  pure
    $ filas
    & fmap
      ( \fila ->
          M.PagadoYConsumido
            { M.pagoId = case fila.gasto of PagoId p -> p
            , M.pagado = desdeUnidadesMinimas fila.moneda fila.pagado_en_unidades_minimas
            , M.consumido = desdeUnidadesMinimas fila.moneda fila.consumido_en_unidades_minimas
            }
      )

-- | Los netos de un grupo sumados en la base, sin traer ningún gasto.
--
-- Incluye los gastos inválidos con lo que tienen hasta ahora, así que mientras
-- haya alguno los netos pueden no sumar cero.
netosDeGrupo :: ULID -> Pg (M.PorMoneda (M.Netos M.Monto))
netosDeGrupo grupoId = foldMap snd <$> filasDeNetos (UnGrupo grupoId)

-- | 'netosDeGrupo' de varios grupos en una sola query.
netosDeGrupos :: [ULID] -> Pg (Map ULID (M.PorMoneda (M.Netos M.Monto)))
netosDeGrupos grupoIds = Map.fromListWith (<>) <$> filasDeNetos (VariosGrupos grupoIds)

-- | Una fila por grupo, participante y moneda, cada una ya como netos para
-- poder sumarlas con '<>'.
filasDeNetos :: CualesGrupos -> Pg [(ULID, M.PorMoneda (M.Netos M.Monto))]
filasDeNetos cuales = do
  filas <- runSelectReturningList $ select $ do
    aggregate_
      -- El cast es necesario: en Postgres SUM(bigint) devuelve numeric, y sin
      -- él la fila no decodifica.
      ( \(grupo, participante, moneda, neto) ->
          (group_ grupo, group_ participante, group_ moneda, cast_ (fromMaybe_ 0 (sum_ neto)) bigint)
      )
      $ do
        -- Una sola tabla: la fila del cache sabe de qué grupo es, así que la
        -- suma no toca 'pagos' para nada.
        fila <- all_ db.pagado_y_consumido_en_gasto
        guard_ (grupoEs_ cuales fila.grupo)
        let ParticipanteId participante = fila.participante
            GrupoId grupo = fila.grupo
        pure
          ( grupo
          , participante
          , fila.moneda
          , fila.pagado_en_unidades_minimas - fila.consumido_en_unidades_minimas
          )
  pure
    $ filas
    & fmap
      ( \(grupo, participante, moneda, neto) ->
          ( grupo
          , M.mkDeuda (M.ParticipanteId participante) (desdeUnidadesMinimas moneda neto)
              `M.enMoneda` moneda
          )
      )

fetchParticipantes :: ULID -> Pg [M.Participante]
fetchParticipantes grupoId = do
  rows <- runSelectReturningList $ select $ orderBy_ (\(p, _) -> asc_ p.id) $ do
    p <- all_ db.participantes
    guard_ (p.grupo ==. GrupoId (val_ grupoId))
    mOwner <- leftJoin_ (all_ db.users) (\u -> just_ (primaryKey u) ==. p.user)
    pure (p, mOwner)
  pure $ fmap (\(p, mOwner) -> toModelParticipante p (fmap toModelUser mOwner)) rows

toModelParticipante :: Participante -> Maybe M.User -> M.Participante
toModelParticipante p mOwner =
  M.Participante
    { M.id = p.id
    , M.nombre = p.nombre
    , M.user = mOwner
    , M.datosDeCobro = p.datos_de_cobro
    }

fetchParticipanteById :: ULID -> Pg M.Participante
fetchParticipanteById participanteId = do
  row <- runSelectReturningOne $ select $ do
    p <- all_ db.participantes
    guard_ (p.id ==. val_ participanteId)
    pure p
  case row of
    Nothing -> fail $ "participante vanished: " <> show participanteId
    Just p -> toModelParticipante p <$> fetchCuentaDe p

-- | 'M.NameAlreadyTaken' si la escritura choca con otro participante del grupo
-- que ya se llama así (los nombres son únicos por grupo). No se chequea antes de
-- escribir: el índice es el que decide, también cuando dos lo intentan a la vez.
nombreRepetidoError :: SqlError -> Maybe M.ParticipanteError
nombreRepetidoError = uniqueViolation "unique_participantes_in_grupo" M.NameAlreadyTaken

addParticipante :: E.Actor -> ULID -> Text -> Pg (Either M.ParticipanteError M.Participante)
addParticipante actor grupoId nombreIngresado = runExceptT $ do
  name <- ExceptT $ pure $ M.validarNombre nombreIngresado
  newId <- generarULID
  ExceptT
    $ tryJustPg nombreRepetidoError
    $ runInsert
    $ insert db.participantes
    $ insertValues
      [ Participante newId (GrupoId grupoId) name (UserId Nothing) Nothing
      ]
  let participante =
        M.Participante
          { M.id = newId
          , M.nombre = name
          , M.user = Nothing
          , M.datosDeCobro = Nothing
          }
  lift $ registrarEvento grupoId actor (E.ParticipanteAgregado (E.altaDeParticipante participante))
  pure participante

-- | Add a new participante already claimed by a user: the "I'm new here" of
-- someone who joins a grupo and isn't any of its participantes yet. Same
-- one-per-grupo rule as 'claimParticipante', checked in the same transaction, so
-- nothing is inserted when it is refused.
addParticipanteForUser :: ULID -> Text -> ULID -> Pg (Either M.ParticipanteClaimError M.Participante)
addParticipanteForUser grupoId nombreIngresado userId = runExceptT $ do
  name <- withExceptT M.ParticipanteError $ ExceptT $ pure $ M.validarNombre nombreIngresado
  existingClaim <- runSelectReturningOne $ select $ do
    p <- all_ db.participantes
    guard_ (p.grupo ==. GrupoId (val_ grupoId))
    guard_ (p.user ==. UserId (val_ (Just userId)))
    pure p.id
  when (isJust existingClaim) $ throwError M.AlreadyOwnAnotherParticipante

  newId <- generarULID
  withExceptT M.ParticipanteError
    $ ExceptT
    $ tryJustPg nombreRepetidoError
    $ runInsert
    $ insert db.participantes
    $ insertValues
      [ Participante newId (GrupoId grupoId) name (UserId (Just userId)) Nothing
      ]
  participante <- lift $ fetchParticipanteById newId
  lift $ registrarEvento grupoId (E.actorReclamado userId participante) (E.ParticipanteAgregado (E.altaDeParticipante participante))
  pure participante

-- | Cambiarle el nombre y los datos de cobro a un participante.
editarParticipante ::
  E.Actor -> ULID -> ULID -> Text -> Maybe Text -> Pg (Either M.ParticipanteError M.Participante)
editarParticipante actor grupoId participanteId nombreIngresado datosDeCobro = runExceptT $ do
  nombre <- ExceptT $ pure $ M.validarNombre nombreIngresado
  filas <-
    ExceptT
      $ tryJustPg nombreRepetidoError
      $ updateReturningOldAndNew
        db.participantes
        (\p -> mconcat [p.nombre <-. val_ nombre, p.datos_de_cobro <-. val_ datosDeCobro])
        (\p -> p.id ==. val_ participanteId &&. p.grupo ==. GrupoId (val_ grupoId))
  (viejo, filaNueva) <- pure (headMay filas) `orElseMay` throwError M.ParticipanteNotFound
  nuevo <- lift $ toModelParticipante filaNueva <$> fetchCuentaDe filaNueva
  lift
    $ forM_ (E.edicionDeParticipante (toModelParticipante viejo Nothing) nuevo)
    $ registrarEvento grupoId actor
    . E.ParticipanteEditado
  pure nuevo

fetchCuentaDe :: Participante -> Pg (Maybe M.User)
fetchCuentaDe participante = case participante.user of
  UserId (Just userId) -> fetchUserById userId
  UserId Nothing -> pure Nothing

-- | Claim a participante as belonging to a user. A user owns at most one
-- participante per grupo, enforced as a hard rule: the claim is refused if the
-- user already owns another participante in the same grupo (they must unclaim it
-- first). See 'M.ParticipanteClaimError' for the ways it can be refused.
--
-- Re-claiming the participante you already own is a no-op that succeeds.
claimParticipante :: ULID -> ULID -> ULID -> Pg (Either M.ParticipanteClaimError M.Participante)
claimParticipante grupoId participanteId userId = runExceptT $ do
  p <-
    runSelectReturningOne
      ( select $ do
          p <- all_ db.participantes
          guard_ (p.id ==. val_ participanteId)
          guard_ (p.grupo ==. GrupoId (val_ grupoId))
          pure p
      )
      `orElseMay` throwError (M.ParticipanteError M.ParticipanteNotFound)
  case p.user of
    UserId (Just ownerId)
      -- Re-claiming your own participante succeeds without changes.
      | ownerId == userId -> lift $ fetchParticipanteById participanteId
      | otherwise -> throwError M.ClaimedByOtherUser
    UserId Nothing -> do
      -- Refuse if the user already owns another participante in this grupo.
      existingClaim <- runSelectReturningOne $ select $ do
        other <- all_ db.participantes
        guard_ (other.grupo ==. GrupoId (val_ grupoId))
        guard_ (other.user ==. UserId (val_ (Just userId)))
        pure other.id
      case existingClaim of
        Just _ -> throwError M.AlreadyOwnAnotherParticipante
        Nothing -> do
          runUpdate
            $ update
              db.participantes
              (\row -> row.user <-. UserId (val_ (Just userId)))
              (\row -> row.id ==. val_ participanteId)
          participante <- lift $ fetchParticipanteById participanteId
          lift
            $ registrarEvento grupoId (E.actorReclamado userId participante)
            $ E.ParticipanteReclamado (E.reclamoDeParticipante userId participante)
          pure participante

unclaimParticipante :: ULID -> ULID -> ULID -> Pg M.Participante
unclaimParticipante grupoId participanteId userId = do
  liberados <-
    runPgUpdateReturningList
      $ updateReturning
        db.participantes
        (\row -> row.user <-. UserId (val_ Nothing))
        ( \row ->
            row.id
              ==. val_ participanteId
              &&. row.grupo
              ==. GrupoId (val_ grupoId)
              &&. row.user
              ==. UserId (val_ (Just userId))
        )
        (.id)
  participante <- fetchParticipanteById participanteId
  unless (null liberados)
    $ registrarEvento grupoId (E.actorReclamado userId participante)
    $ E.ParticipanteLiberado (E.reclamoDeParticipante userId participante)
  pure participante

-- | 'M.ParticipanteInUse' si algo todavía lo referencia (un gasto, por ejemplo):
-- lo rechaza la foreign key, no se chequea tabla por tabla.
deleteShallowParticipante :: E.Actor -> ULID -> ULID -> Pg (Either M.ParticipanteError ())
deleteShallowParticipante actor grupoId participanteId = runExceptT $ do
  borrados <-
    ExceptT
      $ tryJustPg (foreignKeyViolation "participantes" (fmap M.ParticipanteInUse . usoDeParticipante))
      $ runPgDeleteReturningList
      $ deleteReturning
        db.participantes
        (\p -> p.id ==. val_ participanteId &&. p.grupo ==. GrupoId (val_ grupoId))
        (\p -> (p.id, p.nombre))
  lift
    $ forM_ borrados
    $ \(borradoId, nombre) ->
      registrarEvento grupoId actor (E.ParticipanteBorrado E.RefParticipante{E.id = borradoId, E.nombre = nombre})

-- | Qué es lo que referencia a un participante, según la foreign key que frenó
-- el borrado. Tiene que estar cada una de las que apuntan a @participantes@:
-- una que falte se relanza y el borrado termina en un 500. Lo chequea un test
-- contra la base.
usoDeParticipante :: ByteString -> Maybe M.ParticipanteUsage
usoDeParticipante = \case
  "fk_pagado_y_consumido_participante__id" -> Just M.UsedInGasto
  "fk_monto_equitativo_item_participante__id" -> Just M.UsedInGasto
  "fk_montos_especificos_item_participante__id" -> Just M.UsedInGasto
  "fk_partes_item_participante__id" -> Just M.UsedInGasto
  "fk_partes_deudores_participante_id" -> Just M.UsedInGasto
  "fk_partes_pagadores_participante__id" -> Just M.UsedInGasto
  "fk_repartijas_claims_participante__id" -> Just M.UsedInRepartija
  "fk_repartija_no_consumieron_participante__id" -> Just M.UsedInRepartija
  "fk_transacciones_congeladas_participante_from__id" -> Just M.UsedInTransferencia
  "fk_transacciones_congeladas_participante_to__id" -> Just M.UsedInTransferencia
  _ -> Nothing

participanteId2Persistent :: M.ParticipanteId -> ParticipanteId
participanteId2Persistent (M.ParticipanteId p) = ParticipanteId p

savePago :: E.Actor -> ULID -> M.Pago -> Pg M.Pago
savePago actor grupoId pagoWithoutId = do
  pagoId <-
    if pagoWithoutId.pagoId == nullUlid
      then generarULID
      else pure pagoWithoutId.pagoId
  let pago = pagoWithoutId{M.pagoId = pagoId} :: M.Pago

  filaVieja <- runSelectReturningOne $ select $ do
    p <- all_ db.pagos
    guard_ (p.pagoId ==. val_ pagoId)
    pure p

  forM_ filaVieja $ \fila ->
    when (fila.pagoGrupo /= GrupoId grupoId) $ liftIO $ throwIO PagoDeOtroGrupo

  (distribucionPagadores, pagadoresEnLaBase) <- saveDistribucion pago.moneda pago.pagadores
  (distribucionDeudores, deudoresEnLaBase) <- saveDistribucion pago.moneda pago.deudores

  let guardado =
        pago
          { M.pagadores = distribucionPagadores
          , M.deudores = distribucionDeudores
          }
      resumen = M.getResumenGasto guardado

  runInsert
    $ insertOnConflict
      db.pagos
      ( insertValues
          [ Pago
              { pagoId = pago.pagoId
              , pagoGrupo = GrupoId grupoId
              , pagoNombre = pago.nombre
              , pagoMontoEnUnidadesMinimas = aUnidadesMinimas pago.moneda pago.monto
              , pagoMoneda = pago.moneda
              , distribucion_pagadores = DistribucionId distribucionPagadores.id
              , distribucion_deudores = DistribucionId distribucionDeudores.id
              , resumen = ResumenGuardado.resumen2Guardado resumen
              , fecha = pago.fecha
              }
          ]
      )
      (conflictingFields (\p -> p.pagoId))
      onConflictUpdateAll

  anteriores <- for filaVieja $ \vieja -> do
    let enLaBase (DistribucionId viejaId) nuevaId guardadaAntes
          | viejaId == nuevaId = pure guardadaAntes
          | otherwise = borrarDistribucion viejaId
        distribucionAnterior = (>>= distribucionAnteriorDeEvento vieja.pagoMoneda)
    pagadores <- distribucionAnterior <$> enLaBase vieja.distribucion_pagadores distribucionPagadores.id pagadoresEnLaBase
    deudores <- distribucionAnterior <$> enLaBase vieja.distribucion_deudores distribucionDeudores.id deudoresEnLaBase
    pure (vieja, pagadores, deudores)

  (pagadoYConsumidoViejo, _) <- escribirPagadoYConsumido grupoId guardado resumen

  case anteriores of
    Nothing -> registrarEvento grupoId actor (E.PagoCreado (E.datosDePago guardado))
    Just (fila, pagadores, deudores) ->
      forM_ (E.edicionDePago E.PagoAnterior{E.datos = datosDeFilaDePago fila pagadoYConsumidoViejo, E.pagadores = pagadores, E.deudores = deudores} guardado)
        $ registrarEvento grupoId actor
        . E.PagoEditado
  pure guardado

datosDeFilaDePago :: Pago -> [PagadoYConsumidoEnGasto] -> E.DatosDePago
datosDeFilaDePago fila pagadoYConsumido =
  E.DatosDePago
    { E.id = fila.pagoId
    , E.nombre = fila.pagoNombre
    , E.monto = desdeUnidadesMinimas fila.pagoMoneda fila.pagoMontoEnUnidadesMinimas
    , E.moneda = fila.pagoMoneda
    , E.fecha = fila.fecha
    , E.pagadoYConsumido = pagadoYConsumidoDeFilas pagadoYConsumido
    }

pagadoYConsumidoDeFilas :: [PagadoYConsumidoEnGasto] -> [E.PagadoYConsumidoDeParticipante]
pagadoYConsumidoDeFilas filas =
  filas
    & fmap
      ( \r ->
          E.PagadoYConsumidoDeParticipante
            { E.participante = ulidDeParticipante r.participante
            , E.pagado = desdeUnidadesMinimas r.moneda r.pagado_en_unidades_minimas
            , E.consumido = desdeUnidadesMinimas r.moneda r.consumido_en_unidades_minimas
            }
      )
    & sortOn (.participante)

ulidDeParticipante :: ParticipanteId -> ULID
ulidDeParticipante (ParticipanteId participanteId) = participanteId

recomputePagos :: forall m. (Telemetry.MonadTelemetry m, KatipContext m, MonadPg m) => m ()
recomputePagos = go 1 0 nullUlid
  where
    recomputePagosBatchSize = 100

    go :: Int -> Int -> ULID -> m ()
    go lote total ultimoId = do
      resultado <- Telemetry.inSpan' "recompute-pagos.lote" $ \span -> do
        Otel.addAttribute span "app.recompute.lote" lote
        batch <- runBeamFastRead $ runSelectReturningList $ select $ do
          limit_ recomputePagosBatchSize $ orderBy_ (asc_ . fst) $ do
            p <- all_ db.pagos
            guard_ (p.pagoId >. val_ ultimoId)
            pure (p.pagoId, p.pagoGrupo)
        resultado <- case NE.nonEmpty batch of
          Nothing -> pure Nothing
          Just batchNE -> do
            forM_ batchNE $ \(pagoId, GrupoId grupoId) ->
              runBeamWrite $ void $ recalcularResumenGasto grupoId pagoId
            pure $ Just (NE.length batchNE, fst $ NE.last batchNE)
        Otel.addAttribute span "app.recompute.pagos" $ maybe 0 fst resultado
        pure resultado
      case resultado of
        Nothing -> do
          Telemetry.logInfo
            "recompute_pagos.finished"
            [Telemetry.logAttr "app.recompute.total" total]
        Just (procesados, siguienteId) -> do
          let total' = total + procesados
          Telemetry.logInfo
            "recompute_pagos.lote"
            [ Telemetry.logAttr "app.recompute.lote" lote
            , Telemetry.logAttr "app.recompute.pagos" procesados
            , Telemetry.logAttr "app.recompute.total" total'
            ]
          go (succ lote) total' siguienteId

data DistribucionAnterior = DistribucionAnterior Text [DistribucionPartesItem]

distribucionAnteriorDeEvento :: M.Moneda -> DistribucionAnterior -> Maybe E.DistribucionDeEvento
distribucionAnteriorDeEvento moneda (DistribucionAnterior tipo partes) = case tipo of
  "DistribucionPartes" -> Just $ E.distribucionPorPartes (fmap (parteDesdeFila moneda) partes)
  "Repartija" -> Just E.DistribucionPorRepartija
  _ -> Nothing

borrarPartesDe :: ULID -> Pg [DistribucionPartesItem]
borrarPartesDe distribucionId =
  runPgDeleteReturningList
    $ deleteReturning
      db.distribuciones_partes_items
      ( \item ->
          exists_ $ do
            dp <- all_ db.distribuciones_partes
            guard_ (dp.distribucion ==. val_ (DistribucionId distribucionId))
            guard_ (item.distribucion ==. primaryKey dp)
            pure dp.id
      )
      identity

borrarDistribucion :: ULID -> Pg (Maybe DistribucionAnterior)
borrarDistribucion distribucionId = do
  partes <- borrarPartesDe distribucionId
  tipos <-
    runPgDeleteReturningList
      $ deleteReturning
        db.distribuciones
        (\d -> d.id ==. val_ distribucionId)
        (.tipo)
  pure $ (`DistribucionAnterior` partes) <$> headMay tipos

saveDistribucion :: M.Moneda -> M.Distribucion -> Pg (M.Distribucion, Maybe DistribucionAnterior)
saveDistribucion moneda distribucionWithoutId = do
  distribucionId <-
    if distribucionWithoutId.id == nullUlid
      then generarULID
      else pure distribucionWithoutId.id
  let distribucion = distribucionWithoutId{M.id = distribucionId} :: M.Distribucion

  oldTipo <- runSelectReturningOne $ select $ do
    d <- all_ db.distribuciones
    guard_ (d.id ==. val_ distribucionId)
    pure d.tipo

  anterior <- for oldTipo $ \t ->
    DistribucionAnterior t <$> if t == "DistribucionPartes" then borrarPartesDe distribucionId else pure []

  let nuevoTipo = tipoDistribucionToText distribucion.tipo
  case oldTipo of
    Just t | t /= nuevoTipo -> deleteDistribucionSubtipo t distribucionId
    _ -> pure ()

  runInsert
    $ insertOnConflict
      db.distribuciones
      ( insertValues
          [ Distribucion distribucion.id nuevoTipo
          ]
      )
      (conflictingFields (\d -> d.id))
      onConflictUpdateAll
  (\guardada -> (guardada, anterior)) <$> case distribucionWithoutId.tipo of
    M.TipoDistribucionRepartija repartijaWithoutId -> do
      repartija <- saveRepartija moneda distribucion.id repartijaWithoutId
      pure $ distribucion{M.tipo = M.TipoDistribucionRepartija repartija}
    M.TipoDistribucionPartes tipoWithoutId -> do
      tipoId <-
        if tipoWithoutId.id == nullUlid
          then generarULID
          else pure tipoWithoutId.id
      let tipo = tipoWithoutId{M.id = tipoId} :: M.DistribucionPartes

      runDelete
        $ delete
          db.distribuciones_partes
          (\dp -> dp.id /=. val_ tipo.id &&. dp.distribucion ==. val_ (DistribucionId distribucionId))

      runInsert
        $ insertOnConflict
          db.distribuciones_partes
          ( insertValues
              [ DistribucionPartes tipo.id (DistribucionId distribucion.id)
              ]
          )
          (conflictingFields (\dp -> (dp.id, dp.distribucion)))
          onConflictUpdateAll

      items <- forM tipo.partes $ \parte -> do
        itemId <- generarULID
        let mkItem participante monto cuota =
              DistribucionPartesItem
                itemId
                (DistribucionPartesId tipo.id)
                (participanteId2Persistent participante)
                (aUnidadesMinimasMaybe moneda monto)
                (fromIntegral <$> cuota)
        pure $ case parte of
          M.MontoFijo monto participante ->
            mkItem participante (Just monto) Nothing
          M.Ponderado cuota participante ->
            mkItem participante Nothing (Just cuota)
          M.PonderadoYMontoFijo monto cuota participante ->
            mkItem participante (Just monto) (Just cuota)

      runInsert
        $ insert db.distribuciones_partes_items
        $ insertValues items
      pure $ distribucion{M.tipo = M.TipoDistribucionPartes tipo}

tipoDistribucionToText :: M.TipoDistribucion -> Text
tipoDistribucionToText tipo = case tipo of
  M.TipoDistribucionRepartija _ -> "Repartija"
  M.TipoDistribucionPartes _ -> "DistribucionPartes"

deletePago :: E.Actor -> ULID -> ULID -> Pg ()
deletePago actor grupoId unId = do
  maybePago <- runSelectReturningOne $ select $ do
    p <- all_ db.pagos
    guard_ (p.pagoId ==. val_ unId)
    guard_ (p.pagoGrupo ==. GrupoId (val_ grupoId))
    pure p

  case maybePago of
    Nothing -> pure ()
    Just pago -> do
      pagadoYConsumido <-
        runPgDeleteReturningList
          $ deleteReturning
            db.pagado_y_consumido_en_gasto
            (\pn -> pn.gasto ==. val_ (PagoId unId))
            identity
      registrarEvento grupoId actor $ E.PagoBorrado (datosDeFilaDePago pago pagadoYConsumido)
      let DistribucionId pagadoresId = pago.distribucion_pagadores
      let DistribucionId deudoresId = pago.distribucion_deudores

      runDelete
        $ delete
          db.pagos
          (\p -> p.pagoId ==. val_ unId)
      deleteDistribucion pagadoresId
      deleteDistribucion deudoresId

-- | Borra la fila padre del subtipo indicado por el texto de tipo guardado.
-- Los items/claims asociados se eliminan por las FKs con ON DELETE CASCADE,
-- así que sólo hay que borrar la fila padre. Cubre también los tipos legados
-- por si la distribución empezó siendo uno de ellos.
deleteDistribucionSubtipo :: Text -> ULID -> Pg ()
deleteDistribucionSubtipo tipo distribucionId = case tipo of
  "DistribucionPartes" ->
    runDelete
      $ delete
        db.distribuciones_partes
        (\d -> d.distribucion ==. val_ (DistribucionId distribucionId))
  "Repartija" ->
    runDelete
      $ delete
        db.repartijas
        (\r -> r.distribucion ==. val_ (DistribucionId distribucionId))
  "DistribucionMontoEquitativo" ->
    runDelete
      $ delete
        db.distribuciones_monto_equitativo
        (\d -> d.distribucion ==. val_ (DistribucionId distribucionId))
  "DistribucionMontosEspecificos" ->
    runDelete
      $ delete
        db.distribuciones_montos_especificos
        (\d -> d.distribucion ==. val_ (DistribucionId distribucionId))
  _ -> pure ()

deleteDistribucion :: ULID -> Pg ()
deleteDistribucion distribucionId = do
  -- Most references to distribucion have on delete cascade so
  -- we don't need to delete them manually
  runDelete
    $ delete
      db.distribuciones
      (\d -> d.id ==. val_ distribucionId)

saveRepartija :: M.Moneda -> ULID -> M.Repartija -> Pg M.Repartija
saveRepartija moneda distribucionId repartijaSinId = do
  repartijaId <-
    if repartijaSinId.id == nullUlid
      then generarULID
      else pure repartijaSinId.id
  let repartija = repartijaSinId{M.id = repartijaId} :: M.Repartija

  runDelete
    $ delete
      db.repartijas
      (\r -> r.id /=. val_ repartija.id &&. r.distribucion ==. val_ (DistribucionId distribucionId))
  runInsert
    $ insertOnConflict
      db.repartijas
      ( insertValues
          [ Repartija
              { id = repartija.id
              , distribucion = DistribucionId distribucionId
              , extra_en_unidades_minimas = aUnidadesMinimas moneda repartija.extra
              , distribucion_de_sobras = distribucionDeSobrasToText repartija.distribucionDeSobras
              }
          ]
      )
      (conflictingFields (\r -> r.id))
      onConflictUpdateAll
  items <- saveRepartijaItems moneda repartijaId repartija.items

  claims <- claimsDeItems (fmap (RepartijaItemId . (.id)) items)
  noConsumieron <- noConsumieronDe repartijaId
  pure
    repartija
      { M.items = items
      , M.claims = claims
      , M.noConsumieron = noConsumieron
      }

saveRepartijaItems :: M.Moneda -> ULID -> [M.RepartijaItem] -> Pg [M.RepartijaItem]
saveRepartijaItems moneda repartijaId repartijaItemsWithoutId = do
  repartijaItems <- forM repartijaItemsWithoutId $ \repartijaItem -> do
    itemId <-
      if repartijaItem.id == nullUlid
        then generarULID
        else pure repartijaItem.id
    pure (repartijaItem{M.id = itemId} :: M.RepartijaItem)
  runDelete
    $ delete
      db.repartija_items
      ( \item ->
          item.repartijaitemRepartija
            ==. DistribucionRepartijaId (val_ repartijaId)
            &&. not_ (item.repartijaitemId `in_` [val_ i.id | i <- repartijaItems])
      )

  runInsert
    $ insertOnConflict
      db.repartija_items
      ( insertValues
          $ fmap
            ( \item ->
                RepartijaItem
                  { repartijaitemId = item.id
                  , repartijaitemRepartija = DistribucionRepartijaId repartijaId
                  , repartijaitemNombre = item.nombre
                  , repartijaitemMontoEnUnidadesMinimas = aUnidadesMinimas moneda item.monto
                  , repartijaitemCantidad = fromIntegral item.cantidad
                  }
            )
            repartijaItems
      )
      (conflictingFields (\item -> item.repartijaitemId))
      onConflictUpdateAll
  pure repartijaItems

fetchRepartija :: ULID -> Pg (Maybe M.RepartijaForFrontend)
fetchRepartija unRepartijaId = do
  fila :: Maybe (DistribucionRepartija, Text, ULID, M.Moneda) <- runSelectReturningOne $ select $ do
    repartija <- all_ db.repartijas
    guard_ (repartija.id ==. val_ unRepartijaId)
    pago <- pagoDeRepartija repartija
    pure (repartija, pago.pagoNombre, pago.pagoId, pago.pagoMoneda)
  for fila $ \(repartija, pagoNombre, pagoId, moneda) -> do
    items :: [RepartijaItem] <- runSelectReturningList $ select $ do
      item <- all_ db.repartija_items
      guard_ $ item.repartijaitemRepartija ==. val_ (DistribucionRepartijaId repartija.id)
      pure item
    claims <- claimsDeItems (fmap (RepartijaItemId . (.repartijaitemId)) items)
    noConsumieron <- noConsumieronDe repartija.id

    pure
      $ M.repartijaForFrontend pagoId pagoNombre moneda
      $ M.Repartija
        { id = repartija.id
        , nombre = pagoNombre
        , extra = desdeUnidadesMinimas moneda repartija.extra_en_unidades_minimas
        , distribucionDeSobras = distribucionDeSobrasFromText repartija.distribucion_de_sobras
        , claims = claims
        , noConsumieron = noConsumieron
        , items =
            items
              & fmap
                ( \dbItem ->
                    M.RepartijaItem
                      { M.id = dbItem.repartijaitemId
                      , M.nombre = dbItem.repartijaitemNombre
                      , M.monto = desdeUnidadesMinimas moneda dbItem.repartijaitemMontoEnUnidadesMinimas
                      , M.cantidad = fromIntegral dbItem.repartijaitemCantidad
                      }
                )
        }

fetchRepartijaExistente :: ULID -> Pg M.RepartijaForFrontend
fetchRepartijaExistente repartijaId =
  fetchRepartija repartijaId `orElseMay` panic "Repartija not found"

claimDesdeFila :: RepartijaClaim -> M.RepartijaClaim
claimDesdeFila r =
  M.RepartijaClaim
    { M.id = r.repartijaclaimId
    , M.cantidad = fromIntegral <$> r.repartijaclaimCantidad
    , M.participante = M.ParticipanteId $ case r.repartijaclaimParticipante of ParticipanteId ulid -> ulid
    , M.itemId = case r.repartijaclaimRepartijaItem of RepartijaItemId ulid -> ulid
    }

noConsumieronDe :: ULID -> Pg [M.ParticipanteId]
noConsumieronDe repartijaId = do
  filas <- runSelectReturningList $ select $ do
    fila <- all_ db.repartija_no_consumieron
    guard_ (fila.repartija ==. val_ (DistribucionRepartijaId repartijaId))
    pure fila.participante
  pure $ fmap (\(ParticipanteId p) -> M.ParticipanteId p) filas

claimsDeItems :: [RepartijaItemId] -> Pg [M.RepartijaClaim]
claimsDeItems itemIds = do
  claims <- runSelectReturningList $ select $ orderBy_ (asc_ . (.repartijaclaimId)) $ do
    claim <- all_ db.repartija_claims
    guard_ (claim.repartijaclaimRepartijaItem `in_` fmap (val_) itemIds)
    pure claim
  pure $ fmap claimDesdeFila claims

-- | Guarda (o pisa) un claim y devuelve la repartija entera ya actualizada.
--
-- Recalcular el resumen del gasto obliga a leer el gasto completo, y ahí adentro
-- viene la repartija con todos sus claims: devolverla sale gratis y le ahorra al
-- frontend un GET extra después de cada click.
saveRepartijaClaim :: E.Actor -> UbicacionDeRepartija -> M.RepartijaClaim -> Pg (Either (M.ClaimInvalido, M.RepartijaForFrontend) M.RepartijaForFrontend)
saveRepartijaClaim actor ubicacion repartijaClaim = do
  pago <- fetchPago ubicacion.grupoId ubicacion.pagoId
  antes <-
    pure (repartijaDePago ubicacion.repartijaId pago)
      `orElseMay` panic "el gasto no tiene la repartija"
  let comoEstaba motivo = (motivo, M.repartijaForFrontend pago.pagoId pago.nombre pago.moneda antes)
  for (first comoEstaba (M.validarClaim antes repartijaClaim)) $ \() -> do
    claimId <-
      if repartijaClaim.id == nullUlid
        then generarULID
        else pure repartijaClaim.id
    cambiados <-
      runPgInsertReturningList
        $ insertReturning
          db.repartija_claims
          (insertValues [claimToRow repartijaClaim{M.id = claimId}])
          ( onConflict
              (conflictingFields (\c -> (c.repartijaclaimParticipante, c.repartijaclaimRepartijaItem)))
              ( onConflictUpdateSetWhere
                  (\fields excluded -> fields.repartijaclaimCantidad <-. excluded.repartijaclaimCantidad)
                  ( \fields excluded ->
                      coalesce_ [current_ fields.repartijaclaimCantidad] (val_ (-1))
                        /=. coalesce_ [excluded.repartijaclaimCantidad] (val_ (-1))
                  )
              )
          )
          (Just identity)
    _ <- borrarNoConsumio ubicacion.repartijaId repartijaClaim.participante
    let guardados = fmap claimDesdeFila cambiados
        despues = foldr M.conClaim antes guardados
        pagoDespues = conRepartija despues pago
    pagadoYConsumido <- recalcularPagadoYConsumido ubicacion.grupoId pagoDespues
    forM_ guardados
      $ registrarEvento ubicacion.grupoId actor
      . E.ItemReclamado
      . E.reclamoDeItem pagoDespues despues pagadoYConsumido
    pure $ M.repartijaForFrontend pago.pagoId pago.nombre pago.moneda despues

marcarNoConsumio :: E.Actor -> UbicacionDeRepartija -> M.ParticipanteId -> Pg M.RepartijaForFrontend
marcarNoConsumio actor ubicacion participanteId = do
  marcados <-
    runPgInsertReturningList
      $ insertReturning
        db.repartija_no_consumieron
        ( insertValues
            [ RepartijaNoConsumio
                { repartija = DistribucionRepartijaId ubicacion.repartijaId
                , participante = participanteId2Persistent participanteId
                }
            ]
        )
        (onConflict anyConflict onConflictDoNothing)
        (Just identity)
  recalcularRepartija ubicacion $ \pago repartija pagadoYConsumido ->
    unless (null marcados)
      $ registrarEvento ubicacion.grupoId actor
      $ E.NoConsumioMarcado (E.reclamoDeNoConsumio pago repartija pagadoYConsumido participanteId)

desmarcarNoConsumio :: E.Actor -> UbicacionDeRepartija -> M.ParticipanteId -> Pg M.RepartijaForFrontend
desmarcarNoConsumio actor ubicacion participanteId = do
  desmarcado <- borrarNoConsumio ubicacion.repartijaId participanteId
  recalcularRepartija ubicacion $ \pago repartija pagadoYConsumido ->
    when desmarcado
      $ registrarEvento ubicacion.grupoId actor
      $ E.NoConsumioDesmarcado (E.reclamoDeNoConsumio pago repartija pagadoYConsumido participanteId)

borrarNoConsumio :: ULID -> M.ParticipanteId -> Pg Bool
borrarNoConsumio repartijaId participanteId = do
  borrados <-
    runPgDeleteReturningList
      $ deleteReturning
        db.repartija_no_consumieron
        ( \fila ->
            fila.repartija
              ==. val_ (DistribucionRepartijaId repartijaId)
              &&. fila.participante
              ==. val_ (participanteId2Persistent participanteId)
        )
        (.participante)
  pure (not (null borrados))

-- | Lo que le contesta al frontend una mutación de los claims de una
-- repartija: la repartija como quedó, con el resumen de su gasto ya
-- recalculado y guardado.
recalcularRepartija :: UbicacionDeRepartija -> (M.Pago -> M.Repartija -> [E.CambioDePagadoYConsumido] -> Pg ()) -> Pg M.RepartijaForFrontend
recalcularRepartija ubicacion despues = do
  (pago, cambios) <- recalcularResumenGasto ubicacion.grupoId ubicacion.pagoId
  case repartijaDePago ubicacion.repartijaId pago of
    Nothing -> fetchRepartijaExistente ubicacion.repartijaId
    Just repartija -> do
      despues pago repartija cambios
      pure $ M.repartijaForFrontend pago.pagoId pago.nombre pago.moneda repartija

aplicarAccionDeRepartija ::
  E.Actor
  -> UbicacionDeRepartija
  -> M.AccionDeRepartija
  -> Pg (Either M.AccionDeRepartijaInvalida M.RepartijaForFrontend)
aplicarAccionDeRepartija actor ubicacion accion = do
  pago <- fetchPago ubicacion.grupoId ubicacion.pagoId
  (distribucion, antes) <-
    pure (repartijaYDistribucion ubicacion.repartijaId pago)
      `orElseMay` panic "el gasto no tiene la repartija"
  nuevoItemId <- generarULID
  for (M.aplicarAccionDeRepartija nuevoItemId accion antes) $ \despues -> do
    guardarCambiosDeClaims (M.cambiosDeClaims antes.claims despues.claims)
    guardada <- saveRepartija pago.moneda distribucion.id despues
    let guardado = conRepartija guardada pago
    cambios <- recalcularPagadoYConsumido ubicacion.grupoId guardado
    registrarEvento ubicacion.grupoId actor
      $ E.RepartijaEditada
      $ E.edicionDeRepartija nuevoItemId pago cambios antes despues accion
    pure $ M.repartijaForFrontend guardado.pagoId guardado.nombre guardado.moneda guardada

-- | Se borra primero, así un claim nuevo puede ocupar el lugar (participante e
-- item) de uno borrado.
guardarCambiosDeClaims :: M.CambiosDeClaims -> Pg ()
guardarCambiosDeClaims cambios = do
  unless (null cambios.borrados)
    $ runDelete
    $ delete db.repartija_claims (\c -> c.repartijaclaimId `in_` fmap val_ cambios.borrados)
  claims <- forM cambios.nuevosOModificados $ \claim ->
    if claim.id == nullUlid
      then do
        claimId <- generarULID
        pure
          M.RepartijaClaim
            { M.id = claimId
            , M.participante = claim.participante
            , M.itemId = claim.itemId
            , M.cantidad = claim.cantidad
            }
      else pure claim
  unless (null claims)
    $ runInsert
    $ insertOnConflict
      db.repartija_claims
      (insertValues (fmap claimToRow claims))
      (conflictingFields (\c -> (c.repartijaclaimParticipante, c.repartijaclaimRepartijaItem)))
      onConflictUpdateAll

conRepartija :: M.Repartija -> M.Pago -> M.Pago
conRepartija repartija pago =
  M.Pago
    { M.pagoId = pago.pagoId
    , M.monto = pago.monto
    , M.moneda = pago.moneda
    , M.nombre = pago.nombre
    , M.fecha = pago.fecha
    , M.pagadores = reemplazar pago.pagadores
    , M.deudores = reemplazar pago.deudores
    }
  where
    reemplazar distribucion = case distribucion.tipo of
      M.TipoDistribucionRepartija r
        | r.id == repartija.id ->
            M.Distribucion{M.id = distribucion.id, M.tipo = M.TipoDistribucionRepartija repartija}
      _ -> distribucion

-- | La repartija de un gasto, buscándola en las dos distribuciones (puede estar
-- tanto del lado de los pagadores como del de los deudores).
repartijaDePago :: ULID -> M.Pago -> Maybe M.Repartija
repartijaDePago repartijaId pago = snd <$> repartijaYDistribucion repartijaId pago

repartijaYDistribucion :: ULID -> M.Pago -> Maybe (M.Distribucion, M.Repartija)
repartijaYDistribucion repartijaId pago =
  [pago.pagadores, pago.deudores]
    & mapMaybe
      ( \distribucion -> case distribucion.tipo of
          M.TipoDistribucionRepartija repartija -> Just (distribucion, repartija)
          _ -> Nothing
      )
    & find (\(_, repartija) -> repartija.id == repartijaId)

deleteRepartijaClaim :: E.Actor -> UbicacionDeRepartija -> ULID -> Pg M.RepartijaForFrontend
deleteRepartijaClaim actor ubicacion claimId = do
  borrados <-
    runPgDeleteReturningList
      $ deleteReturning
        db.repartija_claims
        (\c -> c.repartijaclaimId ==. val_ claimId)
        identity
  recalcularRepartija ubicacion $ \pago repartija pagadoYConsumido ->
    forM_ borrados
      $ registrarEvento ubicacion.grupoId actor
      . E.ReclamoDeItemQuitado
      . E.reclamoDeItem pago repartija pagadoYConsumido
      . claimDesdeFila

-- | Recalcula y guarda el resumen de un gasto. Llamalo desde cualquier mutación
-- que pueda cambiar el reparto sin pasar por 'savePago' (editar los claims de
-- una repartija, por ejemplo).
-- Devuelve el gasto que leyó para recalcular, así quien la llama no lo tiene que
-- volver a pedir.
recalcularResumenGasto :: ULID -> ULID -> Pg (M.Pago, [E.CambioDePagadoYConsumido])
recalcularResumenGasto grupoId pagoId = do
  pago <- fetchPago grupoId pagoId
  cambios <- recalcularPagadoYConsumido grupoId pago
  pure (pago, cambios)

recalcularPagadoYConsumido :: ULID -> M.Pago -> Pg [E.CambioDePagadoYConsumido]
recalcularPagadoYConsumido grupoId pago = do
  let resumen = M.getResumenGasto pago
  runUpdate
    $ update
      db.pagos
      (\p -> p.resumen <-. val_ (ResumenGuardado.resumen2Guardado resumen))
      (\p -> p.pagoId ==. val_ pago.pagoId)
  (viejas, nuevas) <- escribirPagadoYConsumido grupoId pago resumen
  pure $ E.cambiosDePagadoYConsumido False (pagadoYConsumidoDeFilas viejas) (pagadoYConsumidoDeFilas nuevas)

-- | Query fragment: the pago that owns a given repartija row, following
-- distribución → pago (one repartija belongs to one distribución, which is
-- referenced by exactly one pago, as either pagadores or deudores).
pagoDeRepartija ::
  (HasSqlEqualityCheck be ULID) =>
  DistribucionRepartijaT (QExpr be s)
  -> Q be RepartixDb s (PagoT (QExpr be s))
pagoDeRepartija repartija = do
  distrib <- all_ db.distribuciones
  guard_ (repartija.distribucion `references_` distrib)
  pago <- all_ db.pagos
  guard_ (pago.distribucion_pagadores `references_` distrib ||. pago.distribucion_deudores `references_` distrib)
  pure pago

-- | Query fragment: the pago that owns the repartija with the given id.
pagoDeRepartijaId ::
  (HasSqlEqualityCheck be ULID, BeamSqlBackendCanSerialize be ULID) =>
  ULID
  -> Q be RepartixDb s (PagoT (QExpr be s))
pagoDeRepartijaId repartijaId = do
  repartija <- all_ db.repartijas
  guard_ (repartija.id ==. val_ repartijaId)
  pagoDeRepartija repartija

repartijaDeClaimId ::
  (HasSqlEqualityCheck be ULID, BeamSqlBackendCanSerialize be ULID) =>
  ULID
  -> Q be RepartixDb s (DistribucionRepartijaT (QExpr be s))
repartijaDeClaimId claimId = do
  claim <- all_ db.repartija_claims
  guard_ (claim.repartijaclaimId ==. val_ claimId)
  item <- all_ db.repartija_items
  guard_ (claim.repartijaclaimRepartijaItem `references_` item)
  repartija <- all_ db.repartijas
  guard_ (item.repartijaitemRepartija `references_` repartija)
  pure repartija

grupoIdDePago :: PagoT (QExpr be s) -> QExpr be s ULID
grupoIdDePago pago = let GrupoId grupoId = pago.pagoGrupo in grupoId

claimToRow :: M.RepartijaClaim -> RepartijaClaim
claimToRow claim =
  RepartijaClaim
    { repartijaclaimId = claim.id
    , repartijaclaimParticipante = ParticipanteId $ M.participanteId2ULID claim.participante
    , repartijaclaimRepartijaItem = RepartijaItemId claim.itemId
    , repartijaclaimCantidad = fromIntegral <$> claim.cantidad
    }

data CongelamientoRechazado
  = GrupoNoExiste
  | HayGastosInvalidos Int
  | FaltanTasasDeCambio [M.Moneda]
  deriving stock (Show, Eq)

congelarGrupo :: E.Actor -> ULID -> Pg (Either CongelamientoRechazado M.Grupo)
congelarGrupo actor grupoId = runExceptT $ do
  grupo <- buscarElGrupo
  verificarGastosValidos

  netosPorMoneda <- fetchNetosEnCadaMoneda
  netosConsolidados <- consolidarNetos grupo netosPorMoneda

  transferenciasMinimas <- lift $ M.minimizeTransferencias netosConsolidados

  lift $ saveTransferenciasPendientes grupo.monedaPorDefecto transferenciasMinimas

  lift $ registrarEvento grupoId actor E.GrupoCongelado
  lift $ marcarGrupoComoCongelado grupo
  where
    buscarElGrupo =
      lift (fetchGrupo grupoId)
        `orElseMay` (throwError GrupoNoExiste)

    verificarGastosValidos = do
      conteo <- lift $ contarGastos grupoId
      when (conteo.invalidos > 0)
        $ throwError (HayGastosInvalidos conteo.invalidos)

    fetchNetosEnCadaMoneda = do
      netosDeGastos <- lift $ netosDeGrupo grupoId
      transferencias <- lift $ fetchTransferencias grupoId
      pure
        $ M.netosConSaldo
        $ netosDeGastos
        <> M.netosDeTransferencias transferencias

    consolidarNetos grupo netosPorMoneda = do
      tasasDeCambio <- lift $ fetchTasasDeCambio grupoId

      let consolidado =
            M.consolidarNetos
              (M.tablaDeTasas grupo.monedaPorDefecto tasasDeCambio)
              netosPorMoneda

      unless (null consolidado.monedasSinTasa)
        $ throwError
        $ FaltanTasasDeCambio consolidado.monedasSinTasa

      pure consolidado.netos

    saveTransferenciasPendientes moneda sugeridas = do
      borrarTransferenciasPendientes grupoId
      filas <- forM sugeridas $ \sugerida -> do
        tid <- generarULID
        pure
          $ transferenciaRow grupoId
          $ M.Transferencia
            { M.id = tid
            , M.from = sugerida.from
            , M.to = sugerida.to
            , M.monto = sugerida.monto
            , M.moneda = moneda
            , M.saldadaAt = Nothing
            }
      unless (null filas)
        $ runInsert
        $ insert db.transferencias
        $ insertValues filas

    marcarGrupoComoCongelado grupo = do
      momento <- conseguirFechaActual
      runUpdate
        $ update
          db.grupos
          (\g -> g.congelado_at <-. val_ (Just momento))
          (\g -> g.id ==. val_ grupoId)
      pure $ grupo{M.congeladoAt = Just momento}

data GrupoNoEditable
  = GrupoInexistente
  | GrupoYaCongelado
  deriving stock (Show, Eq)

-- | Corre la acción solo si el grupo existe y no está congelado, viéndolo
-- dentro de la misma transacción que la acción. Tiene que ser la de escritura:
-- su SERIALIZABLE es lo que hace que un 'congelarGrupo' concurrente no pueda
-- colarse entre el chequeo y la acción (ver 'conTransaccionDeEscritura').
withGrupoDescongelado :: ULID -> Pg a -> Pg (Either GrupoNoEditable a)
withGrupoDescongelado grupoId accion = do
  congeladoAt <-
    runSelectReturningOne
      $ select
      $ fmap (.congelado_at)
      $ filter_ (\g -> g.id ==. val_ grupoId)
      $ all_ db.grupos
  case congeladoAt of
    Nothing -> pure $ Left GrupoInexistente
    Just (Just _) -> pure $ Left GrupoYaCongelado
    Just Nothing -> Right <$> accion

unfreezeGrupo :: E.Actor -> ULID -> Pg ()
unfreezeGrupo actor grupoId = do
  borrarTransferenciasPendientes grupoId
  descongelados <-
    runPgUpdateReturningList
      $ updateReturning
        db.grupos
        (\g -> g.congelado_at <-. val_ Nothing)
        (\g -> g.id ==. val_ grupoId &&. isJust_ g.congelado_at)
        (.id)
  unless (null descongelados)
    $ registrarEvento grupoId actor E.GrupoDescongelado

-- | Las pendientes son la sugerencia que dejó el congelamiento, así que
-- descongelar las tira. Las hechas se quedan: son plata que ya se movió y
-- siguen contando en los netos del grupo.
borrarTransferenciasPendientes :: ULID -> Pg ()
borrarTransferenciasPendientes grupoId =
  runDelete
    $ delete
      db.transferencias
      (\t -> t.grupo ==. GrupoId (val_ grupoId) &&. isNothing_ t.saldada_at)

transferenciaRow :: ULID -> M.Transferencia -> Transferencia
transferenciaRow grupoId t =
  Transferencia
    { id = t.id
    , grupo = GrupoId grupoId
    , participante_from = ParticipanteId $ M.participanteId2ULID t.from
    , participante_to = ParticipanteId $ M.participanteId2ULID t.to
    , monto_en_unidades_minimas = aUnidadesMinimas t.moneda t.monto
    , moneda = t.moneda
    , saldada_at = t.saldadaAt
    }

registrarEventoDeTransferencia :: E.Actor -> ULID -> (E.DatosDeTransferencia -> E.TipoEvento) -> M.Transferencia -> Pg ()
registrarEventoDeTransferencia actor grupoId evento transferencia =
  registrarEvento grupoId actor (evento (E.datosDeTransferencia transferencia))

crearTransferenciaSaldada ::
  E.Actor
  -> ULID
  -> M.ParticipanteId
  -> M.ParticipanteId
  -> M.Monto
  -> M.Moneda
  -> Pg M.Transferencia
crearTransferenciaSaldada actor grupoId participanteFrom participanteTo monto moneda = do
  transferenciaId <- generarULID
  momento <- conseguirFechaActual

  let transferencia =
        M.Transferencia
          { M.id = transferenciaId
          , M.from = participanteFrom
          , M.to = participanteTo
          , M.monto = monto
          , M.moneda = moneda
          , M.saldadaAt = Just momento
          }

  runInsert
    $ insert db.transferencias
    $ insertValues [transferenciaRow grupoId transferencia]

  registrarEventoDeTransferencia actor grupoId E.TransferenciaCreada transferencia
  pure transferencia

-- | Devuelve cómo quedó, o 'Nothing' si no es de ese grupo.
marcarTransferenciaSaldada :: E.Actor -> ULID -> ULID -> Pg (Maybe M.Transferencia)
marcarTransferenciaSaldada actor grupoId transferenciaId = do
  momento <- conseguirFechaActual
  (vieja, nueva) <- cambiarSaldadaAt grupoId transferenciaId (Just momento)
  forM_ (find (\t -> isNothing t.saldadaAt) vieja)
    $ registrarEventoDeTransferencia actor grupoId E.TransferenciaSaldada
  pure nueva

-- | La vuelve a dejar pendiente. Solo tiene sentido con el grupo congelado, que
-- es lo único que le da lugar a una transferencia pendiente.
desmarcarTransferenciaSaldada :: E.Actor -> ULID -> ULID -> Pg (Maybe M.Transferencia)
desmarcarTransferenciaSaldada actor grupoId transferenciaId = do
  (vieja, nueva) <- cambiarSaldadaAt grupoId transferenciaId Nothing
  forM_ (find (\t -> isJust t.saldadaAt) vieja)
    $ registrarEventoDeTransferencia actor grupoId E.TransferenciaDesaldada
  pure nueva

cambiarSaldadaAt :: ULID -> ULID -> Maybe UTCTime -> Pg (Maybe M.Transferencia, Maybe M.Transferencia)
cambiarSaldadaAt grupoId transferenciaId saldadaAt =
  viejaYNueva
    <$> updateReturningOldAndNew
      db.transferencias
      (\t -> t.saldada_at <-. val_ saldadaAt)
      (\t -> t.id ==. val_ transferenciaId &&. t.grupo ==. GrupoId (val_ grupoId))

viejaYNueva :: [(Transferencia, Transferencia)] -> (Maybe M.Transferencia, Maybe M.Transferencia)
viejaYNueva filas =
  ( transferenciaDesdeFila . fst <$> headMay filas
  , transferenciaDesdeFila . snd <$> headMay filas
  )

-- | Corrige quién, a quién y cuánto. No toca 'saldada_at': editarla no cambia
-- cuándo se movió la plata. 'Nothing' si no es de ese grupo.
editarTransferencia ::
  E.Actor
  -> ULID
  -> ULID
  -> M.ParticipanteId
  -> M.ParticipanteId
  -> M.Monto
  -> M.Moneda
  -> Pg (Maybe M.Transferencia)
editarTransferencia actor grupoId transferenciaId participanteFrom participanteTo monto moneda = do
  (vieja, nueva) <-
    viejaYNueva
      <$> updateReturningOldAndNew
        db.transferencias
        ( \t ->
            mconcat
              [ case t.participante_from of
                  ParticipanteId columna -> columna <-. val_ (M.participanteId2ULID participanteFrom)
              , case t.participante_to of
                  ParticipanteId columna -> columna <-. val_ (M.participanteId2ULID participanteTo)
              , t.monto_en_unidades_minimas <-. val_ (aUnidadesMinimas moneda monto)
              , t.moneda <-. val_ moneda
              ]
        )
        (\t -> t.id ==. val_ transferenciaId &&. t.grupo ==. GrupoId (val_ grupoId))
  forM_ (join (E.edicionDeTransferencia <$> vieja <*> nueva))
    $ registrarEvento grupoId actor
    . E.TransferenciaEditada
  pure nueva

-- | La borra del todo, para cuando esa transferencia nunca pasó. Distinto de
-- desmarcarla, que la deja pendiente porque todavía hay que hacerla.
borrarTransferencia :: E.Actor -> ULID -> ULID -> Pg ()
borrarTransferencia actor grupoId transferenciaId = do
  borradas <-
    runPgDeleteReturningList
      $ deleteReturning
        db.transferencias
        (\t -> t.id ==. val_ transferenciaId &&. t.grupo ==. GrupoId (val_ grupoId))
        identity
  forM_ borradas
    $ registrarEventoDeTransferencia actor grupoId E.TransferenciaBorrada
    . transferenciaDesdeFila

updateGrupo :: E.Actor -> M.Grupo -> Text -> M.Moneda -> Pg ()
updateGrupo actor viejo nombre monedaPorDefecto = do
  let grupoId = viejo.id
  forM_ (E.edicionDeGrupo viejo nombre monedaPorDefecto)
    $ registrarEvento grupoId actor
    . E.GrupoEditado
  runUpdate
    $ update
      db.grupos
      ( \g ->
          mconcat
            [ g.nombre <-. val_ nombre
            , g.moneda_por_defecto <-. val_ monedaPorDefecto
            ]
      )
      (\g -> g.id ==. val_ grupoId)

fetchTransferencias :: ULID -> Pg [M.Transferencia]
fetchTransferencias grupoId = fmap snd <$> filasDeTransferencias (UnGrupo grupoId)

-- | 'fetchTransferencias' de varios grupos en una sola query. Cada lista queda
-- en el mismo orden que la de un grupo solo.
fetchTransferenciasDeGrupos :: [ULID] -> Pg (Map ULID [M.Transferencia])
fetchTransferenciasDeGrupos grupoIds =
  agruparPorGrupo <$> filasDeTransferencias (VariosGrupos grupoIds)

filasDeTransferencias :: CualesGrupos -> Pg [(ULID, M.Transferencia)]
filasDeTransferencias cuales = do
  rows <- runSelectReturningList $ select $ do
    t <-
      all_ db.transferencias
        & orderBy_ (asc_ . (.id))
    guard_ (grupoEs_ cuales t.grupo)
    pure t
  pure
    $ rows
    & fmap (\t -> (case t.grupo of GrupoId grupoId -> grupoId, transferenciaDesdeFila t))

transferenciaDesdeFila :: Transferencia -> M.Transferencia
transferenciaDesdeFila t =
  M.Transferencia
    { M.id = t.id
    , M.from = M.ParticipanteId $ case t.participante_from of ParticipanteId ulid -> ulid
    , M.to = M.ParticipanteId $ case t.participante_to of ParticipanteId ulid -> ulid
    , M.monto = desdeUnidadesMinimas t.moneda t.monto_en_unidades_minimas
    , M.moneda = t.moneda
    , M.saldadaAt = t.saldada_at
    }

-- | En qué monedas hay pagos cargados. Es lo único que las pantallas de monedas
-- necesitan saber de los pagos, así que no hace falta hidratarlos para eso.
fetchMonedasConPagos :: ULID -> Pg [M.Moneda]
fetchMonedasConPagos grupoId =
  runSelectReturningList $ select $ nub_ $ do
    pago <- all_ db.pagos
    guard_ (pago.pagoGrupo ==. GrupoId (val_ grupoId))
    pure pago.pagoMoneda

fetchTasasDeCambio :: ULID -> Pg [M.TasaDeCambio]
fetchTasasDeCambio grupoId = fmap snd <$> filasDeTasasDeCambio (UnGrupo grupoId)

-- | 'fetchTasasDeCambio' de varios grupos en una sola query.
fetchTasasDeCambioDeGrupos :: [ULID] -> Pg (Map ULID [M.TasaDeCambio])
fetchTasasDeCambioDeGrupos grupoIds =
  agruparPorGrupo <$> filasDeTasasDeCambio (VariosGrupos grupoIds)

filasDeTasasDeCambio :: CualesGrupos -> Pg [(ULID, M.TasaDeCambio)]
filasDeTasasDeCambio cuales = do
  rows <- runSelectReturningList $ select $ do
    tasa <-
      all_ db.tasas_de_cambio
        & orderBy_ (asc_ . (.id))
    guard_ (grupoEs_ cuales tasa.grupo)
    pure tasa
  pure
    $ rows
    & fmap
      ( \tasa ->
          ( case tasa.grupo of GrupoId grupoId -> grupoId
          , tasaDesdeFila tasa
          )
      )

tasaDesdeFila :: TasaDeCambio -> M.TasaDeCambio
tasaDesdeFila tasa =
  M.TasaDeCambio
    { M.id = tasa.id
    , M.unaMoneda = tasa.una_moneda
    , M.otraMoneda = tasa.otra_moneda
    , M.unMonto = desdeUnidadesMinimas tasa.una_moneda tasa.un_monto_en_unidades_minimas
    , M.otroMonto = desdeUnidadesMinimas tasa.otra_moneda tasa.otro_monto_en_unidades_minimas
    }

-- | Deja primero la moneda que va antes por código, que es el orden en que se
-- guarda el par y lo que pide el CHECK de la tabla. El @from@ y el @to@ existen
-- únicamente en las columnas, para poder guardar en dos lugares un par que en
-- el modelo no tiene sentido.
--
-- Comparamos por código y no por 'Ord' 'M.Moneda', que se movería al agregar
-- una moneda al medio del @data Moneda@ y desordenaría en silencio lo que ya
-- está guardado.
normalizarTasa :: M.TasaDeCambio -> M.TasaDeCambio
normalizarTasa tasa
  | (show tasa.unaMoneda :: Text) <= show tasa.otraMoneda = tasa
  | otherwise =
      tasa
        { M.unaMoneda = tasa.otraMoneda
        , M.otraMoneda = tasa.unaMoneda
        , M.unMonto = tasa.otroMonto
        , M.otroMonto = tasa.unMonto
        }

-- | Reemplaza todas las tasas que involucran a esa moneda. Que las tasas tengan
-- sentido lo decide 'M.validarTablaDeTasas' antes de llegar acá; lo único que
-- agrega esta capa es el orden del par.
guardarTasasDeCambio :: E.Actor -> ULID -> M.Moneda -> [M.TasaDeCambio] -> Pg [M.TasaDeCambio]
guardarTasasDeCambio actor grupoId moneda tasas = do
  antes <-
    fmap tasaDesdeFila
      <$> runPgDeleteReturningList
        ( deleteReturning
            db.tasas_de_cambio
            ( \tasa ->
                (tasa.grupo ==. GrupoId (val_ grupoId))
                  &&. (tasa.una_moneda ==. val_ moneda ||. tasa.otra_moneda ==. val_ moneda)
            )
            identity
        )

  unless (null tasas) $ do
    forM
      tasas
      ( \tasa -> do
          tasaId <- generarULID
          let normalizada = normalizarTasa tasa
          pure
            $ TasaDeCambio
              { id = tasaId
              , grupo = GrupoId grupoId
              , una_moneda = normalizada.unaMoneda
              , otra_moneda = normalizada.otraMoneda
              , un_monto_en_unidades_minimas = aUnidadesMinimas normalizada.unaMoneda normalizada.unMonto
              , otro_monto_en_unidades_minimas = aUnidadesMinimas normalizada.otraMoneda normalizada.otroMonto
              }
      )
      >>= (runInsert . insert db.tasas_de_cambio . insertValues)

  despues <- fetchTasasDeCambio grupoId
  let deLaMoneda = filter (\t -> t.unaMoneda == moneda || t.otraMoneda == moneda)
      comparables = sort . fmap (\t -> show (t.unaMoneda, t.otraMoneda, t.unMonto, t.otroMonto) :: Text) . deLaMoneda
  when (comparables antes /= comparables despues)
    $ registrarEvento grupoId actor
    $ E.TasasDeCambioActualizadas (E.cambioDeTasas moneda (deLaMoneda despues))
  pure despues

fetchUbicacionDeRepartija :: ULID -> Pg (Maybe UbicacionDeRepartija)
fetchUbicacionDeRepartija repartijaId =
  runSelectReturningOne
    (select $ (\pago -> (pago.pagoId, grupoIdDePago pago)) <$> pagoDeRepartijaId repartijaId)
    <&> fmap
      ( \(pagoId, grupoId) ->
          UbicacionDeRepartija{repartijaId = repartijaId, pagoId = pagoId, grupoId = grupoId}
      )

fetchUbicacionDeClaim :: ULID -> Pg (Maybe UbicacionDeRepartija)
fetchUbicacionDeClaim claimId =
  runSelectReturningOne
    ( select $ do
        repartija <- repartijaDeClaimId claimId
        pago <- pagoDeRepartija repartija
        pure (repartija.id, pago.pagoId, grupoIdDePago pago)
    )
    <&> fmap
      ( \(repartijaId, pagoId, grupoId) ->
          UbicacionDeRepartija{repartijaId = repartijaId, pagoId = pagoId, grupoId = grupoId}
      )

distribucionDeSobrasToText :: M.DistribucionDeSobras -> Text
distribucionDeSobrasToText = \case
  M.SobrasNoDistribuir -> "SobrasNoDistribuir"
  M.SobrasProporcional -> "SobrasProporcional"

distribucionDeSobrasFromText :: Text -> M.DistribucionDeSobras
distribucionDeSobrasFromText = \case
  "SobrasNoDistribuir" -> M.SobrasNoDistribuir
  "SobrasProporcional" -> M.SobrasProporcional
  other -> panic $ "Unknown DistribucionDeSobras: " <> other

registrarEvento :: ULID -> E.Actor -> E.TipoEvento -> Pg ()
registrarEvento grupoId actor evento = do
  eventoId <- generarULID
  ocurridoAt <- conseguirFechaActual
  runInsert
    $ insert db.eventos_grupo
    $ insertValues [filaDeEvento grupoId actor eventoId ocurridoAt evento]

filaDeEvento :: ULID -> E.Actor -> ULID -> UTCTime -> E.TipoEvento -> EventoGrupo
filaDeEvento grupoId actor eventoId ocurridoAt evento =
  EventoGrupo
    { id = eventoId
    , grupo = GrupoId grupoId
    , tipo = tipoDeEvento evento
    , entidades = V.fromList (entidadesDeEvento grupoId evento)
    , actor_user_id = actor.userId
    , actor_participante_id = actor.participante
    , payload = PgJSONB (payloadDeEvento evento)
    , ocurrido_at = ocurridoAt
    }

eventosPorPagina :: Integer
eventosPorPagina = 50

fetchEventos :: ULID -> Maybe ULID -> Pg E.PaginaDeEventos
fetchEventos grupoId antesDe = do
  filas <-
    runSelectReturningList
      $ select
      $ all_ db.eventos_grupo
      & filter_ (\e -> e.grupo ==. GrupoId (val_ grupoId))
      & filter_ (\e -> maybe (val_ True) (\cursor -> e.id <. val_ cursor) antesDe)
      & orderBy_ (desc_ . (.id))
      & limit_ (eventosPorPagina + 1)
  eventos <- traverse eventoDesdeFila (take (fromIntegral eventosPorPagina) filas)
  let hayMas = length filas > fromIntegral eventosPorPagina
  pure
    E.PaginaDeEventos
      { E.eventos = eventos
      , E.siguiente = if hayMas then (.id) <$> lastMay eventos else Nothing
      }

existeGrupo :: ULID -> Pg Bool
existeGrupo grupoId =
  isJust
    <$> runSelectReturningOne
      ( select
          $ fmap (.id)
          $ filter_ (\g -> g.id ==. val_ grupoId)
          $ all_ db.grupos
      )

eventoDesdeFila :: EventoGrupo -> Pg E.Evento
eventoDesdeFila fila = do
  evento <- case fila.payload of
    PgJSONB payload -> case leerEvento fila.tipo payload of
      Right evento -> pure (E.Legible evento)
      Left motivo -> do
        Telemetry.logError
          "evento.ilegible"
          [ Telemetry.logAttr "app.evento.id" fila.id
          , Telemetry.logAttr "app.evento.tipo" fila.tipo
          , Telemetry.logAttr "error.message" motivo
          ]
        pure (E.Ilegible E.EventoIlegible{E.tipo = fila.tipo, E.contenido = decodeUtf8 (LBS.toStrict (Aeson.encode payload))})
  pure
    E.Evento
      { E.id = fila.id
      , E.actor =
          E.Actor
            { E.userId = fila.actor_user_id
            , E.participante = fila.actor_participante_id
            }
      , E.evento = evento
      , E.ocurridoAt = fila.ocurrido_at
      }

topeDeNovedades :: Int
topeDeNovedades = 100

topeDeNovedadesDelDashboard :: Int
topeDeNovedadesDelDashboard = 11

fetchNovedades :: ULID -> ULID -> Pg (Maybe E.Novedades)
fetchNovedades grupoId participanteId = do
  fila <- runSelectReturningOne $ select $ do
    participante <- all_ db.participantes
    guard_ (participante.id ==. val_ participanteId)
    guard_ (participante.grupo ==. GrupoId (val_ grupoId))
    visto <- leftJoin_ (all_ db.eventos_vistos) (\v -> v.participante ==. ParticipanteId participante.id)
    pure
      ( visto.ultimo_evento_id
      , cantidadDeEventosSinVer (fromIntegral topeDeNovedades) (val_ grupoId, participante.id, visto.ultimo_evento_id)
      )
  pure
    $ fila
    <&> \(ultimoVisto, cantidad) ->
      E.Novedades
        { E.cantidad = fromIntegral cantidad
        , E.ultimoVisto = ultimoVisto
        }

cantidadDeEventosSinVer ::
  forall s.
  Integer
  -> (QExpr Postgres s ULID, QExpr Postgres s ULID, QExpr Postgres s (Maybe ULID))
  -> QExpr Postgres s Int64
cantidadDeEventosSinVer tope correlacion =
  subquery_
    $ aggregate_ (\_ -> as_ @Int64 countAll_)
    $ eventosSinVer tope (rewriteThread (Proxy @(QNested s)) correlacion)

novedadesDeUsuario :: ULID -> Pg (Map ULID Int)
novedadesDeUsuario userId = do
  filas <- runSelectReturningList
    $ select
    $ aggregate_ (\(grupo, _) -> (group_ grupo, as_ @Int64 countAll_))
    $ do
      participante <- all_ db.participantes
      guard_ (participante.user ==. UserId (val_ (Just userId)))
      visto <- leftJoin_ (all_ db.eventos_vistos) (\v -> v.participante ==. ParticipanteId participante.id)
      let GrupoId grupoId = participante.grupo
      eventoId <- lateral_ (grupoId, participante.id, visto.ultimo_evento_id) (eventosSinVer (fromIntegral topeDeNovedadesDelDashboard))
      pure (grupoId, eventoId)
  pure $ Map.fromList [(grupoId, fromIntegral cantidad) | (grupoId, cantidad) <- filas]

eventosSinVer ::
  forall s.
  Integer
  -> (QExpr Postgres s ULID, QExpr Postgres s ULID, QExpr Postgres s (Maybe ULID))
  -> Q Postgres RepartixDb s (QExpr Postgres s ULID)
eventosSinVer tope correlacion =
  limit_ tope $ do
    let (grupoId, participanteId, ultimoVisto) = rewriteThread (Proxy @(QNested s)) correlacion
    e <- all_ db.eventos_grupo
    guard_ (e.grupo ==. GrupoId grupoId)
    guard_ (e.id >. fromMaybe_ (val_ nullUlid) ultimoVisto)
    guard_ (isNothing_ e.actor_participante_id ||. e.actor_participante_id /=. just_ participanteId)
    pure e.id

marcarEventosVistos :: ULID -> ULID -> ULID -> Pg ()
marcarEventosVistos grupoId participanteId eventoId =
  runInsert
    $ insertOnConflict
      db.eventos_vistos
      ( insertFrom $ do
          participante <- all_ db.participantes
          guard_ (participante.id ==. val_ participanteId)
          guard_ (participante.grupo ==. GrupoId (val_ grupoId))
          pure EventoVisto{participante = ParticipanteId participante.id, ultimo_evento_id = val_ eventoId}
      )
      (conflictingFields primaryKey)
      ( onConflictUpdateSetWhere
          (\fila nueva -> fila.ultimo_evento_id <-. nueva.ultimo_evento_id)
          (\fila nueva -> current_ fila.ultimo_evento_id <. nueva.ultimo_evento_id)
      )

fetchDatosDeRetrospectiva :: ULID -> Pg (Maybe R.DatosDeRetrospectiva)
fetchDatosDeRetrospectiva grupoId = do
  maybeGrupo <- fetchGrupo grupoId
  for maybeGrupo $ \grupo -> do
    pagos <- runSelectReturningList $ select $ do
      pago <- all_ db.pagos
      guard_ (pago.pagoGrupo ==. GrupoId (val_ grupoId))
      pure pago
    partes <- runSelectReturningList $ select $ do
      fila <- all_ db.pagado_y_consumido_en_gasto
      guard_ (fila.grupo ==. GrupoId (val_ grupoId))
      pure fila
    filasDeItems <- runSelectReturningList $ select $ do
      pago <- all_ db.pagos
      guard_ (pago.pagoGrupo ==. GrupoId (val_ grupoId))
      repartija <- all_ db.repartijas
      guard_ (repartija.distribucion ==. pago.distribucion_pagadores ||. repartija.distribucion ==. pago.distribucion_deudores)
      item <- all_ db.repartija_items
      guard_ (item.repartijaitemRepartija `references_` repartija)
      pure (pago.pagoId, pago.pagoMoneda, item)
    claims <- claimsDeItems (fmap (\(_, _, item) -> RepartijaItemId item.repartijaitemId) filasDeItems)
    noConsumieron <- runSelectReturningList $ select $ do
      pago <- all_ db.pagos
      guard_ (pago.pagoGrupo ==. GrupoId (val_ grupoId))
      repartija <- all_ db.repartijas
      guard_ (repartija.distribucion ==. pago.distribucion_pagadores ||. repartija.distribucion ==. pago.distribucion_deudores)
      fila <- all_ db.repartija_no_consumieron
      guard_ (fila.repartija `references_` repartija)
      pure fila.participante
    transferencias <- fetchTransferencias grupoId
    creaciones <- runSelectReturningList $ select $ do
      evento <- all_ db.eventos_grupo
      guard_ (evento.grupo ==. GrupoId (val_ grupoId))
      guard_ (evento.tipo ==. val_ tipoDeGrupoCreado)
      pure evento.id
    cargas <-
      if null creaciones
        then pure Nothing
        else fmap Just $ runSelectReturningList $ select $ do
          evento <- all_ db.eventos_grupo
          guard_ (evento.grupo ==. GrupoId (val_ grupoId))
          guard_ (evento.tipo `in_` [val_ tipoDePagoCreado, val_ tipoDePagoEditado])
          guard_ (isJust_ evento.actor_participante_id)
          pure (evento.actor_participante_id, evento.ocurrido_at, evento.tipo)
    let claimsPorItem = Map.fromListWith (<>) [(c.itemId, [c]) | c <- claims]
    pure
      R.DatosDeRetrospectiva
        { R.grupo = grupo
        , R.gastos =
            pagos
              & fmap
                ( \pago ->
                    R.GastoDeRetrospectiva
                      { R.id = pago.pagoId
                      , R.nombre = pago.pagoNombre
                      , R.fecha = pago.fecha
                      , R.monto = desdeUnidadesMinimas pago.pagoMoneda pago.pagoMontoEnUnidadesMinimas
                      , R.moneda = pago.pagoMoneda
                      }
                )
        , R.partes =
            partes
              & fmap
                ( \fila ->
                    R.ParteDeGasto
                      { R.gasto = case fila.gasto of PagoId p -> p
                      , R.participante = M.ParticipanteId (ulidDeParticipante fila.participante)
                      , R.pagado = desdeUnidadesMinimas fila.moneda fila.pagado_en_unidades_minimas
                      , R.consumido = desdeUnidadesMinimas fila.moneda fila.consumido_en_unidades_minimas
                      , R.moneda = fila.moneda
                      }
                )
        , R.items =
            filasDeItems
              & fmap
                ( \(pagoId, moneda, item) ->
                    R.ItemDeRetrospectiva
                      { R.gasto = pagoId
                      , R.nombre = item.repartijaitemNombre
                      , R.monto = desdeUnidadesMinimas moneda item.repartijaitemMontoEnUnidadesMinimas
                      , R.moneda = moneda
                      , R.cantidad = fromIntegral item.repartijaitemCantidad
                      , R.reclamos =
                          Map.findWithDefault [] item.repartijaitemId claimsPorItem
                            & fmap (\c -> R.ReclamoDeItem{R.participante = c.participante, R.cantidad = c.cantidad})
                      }
                )
        , R.noConsumieron = fmap (M.ParticipanteId . ulidDeParticipante) noConsumieron
        , R.transferencias = transferencias
        , R.cargas =
            cargas
              <&> mapMaybe
                ( \(participante, ocurridoAt, tipo) ->
                    participante
                      <&> \actor ->
                        R.CargaDeGasto
                          { R.participante = M.ParticipanteId actor
                          , R.ocurridoAt = ocurridoAt
                          , R.esAlta = tipo == tipoDePagoCreado
                          }
                )
        }
  where
    tipoDeGrupoCreado = "grupo.creado.v1"
    tipoDePagoCreado = "pago.creado.v1"
    tipoDePagoEditado = "pago.editado.v1"
