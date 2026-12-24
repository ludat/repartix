{-# LANGUAGE NoFieldSelectors #-}

module Site.EndpointsSpec (
  spec,
) where

import Data.Aeson (FromJSON, Value, eitherDecode, encode, toJSON)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Pool (Pool)
import Data.Pool qualified as Pool
import Data.String (fromString)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), fromGregorian)
import Database.PostgreSQL.Simple (Connection, Only (..), execute_, query_)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (Method, methodDelete, methodGet, methodPost, methodPut, statusCode)
import Network.Wai (Request (..))
import Network.Wai.Test (SRequest (..), SResponse (..), Session, defaultRequest, runSession, setPath, srequest)
import System.Environment (lookupEnv)
import Test.Hspec

import Preludat
import Repartix hiding (aplicarAccionDeRepartija)
import Repartix.Evento (Evento (..), PaginaDeEventos (..))
import Repartix.FechaActual (fechasDeTest)
import Repartix.Persistence (ContextoPg (..), EspiaDeQueries (..), conTransaccionDeEscritura, createUser, makePool)
import Repartix.PgRoll qualified as PgRoll
import Repartix.Receipts (ReceiptsReaderConfig (..))
import Repartix.Telemetry (Telemetry, telemetryFromGlobals)
import Repartix.ULID (ulidsDeTest)
import Site.Api
import Site.Auth (issueToken, mkSessionKey)
import Site.Config qualified as Config
import Site.Mailer (consoleMailer)
import Site.Server (app)
import Site.Types (App (..))
import TestRunner (runTest)

spec :: Spec
spec = aroundAll levantarBase $ do
  describe "grupos" $ do
    golden "grupo-crear" $ \_ ->
      pedido methodPost "/grupo" (Just (toJSON CreateGrupoParams{grupoName = "Viaje", grupoParticipante = "Ana"}))

    golden "grupo-crear-con-cuenta" $ \e ->
      (pedido methodPost "/me/grupos" (Just (toJSON CreateGrupoAsUserParams{grupoName = "Otro viaje"}))){sesion = Just e.sesionDeAna}

    golden "grupo-ver" $ \e ->
      pedido methodGet (grupo e "") Nothing

    golden "grupo-ver-inexistente" $ \_ ->
      pedido methodGet "/grupo/01KDZZZZZZZZZZZZZZZZZZZZZZ" Nothing

    golden "grupo-resumen" $ \e ->
      pedido methodGet (grupo e "/resumen") Nothing

    golden "grupo-editar" $ \e ->
      comoAna e $ pedido methodPut (grupo e "") (Just (toJSON UpdateGrupoParams{nombre = "Viaje a Bariloche", monedaPorDefecto = ARS}))

    goldenDespuesDe "grupo-congelar" borrarLaCena $ \e () ->
      comoAna e $ pedido methodPost (grupo e "/freeze") Nothing

    goldenDespuesDe "grupo-descongelar" congelar $ \e () ->
      comoAna e $ pedido methodDelete (grupo e "/freeze") Nothing

    golden "grupo-guardar-tasas" $ \e ->
      comoAna e $ pedido methodPut (grupo e "/tasas-de-cambio/USD") (Just (toJSON [tasaUsdArs]))

    golden "mis-grupos" $ \e ->
      (pedido methodGet "/me/grupos" Nothing){sesion = Just e.sesionDeAna}

    golden "grupos-nombres" $ \e ->
      pedido methodGet ("/grupos/nombres?id=" <> show e.grupoId) Nothing

  describe "historial" $ do
    golden "eventos-ver" $ \e ->
      pedido methodGet (grupo e "/eventos") Nothing

    goldenDespuesDe "eventos-ver-mas" (\e -> (.id) <$> ultimoEvento e) $ \e masViejo ->
      pedido methodGet (grupo e "/eventos?antesDe=" <> show masViejo) Nothing

    golden "novedades-ver" $ \e ->
      pedido methodGet (grupo e "/participantes/" <> show e.ana.id <> "/novedades") Nothing

    goldenDespuesDe "novedades-marcar-visto" (\e -> (.id) <$> primerEvento e) $ \e ultimo ->
      pedido methodPut (grupo e "/participantes/" <> show e.ana.id <> "/visto") (Just (toJSON ultimo))

  describe "participantes" $ do
    golden "participante-agregar" $ \e ->
      comoAna e $ pedido methodPost (grupo e "/participantes") (Just (toJSON ParticipanteAddParams{name = "Pedro"}))

    golden "participante-editar" $ \e ->
      comoAna e $ pedido methodPut (grupo e "/participantes/" <> show e.juan.id) (Just (toJSON ParticipanteUpdateParams{nombre = "Juan Pérez", datosDeCobro = Just "juan.mp"}))

    golden "participante-borrar-en-uso" $ \e ->
      comoAna e $ pedido methodDelete (grupo e "/participantes/" <> show e.juan.id) Nothing

    goldenDespuesDe "participante-borrar" (\e -> pedirOk @Participante (pedido methodPost (grupo e "/participantes") (Just (toJSON ParticipanteAddParams{name = "Pedro"})))) $ \e pedro ->
      comoAna e $ pedido methodDelete (grupo e "/participantes/" <> show pedro.id) Nothing

    goldenDespuesDe "participante-reclamar" (\e -> sesionNueva e "juan@example.com" "Juan") $ \e sesionDeJuan ->
      (pedido methodPut (grupo e "/participantes/" <> show e.juan.id <> "/claim") Nothing){sesion = Just sesionDeJuan}

    golden "participante-liberar" $ \e ->
      (pedido methodDelete (grupo e "/participantes/" <> show e.ana.id <> "/claim") Nothing){sesion = Just e.sesionDeAna}

    goldenDespuesDe "participante-agregarme" (\e -> sesionNueva e "pedro@example.com" "Pedro") $ \e sesionDePedro ->
      (pedido methodPost (grupo e "/participantes/me") (Just (toJSON ParticipanteAddParams{name = "Pedro"}))){sesion = Just sesionDePedro}

  describe "gastos" $ do
    golden "gastos-listar" $ \e ->
      pedido methodGet (grupo e "/pagos") Nothing

    golden "gasto-ver" $ \e ->
      pedido methodGet (grupo e "/pagos/" <> show e.gasto.pagoId) Nothing

    golden "gasto-ver-con-repartija" $ \e ->
      pedido methodGet (grupo e "/pagos/" <> show e.cena.pagoId) Nothing

    golden "gasto-crear" $ \e ->
      comoAna e $ pedido methodPost (grupo e "/pagos") (Just (toJSON (gastoEntre nullUlid e.juan e.ana)))

    golden "gasto-editar" $ \e ->
      comoAna e $ pedido methodPut (grupo e "/pagos/" <> show e.gasto.pagoId) (Just (toJSON (gastoEntre e.gasto.pagoId e.juan e.ana)))

    golden "gasto-editar-mismos-ids" $ \e ->
      comoAna e $ pedido methodPut (grupo e "/pagos/" <> show e.gasto.pagoId) (Just (toJSON (conLosIdsDe e.gasto (gastoEntre e.gasto.pagoId e.juan e.ana))))

    golden "gasto-guardar-sin-cambios" $ \e ->
      comoAna e $ pedido methodPut (grupo e "/pagos/" <> show e.gasto.pagoId) (Just (toJSON e.gasto))

    golden "gasto-borrar" $ \e ->
      comoAna e $ pedido methodDelete (grupo e "/pagos/" <> show e.gasto.pagoId) Nothing

    golden "pagado-y-consumido" $ \e ->
      pedido methodGet (grupo e "/participantes/" <> show e.ana.id <> "/pagado-y-consumido") Nothing

  describe "repartijas" $ do
    golden "repartija-ver" $ \e ->
      pedido methodGet (repartija e "") Nothing

    golden "repartija-reclamar-item" $ \e ->
      comoAna e $ pedido methodPut (repartija e "/claims") (Just (toJSON (reclamoDeJuan e)))

    goldenDespuesDe "repartija-quitar-reclamo" reclamarItem $ \e claimId ->
      comoAna e $ pedido methodDelete ("/repartijas/claims/" <> show claimId) Nothing

    golden "repartija-marcar-no-consumio" $ \e ->
      comoAna e $ pedido methodPut (repartija e "/no-consumieron/" <> show e.juan.id) Nothing

    goldenDespuesDe "repartija-desmarcar-no-consumio" marcarQueJuanNoConsumio $ \e () ->
      comoAna e $ pedido methodDelete (repartija e "/no-consumieron/" <> show e.juan.id) Nothing

    golden "repartija-accion" $ \e ->
      comoAna e $ pedido methodPost (repartija e "/acciones") (Just (toJSON (AgregarUnidades e.item.id 1)))

  describe "transferencias" $ do
    golden "transferencias-listar" $ \e ->
      pedido methodGet (grupo e "/transferencias") Nothing

    golden "transferencia-crear" $ \e ->
      comoAna e $ pedido methodPost (grupo e "/transferencias") (Just (toJSON (transferenciaDeJuan 50 e)))

    goldenDespuesDe "transferencia-editar" crearTransferencia $ \e transferenciaId ->
      comoAna e $ pedido methodPut (grupo e "/transferencias/" <> show transferenciaId) (Just (toJSON (transferenciaDeJuan 70 e)))

    goldenDespuesDe "transferencia-borrar" crearTransferencia $ \e transferenciaId ->
      comoAna e $ pedido methodDelete (grupo e "/transferencias/" <> show transferenciaId) Nothing

    goldenDespuesDe "transferencia-saldar" (\e -> congelar e >> unaPendiente e) $ \e transferenciaId ->
      comoAna e $ pedido methodPost (grupo e "/transferencias/" <> show transferenciaId <> "/saldar") Nothing

    goldenDespuesDe "transferencia-desmarcar" (\e -> congelar e >> unaPendiente e >>= saldar e) $ \e transferenciaId ->
      comoAna e $ pedido methodDelete (grupo e "/transferencias/" <> show transferenciaId <> "/saldar") Nothing

data Base = Base
  { pool :: Pool Connection
  , telemetry :: Telemetry
  }

levantarBase :: ActionWith Base -> IO ()
levantarBase usar = do
  config <- Config.createConfig "test"
  telemetry <- telemetryFromGlobals config
  runTest telemetry $ do
    PgRoll.init config
    PgRoll.startAndComplete config
  pool <- makePool config
  usar Base{pool, telemetry}

data Escenario = Escenario
  { base :: Base
  , app :: App
  , queries :: IORef [Text]
  , sesionDeAna :: Text
  , grupoId :: ULID
  , ana :: Participante
  , juan :: Participante
  , gasto :: Pago
  , cena :: Pago
  , repartija :: Repartija
  , item :: RepartijaItem
  }

data Pedido = Pedido
  { metodo :: Method
  , ruta :: Text
  , cuerpo :: Maybe Value
  , sesion :: Maybe Text
  , declarado :: Maybe ULID
  }

pedido :: Method -> Text -> Maybe Value -> Pedido
pedido metodo ruta cuerpo = Pedido{metodo, ruta, cuerpo, sesion = Nothing, declarado = Nothing}

comoAna :: Escenario -> Pedido -> Pedido
comoAna e p = p{declarado = Just e.ana.id}

grupo :: Escenario -> Text -> Text
grupo e resto = "/grupo/" <> show e.grupoId <> resto

repartija :: Escenario -> Text -> Text
repartija e resto = "/repartijas/" <> show e.repartija.id <> resto

golden :: FilePath -> (Escenario -> Pedido) -> SpecWith Base
golden nombre armar = goldenDespuesDe nombre (\_ -> pure ()) (\e () -> armar e)

goldenDespuesDe :: FilePath -> (Escenario -> Session a) -> (Escenario -> a -> Pedido) -> SpecWith Base
goldenDespuesDe nombre preparar armar =
  it nombre $ \base -> do
    vaciarLaBase base.pool
    let inicio = UTCTime (fromGregorian 2026 1 1) 0
    fechaActual <- fechasDeTest inicio
    nuevoULID <- ulidsDeTest inicio
    queries <- newIORef []
    aplicacion <- appDeTest base fechaActual nuevoULID queries
    registradas <- flip runSession (app aplicacion) $ do
      e <- escenario base aplicacion queries
      preparado <- preparar e
      let pedidoDelCaso = armar e preparado
      liftIO $ writeIORef queries []
      _ <- mandar pedidoDelCaso
      liftIO $ reverse <$> readIORef queries
    queriesComoEnElGolden nombre registradas

appDeTest :: Base -> IO UTCTime -> IO ULID -> IORef [Text] -> IO App
appDeTest base fechaActual nuevoULID queries = do
  manager <- newManager defaultManagerSettings
  pure
    App
      { beamConnectionPool = base.pool
      , receipts = ReceiptsReaderConfig{apiKey = "", models = [], manager}
      , jwk = mkSessionKey "una clave de test que alcanza los treinta y dos bytes"
      , authPepper = "pimienta"
      , cookieSecure = False
      , mailer = consoleMailer
      , frontendShell = Nothing
      , telemetry = base.telemetry
      , fechaActual
      , nuevoULID
      , espiaDeQueries =
          Just
            EspiaDeQueries
              { alAbrirTransaccion = \nombre -> modifyIORef' queries (("\n-- " <> nombre) :)
              , alMandarQuery = \sql -> modifyIORef' queries ((sql <> ";") :)
              }
      }

escenario :: Base -> App -> IORef [Text] -> Session Escenario
escenario base aplicacion queries = do
  (_, sesionDeAna) <- liftIO $ cuentaConSesion base aplicacion "ana@example.com" "Ana"
  let sinEscenario = pedido methodGet "" Nothing
  creado <- pedirOk @Grupo (sinEscenario{metodo = methodPost, ruta = "/me/grupos", cuerpo = Just (toJSON CreateGrupoAsUserParams{grupoName = "Viaje"}), sesion = Just sesionDeAna})
  let ana = case creado.participantes of
        [p] -> p
        _ -> panic "se esperaba un solo participante"
      enElGrupo resto = "/grupo/" <> show creado.id <> resto
  juan <- pedirOk @Participante (sinEscenario{metodo = methodPost, ruta = enElGrupo "/participantes", cuerpo = Just (toJSON ParticipanteAddParams{name = "Juan"})})
  gasto <- pedirOk @Pago (sinEscenario{metodo = methodPost, ruta = enElGrupo "/pagos", cuerpo = Just (toJSON (gastoEntre nullUlid ana juan))})
  cena <- pedirOk @Pago (sinEscenario{metodo = methodPost, ruta = enElGrupo "/pagos", cuerpo = Just (toJSON (conRepartija ana))})
  let laRepartija = case cena.deudores.tipo of
        TipoDistribucionRepartija r -> r
        _ -> panic "esperaba una repartija en deudores"
      elItem = case laRepartija.items of
        [i] -> i
        _ -> panic "esperaba un solo item"
  pure Escenario{base, app = aplicacion, queries, sesionDeAna, grupoId = creado.id, ana, juan, gasto, cena, repartija = laRepartija, item = elItem}

cuentaConSesion :: Base -> App -> Email -> Text -> IO (User, Text)
cuentaConSesion base aplicacion email nombre = do
  cuenta <-
    Pool.withResource base.pool $ \conn ->
      conTransaccionDeEscritura ContextoPg{telemetry = base.telemetry, fechaActual = aplicacion.fechaActual, nuevoULID = aplicacion.nuevoULID, espia = Nothing} conn
        $ createUser email nombre
  token <- issueToken aplicacion.jwk cuenta >>= either (panic . show) pure
  pure (cuenta, token)

sesionNueva :: Escenario -> Email -> Text -> Session Text
sesionNueva e email nombre = liftIO $ snd <$> cuentaConSesion e.base e.app email nombre

mandar :: Pedido -> Session SResponse
mandar p =
  srequest
    $ SRequest
      (setPath defaultRequest{requestMethod = p.metodo, requestHeaders = encabezados} (encodeUtf8 ("/api" <> p.ruta)))
      (maybe "" encode p.cuerpo)
  where
    encabezados =
      [("Content-Type", "application/json"), ("Accept", "application/json")]
        <> [("Cookie", "session=" <> encodeUtf8 token) | Just token <- [p.sesion]]
        <> [("X-Participante", show participante) | Just participante <- [p.declarado]]

pedirOk :: (FromJSON a) => Pedido -> Session a
pedirOk p = do
  respuesta <- mandar p
  case eitherDecode (simpleBody respuesta) of
    Right a | statusCode (simpleStatus respuesta) == 200 -> pure a
    _ -> panic $ "falló " <> decodeUtf8 p.metodo <> " " <> p.ruta <> ": " <> show (simpleStatus respuesta) <> " " <> decodeUtf8 (LBS.toStrict (simpleBody respuesta))

queriesComoEnElGolden :: FilePath -> [Text] -> Expectation
queriesComoEnElGolden nombre queries = do
  let archivo = "test/golden/queries/" <> nombre <> ".sql"
      actual = Text.strip (Text.unlines queries) <> "\n"
  aceptar <- isJust <$> lookupEnv "GOLDEN_ACEPTAR"
  guardado <- (Just <$> readFile archivo) `catch` \(_ :: IOException) -> pure Nothing
  case guardado of
    Just esperado
      | not aceptar ->
          Text.lines actual `shouldBe` Text.lines esperado
    _ -> writeFile archivo actual

vaciarLaBase :: Pool Connection -> IO ()
vaciarLaBase pool = Pool.withResource pool $ \conn -> do
  tablas <- query_ @(Only Text) conn "SELECT tablename FROM pg_tables WHERE schemaname = 'public'"
  unless (null tablas)
    $ void
    $ execute_ conn
    $ fromString
    $ toS
    $ "TRUNCATE "
    <> Text.intercalate ", " (fmap (\(Only tabla) -> "public.\"" <> tabla <> "\"") tablas)
    <> " CASCADE"

borrarLaCena :: Escenario -> Session ()
borrarLaCena e = void $ pedirOk @ULID (pedido methodDelete (grupo e "/pagos/" <> show e.cena.pagoId) Nothing)

congelar :: Escenario -> Session ()
congelar e = do
  borrarLaCena e
  void $ pedirOk @Grupo (pedido methodPost (grupo e "/freeze") Nothing)

unaPendiente :: Escenario -> Session ULID
unaPendiente e =
  pedirOk @[Transferencia] (pedido methodGet (grupo e "/transferencias") Nothing) <&> \case
    t : _ -> t.id
    [] -> panic "el congelamiento no dejó transferencias"

saldar :: Escenario -> ULID -> Session ULID
saldar e transferenciaId =
  transferenciaId <$ pedirOk @Transferencia (pedido methodPost (grupo e "/transferencias/" <> show transferenciaId <> "/saldar") Nothing)

crearTransferencia :: Escenario -> Session ULID
crearTransferencia e = (.id) <$> pedirOk @Transferencia (pedido methodPost (grupo e "/transferencias") (Just (toJSON (transferenciaDeJuan 50 e))))

reclamarItem :: Escenario -> Session ULID
reclamarItem e = do
  resultado <- pedirOk @ResultadoClaim (pedido methodPut (repartija e "/claims") (Just (toJSON (reclamoDeJuan e))))
  case resultado of
    ClaimAceptado guardada | claim : _ <- guardada.repartija.claims -> pure claim.id
    _ -> panic "no quedó el claim"

marcarQueJuanNoConsumio :: Escenario -> Session ()
marcarQueJuanNoConsumio e = void $ pedirOk @RepartijaForFrontend (pedido methodPut (repartija e "/no-consumieron/" <> show e.juan.id) Nothing)

primerEvento :: Escenario -> Session Evento
primerEvento e =
  pedirOk @PaginaDeEventos (pedido methodGet (grupo e "/eventos") Nothing) <&> \pagina -> case pagina.eventos of
    evento : _ -> evento
    [] -> panic "el grupo no tiene eventos"

ultimoEvento :: Escenario -> Session Evento
ultimoEvento e =
  pedirOk @PaginaDeEventos (pedido methodGet (grupo e "/eventos") Nothing) <&> \pagina -> case lastMay pagina.eventos of
    Just evento -> evento
    Nothing -> panic "el grupo no tiene eventos"

reclamoDeJuan :: Escenario -> RepartijaClaim
reclamoDeJuan e = RepartijaClaim nullUlid (ParticipanteId e.juan.id) e.item.id (Just 1)

transferenciaDeJuanA :: Participante -> Participante -> Monto -> NuevaTransferenciaParams
transferenciaDeJuanA desde hacia monto = NuevaTransferenciaParams{from = ParticipanteId desde.id, to = ParticipanteId hacia.id, monto, moneda = ARS}

transferenciaDeJuan :: Monto -> Escenario -> NuevaTransferenciaParams
transferenciaDeJuan monto e = transferenciaDeJuanA e.juan e.ana monto

tasaUsdArs :: TasaDeCambio
tasaUsdArs = TasaDeCambio{id = nullUlid, unaMoneda = USD, otraMoneda = ARS, unMonto = 1, otroMonto = 1350}

gastoEntre :: ULID -> Participante -> Participante -> Pago
gastoEntre pagoId pagador deudor =
  Pago
    { pagoId
    , monto = 100
    , moneda = ARS
    , nombre = "Cena"
    , fecha = fromGregorian 2026 1 1
    , pagadores = distribucion [MontoFijo 100 (ParticipanteId pagador.id)]
    , deudores = distribucion [MontoFijo 100 (ParticipanteId deudor.id)]
    }
  where
    distribucion partes = Distribucion nullUlid $ TipoDistribucionPartes $ DistribucionPartes nullUlid partes

conLosIdsDe :: Pago -> Pago -> Pago
conLosIdsDe guardado nuevo =
  Pago
    { pagoId = guardado.pagoId
    , monto = nuevo.monto
    , moneda = nuevo.moneda
    , nombre = nuevo.nombre
    , fecha = nuevo.fecha
    , pagadores = mismosIds guardado.pagadores nuevo.pagadores
    , deudores = mismosIds guardado.deudores nuevo.deudores
    }
  where
    mismosIds vieja nueva = case (vieja.tipo, nueva.tipo) of
      (TipoDistribucionPartes partesViejas, TipoDistribucionPartes partesNuevas) ->
        Distribucion vieja.id $ TipoDistribucionPartes $ DistribucionPartes partesViejas.id partesNuevas.partes
      _ -> Distribucion vieja.id nueva.tipo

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
        Distribucion nullUlid
          $ TipoDistribucionRepartija
          $ Repartija nullUlid "Cena" 0 SobrasNoDistribuir [RepartijaItem nullUlid "Pizza" 100 4] [] []
    }
