{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Site.Types (
  App (..),
  AppHandler (..),
) where

import Control.Monad.Reader
import Crypto.JWT (JWK)
import Data.Pool
import Data.Time (UTCTime)
import Database.Beam.Postgres qualified as Beam
import Katip qualified
import OpenTelemetry.Trace.Core qualified as Otel
import Servant

import Preludat
import Repartix.FechaActual (MonadFechaActual (..))
import Repartix.Persistence qualified as Persistence
import Repartix.Receipts
import Repartix.Telemetry (Telemetry (..))
import Repartix.Telemetry qualified as Telemetry
import Repartix.ULID (MonadGenerarULID (..), ULID)
import Site.Frontend (FrontendShell)
import Site.Mailer (Mailer)

data App = App
  { beamConnectionPool :: Pool Beam.Connection
  , receipts :: ReceiptsReaderConfig
  , jwk :: JWK
  -- ^ Symmetric key used to sign and verify session JWTs.
  , authPepper :: ByteString
  -- ^ Server secret peppering the login-code commitment (see "Site.Auth").
  , cookieSecure :: Bool
  -- ^ Whether session cookies are marked @Secure@ (HTTPS only). Off in dev.
  , mailer :: Mailer
  -- ^ Delivers login confirmation codes (console in dev, email in prod).
  , frontendShell :: Maybe FrontendShell
  -- ^ @public\/index.html@, parsed at startup. 'Nothing' when there is no built
  -- frontend to serve (a backend run on its own in dev).
  , telemetry :: Telemetry
  -- ^ Los providers y el estado de logging de Katip, todo junto: es lo que hace
  -- que las instancias de abajo sean cirugía sobre un solo campo.
  , fechaActual :: IO UTCTime
  , nuevoULID :: IO ULID
  , espiaDeQueries :: Maybe Persistence.EspiaDeQueries
  }

instance Telemetry.HasTelemetry App where
  getTelemetry app = app.telemetry
  overTelemetry f app = app{telemetry = f app.telemetry}

newtype AppHandler a = AppHandler {runAppHandler :: ReaderT App Servant.Handler a}
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadReader App
    , MonadError ServerError
    )
  deriving
    (Katip.Katip, Katip.KatipContext, Telemetry.MonadTracer)
    via (Telemetry.ViaTelemetry (ReaderT App Servant.Handler))

instance MonadFechaActual AppHandler where
  conseguirFechaActual = asks (.fechaActual) >>= liftIO

instance MonadGenerarULID AppHandler where
  generarULID = asks (.nuevoULID) >>= liftIO

instance Persistence.MonadPg AppHandler where
  runBeamWrite dbAction = conUnaConexionDelPool $ \contexto conn ->
    Persistence.conTransaccionDeEscritura contexto conn dbAction

  runBeamFastRead dbAction = conUnaConexionDelPool $ \contexto conn ->
    Persistence.conTransaccionDeLecturaRapida contexto conn dbAction

conUnaConexionDelPool :: (Persistence.ContextoPg -> Beam.Connection -> IO a) -> AppHandler a
conUnaConexionDelPool accion = do
  app <- ask
  liftIO
    $ Persistence.conConexionDelPool app.telemetry app.beamConnectionPool
    $ accion
      Persistence.ContextoPg
        { telemetry = app.telemetry
        , fechaActual = app.fechaActual
        , nuevoULID = app.nuevoULID
        , espia = app.espiaDeQueries
        }

instance Telemetry.MonadTelemetry AppHandler where
  inSpan' name action = do
    app <- ask
    outcome <-
      liftIO
        $ Otel.inSpan' app.telemetry.tracer name Otel.defaultSpanArguments
        $ \span -> runHandler $ runReaderT (runAppHandler (action span)) app
    either throwError pure outcome
