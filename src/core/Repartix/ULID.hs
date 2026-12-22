{-# OPTIONS_GHC -Wno-orphans #-}

module Repartix.ULID (
  module Data.ULID,
  nullUlid,
  MonadGenerarULID (..),
  ulidDelSistema,
  ulidsDeTest,
) where

import Control.Monad
import Data.Aeson
import Data.Aeson.Types
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.ULID hiding (getULID)
import Data.ULID qualified as DeLaLibreria (getULID)
import Elm.TyRep (
  EPrimAlias (..),
  ETCon (..),
  EType (..),
  ETypeDef (..),
  ETypeName (..),
  IsElmDefinition (..),
 )
import Protolude
import Servant.API

instance ToJSON ULID where
  toJSON :: ULID -> Value
  toJSON = String . show

instance FromJSON ULID where
  parseJSON :: Value -> Parser ULID
  parseJSON = withText "ULID" $ \t ->
    case readMaybe @ULID t of
      Just ulid -> pure ulid
      Nothing -> fail "Invalid ulid"

instance ToJSONKey ULID

instance FromJSONKey ULID

instance ToHttpApiData ULID where
  toQueryParam :: ULID -> Text
  toQueryParam = show

instance FromHttpApiData ULID where
  parseUrlPiece :: Text -> Either Text ULID
  parseUrlPiece t = do
    case readMaybe @ULID t of
      Just ulid -> pure ulid
      Nothing -> Left $ "cant parse a ulid from: " <> show t <> ""

instance IsElmDefinition ULID where
  compileElmDef :: Proxy ULID -> ETypeDef
  compileElmDef _ =
    ETypePrimAlias (EPrimAlias{epa_name = ETypeName{et_name = "ULID", et_args = []}, epa_type = ETyCon (ETCon{tc_name = "String"})})

nullUlid :: ULID
nullUlid = fromRight (panic "impossible") $ ulidFromInteger 0

class (Monad m) => MonadGenerarULID m where
  generarULID :: m ULID

instance (MonadGenerarULID m) => MonadGenerarULID (ExceptT e m) where
  generarULID = lift generarULID

ulidDelSistema :: IO ULID
ulidDelSistema = DeLaLibreria.getULID

ulidsDeTest :: UTCTime -> IO (IO ULID)
ulidsDeTest inicio = do
  generados <- newIORef (0 :: Integer)
  let milisegundosDeInicio = floor (utcTimeToPOSIXSeconds inicio * 1000) :: Integer
      primero = milisegundosDeInicio * 2 ^ (80 :: Integer)
  pure $ do
    n <- atomicModifyIORef' generados (\i -> (i + 1, i))
    ulidDesdeEntero (primero + n)

ulidDesdeEntero :: Integer -> IO ULID
ulidDesdeEntero n = either (\motivo -> panic $ "ULID inválido: " <> motivo) pure (ulidFromInteger n)
