module Repartix.FechaActual (
  MonadFechaActual (..),
  fechaDelSistema,
  fechasDeTest,
) where

import Data.IORef (atomicModifyIORef', newIORef)
import Data.Time (UTCTime, addUTCTime, getCurrentTime)

import Preludat

class (Monad m) => MonadFechaActual m where
  conseguirFechaActual :: m UTCTime

instance (MonadFechaActual m) => MonadFechaActual (ExceptT e m) where
  conseguirFechaActual = lift conseguirFechaActual

fechaDelSistema :: IO UTCTime
fechaDelSistema = getCurrentTime

fechasDeTest :: UTCTime -> IO (IO UTCTime)
fechasDeTest inicio = do
  segundos <- newIORef (0 :: Integer)
  pure $ do
    transcurridos <- atomicModifyIORef' segundos (\s -> (s + 1, s))
    pure $ addUTCTime (fromIntegral transcurridos) inicio
