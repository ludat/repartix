{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}

module Repartix.EventosGuardadosSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import GHC.Generics
import Protolude
import System.Directory (listDirectory)
import System.FilePath (dropExtension, (</>))
import Test.Hspec

import Repartix.Evento
import Repartix.Persistence.FormatoDeEvento (leerEvento, payloadDeEvento, tipoDeEvento)

directorio :: FilePath
directorio = "test/golden/eventos"

spec :: Spec
spec = describe "eventos guardados" $ do
  archivos <- runIO $ sort <$> listDirectory directorio

  forM_ archivos $ \archivo ->
    it (archivo <> " se sigue pudiendo leer (si falla, no edites el archivo: agregá un tipo nuevo y seguí leyendo el viejo)") $ do
      let tipo = toS (dropExtension archivo)
      payloads <- leer archivo
      payloads `shouldNotBe` []
      forM_ payloads $ \payload ->
        case leerEvento tipo payload of
          Left e -> expectationFailure (toS e <> "\n" <> show payload)
          Right evento -> do
            leerEvento (tipoDeEvento evento) (payloadDeEvento evento) `shouldBe` Right evento

  it "hay al menos un payload guardado de cada tipo de evento" $ do
    eventos <- concat <$> traverse leerArchivo archivos
    let guardados = Set.fromList (fmap constructorDe eventos)
    Set.fromList (constructores @(Rep TipoEvento)) `Set.difference` guardados `shouldBe` Set.empty

  it "la versión que se escribe de cada evento tiene su archivo" $ do
    eventos <- concat <$> traverse leerArchivo archivos
    let conArchivo = Set.fromList (fmap (toS . dropExtension) archivos)
    Set.fromList (fmap tipoDeEvento eventos) `Set.difference` conArchivo `shouldBe` Set.empty

leer :: FilePath -> IO [Aeson.Value]
leer archivo =
  LBS.readFile (directorio </> archivo)
    >>= either (\e -> panic (toS archivo <> ": " <> toS e)) pure
    . Aeson.eitherDecode

leerArchivo :: FilePath -> IO [TipoEvento]
leerArchivo archivo = do
  payloads <- leer archivo
  pure $ rights $ fmap (leerEvento (toS (dropExtension archivo))) payloads

constructorDe :: TipoEvento -> Text
constructorDe = nombreDe . from

class Constructores (f :: Type -> Type) where
  constructores :: [Text]
  nombreDe :: f p -> Text

instance (Constructores f) => Constructores (D1 meta f) where
  constructores = constructores @f
  nombreDe (M1 x) = nombreDe x

instance (Constructores f, Constructores g) => Constructores (f :+: g) where
  constructores = constructores @f <> constructores @g
  nombreDe = \case
    L1 x -> nombreDe x
    R1 x -> nombreDe x

instance (KnownSymbol nombre) => Constructores (C1 ('MetaCons nombre fixity campos) f) where
  constructores = [toS (symbolVal (Proxy @nombre))]
  nombreDe _ = toS (symbolVal (Proxy @nombre))
