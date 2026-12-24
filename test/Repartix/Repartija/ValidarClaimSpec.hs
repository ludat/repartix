module Repartix.Repartija.ValidarClaimSpec (
  spec,
) where

import Protolude
import Test.Hspec

import Repartix
import Repartix.TestUtils

spec :: Spec
spec = describe "validarClaim" $ do
  it "en un item sin reclamar se puede reclamar de cualquier forma" $ do
    validarClaim (conClaims []) (porCantidad 1 2) `shouldBe` Right ()
    validarClaim (conClaims []) (equitativo 1) `shouldBe` Right ()

  it "se puede sumar a la forma en que ya se reparte el item" $ do
    validarClaim (conClaims [porCantidad 2 1]) (porCantidad 1 1) `shouldBe` Right ()
    validarClaim (conClaims [equitativo 2]) (equitativo 1) `shouldBe` Right ()

  it "no se puede reclamar de otra forma que la de los demás" $ do
    validarClaim (conClaims [porCantidad 2 1]) (equitativo 1) `shouldBe` Left ClaimMezclaFormasDeRepartir
    validarClaim (conClaims [equitativo 2]) (porCantidad 1 1) `shouldBe` Left ClaimMezclaFormasDeRepartir

  it "el único que reclamó puede cambiar de forma" $ do
    validarClaim (conClaims [porCantidad 1 2]) (equitativo 1) `shouldBe` Right ()
    validarClaim (conClaims [equitativo 1]) (porCantidad 1 2) `shouldBe` Right ()

  it "los claims de otros items no importan" $ do
    let deOtroItem = RepartijaClaim (fakeUlid 300) (participante 2) otroItem Nothing
    validarClaim (conClaims [deOtroItem]) (porCantidad 1 1) `shouldBe` Right ()

  it "en un item que ya quedó mixto se puede seguir cambiando para arreglarlo" $ do
    let mixto = conClaims [porCantidad 1 2, equitativo 2, equitativo 3]
    validarClaim mixto (porCantidad 1 1) `shouldBe` Right ()
    validarClaim mixto (equitativo 1) `shouldBe` Right ()
    validarClaim mixto (porCantidad 2 1) `shouldBe` Right ()

  it "en un item que ya quedó mixto un cambio que lo deja mixto igual se permite" $ do
    let mixto = conClaims [porCantidad 1 1, equitativo 2]
    validarClaim mixto (porCantidad 1 3) `shouldBe` Right ()
    validarClaim mixto (equitativo 3) `shouldBe` Right ()
    validarClaim mixto (porCantidad 4 1) `shouldBe` Right ()

  it "no se puede reclamar un item de otra repartija" $ do
    validarClaim (conClaims []) (RepartijaClaim nullUlid (participante 1) (fakeUlid 999) Nothing)
      `shouldBe` Left ClaimDeItemAjeno

  it "no se pueden reclamar cero unidades ni menos" $ do
    validarClaim (conClaims []) (porCantidad 1 0) `shouldBe` Left ClaimConCantidadInvalida
    validarClaim (conClaims []) (porCantidad 1 (-1)) `shouldBe` Left ClaimConCantidadInvalida

item :: ULID
item = fakeUlid 2

otroItem :: ULID
otroItem = fakeUlid 3

porCantidad :: Integer -> Int -> RepartijaClaim
porCantidad p n = RepartijaClaim (fakeUlid (100 + p)) (participante p) item (Just n)

equitativo :: Integer -> RepartijaClaim
equitativo p = RepartijaClaim (fakeUlid (100 + p)) (participante p) item Nothing

conClaims :: [RepartijaClaim] -> Repartija
conClaims claims =
  Repartija
    { id = fakeUlid 1
    , nombre = "cena"
    , extra = 0
    , distribucionDeSobras = SobrasNoDistribuir
    , items =
        [ RepartijaItem item "Pizza" (mkMonto 2 3000) 3
        , RepartijaItem otroItem "Birra" (mkMonto 2 1000) 1
        ]
    , claims = claims
    , noConsumieron = []
    }
